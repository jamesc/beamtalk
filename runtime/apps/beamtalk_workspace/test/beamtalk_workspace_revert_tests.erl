%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_revert_tests).

-moduledoc """
End-to-end tests for the ChangeLog revert completeness set (ADR 0082):

  - Reverting a newly-added *method* removes it from the live image.
  - Reverting a newly-added *class* removes the class from the live image.
  - Reverting a *class-side* method works symmetrically with instance
    side — a modify re-installs the prior class-side body; an add removes it.

Also covers the stdlib policy `beamtalk_repl_eval:remove_method/3,4` gates on
(ADR 0112 Phase 1): `remove_method/3` (the revert-of-an-add path
above) keeps refusing stdlib classes, while `remove_method/4` with
`allow_stdlib` reaches them — the mechanism `removeSelector:` (ADR 0112 Phase
2) drives.

ADR 0113 Phase 1: also covers `"remove-class"` ChangeLog entries
appended by `beamtalk_behaviour_intrinsics:classRemoveFromSystemByName/1` —
an ordinary in-project class's removal (flushable, sourceFile + prev_source
recovered) and a ClassBuilder (dynamic) class's removal
(`not_flushable_reason: "dynamic"`). Needs this module's full-stack scaffolding
for the same reason the `removeSelector:` coverage above does: the append
routes through `beamtalk_repl_eval`/`beamtalk_workspace_changelog`, both of
which are no-ops without a running workspace.

Also covers `beamtalk_class_refactor:classRemoveSelector/2` /
`classRemoveSelectorIfAbsent/3` themselves for every scenario that needs this
module's live-workspace scaffolding — the local-method-table removal branch
routes through `beamtalk_repl_eval:remove_method/4` exactly like the revert
tests above, so it needs the identical `beamtalk_workspace_meta` +
real-on-disk-source setup and cannot run under plain BUnit (no workspace app
running there — the same reason `compile:source:`/`tryCompile:source:` have
no BUnit coverage either, only `tests/repl-protocol/cases/*.btscript`).
Functional re-exposure (an actual dispatch after removal), extension
removal, `removeSelector:ifAbsent:`'s block execution context, and the full
Beamtalk-syntax surface are covered by
`tests/repl-protocol/cases/remove_selector.btscript` instead; the tests here
are the structural/error-path checks that are more naturally expressed
against the Erlang primitives directly (mirroring `remove_method_*` above),
plus the stdlib-class scenario that needs `define_stdlib_class/3`'s
`stdlib/src/`-pathed scaffolding — the same reason similar stdlib coverage
lives here rather than in a `.bt`/`.btscript` file.

ADR 0113 Phase 3: also covers `revert:` itself for `"remove-class"`
entries — recompile+reinstall the whole class from `prev_source_ref`, reusing
the `newClass:at:` install path (`find_revert_target/3`'s `reinstall_class`
outcome, `beamtalk_workspace_revert:reinstall_reverted_class/5`,
`beamtalk_repl_loader_newclass:revert_remove_class/2`) — and the post-flush "nothing to
revert" degrade for both `"remove-method"` and `"remove-class"` entries (an
entry drops out of the active ChangeLog view once flushed, matching ADR
0082/0113's documented "best-effort, pre-flush semantics only" contract).

Also covers
`check_no_external_drift/3` — the drift check `reinstall_reverted_class/5`
runs before reinstalling a pending `"remove-class"` entry's snapshot, so a
concurrent out-of-band edit landing on the recorded `sourceFile` while the
removal sat pending is detected (and refused) instead of silently discarded.

Also covers the edits of a class without a file (typed at a prompt, or replaced by an
evaluated text): the entry itself records what the method was before (BT-6989).

These boot the full stack (compiler port + runtime + workspace_meta + changelog)
against an isolated, in-project temp tree so the live install / remove and the
flushable-with-prev-source recording paths run for real, then drive revert
through the public `revert_method/2` / `changeLogRevert/1` surface.

Each test uses a UNIQUE workspace_id + temp project dir and cleans up (workspace
servers, loaded modules, temp tree) in an `after`/teardown block so a failed
assertion cannot leak state into another run (a fixed-id reuse pollutes the
persisted ChangeLog and produces misleading results).
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%====================================================================
%% Fixtures
%%====================================================================

revert_e2e_test_() ->
    {setup, fun suite_setup/0, fun suite_teardown/1,
        {foreach, fun case_setup/0, fun case_teardown/1, [
            fun revert_added_instance_method_removes_it/1,
            fun revert_modified_instance_method_restores_prior_body/1,
            fun revert_on_an_mcp_session_is_recorded_as_an_agents/1,
            fun revert_added_class_side_method_removes_it/1,
            %% Undoing an add retires its ChangeLog entries, so a later flush
            %% does not write the undone method to disk.
            fun revert_added_instance_method_retires_its_entry/1,
            fun revert_added_class_side_method_retires_its_entry/1,
            fun revert_added_then_patched_instance_method_retires_every_entry/1,
            fun revert_added_then_patched_class_side_method_retires_every_entry/1,
            fun revert_added_method_keeps_other_pending_entries/1,
            fun revert_patch_of_a_renamed_selector_keeps_the_rename_entry/1,
            fun revert_patch_made_before_a_rename_is_refused_until_that_is_undone/1,
            fun revert_patch_of_a_method_that_a_later_rename_rewrote_is_refused/1,
            fun revert_patch_of_a_class_renamed_or_removed_since_is_refused/1,
            fun revert_is_refused_when_another_class_has_the_name_now/1,
            fun revert_of_a_new_class_leaves_another_one_with_its_name/1,
            fun revert_of_an_edit_made_after_a_class_rename_works/1,
            fun revert_of_a_rename_leaves_another_class_with_the_name/1,
            fun revert_waits_for_a_rename_before_it_looks/1,
            fun revert_of_a_definition_after_its_superclass_was_renamed_is_refused/1,
            fun revert_of_an_edit_of_a_moved_class_works/1,
            fun revert_of_a_trial_edit_works_after_its_class_got_another_file/1,
            fun revert_added_method_that_is_already_gone_retires_its_entry/1,
            fun undoing_a_trial_edit_goes_back_to_what_was_saved/1,
            fun revert_modified_class_side_method_restores_prior_body/1,
            fun revert_new_class_removes_the_class/1,
            %% Edits of a new class before its first flush.
            fun flush_writes_a_new_class_with_its_edits/1,
            fun flush_writes_a_new_class_with_its_new_definition/1,
            fun flush_leaves_out_a_method_added_and_removed_again/1,
            fun flush_does_not_write_a_method_removed_before_it_was_saved/1,
            fun edits_of_a_new_class_flush_after_the_class_itself/1,
            fun edits_of_a_new_class_alone_ask_for_the_class_first/1,
            fun edits_of_an_unselected_new_class_do_not_stop_the_rest/1,
            fun undoing_an_edit_of_a_new_class_goes_back_to_its_source/1,
            fun undoing_a_method_added_to_a_new_class_removes_it/1,
            fun flush_reports_an_edit_it_cannot_write/1,
            %% BT-6905: undoing a whole-class redefinition.
            fun undoing_a_redefinition_brings_the_class_back/1,
            fun undoing_a_redefinition_undoes_the_ones_before_it/1,
            fun undoing_a_redefinition_keeps_edits_made_before_it/1,
            fun undoing_a_redefinition_is_refused_while_a_later_edit_would_be_lost/1,
            fun undoing_a_redefinition_is_refused_when_the_file_was_loaded_since/1,
            fun undoing_a_redefinition_goes_back_to_the_file_loaded_before_it/1,
            fun undoing_a_redefinition_can_be_retried_after_a_failed_retire/1,
            fun undoing_a_typed_redefinition_gives_the_class_its_file_back/1,
            fun undoing_a_redefinition_of_a_class_removed_since_is_refused/1,
            fun undoing_a_redefinition_without_its_earlier_source_is_refused/1,
            fun undoing_the_creation_of_a_redefined_class_removes_it/1,
            fun undoing_the_redefinition_of_a_new_class_leaves_it_new/1,
            fun undoing_a_redefinition_keeps_the_entry_of_an_edit_queued_behind_it/1,
            fun undoing_a_redefinition_is_refused_after_a_rename_that_rewrote_the_class/1,
            fun undoing_a_redefinition_does_not_bring_back_an_undone_method/1,
            fun undoing_a_redefinition_that_dropped_an_undone_method_is_refused/1,
            fun undoing_a_redefinition_after_a_method_was_undone_before_it/1,
            fun undoing_a_redefinition_leaves_an_earlier_rename_to_undo/1,
            fun undoing_a_redefinition_keeps_a_rename_made_before_the_last_one/1,
            fun undoing_a_redefinition_when_the_name_was_another_class_s/1,
            fun undoing_a_rename_does_not_undo_a_later_redefinition/1,
            fun undoing_a_removal_leaves_a_later_class_of_that_name/1,
            fun undoing_a_new_class_leaves_the_removal_before_it/1,
            %% ADR 0169: undoing a set of entries in one step.
            fun undoing_a_set_goes_back_to_before_its_first_edit/1,
            fun undoing_a_set_keeps_an_unsaved_edit_made_before_it/1,
            fun undoing_a_set_keeps_an_unsaved_redefinition_made_before_it/1,
            fun undoing_a_set_leaves_what_was_edited_after_it/1,
            fun undoing_a_set_restores_removed_methods_and_removes_added_ones/1,
            fun undoing_a_set_removes_the_classes_it_created/1,
            fun undoing_a_set_leaves_a_created_class_that_was_edited_since/1,
            fun undoing_a_set_brings_a_removed_class_back/1,
            fun undoing_a_set_brings_back_a_class_it_edited_and_removed/1,
            fun undoing_a_set_brings_back_a_class_it_redefined_and_removed/1,
            fun undoing_a_set_brings_a_removed_class_back_with_a_persons_edit/1,
            fun undoing_a_set_leaves_a_removed_class_whose_file_was_edited/1,
            fun undoing_a_set_removes_a_superclass_it_extracted/1,
            fun undoing_a_set_undoes_a_rename_and_the_edits_around_it/1,
            fun undoing_a_set_undoes_a_selector_rename_and_edits_it_did_not_touch/1,
            fun undoing_a_set_undoes_a_rename_between_two_edits_of_a_method/1,
            fun undoing_a_set_leaves_an_edit_whose_earlier_text_a_rename_changed/1,
            fun undoing_a_set_leaves_edits_from_before_someone_elses_rename/1,
            fun undoing_a_set_leaves_another_class_that_has_the_name_now/1,
            fun undoing_a_set_restores_a_method_written_outside_its_class/1,
            fun undoing_a_set_records_the_restored_signatures/1,
            fun undoing_a_set_leaves_what_was_saved_meanwhile/1,
            fun undoing_a_set_undoes_a_redefinition_and_the_edits_around_it/1,
            fun undoing_a_set_does_not_bring_back_what_was_undone_since/1,
            fun undoing_a_set_leaves_a_class_loaded_from_its_file_since/1,
            fun undoing_a_set_goes_back_to_the_file_loaded_before_its_last_redefinition/1,
            fun undoing_a_set_can_be_retried_after_a_failed_retire/1,
            fun undoing_a_set_with_a_saved_entry_undoes_nothing/1,
            fun undoing_a_set_twice_has_nothing_left_to_undo/1,
            fun undoing_a_set_takes_a_list_of_change_entries/1,
            fun remove_method_default_still_refuses_stdlib/1,
            fun remove_method_allow_stdlib_removes_from_a_stdlib_class/1,
            fun remove_method_unknown_policy_fails_closed/1,
            fun remove_selector_instance_side_removes_local_method/1,
            fun remove_selector_class_side_removes_local_method/1,
            fun remove_selector_absent_raises_selector_not_found/1,
            fun remove_selector_if_absent_returns_block_value_on_absence/1,
            fun remove_selector_if_absent_returns_receiver_on_success/1,
            fun remove_selector_allow_stdlib_removes_from_a_stdlib_class/1,
            %% ADR 0112 Phase 3: "remove-method" ChangeLog entries +
            %% the (class, selector, side) flush-shadow-key / revert-side-
            %% resolution required fix.
            fun remove_selector_instance_side_logs_remove_method_changelog_entry/1,
            fun remove_selector_class_side_logs_remove_method_changelog_entry/1,
            %% ADR 0113 Phase 1: "remove-class" ChangeLog entries
            %% for `removeFromSystem`.
            fun remove_from_system_logs_remove_class_changelog_entry/1,
            fun remove_from_system_dynamic_class_logs_not_flushable_dynamic/1,
            fun remove_selector_and_instance_patch_do_not_shadow_across_sides/1,
            fun revert_remove_method_entry_restores_removed_instance_method/1,
            fun revert_remove_method_entry_restores_removed_class_side_method/1,
            fun revert_selects_correct_side_entry_when_both_sides_have_entries/1,
            fun revert_method_selects_correct_side_entry_when_both_sides_have_entries/1,
            fun revert_method_side_agnostic_fallback_still_picks_highest_seq/1,
            fun recover_prev_from_disk_resolves_remove_method_entry_via_entry_side/1,
            %% ADR 0113 Phase 3: `revert:` extended to `"remove-class"`
            %% entries, and the post-flush "nothing to revert" degrade for both
            %% `"remove-method"` and `"remove-class"`.
            fun revert_remove_class_entry_reinstalls_the_class/1,
            fun revert_remove_class_entry_leaves_no_phantom_pending_entry/1,
            fun revert_remove_class_entry_dynamic_class_has_no_source_to_reinstall_from/1,
            fun revert_remove_class_entry_recovers_prev_source_from_disk_when_changelog_copy_missing/1,
            %% Drift detection
            %% between the recorded `prev_source_ref` snapshot and the current
            %% on-disk file before a pending "remove-class" entry is treated
            %% as cleanly reverted.
            fun revert_remove_class_entry_no_drift_reverts_as_before/1,
            fun revert_remove_class_entry_detects_external_drift_and_refuses_to_reinstall/1,
            fun revert_remove_class_entry_after_edits_of_the_class/1,
            fun revert_remove_class_entry_after_edits_on_a_shared_line/1,
            fun revert_remove_class_entry_after_the_file_was_reordered/1,
            fun revert_remove_class_entry_with_a_pending_rename/1,
            fun revert_remove_class_entry_detects_file_deleted_externally/1,
            fun revert_remove_method_entry_after_flush_is_unsupported/1,
            fun an_undone_edit_is_put_back_after_a_save/1,
            fun revert_remove_class_entry_after_flush_is_unsupported/1,
            %% `"remove-method"` revert on an eval-defined class (no
            %% on-disk `sources/` file at all) — the `do_revert/3`
            %% `no_prev_source` message-wording regression the LiveView e2e
            %% test caught, uncovered by any EUnit test until now.
            fun removing_a_method_of_an_eval_defined_class_can_be_undone/1,
            fun undoing_an_entry_of_an_older_build_is_refused_without_a_file/1,
            fun undoing_an_edit_without_a_file/1,
            fun undoing_a_trial_without_a_file/1,
            fun undoing_an_edit_and_then_the_replacement/1,
            fun undoing_an_edit_leaves_one_from_before_the_replacement/1,
            fun taking_back_an_edit_after_the_file_was_loaded_again/1,
            fun undoing_an_edit_from_before_the_file_was_loaded_is_refused/1,
            fun undoing_an_edit_from_before_a_new_definition_is_refused/1,
            fun undoing_a_change_goes_back_to_the_file_loaded_before_it/1,
            fun a_rename_of_another_class_is_no_load/1,
            fun a_written_removal_retires_the_edits_of_the_class/1,
            fun a_removal_that_is_not_written_keeps_the_edits/1,
            fun a_written_removal_leaves_the_rest_of_a_rename/1,
            fun a_written_removal_after_a_class_rename/1,
            fun a_written_removal_with_a_user_without_a_file/1,
            fun the_rest_of_a_rename_is_undone_or_known_as_written/1,
            fun undoing_a_creation_leaves_the_removed_class_before_it/1,
            fun undoing_a_set_after_the_file_was_loaded_between_two_definitions/1,
            fun loading_a_file_of_no_flush_retires_the_edits_it_replaces/1,
            fun loading_a_file_keeps_the_edits_that_a_flush_can_write/1,
            fun loading_a_file_retires_the_edits_with_nothing_to_write/1,
            fun loading_a_file_keeps_an_edit_over_an_undone_one/1,
            fun a_method_that_the_file_got_too_is_not_written_twice/1,
            fun loading_a_protocol_keeps_the_edits_of_its_users/1
        ]}}.

%% Start the heavy, node-global apps once for the whole suite (the compiler port
%% + runtime). Stopping/restarting them per case is slow and flaky.
suite_setup() ->
    ok = beamtalk_test_boot:compiler(),
    %% Boot the runtime and the real stdlib: the stdlib-policy tests assert the
    %% stdlib class `ErlangModule` is registered, which must not depend on an
    %% earlier suite having loaded it (BT-6276).
    ok = beamtalk_test_boot:boot_real_stdlib('ErlangModule'),
    %% Let the runtime register bootstrap classes before compiling user code.
    ok = beamtalk_test_wait:class('Object'),
    %% ADR 0129: workspace-only operations (rename/remove/revert) refuse with
    %% `no_workspace` unless this node records a workspace capability.
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    %% BT-4792: the runtime reaches the workspace pipeline through this callback.
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    beamtalk_test_boot:without_optimiser().

suite_teardown(Options) ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear(),
    ok = beamtalk_test_boot:stop_compiler(Options).

%% Per-case: an isolated workspace (unique id + temp HOME/project) plus the
%% changelog and meta gen_servers, with `project_path` pointing at the temp tree
%% so files written there classify as in-project (flushable + revertable).
%%
%% Cross-invocation-unique — see `beamtalk_test_unique:id/0`: the
%% changelog's own `load_from_disk` would otherwise restore a prior run's
%% leftover `changes.jsonl` entries into this run's ETS table.
case_setup() ->
    Unique = beamtalk_test_unique:id(),
    {WorkspaceId, Tmp, OldHome} = beamtalk_test_fs:changelog_workspace(),
    stop_existing(beamtalk_workspace_changelog),
    stop_existing(beamtalk_workspace_meta),
    {ok, ClogPid} = beamtalk_workspace_changelog:start_link(#{workspace_id => WorkspaceId}),
    {ok, MetaPid} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WorkspaceId,
        project_path => list_to_binary(Tmp),
        created_at => erlang:system_time(second),
        last_activity => erlang:system_time(second)
    }),
    #{
        clog_pid => ClogPid,
        meta_pid => MetaPid,
        workspace_id => WorkspaceId,
        tmp => Tmp,
        unique => Unique,
        old_home => OldHome,
        classes => beamtalk_test_class:live_names()
    }.

%% Every class left behind makes each later load in this node slower (BT-7091).
case_teardown(#{
    clog_pid := ClogPid, meta_pid := MetaPid, tmp := Tmp, old_home := OldHome, classes := Classes
}) ->
    try
        ok = beamtalk_test_class:remove_since(Classes)
    after
        beamtalk_test_proc:shutdown(MetaPid),
        beamtalk_test_proc:shutdown(ClogPid),
        beamtalk_test_fs:restore_home(OldHome),
        _ = file:del_dir_r(Tmp)
    end,
    ok.

%%====================================================================
%% Added instance method reverts as a removal
%%====================================================================

revert_added_instance_method_removes_it(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("RevAddInst" ++ U),
    {ok, Class} = define_project_class(
        Tmp, ClassName, ["  base => 1\n"]
    ),
    %% Add a brand-new instance method live.
    {ok, _} = beamtalk_repl_eval:compile_method(
        ClassName, <<"added">>, <<"^ 42">>, durable, <<"sess">>, human
    ),
    AfterAdd = beamtalk_runtime_api:local_instance_methods(Class),
    %% Revert the add → the method must be gone.
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(ClassName, <<"added">>),
    AfterRevert = beamtalk_runtime_api:local_instance_methods(Class),
    [
        ?_assert(lists:member(added, AfterAdd)),
        ?_assertMatch({ok, _}, RevertResult),
        ?_assertNot(lists:member(added, AfterRevert)),
        %% The pre-existing method is untouched.
        ?_assert(lists:member(base, AfterRevert))
    ].

%%====================================================================
%% Regression — modified instance method reverts to prior body
%%====================================================================

revert_modified_instance_method_restores_prior_body(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("RevModInst" ++ U),
    {ok, Class} = define_project_class(
        Tmp, ClassName, ["  value => 1\n"]
    ),
    %% Modify the existing instance method.
    {ok, _} = beamtalk_repl_eval:compile_method(
        ClassName, <<"value">>, <<"^ 2">>, durable, <<"sess">>, human
    ),
    %% Revert the modify → the method still exists (the prior body is re-installed,
    %% not removed).
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(ClassName, <<"value">>),
    AfterRevert = beamtalk_runtime_api:local_instance_methods(Class),
    [
        ?_assertMatch({ok, _}, RevertResult),
        ?_assert(lists:member(value, AfterRevert))
    ].

%%====================================================================
%% Class-side add reverts as a removal
%%====================================================================

%% ADR 0169: an agent's undo is an agent's edit.
%% White-box: plants the `beamtalk_session_meta` process-dictionary entry an eval on an MCP connection runs with.
revert_on_an_mcp_session_is_recorded_as_an_agents(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("RevByAgent" ++ U),
    {ok, _} = define_project_class(Tmp, ClassName, ["  f => 1\n"]),
    ok = edit(ClassName, <<"f">>, <<"f => 2">>),
    put(beamtalk_session_meta, #{kind => <<"mcp">>}),
    try
        {ok, _} = beamtalk_workspace_interface_primitives:revert_method(ClassName, <<"f">>)
    after
        erase(beamtalk_session_meta)
    end,
    Kinds = [
        beamtalk_workspace_changelog:entry_author_kind(E)
     || E <- beamtalk_workspace_changelog:entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= ClassName
    ],
    [?_assertEqual([human, agent], Kinds)].

revert_added_class_side_method_removes_it(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("RevAddCls" ++ U),
    {ok, Class} = define_project_class(
        Tmp, ClassName, ["  base => 1\n"]
    ),
    %% Add a brand-new class-side method live (side = class).
    {ok, _} = beamtalk_repl_eval:compile_method(
        ClassName, <<"make">>, <<"^ self new">>, durable, <<"sess">>, human, class
    ),
    AfterAdd = beamtalk_runtime_api:local_class_methods(Class),
    %% Revert the class-side add → the class-side method must be gone.
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(ClassName, <<"make">>),
    AfterRevert = beamtalk_runtime_api:local_class_methods(Class),
    [
        ?_assert(lists:member(make, AfterAdd)),
        ?_assertMatch({ok, _}, RevertResult),
        ?_assertNot(lists:member(make, AfterRevert))
    ].

%%====================================================================
%% Undoing an add retires its ChangeLog entries
%%====================================================================

revert_added_instance_method_retires_its_entry(Ctx) ->
    assert_undone_add_is_not_flushed(Ctx, "RevRetInst", instance, [<<"^ 42">>]).

revert_added_class_side_method_retires_its_entry(Ctx) ->
    assert_undone_add_is_not_flushed(Ctx, "RevRetCls", class, [<<"^ 42">>]).

%% Added, then patched again before the undo. The method is still not on disk,
%% so the pre-patch state of the newest entry is "absent" too, and one undo
%% removes the method. The older, shadowed add must be retired with it: left
%% active, it would become the entry a flush applies and write the first body.
revert_added_then_patched_instance_method_retires_every_entry(Ctx) ->
    assert_undone_add_is_not_flushed(Ctx, "RevRetInst2", instance, [<<"^ 42">>, <<"^ 43">>]).

revert_added_then_patched_class_side_method_retires_every_entry(Ctx) ->
    assert_undone_add_is_not_flushed(Ctx, "RevRetCls2", class, [<<"^ 42">>, <<"^ 43">>]).

%% Add `added` on `Side`, patching it once per element of `Bodies`, and undo it
%% once: the method is gone, none of its entries is active, all of them stay in
%% the log as cancelled (never as flushed), and a flush leaves the file alone.
assert_undone_add_is_not_flushed(#{tmp := Tmp, unique := U}, Prefix, Side, Bodies) ->
    ClassName = list_to_binary(Prefix ++ U),
    {ok, Class} = define_project_class(Tmp, ClassName, ["  base => 1\n"]),
    Path = project_class_path(Tmp, ClassName),
    {ok, DiskBefore} = file:read_file(Path),
    [patch_method(ClassName, <<"added">>, Body, Side) || Body <- Bodies],
    ActiveBefore = active_entries_for(ClassName),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(
        ClassName, <<"added">>, Side
    ),
    MethodsAfter = local_methods(Class, Side),
    ActiveAfter = active_entries_for(ClassName),
    Logged = [
        E
     || E <- beamtalk_workspace_changelog:entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= ClassName
    ],
    %% The `allEntries` view of the same log.
    ShownAsFlushed = [
        maps:get(flushed, V)
     || V <- maps:get(entries, beamtalk_workspace_changelog_views:changeLog()),
        maps:get(className, V) =:= binary_to_atom(ClassName, utf8)
    ],
    SecondUndo = beamtalk_workspace_interface_primitives:revert_method(
        ClassName, <<"added">>, Side
    ),
    FlushResult = beamtalk_workspace_flush:flush(),
    {ok, DiskAfter} = file:read_file(Path),
    [
        ?_assertEqual(length(Bodies), length(ActiveBefore)),
        ?_assertMatch({ok, _}, RevertResult),
        ?_assertNot(lists:member(added, MethodsAfter)),
        ?_assertEqual([], ActiveAfter),
        ?_assertEqual(length(Bodies), length(Logged)),
        ?_assert(lists:all(fun beamtalk_workspace_changelog:entry_cancelled/1, Logged)),
        ?_assertEqual([false || _ <- Bodies], ShownAsFlushed),
        ?_assertMatch({error, #beamtalk_error{kind = revert_not_possible}}, SecondUndo),
        ?_assertMatch({ok, _}, FlushResult),
        ?_assertEqual(DiskBefore, DiskAfter)
    ].

%% Only the undone `(class, selector, side)` target is retired: the same
%% selector added on the other side and a patch of another method stay pending
%% and are flushed.
revert_added_method_keeps_other_pending_entries(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("RevRetOther" ++ U),
    {ok, _} = define_project_class(Tmp, ClassName, ["  base => 1\n"]),
    patch_method(ClassName, <<"added">>, <<"^ #undoneAdd">>, instance),
    patch_method(ClassName, <<"added">>, <<"^ #keptAdd">>, class),
    patch_method(ClassName, <<"base">>, <<"^ 2">>, instance),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(
        ClassName, <<"added">>, instance
    ),
    Pending = [
        {
            beamtalk_workspace_changelog:entry_selector(E),
            beamtalk_workspace_changelog:entry_side(E)
        }
     || E <- active_entries_for(ClassName)
    ],
    {ok, _} = beamtalk_workspace_flush:flush(),
    {ok, Disk} = file:read_file(project_class_path(Tmp, ClassName)),
    [
        ?_assertMatch({ok, _}, RevertResult),
        ?_assertEqual([{<<"added">>, class}, {<<"base">>, instance}], lists:sort(Pending)),
        ?_assertEqual(nomatch, binary:match(Disk, <<"undoneAdd">>)),
        ?_assertMatch({_, _}, binary:match(Disk, <<"keptAdd">>)),
        ?_assertEqual(nomatch, binary:match(Disk, <<"base => 1">>))
    ].

%% Undoing a patch made after a pending rename gives the renamed method back
%% (BT-6910); the rename itself stays pending.
revert_patch_of_a_renamed_selector_keeps_the_rename_entry(#{tmp := Tmp, unique := U}) ->
    with_edit_servers(fun() ->
        ClassName = list_to_binary("RevRetRename" ++ U),
        {ok, _} = define_project_class(Tmp, ClassName, ["  base => 1\n", "  greet => 2\n"]),
        _ = beamtalk_selector_refactor:classRenameSelector(
            instance_self(ClassName), greet, renamedGreet
        ),
        patch_method(ClassName, <<"renamedGreet">>, <<"^ 3">>, instance),
        KindsBefore = [
            beamtalk_workspace_changelog:entry_kind(E)
         || E <- active_entries_for(ClassName)
        ],
        RevertResult = beamtalk_workspace_interface_primitives:revert_method(
            ClassName, <<"renamedGreet">>, instance
        ),
        LiveSource = unicode:characters_to_binary(
            beamtalk_workspace_meta:get_class_source(ClassName)
        ),
        KindsAfter = [
            beamtalk_workspace_changelog:entry_kind(E)
         || E <- active_entries_for(ClassName)
        ],
        [
            ?_assertEqual([instance, 'rename-method'], lists:sort(KindsBefore)),
            ?_assertMatch({ok, _}, RevertResult),
            ?_assert(lists:member('rename-method', KindsAfter)),
            ?_assertMatch({_, _}, binary:match(LiveSource, <<"renamedGreet => 2">>)),
            ?_assertEqual(nomatch, binary:match(LiveSource, <<"^ 3">>))
        ]
    end).

%% Going back would bring the old name back next to the new one.
revert_patch_made_before_a_rename_is_refused_until_that_is_undone(Ctx) ->
    #{tmp := Tmp, unique := U} = Ctx,
    with_edit_servers(fun() ->
        ClassName = list_to_binary("RevRetEdited" ++ U),
        {ok, _} = define_project_class(Tmp, ClassName, ["  greet => 2\n"]),
        patch_method(ClassName, <<"greet">>, <<"3">>, instance),
        patch_method(ClassName, <<"added">>, <<"4">>, instance),
        [
            beamtalk_selector_refactor:classRenameSelector(instance_self(ClassName), Old, New)
         || {Old, New} <- [{greet, renamedGreet}, {added, renamedAdded}]
        ],
        Renamed = tracked_source(ClassName),
        Undo = fun(Selector) ->
            beamtalk_workspace_interface_primitives:revert_method(ClassName, Selector, instance)
        end,
        Refused = [Undo(S) || S <- [<<"greet">>, <<"added">>]],
        Kept = tracked_source(ClassName),
        Then = [
            Undo(S)
         || S <- [<<"renamedAdded">>, <<"renamedGreet">>, <<"greet">>, <<"added">>]
        ],
        [
            ?_assertMatch([{error, #beamtalk_error{}}, {error, #beamtalk_error{}}], Refused),
            ?_assertEqual(Renamed, Kept),
            ?_assertMatch([{ok, _}, {ok, _}, {ok, _}, {ok, _}], Then),
            ?_assertMatch({_, _}, binary:match(tracked_source(ClassName), <<"greet => 2">>)),
            ?_assertEqual([greet], live_methods(ClassName))
        ]
    end).

%% The earlier text sends the old name.
revert_patch_of_a_method_that_a_later_rename_rewrote_is_refused(#{tmp := Tmp, unique := U}) ->
    with_edit_servers(fun() ->
        {Base, Name, _Path, _Source} = class_that_sends_old(Tmp, "RevRetSender" ++ U),
        ok = edit(Name, <<"go">>, <<"go => self old + 1">>),
        _ = beamtalk_selector_refactor:classRenameSelector(instance_self(Base), old, newer),
        Renamed = tracked_source(Name),
        Refused = beamtalk_workspace_interface_primitives:revert_method(Name, <<"go">>),
        {error, #beamtalk_error{message = {beamtalk_string, Message}}} = Refused,
        [
            ?_assertMatch({_, _}, binary:match(Renamed, <<"self newer + 1">>)),
            ?_assertMatch({_, _}, binary:match(Message, <<"rename to newer">>)),
            ?_assertEqual(Renamed, tracked_source(Name))
        ]
    end).

%% The method is not gone: it is in the class with the new name, or comes back with it.
revert_patch_of_a_class_renamed_or_removed_since_is_refused(#{tmp := Tmp, unique := U}) ->
    Rename = fun(Name) ->
        beamtalk_class_refactor:classRenameTo(
            instance_self(Name), binary_to_atom(<<Name/binary, "New">>, utf8)
        )
    end,
    Remove = fun(Name) ->
        beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(binary_to_atom(Name, utf8))
    end,
    with_edit_servers(fun() ->
        [
            begin
                {Name, _Path, _Source} = saved_class(Tmp, Tag ++ U),
                ok = edit(Name, <<"f">>, <<"f => 3">>),
                ok = edit(Name, <<"added">>, <<"added => 4">>),
                _ = Change(Name),
                Before = pending_kinds(Name),
                Refused = [
                    beamtalk_workspace_interface_primitives:revert_method(Name, S, instance)
                 || S <- [<<"f">>, <<"added">>]
                ],
                [
                    ?_assertMatch(
                        [{error, #beamtalk_error{}}, {error, #beamtalk_error{}}], Refused
                    ),
                    ?_assertEqual(Before, pending_kinds(Name)),
                    ?_assert(length(Before) >= 2)
                ]
            end
         || {Tag, Change} <- [{"RevRetClassRenamed", Rename}, {"RevRetClassRemoved", Remove}]
        ]
    end).

%% Undoing it would change the class that has the name now, and an added method would
%% lose its entry while it is still in the class it was added to.
revert_is_refused_when_another_class_has_the_name_now(#{tmp := Tmp, unique := U}) ->
    Rename = fun(Name) ->
        beamtalk_class_refactor:classRenameTo(
            instance_self(Name), binary_to_atom(<<Name/binary, "New">>, utf8)
        )
    end,
    Remove = fun(Name) ->
        beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(binary_to_atom(Name, utf8))
    end,
    Nothing = fun(_Name) -> ok end,
    with_edit_servers(fun() ->
        [
            begin
                {Name, _Path, _Source} = saved_class(Tmp, Tag ++ U),
                ok = edit(Name, <<"f">>, <<"f => 3">>),
                ok = edit(Name, <<"added">>, <<"added => 4">>),
                _ = Change(Name),
                ok = load_another_class(Tmp, Name, <<"  f => 7\n">>),
                Live = tracked_source(Name),
                Before = pending_kinds(Name),
                Refused = [
                    beamtalk_workspace_interface_primitives:revert_method(Name, S, instance)
                 || S <- [<<"f">>, <<"added">>]
                ],
                [
                    ?_assertMatch(
                        {Tag, [{error, #beamtalk_error{}}, {error, #beamtalk_error{}}]},
                        {Tag, Refused}
                    ),
                    ?_assertEqual({Tag, Live}, {Tag, tracked_source(Name)}),
                    ?_assertEqual({Tag, Before}, {Tag, pending_kinds(Name)}),
                    ?_assert(length(Before) >= 2)
                ]
            end
         || {Tag, Change} <- [
                {"RevRetNameRenamed", Rename},
                {"RevRetNameRemoved", Remove},
                {"RevRetNameLoaded", Nothing},
                {"RevRetNameMoved", fun(Name) -> move_class(Tmp, Name) end}
            ]
        ]
    end).

revert_of_a_new_class_leaves_another_one_with_its_name(#{tmp := Tmp, unique := U}) ->
    with_edit_servers(fun() ->
        {Name, _Path} = new_class(Tmp, "RevRetNewTaken" ++ U, <<"  f => 1\n">>),
        _ = beamtalk_class_refactor:classRenameTo(
            instance_self(Name), binary_to_atom(<<Name/binary, "New">>, utf8)
        ),
        ok = load_another_class(Tmp, Name, <<"  other => 7\n">>),
        Refused = beamtalk_workspace_interface_primitives:revert_method(Name, <<"new-class">>),
        [
            ?_assertMatch({error, #beamtalk_error{}}, Refused),
            ?_assertEqual([other], live_methods(Name))
        ]
    end).

%% The class keeps its file until the rename is saved, and has a new one after that.
revert_of_an_edit_made_after_a_class_rename_works(#{tmp := Tmp, unique := U}) ->
    with_edit_servers(fun() ->
        [
            begin
                {Old, _Path, _Source} = saved_class(Tmp, Tag ++ U),
                Name = <<Old/binary, "New">>,
                _ = beamtalk_class_refactor:classRenameTo(
                    instance_self(Old), binary_to_atom(Name, utf8)
                ),
                ok = BeforeEdit(),
                ok = edit(Name, <<"f">>, <<"f => 3">>),
                ok = edit(Name, <<"added">>, <<"added => 4">>),
                Results = [
                    beamtalk_workspace_interface_primitives:revert_method(Name, S, instance)
                 || S <- [<<"f">>, <<"added">>]
                ],
                [
                    ?_assertMatch({Tag, [{ok, _}, {ok, _}]}, {Tag, Results}),
                    ?_assertEqual({Tag, [f]}, {Tag, live_methods(Name)})
                ]
            end
         || {Tag, BeforeEdit} <- [
                {"RevRetAfterRename", fun() -> ok end},
                {"RevRetAfterSaved", fun() ->
                    {ok, _} = beamtalk_workspace_flush:flush_including_destructive(),
                    ok
                end}
            ]
        ]
    end).

%% A move leaves the name with its class.
revert_of_an_edit_of_a_moved_class_works(#{tmp := Tmp, unique := U}) ->
    with_edit_servers(fun() ->
        Move = fun(Name) -> move_class(Tmp, Name) end,
        Edit = fun(Name) ->
            ok = edit(Name, <<"f">>, <<"f => 3">>),
            ok = edit(Name, <<"added">>, <<"added => 4">>)
        end,
        [
            begin
                {Name, _Path, _Source} = saved_class(Tmp, Tag ++ U),
                [Step(Name) || Step <- Steps],
                Results = [
                    beamtalk_workspace_interface_primitives:revert_method(Name, S, instance)
                 || S <- [<<"f">>, <<"added">>]
                ],
                [
                    ?_assertMatch({Tag, [{ok, _}, {ok, _}]}, {Tag, Results}),
                    ?_assertEqual({Tag, [f]}, {Tag, live_methods(Name)})
                ]
            end
         || {Tag, Steps} <- [
                {"RevRetMovedAfter", [Edit, Move]}, {"RevRetMovedBefore", [Move, Edit]}
            ]
        ]
    end).

%% Saving a rename or a move does not write a trial edit, which stays pending with the
%% file that the class had when it was made.
revert_of_a_trial_edit_works_after_its_class_got_another_file(#{tmp := Tmp, unique := U}) ->
    Rename = fun(Name) ->
        New = <<Name/binary, "New">>,
        _ = beamtalk_class_refactor:classRenameTo(
            instance_self(Name), binary_to_atom(New, utf8)
        ),
        New
    end,
    Move = fun(Name) ->
        ok = move_class(Tmp, Name),
        Name
    end,
    with_edit_servers(fun() ->
        [
            begin
                {Old, _Path, _Source} = saved_class(Tmp, Tag ++ U),
                Name = Change(Old),
                {ok, _} = patch_method(Name, <<"f">>, <<"3">>, instance, ephemeral),
                {ok, _} = beamtalk_workspace_flush:flush_including_destructive(),
                Pending = pending_kinds(Name),
                Result = beamtalk_workspace_interface_primitives:revert_method(
                    Name, <<"f">>, instance
                ),
                [
                    ?_assertEqual({Tag, [instance]}, {Tag, Pending}),
                    ?_assertMatch({Tag, {ok, _}}, {Tag, Result}),
                    ?_assertMatch(
                        {_, _}, binary:match(tracked_source(Name), <<"f => 1">>)
                    )
                ]
            end
         || {Tag, Change} <- [{"RevRetTrialRenamed", Rename}, {"RevRetTrialMoved", Move}]
        ]
    end).

revert_of_a_rename_leaves_another_class_with_the_name(#{tmp := Tmp, unique := U}) ->
    RenameMethod = fun(Name) ->
        _ = beamtalk_selector_refactor:classRenameSelector(instance_self(Name), f, newF),
        {Name, <<"newF">>}
    end,
    RenameClass = fun(Name) ->
        New = <<Name/binary, "New">>,
        _ = beamtalk_class_refactor:classRenameTo(
            instance_self(Name), binary_to_atom(New, utf8)
        ),
        {New, <<"rename-class">>}
    end,
    Move = fun(Name) ->
        ok = move_class(Tmp, Name),
        {Name, <<"rename-class">>}
    end,
    with_edit_servers(fun() ->
        [
            begin
                {Old, _Path, _Source} = saved_class(Tmp, Tag ++ U),
                {Name, Target} = Change(Old),
                ok = load_another_class(Tmp, Name, <<"  newF => 7\n">>),
                Live = {tracked_source(Name), pending_kinds(Name)},
                Result = beamtalk_workspace_interface_primitives:revert_method(Name, Target),
                After = {tracked_source(Name), pending_kinds(Name)},
                [
                    ?_assertMatch({Tag, {error, #beamtalk_error{}}}, {Tag, Result}),
                    ?_assertEqual({Tag, Live}, {Tag, After})
                ]
            end
         || {Tag, Change} <- [
                {"RevRetRenMethod", RenameMethod},
                {"RevRetRenClass", RenameClass},
                {"RevRetRenMove", Move}
            ]
        ]
    end).

%% The rename is queued ahead of the undo, and says what it did at its end.
revert_waits_for_a_rename_before_it_looks(#{tmp := Tmp, unique := U}) ->
    with_edit_servers(fun() ->
        [
            begin
                {Name, _Path, _Source} = saved_class(Tmp, Tag ++ U),
                ok = edit(Name, atom_to_binary(Selector), Source),
                Holder = hold_edits(Name),
                Rename = queue_edit(fun() ->
                    _ = beamtalk_selector_refactor:classRenameSelector(
                        instance_self(Name), Selector, other
                    )
                end),
                Self = self(),
                Undo = queue_edit(fun() ->
                    Self !
                        {undo, Tag,
                            beamtalk_workspace_interface_primitives:revert_method(
                                Name, atom_to_binary(Selector), instance
                            )}
                end),
                Holder ! release,
                ok = await_edit(Rename),
                ok = await_edit(Undo),
                Result =
                    receive
                        {undo, Tag, R} -> R
                    after 5000 -> error(no_result)
                    end,
                Kinds = pending_kinds(Name),
                [
                    ?_assertMatch({Tag, {error, #beamtalk_error{}}}, {Tag, Result}),
                    ?_assertEqual({Tag, [instance, 'rename-method']}, {Tag, Kinds}),
                    ?_assertNot(lists:member(Selector, live_methods(Name))),
                    ?_assert(lists:member(other, live_methods(Name)))
                ]
            end
         || {Tag, Selector, Source} <- [
                {"RevRetQueuedAdd", added, <<"added => 4">>},
                {"RevRetQueuedEdit", f, <<"f => 3">>}
            ]
        ]
    end).

%% Keep the edits that come next waiting until the answered process gets `release'.
hold_edits(Name) ->
    Self = self(),
    _ = spawn_link(fun() ->
        beamtalk_workspace_edit_executor:run(#{keys => [Name]}, fun() ->
            Self ! {holding, self()},
            receive
                release -> ok
            end
        end)
    end),
    receive
        {holding, Job} -> Job
    after 5000 -> error(hold_timeout)
    end.

%% The earlier definition names the superclass as it was called then.
revert_of_a_definition_after_its_superclass_was_renamed_is_refused(Ctx) ->
    #{tmp := Tmp, unique := U} = Ctx,
    with_edit_servers(fun() ->
        {Base, Name, _Path, _Source} = class_that_sends_old(Tmp, "RevRetHeader" ++ U),
        {ok, _} = beamtalk_repl_loader_redefine:redefine(
            Name, <<Base/binary, " subclass: ", Name/binary, "\n  field: a = 1">>
        ),
        NewBase = <<Base/binary, "New">>,
        _ = beamtalk_class_refactor:classRenameTo(
            instance_self(Base), binary_to_atom(NewBase, utf8)
        ),
        Undo = fun(Class, Kind) ->
            beamtalk_workspace_interface_primitives:revert_method(Class, Kind)
        end,
        Renamed = tracked_source(Name),
        Refused = Undo(Name, <<"class-def">>),
        Kept = {tracked_source(Name), pending_kinds(Name)},
        Then = [Undo(NewBase, <<"rename-class">>), Undo(Name, <<"class-def">>)],
        {error, #beamtalk_error{message = {beamtalk_string, Message}}} = Refused,
        [
            ?_assertMatch({0, _}, binary:match(Renamed, NewBase)),
            ?_assertMatch({_, _}, binary:match(Message, <<"rename to ", NewBase/binary>>)),
            ?_assertEqual({Renamed, ['class-def']}, Kept),
            ?_assertMatch([{ok, _}, {ok, _}], Then),
            ?_assertEqual(nomatch, binary:match(tracked_source(Name), <<"field: a">>)),
            ?_assertEqual([], pending_kinds(Name))
        ]
    end).

%% BT-7089: a flush never writes a file outside the project, or one below its `_build`, so
%% nothing else says that an edit is over once the file was loaded.
loading_a_file_of_no_flush_retires_the_edits_it_replaces(#{tmp := Tmp, unique := U}) ->
    [
        begin
            Name = <<"RevLoadOutside", Tag/binary, (list_to_binary(U))/binary>>,
            Path = dependency_class(Tmp, Name, <<"  f => 1\n  g => 1\n  class k => 1\n">>),
            ok = trial_edit(Name, instance, f, 9, durable),
            ok = trial_edit(Name, instance, g, 9, ephemeral),
            ok = trial_edit(Name, class, k, 9, durable),
            ok = trial_edit(Name, instance, added, 9, durable),
            ok = write_class(Path, Name, <<"  f => 5\n  g => 5\n  class k => 5\n">>),
            Warnings = load_warnings(Load, Path),
            Pending = pending_kinds(Name),
            Logged = length([
                E
             || E <- beamtalk_workspace_changelog:entries(),
                beamtalk_workspace_changelog:entry_class(E) =:= Name
            ]),
            Undone = [
                begin
                    ok = trial_edit(Name, Side, Selector, 3, ephemeral),
                    {ok, _} = undo_one(Name, Selector, Side),
                    method_now(tracked_source(Name), Name, Selector, Side)
                end
             || {Side, Selector} <- [{instance, f}, {instance, g}, {class, k}]
            ],
            Again = load_warnings(Load, Path),
            [
                ?_assertEqual({Tag, []}, {Tag, Pending}),
                ?_assertEqual({Tag, 4}, {Tag, Logged}),
                ?_assertEqual(
                    {Tag, [<<"f => 5">>, <<"g => 5">>, <<"class k => 5">>]}, {Tag, Undone}
                ),
                ?_assertMatch({Tag, [_]}, {Tag, Warnings}),
                [
                    ?_assertMatch({_, _}, binary:match(hd(Warnings), Text))
                 || Text <- [
                        iolist_to_binary(
                            lists:join(<<", ">>, [
                                <<Name/binary, ">>", M/binary>>
                             || M <- [<<"added">>, <<"f">>, <<"g">>, <<"k">>]
                            ])
                        ),
                        filename:basename(list_to_binary(Path))
                    ]
                ],
                %% Nothing is left to retire.
                ?_assertEqual({Tag, []}, {Tag, Again})
            ]
        end
     || {Tag, Load} <- [{<<"Reload">>, fun reload/1}, {<<"Session">>, fun load_in_session/1}]
    ].

loading_a_file_keeps_the_edits_that_a_flush_can_write(#{tmp := Tmp, unique := U}) ->
    Own = list_to_binary("RevLoadOwn" ++ U),
    {ok, _} = define_project_class(Tmp, Own, <<"  f => 1\n">>),
    OwnPath = binary_to_list(project_class_path(Tmp, Own)),
    ok = trial_edit(Own, instance, f, 9, durable),
    OwnWarnings = load_warnings(fun reload/1, OwnPath),
    OwnPending = pending_kinds(Own),
    %% The file of a dependency now defines the class; the edit still belongs in the project.
    _ = dependency_class(Tmp, Own, <<"  f => 5\n">>),
    Elsewhere = pending_kinds(Own),
    [
        ?_assertEqual([], OwnWarnings),
        ?_assertEqual([instance], OwnPending),
        ?_assertEqual([instance], Elsewhere)
    ].

%% BT-7191: the file changes again after an edit was undone, or after someone made the same edit
%% in the file. The edit is over then, and a flush leaves the file alone. A trial made before it
%% does not come back.
loading_a_file_retires_the_edits_with_nothing_to_write(#{tmp := Tmp, unique := U}) ->
    Text = fun(F, K, Rest) ->
        <<"  f => ", F/binary, "\n\n  class k => ", K/binary, "\n", Rest/binary>>
    end,
    First = Text(<<"1">>, <<"1">>, <<>>),
    Same = fun(Path, Name, Load, InFile) ->
        ok = write_class(Path, Name, InFile),
        [] = load_warnings(Load, Path)
    end,
    Undo = fun(Side, Selector) ->
        fun(_Path, Name, _Load) -> {ok, _} = undo_one(Name, Selector, Side) end
    end,
    Edit = fun(Side, Selector) ->
        fun(Name) -> ok = trial_edit(Name, Side, Selector, 9, durable) end
    end,
    Cases = [
        {<<"UndoneF">>, Edit(instance, f), Undo(instance, f)},
        {<<"UndoneK">>, Edit(class, k), Undo(class, k)},
        {<<"UndoneOverTrial">>,
            fun(Name) ->
                ok = trial_edit(Name, instance, f, 8, ephemeral),
                ok = trial_edit(Name, instance, f, 9, durable)
            end,
            Undo(instance, f)},
        {<<"UndoneRemoval">>, fun(Name) -> ok = remove(Name, f) end, Undo(instance, f)},
        {<<"InFileF">>, Edit(instance, f), fun(Path, Name, Load) ->
            Same(Path, Name, Load, Text(<<"9">>, <<"1">>, <<>>))
        end},
        {<<"InFileK">>, Edit(class, k), fun(Path, Name, Load) ->
            Same(Path, Name, Load, Text(<<"1">>, <<"9">>, <<>>))
        end},
        {<<"InFileAdded">>, Edit(instance, added), fun(Path, Name, Load) ->
            Same(Path, Name, Load, Text(<<"1">>, <<"1">>, <<"\n  added => 9\n">>))
        end},
        {<<"InFileRemoval">>, fun(Name) -> ok = remove(Name, f) end, fun(Path, Name, Load) ->
            Same(Path, Name, Load, <<"  class k => 1\n">>)
        end},
        {<<"InFileDefinition">>,
            fun(Name) ->
                {ok, _} = beamtalk_repl_loader_redefine:redefine(
                    Name, <<"Value subclass: ", Name/binary, "\n  field: a = 1">>
                )
            end,
            fun(Path, Name, Load) ->
                Same(Path, Name, Load, <<"  field: a = 1\n\n", First/binary>>)
            end}
    ],
    Changed = Text(<<"5">>, <<"5">>, <<"\n  added => 5\n">>),
    [
        begin
            Name = <<"RevSettled", Tag/binary, LoadTag/binary, (list_to_binary(U))/binary>>,
            {ok, _} = define_project_class(Tmp, Name, First),
            Path = binary_to_list(project_class_path(Tmp, Name)),
            _ = Change(Name),
            _ = Settle(Path, Name, Load),
            ok = write_class(Path, Name, Changed),
            {ok, OnDisk} = file:read_file(Path),
            Warnings = load_warnings(Load, Path),
            Pending = pending_kinds(Name),
            {ok, #{conflicts := Conflicts}} = beamtalk_workspace_flush:flush(Name),
            [
                ?_assertEqual({Tag, LoadTag, []}, {Tag, LoadTag, Pending}),
                ?_assertEqual({Tag, LoadTag, []}, {Tag, LoadTag, Warnings}),
                ?_assertEqual({Tag, LoadTag, []}, {Tag, LoadTag, Conflicts}),
                ?_assertEqual({ok, OnDisk}, file:read_file(Path)),
                ?_assertEqual(<<"f => 5">>, method_now(tracked_source(Name), Name, f, instance))
            ]
        end
     || {Tag, Change, Settle} <- Cases,
        {LoadTag, Load} <- [{<<"Reload">>, fun reload/1}, {<<"Session">>, fun load_in_session/1}]
    ].

%% An edit made after the undo is not written yet, and the file has another text: the edit
%% stays, and a flush refuses to replace what the file says.
loading_a_file_keeps_an_edit_over_an_undone_one(#{tmp := Tmp, unique := U}) ->
    Name = list_to_binary("RevSettledNot" ++ U),
    {ok, _} = define_project_class(Tmp, Name, <<"  f => 1\n">>),
    Path = binary_to_list(project_class_path(Tmp, Name)),
    ok = trial_edit(Name, instance, f, 8, durable),
    {ok, _} = undo_one(Name, f, instance),
    ok = trial_edit(Name, instance, f, 9, durable),
    ok = write_class(Path, Name, <<"  f => 5\n">>),
    {ok, OnDisk} = file:read_file(Path),
    [] = load_warnings(fun reload/1, Path),
    Pending = pending_kinds(Name),
    {ok, #{conflicts := Conflicts}} = beamtalk_workspace_flush:flush(Name),
    [
        ?_assertEqual([instance, instance, instance], Pending),
        ?_assertMatch([#{reason := <<"external_edit">>}], Conflicts),
        ?_assertEqual({ok, OnDisk}, file:read_file(Path))
    ].

%% BT-7192: a method was added here, and someone added one of that name in the file.
a_method_that_the_file_got_too_is_not_written_twice(#{tmp := Tmp, unique := U}) ->
    [
        begin
            Tag = lists:concat([Side, Load, InFile]),
            Name = list_to_binary("RevTwice" ++ Tag ++ U),
            {ok, _} = define_project_class(Tmp, Name, <<"  f => 1\n">>),
            Path = binary_to_list(project_class_path(Tmp, Name)),
            ok = trial_edit(Name, Side, added, 9, durable),
            Prefix =
                case Side of
                    class -> <<"class ">>;
                    instance -> <<>>
                end,
            ok = write_class(
                Path,
                Name,
                <<"  f => 1\n\n  ", Prefix/binary, "added => ", (integer_to_binary(InFile))/binary,
                    "\n">>
            ),
            {ok, OnDisk} = file:read_file(Path),
            Load =:= loaded andalso reload(Path),
            {ok, #{conflicts := Conflicts}} = beamtalk_workspace_flush:flush(Name),
            [
                ?_assertEqual({Tag, {ok, OnDisk}}, {Tag, file:read_file(Path)}),
                case InFile of
                    9 ->
                        [
                            ?_assertEqual({Tag, []}, {Tag, Conflicts}),
                            ?_assertEqual({Tag, []}, {Tag, pending_kinds(Name)})
                        ];
                    5 ->
                        ?_assertMatch({Tag, [#{reason := <<"external_edit">>}]}, {Tag, Conflicts})
                end
            ]
        end
     || Side <- [instance, class], Load <- [loaded, not_loaded], InFile <- [9, 5]
    ].

loading_a_protocol_keeps_the_edits_of_its_users(#{tmp := Tmp, unique := U}) ->
    Protocol = list_to_binary("RevLoadProtocol" ++ U),
    User = list_to_binary("RevLoadUser" ++ U),
    Path = dependency_path(Tmp, Protocol),
    ok = file:write_file(Path, <<"Protocol define: ", Protocol/binary, "\n  p => 1\n">>),
    {ok, _} = reload(Path),
    UserPath = dependency_path(Tmp, User),
    ok = file:write_file(
        UserPath,
        <<"Value subclass: ", User/binary, " uses: ", Protocol/binary, "\n  f => 1\n">>
    ),
    {ok, _} = reload(UserPath),
    ok = trial_edit(User, instance, f, 9, durable),
    ok = file:write_file(Path, <<"Protocol define: ", Protocol/binary, "\n  p => 5\n">>),
    Warnings = load_warnings(fun reload/1, Path),
    [
        ?_assertEqual([], Warnings),
        ?_assertEqual([instance], pending_kinds(User)),
        ?_assertEqual(<<"f => 9">>, method_now(tracked_source(User), User, f, instance))
    ].

%% A class whose file is a dependency's, loaded from it.
dependency_class(Tmp, Name, Methods) ->
    Path = dependency_path(Tmp, Name),
    ok = write_class(Path, Name, Methods),
    {ok, _} = reload(Path),
    Path.

dependency_path(Tmp, Name) ->
    Path = filename:join([Tmp, "_build", "deps", binary_to_list(Name) ++ ".bt"]),
    ok = filelib:ensure_dir(Path),
    Path.

write_class(Path, Name, Methods) ->
    file:write_file(Path, <<"Value subclass: ", Name/binary, "\n", Methods/binary>>).

reload(Path) ->
    beamtalk_repl_loader_reload:reload_class_file(Path).

load_in_session(Path) ->
    {ok, Classes, _} = beamtalk_repl_loader:handle_load(
        Path, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
    ),
    {ok, Classes}.

load_warnings(Load, Path) ->
    {{ok, _}, Warnings} = beamtalk_refactor_support:collect_changelog_warnings(fun() ->
        Load(Path)
    end),
    Warnings.

move_class(Tmp, Name) ->
    Target = filename:join(Tmp, "moved_" ++ binary_to_list(Name) ++ ".bt"),
    ok = beamtalk_repl_loader_rewrite:move_class(
        binary_to_atom(Name, utf8), list_to_binary(Target)
    ).

load_another_class(Tmp, Name, Body) ->
    Path = filename:join(Tmp, "another_" ++ binary_to_list(Name) ++ ".bt"),
    ok = file:write_file(Path, <<"Value subclass: ", Name/binary, "\n", Body/binary>>),
    {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
    ok.

%% The state after an undo whose retire step failed: the method is gone and its
%% entry is still pending. Undoing again must finish the job.
revert_added_method_that_is_already_gone_retires_its_entry(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("RevRetGone" ++ U),
    {ok, _} = define_project_class(Tmp, ClassName, ["  base => 1\n"]),
    Path = project_class_path(Tmp, ClassName),
    {ok, DiskBefore} = file:read_file(Path),
    [
        begin
            patch_method(ClassName, <<"added">>, <<"^ 42">>, Side),
            {ok, _} = beamtalk_repl_eval:remove_method(ClassName, <<"added">>, Side)
        end
     || Side <- [instance, class]
    ],
    ActiveBefore = active_entries_for(ClassName),
    Results = [
        beamtalk_workspace_interface_primitives:revert_method(ClassName, <<"added">>, Side)
     || Side <- [instance, class]
    ],
    ActiveAfter = active_entries_for(ClassName),
    {ok, _} = beamtalk_workspace_flush:flush(),
    {ok, DiskAfter} = file:read_file(Path),
    [
        ?_assertEqual(2, length(ActiveBefore)),
        ?_assertMatch([{ok, _}, {ok, _}], Results),
        ?_assertEqual([], ActiveAfter),
        ?_assertEqual(DiskBefore, DiskAfter)
    ].

%% Undoing `tryCompile:source:` leaves the method as it was before the trial, and what
%% was saved by then still pending. Each row: what is done to a class whose file has
%% `f => 1`, the method undone, its text after the undo (`absent` without it), the kinds
%% still pending, and its text in the file after a flush.
undoing_a_trial_edit_goes_back_to_what_was_saved(#{tmp := Tmp, unique := U}) ->
    Rows = [
        {"Saved", [{save, f, 2}, {try_it, f, 3}], f, 2, [edit], 2},
        {"Several", [{save, f, 2}, {try_it, f, 3}, {try_it, f, 4}], f, 2, [edit], 2},
        {"Stacked", [{save, f, 2}, {save, f, 3}, {try_it, f, 4}], f, 3, [edit, edit], 3},
        {"Added", [{save, g, 2}, {try_it, g, 3}], g, 2, [edit], 2},
        {"Removed", [{remove, f}, {try_it, f, 3}], f, absent, [removal], absent},
        {"Other", [{save, f, 2}, {try_it, f, 3}, {save, g, 7}], f, 2, [edit, edit], 2},
        {"Renamed", [{rename, f, g}, {save, g, 2}, {try_it, g, 3}], g, 2, [edit, rename], 2},
        {"New", [new, {save, f, 2}, {try_it, f, 3}], f, 2, [edit, new], 2},
        {"NewAdded", [new, {save, g, 2}, {try_it, g, 3}], g, 2, [edit, new], 2},
        %% The class got a new text as a whole, which has no file.
        {"Replaced", [{replace, 5}, {try_it, f, 3}], f, 5, [definition], 1},
        {"SavedReplaced", [{save, f, 2}, {replace, 5}, {try_it, f, 3}], f, 5, [edit, definition],
            2},
        {"ReplacedSaved", [{replace, 5}, {save, f, 2}, {try_it, f, 3}], f, 2, [edit, definition],
            1},
        %% Nothing saved under the trial: back to the file, as before.
        {"Alone", [{try_it, f, 3}], f, 1, [edit, edit], 1},
        {"AloneAdded", [{try_it, g, 3}], g, absent, [], absent},
        {"AloneRenamed", [{rename, f, g}, {try_it, g, 3}], g, 1, [edit, edit, rename], 1},
        {"AloneFlushed", [{save, f, 2}, flush, {try_it, f, 3}], f, 2, [edit, edit], 2},
        %% What was saved under the trial is in the file since (a flush leaves the trial).
        {"Flushed", [{save, f, 2}, {try_it, f, 3}, flush], f, 2, [edit, edit], 2},
        {"FlushedSeveral", [{save, f, 2}, {try_it, f, 3}, {try_it, f, 4}, flush], f, 2,
            [edit, edit, edit], 2},
        {"FlushedAdded", [{save, g, 2}, {try_it, g, 3}, flush], g, 2, [edit, edit], 2},
        {"FlushedRemoved", [{remove, f}, {try_it, f, 3}, flush], f, absent, [], absent},
        {"FlushedNew", [new, {save, f, 2}, {try_it, f, 3}, flush], f, 2, [edit, edit], 2},
        {"FlushedMoved", [{save, f, 2}, {try_it, f, 3}, flush, move, flush], f, 2, [edit, edit], 2},
        {"FlushedSaved", [{save, f, 2}, {try_it, f, 3}, flush, {save, f, 4}, {try_it, f, 5}], f, 4,
            [edit, edit], 4},
        %% Undoing the saved edit goes back to the file, as before.
        {"Then", [{save, f, 2}, {try_it, f, 3}, {undo, f}], f, 1, [edit, edit], 1},
        {"Over", [{try_it, f, 3}, {save, f, 2}], f, 1, [edit, edit, edit], 1}
    ],
    with_edit_servers(fun() ->
        [
            trial_row(
                Tmp,
                list_to_binary(["Trial", Tag, atom_to_list(Side), U]),
                Side,
                fun undo_one/3,
                Row
            )
         || {Tag, _, _, _, _, _} = Row <- Rows, Side <- [instance, class]
        ] ++
            %% As a set (`revertAll:`), the trials are only retired.
            [
                trial_row(
                    Tmp,
                    list_to_binary(["Set", Tag, atom_to_list(Side), U]),
                    Side,
                    fun undo_trials_as_set/3,
                    {"Set" ++ Tag, Steps, Selector, Live, Left, Saved}
                )
             || {Tag, Steps, Selector, Live, _, Saved} <- Rows,
                Left <- set_leaves(Tag),
                Side <- [instance, class]
            ]
    end).

set_leaves("Saved") -> [[edit]];
set_leaves("Several") -> [[edit]];
%% A set leaves these alone: the class was moved, or the method saved, after a trial.
set_leaves("FlushedMoved") -> [];
set_leaves("FlushedSaved") -> [];
set_leaves("Flushed" ++ _) -> [[]];
set_leaves(_) -> [].

undo_one(Name, Selector, Side) ->
    beamtalk_workspace_interface_primitives:revert_method(Name, atom_to_binary(Selector), Side).

undo_trials_as_set(Name, _Selector, _Side) ->
    Result = beamtalk_workspace_revert_set:revert_entries([
        beamtalk_workspace_changelog:entry_seq(E)
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= Name,
        beamtalk_workspace_changelog:entry_intent(E) =:= ephemeral
    ]),
    case Result of
        {ok, #{left := []}} -> Result;
        _ -> {left, Result}
    end.

trial_row(Tmp, Name, Side, Undo, {Tag, Steps, Selector, Live, Kinds, Saved}) ->
    Methods = iolist_to_binary([on_side(Side), "f => 1\n"]),
    [First | Later] = Steps,
    {Path, Edits} =
        case First of
            new ->
                {_, NewPath} = new_class(Tmp, binary_to_list(Name), Methods),
                {NewPath, Later};
            _ ->
                {ok, _} = define_project_class(Tmp, Name, Methods),
                {project_class_path(Tmp, Name), Steps}
        end,
    [ok = trial_step(Tmp, Name, Side, Step) || Step <- Edits],
    Undone = Undo(Name, Selector, Side),
    LiveNow = method_now(tracked_source(Name), Name, Selector, Side),
    Pending = pending_kinds(Name),
    Shown = [
        beamtalk_workspace_changelog:entry_intent(E)
     || E <- beamtalk_workspace_changelog:entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= Name
    ],
    {ok, _} = beamtalk_workspace_flush:flush_including_destructive(),
    File =
        case beamtalk_repl_loader_changelog_entries:class_source_file(Name) of
            nil -> Path;
            Now -> Now
        end,
    {ok, Text} = file:read_file(File),
    Kind = fun
        (edit) -> Side;
        (removal) -> 'remove-method';
        (rename) -> 'rename-method';
        (new) -> 'new-class';
        (definition) -> 'class-def'
    end,
    Method = fun
        (absent) -> absent;
        (N) -> string:trim(iolist_to_binary([on_side(Side), method_text(Selector, N)]))
    end,
    [
        ?_assertMatch({Tag, {ok, _}}, {Tag, Undone}),
        ?_assertEqual({Tag, Method(Live)}, {Tag, LiveNow}),
        ?_assertEqual({Tag, lists:sort(lists:map(Kind, Kinds))}, {Tag, Pending}),
        ?_assertEqual({Tag, Method(Saved)}, {Tag, method_now(Text, Name, Selector, Side)}),
        %% The undone trial is still in the log.
        ?_assert(lists:member(ephemeral, Shown))
    ].

method_text(Selector, N) ->
    [atom_to_binary(Selector), " => ", integer_to_binary(N)].

on_side(instance) -> "  ";
on_side(class) -> "  class ".

trial_step(_Tmp, Name, Side, {save, Selector, N}) ->
    trial_edit(Name, Side, Selector, N, durable);
trial_step(_Tmp, Name, Side, {try_it, Selector, N}) ->
    trial_edit(Name, Side, Selector, N, ephemeral);
trial_step(_Tmp, Name, Side, {remove, Selector}) ->
    _ = beamtalk_class_refactor:classRemoveSelector(side_self(Name, Side), Selector),
    ok;
trial_step(_Tmp, Name, Side, {rename, Old, New}) ->
    _ = beamtalk_selector_refactor:classRenameSelector(side_self(Name, Side), Old, New),
    ok;
trial_step(_Tmp, Name, Side, {undo, Selector}) ->
    {ok, _} = beamtalk_workspace_interface_primitives:revert_method(
        Name, atom_to_binary(Selector), Side
    ),
    ok;
trial_step(_Tmp, Name, Side, {replace, N}) ->
    redefine(Name, iolist_to_binary([on_side(Side), "f => ", integer_to_binary(N), "\n"]));
trial_step(_Tmp, _Name, _Side, flush) ->
    {ok, #{conflicts := []}} = beamtalk_workspace_flush:flush_including_destructive(),
    ok;
trial_step(Tmp, Name, _Side, move) ->
    move_class(Tmp, Name).

trial_edit(Name, Side, Selector, N, Intent) ->
    {ok, _} = patch_method(
        Name, atom_to_binary(Selector), integer_to_binary(N), Side, Intent
    ),
    ok.

side_self(Name, instance) -> instance_self(Name);
side_self(Name, class) -> beamtalk_class_object:new_meta(binary_to_atom(Name)).

method_now(Source, Name, Selector, Side) ->
    beamtalk_workspace_revert:method_text(Source, Name, atom_to_binary(Selector), Side).

patch_method(ClassName, Selector, Body, Side) ->
    patch_method(ClassName, Selector, Body, Side, durable).

patch_method(ClassName, Selector, Body, Side, Intent) ->
    {ok, _} = beamtalk_repl_eval:compile_method(
        ClassName, Selector, Body, Intent, <<"sess">>, human, Side
    ).

local_methods(Class, instance) -> beamtalk_runtime_api:local_instance_methods(Class);
local_methods(Class, class) -> beamtalk_runtime_api:local_class_methods(Class).

active_entries_for(ClassName) ->
    [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= ClassName
    ].

%%====================================================================
%% Class-side modify reverts to the prior class-side body
%%====================================================================

revert_modified_class_side_method_restores_prior_body(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("RevModCls" ++ U),
    %% Define the class WITH a class-side method on disk so the modify has a
    %% recoverable prior class-side body.
    {ok, Class} = define_project_class(
        Tmp, ClassName, ["  class build => 1\n"]
    ),
    %% Modify the existing class-side method.
    {ok, _} = beamtalk_repl_eval:compile_method(
        ClassName, <<"build">>, <<"^ 2">>, durable, <<"sess">>, human, class
    ),
    %% Revert the class-side modify → the class-side method still exists (prior
    %% class-side body re-installed, not removed).
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(ClassName, <<"build">>),
    AfterRevert = beamtalk_runtime_api:local_class_methods(Class),
    [
        ?_assertMatch({ok, _}, RevertResult),
        ?_assert(lists:member(build, AfterRevert))
    ].

%%====================================================================
%% New-class reverts as a class removal
%%====================================================================

revert_new_class_removes_the_class(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("RevNewCls" ++ U),
    TargetPath = filename:join(Tmp, binary_to_list(ClassName) ++ ".bt"),
    Source = iolist_to_binary([
        <<"Value subclass: ">>, ClassName, <<"\n  v => 1\n">>
    ]),
    {ok, _Objs} = beamtalk_repl_loader_newclass:new_class(Source, list_to_binary(TargetPath)),
    LoadedBefore = beamtalk_class_registry:class_exists(binary_to_atom(ClassName, utf8)),
    %% Revert the new-class entry via the FFI surface (new-class rows carry
    %% selector = nil, mapped to the `new-class` placeholder).
    Entry = #{
        '$beamtalk_class' => 'ChangeEntry',
        className => binary_to_atom(ClassName, utf8),
        selector => nil,
        kind => 'new-class'
    },
    Answer = beamtalk_workspace_interface_primitives:changeLogRevert(Entry),
    LoadedAfter = beamtalk_class_registry:class_exists(binary_to_atom(ClassName, utf8)),
    [
        %% `ChangeLog revert:` is declared `-> Behaviour | Nil`.
        ?_assertEqual(nil, Answer),
        ?_assert(LoadedBefore),
        ?_assertNot(LoadedAfter)
    ].

%%====================================================================
%% Edits of a new class before its first flush: they are recorded against its
%% source, and a flush writes that source with the edits in it.
%%====================================================================

flush_writes_a_new_class_with_its_edits(#{tmp := Tmp, unique := U}) ->
    {Name, Path} = new_class(Tmp, "FreshEdit" ++ U, <<"  f => 1\n\n  gone => 2\n\n  h => 3\n">>),
    %% The second edit of `f` wins, as it does for a class with a file.
    ok = edit(Name, <<"f">>, <<"f => 10">>),
    ok = edit(Name, <<"f">>, <<"f => 11">>),
    ok = edit(Name, <<"added">>, <<"added => 4">>),
    ok = remove(Name, gone),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    Header = <<"Object subclass: ", Name/binary, "\n">>,
    [
        ?_assertEqual(
            {ok, <<Header/binary, "\n  f => 11\n\n  h => 3\n\n  added => 4\n">>},
            file:read_file(Path)
        ),
        ?_assertMatch(#{newClasses := 1, conflicts := [], skipped := []}, Summary),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
    ].

flush_writes_a_new_class_with_its_new_definition(#{tmp := Tmp, unique := U}) ->
    {Name, Path} = new_class(Tmp, "FreshDef" ++ U, <<"  f => 1\n">>),
    Definition = <<"Value subclass: ", Name/binary, "\n  field: a = 1\n">>,
    {ok, _} = beamtalk_repl_loader_redefine:redefine(Name, Definition),
    ok = edit(Name, <<"f">>, <<"f => 2">>),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    [
        ?_assertEqual({ok, <<Definition/binary, "\n  f => 2\n">>}, file:read_file(Path)),
        ?_assertMatch(#{conflicts := [], skipped := []}, Summary),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
    ].

flush_leaves_out_a_method_added_and_removed_again(#{tmp := Tmp, unique := U}) ->
    {Name, Path} = new_class(Tmp, "FreshUndoAdd" ++ U, <<"  f => 1\n">>),
    ok = edit(Name, <<"added">>, <<"added => 4">>),
    ok = remove(Name, added),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    [
        ?_assertEqual(
            {ok, <<"Object subclass: ", Name/binary, "\n\n  f => 1\n">>}, file:read_file(Path)
        ),
        ?_assertMatch(#{conflicts := [], skipped := []}, Summary),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
    ].

%% The same for a class with a file, and with more than one edit in between.
flush_does_not_write_a_method_removed_before_it_was_saved(#{tmp := Tmp, unique := U}) ->
    Name = list_to_binary("SavedUndoAdd" ++ U),
    {ok, _} = define_project_class(Tmp, Name, <<"  f => 1\n">>),
    Path = project_class_path(Tmp, Name),
    Before = file:read_file(Path),
    ok = edit(Name, <<"added">>, <<"added => 4">>),
    ok = edit(Name, <<"added">>, <<"added => 5">>),
    ok = edit(Name, <<"kept">>, <<"kept => 6">>),
    ok = remove(Name, added),
    Pending = [
        beamtalk_workspace_changelog:entry_selector(E)
     || E <- beamtalk_workspace_changelog:active_entries()
    ],
    {ok, _} = beamtalk_workspace_flush:flush(),
    {ok, Source} = Before,
    [
        ?_assertEqual([<<"kept">>], Pending),
        ?_assertEqual({ok, <<Source/binary, "\n  kept => 6\n">>}, file:read_file(Path))
    ].

%% A flush can be scoped so that the class goes first and its edits later.
edits_of_a_new_class_flush_after_the_class_itself(#{tmp := Tmp, unique := U}) ->
    {Name, Path} = new_class(Tmp, "FreshTwoStep" ++ U, <<"  f => 1\n">>),
    ok = edit(Name, <<"f">>, <<"f => 2">>),
    ok = edit(Name, <<"added">>, <<"added => 4">>),
    {ok, _} = beamtalk_workspace_flush:flush('new-class'),
    First = file:read_file(Path),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    Header = <<"Object subclass: ", Name/binary, "\n">>,
    [
        ?_assertEqual({ok, <<Header/binary, "\n  f => 1\n">>}, First),
        ?_assertEqual(
            {ok, <<Header/binary, "\n  f => 2\n\n  added => 4\n">>}, file:read_file(Path)
        ),
        ?_assertMatch(#{conflicts := [], skipped := []}, Summary)
    ].

edits_of_a_new_class_alone_ask_for_the_class_first(#{tmp := Tmp, unique := U}) ->
    {Name, Path} = new_class(Tmp, "FreshAlone" ++ U, <<"  f => 1\n">>),
    ok = edit(Name, <<"f">>, <<"f => 2">>),
    {ok, Summary} = beamtalk_workspace_flush:flush_method(Name, <<"f">>, false),
    [
        ?_assertMatch(
            #{flushed := 0, conflicts := [#{reason := <<"new_class_not_flushed">>}]}, Summary
        ),
        ?_assertNot(filelib:is_file(Path)),
        ?_assertEqual(2, length(beamtalk_workspace_changelog:active_entries()))
    ].

edits_of_an_unselected_new_class_do_not_stop_the_rest(#{tmp := Tmp, unique := U}) ->
    {New, NewPath} = new_class(Tmp, "FreshHeld" ++ U, <<"  f => 1\n">>),
    ok = edit(New, <<"f">>, <<"f => 2">>),
    {Saved, Path, _Source} = saved_class(Tmp, "SavedBeside" ++ U),
    ok = edit(Saved, <<"f">>, <<"f => 3">>),
    {ok, Summary} = beamtalk_workspace_flush:flush_kinds([instance]),
    Written = file:read_file(Path),
    {ok, Rest} = beamtalk_workspace_flush:flush(),
    [
        ?_assertMatch(
            #{
                flushed := 1,
                conflicts := [],
                skipped := [#{class := New, reason := <<"new class not flushed">>}]
            },
            Summary
        ),
        ?_assertEqual(
            {ok, <<"Value subclass: ", Saved/binary, "\n  f => 3\n">>}, Written
        ),
        ?_assertMatch(#{newClasses := 1, conflicts := [], skipped := []}, Rest),
        ?_assertEqual(
            {ok, <<"Object subclass: ", New/binary, "\n\n  f => 2\n">>}, file:read_file(NewPath)
        )
    ].

undoing_an_edit_of_a_new_class_goes_back_to_its_source(#{tmp := Tmp, unique := U}) ->
    {Name, Path} = new_class(Tmp, "FreshUndoEdit" ++ U, <<"  f => 1\n">>),
    ok = edit(Name, <<"f">>, <<"f => 2">>),
    Undone = beamtalk_workspace_interface_primitives:revert_method(Name, <<"f">>),
    {ok, _} = beamtalk_workspace_flush:flush(),
    [
        ?_assertMatch({ok, _}, Undone),
        ?_assertEqual(
            {ok, <<"Object subclass: ", Name/binary, "\n\n  f => 1\n">>}, file:read_file(Path)
        )
    ].

undoing_a_method_added_to_a_new_class_removes_it(#{tmp := Tmp, unique := U}) ->
    {Name, Path} = new_class(Tmp, "FreshUndoNew" ++ U, <<"  f => 1\n">>),
    ok = edit(Name, <<"added">>, <<"added => 4">>),
    Undone = beamtalk_workspace_interface_primitives:revert_method(Name, <<"added">>),
    ClassName = binary_to_atom(Name, utf8),
    Live = beamtalk_runtime_api:local_instance_methods(ClassName),
    {ok, _} = beamtalk_workspace_flush:flush(),
    [
        ?_assertMatch({ok, _}, Undone),
        ?_assertNot(lists:member(added, Live)),
        ?_assertEqual(
            {ok, <<"Object subclass: ", Name/binary, "\n\n  f => 1\n">>}, file:read_file(Path)
        )
    ].

flush_reports_an_edit_it_cannot_write(#{tmp := Tmp, unique := U}) ->
    Name = list_to_binary("NoWay" ++ U),
    {ok, _} = define_project_class(Tmp, Name, <<"  f => 1\n">>),
    ok = file:delete(project_class_path(Tmp, Name)),
    ok = edit(Name, <<"f">>, <<"f => 2">>),
    ok = edit(Name, <<"f">>, <<"f => 3">>),
    %% A trial edit on top does not hide it.
    {ok, _} = beamtalk_repl_eval:compile_method(
        Name, <<"f">>, <<"f => 4">>, ephemeral, <<"sess">>, human, instance
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    {ok, Other} = beamtalk_workspace_flush:flush(<<"SomeOtherClass">>),
    [
        %% One line per method, not per edit.
        ?_assertMatch(
            #{
                flushed := 0,
                skipped := [
                    #{class := Name, reason := <<"not flushable (disk_read_failed)">>}
                ]
            },
            Summary
        ),
        ?_assertMatch(#{skipped := []}, Other)
    ].

%%====================================================================
%% Undoing a whole-class redefinition (BT-6905)
%%====================================================================

undoing_a_redefinition_brings_the_class_back(#{tmp := Tmp, unique := U}) ->
    {Name, Path, Source} = saved_class(Tmp, "RedefBack" ++ U),
    ok = redefine(Name, <<"  field: a = 1\n">>),
    LiveBetween = live_methods(Name),
    Undone = revert_row(Name, 'class-def'),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    [
        ?_assertNot(lists:member(f, LiveBetween)),
        ?_assertMatch({'$beamtalk_class', _}, Undone),
        ?_assert(lists:member(f, live_methods(Name))),
        ?_assertEqual(Source, tracked_source(Name)),
        ?_assertMatch(#{flushed := 0, conflicts := [], skipped := []}, Summary),
        ?_assertEqual({ok, Source}, file:read_file(Path)),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
    ].

%% As for a method, undo goes back to the last saved state, not one step.
undoing_a_redefinition_undoes_the_ones_before_it(#{tmp := Tmp, unique := U}) ->
    {Name, _Path, Source} = saved_class(Tmp, "RedefTwice" ++ U),
    ok = redefine(Name, <<"  field: a = 1\n">>),
    ok = redefine(Name, <<"  field: b = 2\n">>),
    _ = revert_row(Name, 'class-def'),
    [
        ?_assertEqual(Source, tracked_source(Name)),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
    ].

undoing_a_redefinition_keeps_edits_made_before_it(#{tmp := Tmp, unique := U}) ->
    {Name, _Path, _Source} = saved_class(Tmp, "RedefBefore" ++ U),
    ok = edit(Name, <<"f">>, <<"f => 2">>),
    Edited = tracked_source(Name),
    ok = redefine(Name, <<"  field: a = 1\n">>),
    {ok, _} = beamtalk_workspace_interface_primitives:revert_method(Name, <<"class-def">>),
    Pending = beamtalk_workspace_changelog:active_entries(),
    [
        ?_assertEqual(Edited, tracked_source(Name)),
        ?_assertEqual(
            [<<"f">>], [beamtalk_workspace_changelog:entry_selector(E) || E <- Pending]
        )
    ].

undoing_a_redefinition_is_refused_while_a_later_edit_would_be_lost(#{tmp := Tmp, unique := U}) ->
    {Name, _Path, _Source} = saved_class(Tmp, "RedefLater" ++ U),
    ok = redefine(Name, <<"  field: a = 1\n">>),
    ok = edit(Name, <<"f">>, <<"f => 2">>),
    ok = edit(Name, <<"g">>, <<"g => 3">>),
    Live = tracked_source(Name),
    Revert = fun(What) ->
        beamtalk_workspace_interface_primitives:revert_method(Name, What)
    end,
    Refused = Revert(<<"class-def">>),
    Unchanged = tracked_source(Name),
    {error, #beamtalk_error{message = {beamtalk_string, Message}}} = Refused,
    [
        ?_assertNotEqual(
            nomatch, binary:match(Message, <<"would be lost: f, g. Undo those first">>)
        ),
        ?_assertEqual(Live, Unchanged),
        ?_assertEqual(3, length(beamtalk_workspace_changelog:active_entries()))
    ].

undoing_a_typed_redefinition_gives_the_class_its_file_back(#{tmp := Tmp, unique := U}) ->
    {Name, Path, _Source} = saved_class(Tmp, "RedefTyped" ++ U),
    File = beamtalk_repl_loader_changelog_entries:class_source_file(Name),
    Module = beamtalk_repl_loader_changelog_entries:class_module(Name),
    ok = redefine(Name, <<"  field: a = 1\n">>),
    Loose = beamtalk_repl_loader_changelog_entries:class_source_file(Name),
    _ = revert_row(Name, 'class-def'),
    Restored = beamtalk_repl_loader_changelog_entries:class_source_file(Name),
    RestoredModule = beamtalk_repl_loader_changelog_entries:class_module(Name),
    ok = edit(Name, <<"f">>, <<"f => 2">>),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    [
        ?_assertEqual(nil, Loose),
        ?_assertEqual(File, Restored),
        ?_assertEqual(Module, RestoredModule),
        ?_assertMatch(#{flushed := 1, skipped := []}, Summary),
        ?_assertEqual(
            {ok, <<"Value subclass: ", Name/binary, "\n  f => 2\n">>}, file:read_file(Path)
        )
    ].

%% Undoing would leave the running class behind its file.
undoing_a_redefinition_is_refused_when_the_file_was_loaded_since(#{tmp := Tmp, unique := U}) ->
    {Name, Path, _Source} = saved_class(Tmp, "RedefLoaded" ++ U),
    ok = redefine(Name, <<"  field: a = 1\n">>),
    ok = file:write_file(Path, <<"Value subclass: ", Name/binary, "\n  f => 5\n">>),
    {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
    Loaded = tracked_source(Name),
    Refused = beamtalk_workspace_interface_primitives:revert_method(Name, <<"class-def">>),
    {error, #beamtalk_error{message = {beamtalk_string, Message}}} = Refused,
    [
        ?_assertNotEqual(nomatch, binary:match(Message, <<"Load that file">>)),
        ?_assertEqual(
            Loaded, tracked_source(Name)
        ),
        ?_assert(lists:member(f, live_methods(Name)))
    ].

%% Nothing is left that a flush could write them to, or an undo take back (BT-7087).
a_written_removal_retires_the_edits_of_the_class(#{tmp := Tmp, unique := U}) ->
    Edits = [
        {save, f, 9},
        {save, added, 9},
        {try_it, f, 9},
        {remove, f},
        {rename, f, renamed}
    ],
    [
        {
            lists:flatten(io_lib:format("~p ~p", [Side, Edit])),
            fun() ->
                beamtalk_workspace_changelog:clear(),
                NameStr = lists:concat(["Gone", U, Side, element(1, Edit), element(2, Edit)]),
                {Name, Path} = both_sided_class(Tmp, NameStr),
                {Other, _, _} = saved_class(Tmp, NameStr ++ "Other"),
                ok = trial_step(Tmp, Other, instance, {save, f, 3}),
                ok = trial_step(Tmp, Name, Side, Edit),
                ok = remove_class(Name),
                {ok, #{removedClasses := 1}} =
                    beamtalk_workspace_flush:flush_kinds(['remove-class'], true),
                ?assertNot(filelib:is_file(Path)),
                ?assertEqual([], pending_kinds(Name)),
                ?assertEqual([instance], pending_kinds(Other)),
                ?assertMatch(
                    {ok, #{flushed := 1, conflicts := [], skipped := []}},
                    beamtalk_workspace_flush:flush_including_destructive()
                ),
                %% A class made since with that name has its own edits.
                {Name, _} = new_class(Tmp, NameStr, <<"  f => 1\n">>),
                ok = trial_step(Tmp, Name, instance, {save, f, 5}),
                {ok, #{conflicts := []}} = beamtalk_workspace_flush:flush(),
                {ok, Written} = file:read_file(Path),
                ?assertNotEqual(nomatch, binary:match(Written, <<"f => 5">>))
            end
        }
     || Side <- [instance, class], Edit <- Edits
    ].

%% The edits are pending as before, and undoing the removal brings them back.
a_removal_that_is_not_written_keeps_the_edits(#{tmp := Tmp, unique := U}) ->
    [
        {
            lists:flatten(io_lib:format("~p ~p", [Why, Edit])),
            fun() ->
                beamtalk_workspace_changelog:clear(),
                NameStr = lists:concat(["Kept", U, Why, element(1, Edit)]),
                {Name, Path, Source} = saved_class(Tmp, NameStr),
                {Other, OtherPath, _} = saved_class(Tmp, NameStr ++ "Other"),
                ok = trial_step(Tmp, Name, instance, Edit),
                Edited = pending_seqs(),
                Live = tracked_source(Name),
                ok = remove_class(Other),
                [ItsRemoval] = pending_seqs() -- Edited,
                ok = remove_class(Name),
                [Removal] = pending_seqs() -- [ItsRemoval | Edited],
                Before = beamtalk_workspace_changelog:active_entries(),
                Summary = unwritten_removal(Why, Path, Removal),
                ?assertEqual({ok, Source}, file:read_file(Path)),
                case Why of
                    filtered ->
                        ?assertMatch({ok, #{removedClasses := 1}}, Summary),
                        ?assertNot(filelib:is_file(OtherPath)),
                        ?assertEqual([ItsRemoval], [
                            E
                         || E <- [ItsRemoval | Edited], not lists:member(E, pending_seqs())
                        ]);
                    _ ->
                        ?assertEqual(Before, beamtalk_workspace_changelog:active_entries())
                end,
                ?assertMatch(
                    {ok, #{left := []}}, beamtalk_workspace_revert_set:revert_entries([Removal])
                ),
                ?assertEqual(Edited, pending_seqs() -- [ItsRemoval]),
                ?assertEqual(code_of(Live), code_of(tracked_source(Name)))
            end
        }
     || Why <- [not_confirmed, filtered, conflict, cannot_delete],
        Edit <- [{save, f, 9}, {try_it, f, 9}, {remove, f}],
        %% A trial is in no flush, so it is in no conflict; without a confirmation a
        %% saved edit is written.
        Why =/= conflict orelse element(1, Edit) =/= try_it,
        Why =/= not_confirmed orelse element(1, Edit) =:= try_it
    ].

unwritten_removal(not_confirmed, _Path, _Removal) ->
    {ok, #{removedClasses := 0}} = beamtalk_workspace_flush:flush();
unwritten_removal(filtered, Path, _Removal) ->
    Other = list_to_binary(filename:basename(Path, ".bt") ++ "Other"),
    beamtalk_workspace_flush:flush(binary_to_atom(Other), true);
unwritten_removal(conflict, _Path, _Removal) ->
    {ok, #{conflicts := [_]}} = beamtalk_workspace_flush:flush_kinds(
        ['remove-class', instance, 'remove-method'], true
    );
unwritten_removal(cannot_delete, Path, Removal) ->
    %% The name that the file gets before it is deleted is taken by a directory.
    [Epoch] = [
        beamtalk_workspace_changelog:entry_epoch(E)
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_seq(E) =:= Removal
    ],
    Staged = lists:concat([Path, ".tmp-delete-", Epoch, "-", Removal]),
    ok = file:make_dir(Staged),
    Answer = beamtalk_workspace_flush:flush_kinds(['remove-class'], true),
    ok = file:del_dir(Staged),
    ?assertMatch({error, #beamtalk_error{}}, Answer),
    Answer.

%% The class that is removed used the name that was renamed. Its file is gone, and the
%% rename is still to be written to the others.
a_written_removal_leaves_the_rest_of_a_rename(#{tmp := Tmp, unique := U}) ->
    [
        {atom_to_list(Rename), fun() ->
            with_edit_servers(fun() ->
                beamtalk_workspace_changelog:clear(),
                Tag = lists:concat([Rename, U]),
                {Name, Path, _} = saved_class(Tmp, "Renamed" ++ Tag),
                User = list_to_binary("User" ++ Tag),
                UserPath = filename:join(Tmp, "User" ++ Tag ++ ".bt"),
                ok = file:write_file(UserPath, [
                    Name, <<" subclass: ">>, User, <<"\n  go => self f\n">>
                ]),
                {ok, _} = beamtalk_repl_loader_reload:reload_class_file(UserPath),
                NewPath =
                    case Rename of
                        method ->
                            ok = trial_step(Tmp, Name, instance, {rename, f, k}),
                            Path;
                        class ->
                            New = <<Name/binary, "New">>,
                            _ = beamtalk_class_refactor:classRenameTo(
                                instance_self(Name), binary_to_atom(New)
                            ),
                            filename:join(Tmp, binary_to_list(New) ++ ".bt")
                    end,
                ok = remove_class(User),
                {ok, #{removedClasses := 1, conflicts := []}} =
                    beamtalk_workspace_flush:flush_kinds(['remove-class'], true),
                ?assertMatch(
                    {ok, #{flushed := 1, conflicts := [], skipped := []}},
                    beamtalk_workspace_flush:flush_including_destructive()
                ),
                ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
                ?assertNot(filelib:is_file(UserPath)),
                {ok, Written} = file:read_file(NewPath),
                Expected =
                    case Rename of
                        method -> <<"k => 1">>;
                        class -> <<Name/binary, "New">>
                    end,
                ?assertNotEqual(nomatch, binary:match(Written, Expected))
            end)
        end}
     || Rename <- [method, class]
    ].

%% The file of a removed user of `f' is deleted, not written with the new name: the rename
%% can still be undone. If its other file was written before, it is flushed, not cancelled.
the_rest_of_a_rename_is_undone_or_known_as_written(#{tmp := Tmp, unique := U}) ->
    [
        {atom_to_list(Before), fun() ->
            with_edit_servers(fun() ->
                beamtalk_workspace_changelog:clear(),
                Tag = lists:concat([Before, U]),
                {Name, Path, _} = saved_class(Tmp, "Rest" ++ Tag),
                User = list_to_binary("RestUser" ++ Tag),
                UserPath = filename:join(Tmp, "RestUser" ++ Tag ++ ".bt"),
                ok = file:write_file(UserPath, [
                    Name, <<" subclass: ">>, User, <<"\n  go => self f\n">>
                ]),
                {ok, _} = beamtalk_repl_loader_reload:reload_class_file(UserPath),
                Loaded = tracked_source(Name),
                ok = trial_step(Tmp, Name, instance, {rename, f, k}),
                [Rename] = pending_seqs(),
                Before =:= half_written andalso
                    (ok = beamtalk_workspace_changelog:mark_flushed([], #{
                        Rename => [unicode:characters_to_binary(Path)]
                    })),
                ok = remove_class(User),
                {ok, #{removedClasses := 1, conflicts := []}} =
                    beamtalk_workspace_flush:flush_kinds(['remove-class'], true),
                case Before of
                    unwritten ->
                        ?assertEqual([Rename], pending_seqs()),
                        ?assertMatch(
                            {ok, #{left := []}},
                            beamtalk_workspace_revert_set:revert_entries([Rename])
                        ),
                        ?assertEqual(code_of(Loaded), code_of(tracked_source(Name)));
                    half_written ->
                        [Entry] = [
                            E
                         || E <- beamtalk_workspace_changelog:entries(),
                            beamtalk_workspace_changelog:entry_seq(E) =:= Rename
                        ],
                        ?assertNot(beamtalk_workspace_changelog:entry_cancelled(Entry)),
                        ?assert(beamtalk_workspace_changelog:entry_flushed(Entry))
                end,
                ?assertEqual([], beamtalk_workspace_changelog:active_entries())
            end)
        end}
     || Before <- [unwritten, half_written]
    ].

%% The edit was made under the old name of the class. A class that uses it, in another
%% file, still gets the new name.
a_written_removal_after_a_class_rename(#{tmp := Tmp, unique := U}) ->
    [
        {
            lists:flatten(io_lib:format("~p user: ~p", [Edit, WithUser])),
            fun() ->
                with_edit_servers(fun() ->
                    beamtalk_workspace_changelog:clear(),
                    Tag = lists:concat([element(1, Edit), WithUser, U]),
                    {Name, Path, _} = saved_class(Tmp, "Before" ++ Tag),
                    New = list_to_binary("After" ++ Tag),
                    User = list_to_binary("NameUser" ++ Tag),
                    UserFile = binary_to_list(project_class_path(Tmp, User)),
                    _ =
                        WithUser andalso
                            define_project_class(
                                Tmp, User, <<"  go => ", Name/binary, " new\n">>
                            ),
                    ok = trial_step(Tmp, Name, instance, Edit),
                    _ = beamtalk_class_refactor:classRenameTo(
                        instance_self(Name), binary_to_atom(New)
                    ),
                    ok = remove_class(New),
                    {ok, #{removedClasses := 1, conflicts := []}} =
                        beamtalk_workspace_flush:flush_kinds(['remove-class'], true),
                    ?assertNot(filelib:is_file(Path)),
                    ?assertEqual(
                        ['rename-class' || WithUser],
                        [
                            beamtalk_workspace_changelog:entry_kind(E)
                         || E <- beamtalk_workspace_changelog:active_entries()
                        ]
                    ),
                    WithUser andalso refused_after_written_removal(New, UserFile),
                    %% What the refusal says to do.
                    ?assertMatch(
                        {ok, #{conflicts := [], skipped := []}},
                        beamtalk_workspace_flush:flush_including_destructive()
                    ),
                    ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
                    WithUser andalso
                        begin
                            {ok, Written} = file:read_file(UserFile),
                            ?assertNotEqual(nomatch, binary:match(Written, New))
                        end
                end)
            end
        }
     || Edit <- [{save, f, 9}, {try_it, f, 9}, {remove, f}], WithUser <- [false, true]
    ].

%% A class typed at the prompt is in no file, so a flush does not write the rename at all.
a_written_removal_with_a_user_without_a_file(#{tmp := Tmp, unique := U}) ->
    [
        {atom_to_list(WithFile), fun() ->
            with_edit_servers(fun() ->
                beamtalk_workspace_changelog:clear(),
                Tag = lists:concat([WithFile, U]),
                {Name, Path, _} = saved_class(Tmp, "BeforeTyped" ++ Tag),
                New = list_to_binary("AfterTyped" ++ Tag),
                Uses = <<"  go => ", Name/binary, " new\n">>,
                Typed = typed_class("TypedUser" ++ Tag, Uses),
                _ =
                    WithFile andalso
                        define_project_class(Tmp, list_to_binary("FiledUser" ++ Tag), Uses),
                _ = beamtalk_class_refactor:classRenameTo(
                    instance_self(Name), binary_to_atom(New)
                ),
                ok = remove_class(New),
                {ok, #{removedClasses := 1}} = beamtalk_workspace_flush:flush_including_destructive(),
                ?assertNot(filelib:is_file(Path)),
                {ok, #{reverted := 0, left := [#{reason := Reason}]}} =
                    beamtalk_workspace_revert_set:revert_entries(pending_seqs()),
                ?assertNotEqual(nomatch, binary:match(Reason, <<"its file is deleted">>)),
                ?assertBtErrorMatch(
                    #beamtalk_error{message = {beamtalk_string, Reason}},
                    revert_row(New, 'rename-class')
                ),
                Filed = [
                    project_class_path(Tmp, list_to_binary("FiledUser" ++ Tag))
                 || WithFile
                ],
                Hint = iolist_to_binary([
                    <<"A flush does not write what is left of the rename. ">>,
                    <<"Change the code that uses the removed class in ">>,
                    lists:join(<<", ">>, lists:sort([Typed | Filed]))
                ]),
                ?assertBtErrorHint(
                    _, _, _, {beamtalk_string, Hint}, revert_row(New, 'rename-class')
                )
            end)
        end}
     || WithFile <- [false, true]
    ].

%% The removal can't be undone any more, so neither refusal says to do that (BT-7104).
refused_after_written_removal(Class, UserFile) ->
    {ok, #{reverted := 0, left := [#{reason := Reason}]}} =
        beamtalk_workspace_revert_set:revert_entries(pending_seqs()),
    ?assertNotEqual(nomatch, binary:match(Reason, <<"its file is deleted">>)),
    ?assertBtErrorMessage(
        _, _, _, {beamtalk_string, Reason}, revert_row(Class, 'rename-class')
    ),
    [
        ?assertBtErrorHintContains(_, _, _, Needle, revert_row(Class, 'rename-class'))
     || Needle <- [list_to_binary(UserFile), <<"Workspace flushIncludingDestructive">>]
    ].

%% What is pending from before is of the class that had the name before.
undoing_a_creation_leaves_the_removed_class_before_it(#{tmp := Tmp, unique := U}) ->
    [
        {
            lists:flatten(io_lib:format("~p ~p", [Before, Undo])),
            fun() ->
                beamtalk_workspace_changelog:clear(),
                NameStr = lists:concat(["Again", U, Before, Undo]),
                {Name, _, _} = saved_class(Tmp, NameStr),
                ok =
                    case Before of
                        nothing -> ok;
                        saved -> trial_step(Tmp, Name, instance, {save, f, 9});
                        replaced -> redefine(Name, evaluated(changed, instance))
                    end,
                ok = remove_class(Name),
                Left = beamtalk_workspace_changelog:active_entries(),
                Older = pending_seqs(),
                Elsewhere = filename:join(Tmp, NameStr),
                ok = filelib:ensure_path(Elsewhere),
                {Name, _} = new_class(Elsewhere, NameStr, <<"  f => 1\n">>),
                case Undo of
                    alone ->
                        nil = revert_row(Name, 'new-class');
                    as_set ->
                        ?assertMatch(
                            {ok, #{reverted := 1, left := []}},
                            beamtalk_workspace_revert_set:revert_entries(pending_seqs() -- Older)
                        )
                end,
                ?assertEqual(Left, beamtalk_workspace_changelog:active_entries()),
                ?assertNot(
                    beamtalk_class_registry:class_exists(binary_to_atom(Name, utf8))
                )
            end
        }
     || Before <- [nothing, saved, replaced], Undo <- [alone, as_set]
    ].

both_sided_class(Tmp, NameStr) ->
    Name = list_to_binary(NameStr),
    {ok, _} = define_project_class(Tmp, Name, both_sides()),
    {Name, binary_to_list(project_class_path(Tmp, Name))}.

%% Replaced, loaded from its changed file, replaced again.
undoing_a_redefinition_goes_back_to_the_file_loaded_before_it(#{tmp := Tmp, unique := U}) ->
    {Name, Path, _Source} = saved_class(Tmp, "RedefLoadedBetween" ++ U),
    ok = redefine(Name, <<"  field: a = 1\n">>),
    ok = file:write_file(Path, <<"Value subclass: ", Name/binary, "\n  f => 5\n  h => 6\n">>),
    {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
    Loaded = tracked_source(Name),
    ok = redefine(Name, <<"  field: b = 2\n">>),
    _ = revert_row(Name, 'class-def'),
    [
        ?_assertEqual(Loaded, tracked_source(Name)),
        ?_assertEqual([f, h], live_methods(Name)),
        ?_assertEqual(
            list_to_binary(Path), beamtalk_repl_loader_changelog_entries:class_source_file(Name)
        ),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
    ].

undoing_a_redefinition_can_be_retried_after_a_failed_retire(Ctx) ->
    #{tmp := Tmp, unique := U, workspace_id := WorkspaceId} = Ctx,
    {Name, _Path, Source} = saved_class(Tmp, "RedefRetry" ++ U),
    ok = redefine(Name, <<"  field: a = 1\n">>),
    Revert = fun() ->
        beamtalk_workspace_interface_primitives:revert_method(Name, <<"class-def">>)
    end,
    {{error, #beamtalk_error{message = {beamtalk_string, Message}}}, Back, Pending} =
        with_unwritable_log(WorkspaceId, fun() ->
            {Revert(), tracked_source(Name), length(beamtalk_workspace_changelog:active_entries())}
        end),
    Retried = Revert(),
    [
        ?_assertNotEqual(nomatch, binary:match(Message, <<"revert the entry again to retry">>)),
        ?_assertEqual(Source, Back),
        ?_assertEqual(1, Pending),
        ?_assertMatch({ok, _}, Retried),
        ?_assertEqual(Source, tracked_source(Name)),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
    ].

undoing_a_redefinition_of_a_class_removed_since_is_refused(#{tmp := Tmp, unique := U}) ->
    {Name, _Path, _Source} = saved_class(Tmp, "RedefGone" ++ U),
    ok = redefine(Name, <<"  field: a = 1\n">>),
    _ = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(binary_to_atom(Name, utf8)),
    Pending = length(beamtalk_workspace_changelog:active_entries()),
    Refused = beamtalk_workspace_interface_primitives:revert_method(Name, <<"class-def">>),
    [
        ?_assertMatch({error, #beamtalk_error{}}, Refused),
        ?_assertEqual(Pending, length(beamtalk_workspace_changelog:active_entries()))
    ].

%% An entry an older build wrote does not have it.
undoing_a_redefinition_without_its_earlier_source_is_refused(#{tmp := Tmp, unique := U}) ->
    {Name, Path, _Source} = saved_class(Tmp, "RedefOld" ++ U),
    {ok, _} = beamtalk_workspace_changelog:append(#{
        class => Name,
        kind => 'class-def',
        source => <<"Value subclass: ", Name/binary, "\n">>,
        source_file => list_to_binary(Path),
        intent => durable,
        flushable => true,
        author => <<"sess">>,
        author_kind => human
    }),
    Refused = beamtalk_workspace_interface_primitives:revert_method(Name, <<"class-def">>),
    [
        ?_assertMatch({error, #beamtalk_error{}}, Refused),
        ?_assertEqual(1, length(beamtalk_workspace_changelog:active_entries()))
    ].

undoing_the_creation_of_a_redefined_class_removes_it(#{tmp := Tmp, unique := U}) ->
    {Name, _Path} = new_class(Tmp, "RedefNew" ++ U, <<"  f => 1\n">>),
    ok = redefine(Name, <<"  g => 2\n">>),
    _ = revert_row(Name, 'new-class'),
    [
        ?_assertNot(beamtalk_runtime_api:class_exists(binary_to_atom(Name, utf8))),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
    ].

undoing_the_redefinition_of_a_new_class_leaves_it_new(#{tmp := Tmp, unique := U}) ->
    {Name, Path} = new_class(Tmp, "RedefNewBack" ++ U, <<"  f => 1\n">>),
    ok = redefine(Name, <<"  g => 2\n">>),
    _ = revert_row(Name, 'class-def'),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    [
        ?_assertMatch(#{newClasses := 1, conflicts := [], skipped := []}, Summary),
        ?_assertEqual(
            {ok, <<"Object subclass: ", Name/binary, "\n\n  f => 1\n">>}, file:read_file(Path)
        )
    ].

%% The entries to retire are the ones the undo checked: an edit that runs right
%% behind it is live, so a later flush must still write it.
undoing_a_redefinition_keeps_the_entry_of_an_edit_queued_behind_it(#{tmp := Tmp, unique := U}) ->
    with_edit_servers(fun() ->
        {Name, _Path, _Source} = saved_class(Tmp, "RedefQueued" ++ U),
        ok = redefine(Name, <<"  field: a = 1\n">>),
        Holder = hold_edits(Name),
        Undo = queue_edit(fun() ->
            {ok, _} = beamtalk_workspace_interface_primitives:revert_method(Name, <<"class-def">>)
        end),
        Edit = queue_edit(fun() -> edit(Name, <<"later">>, <<"later => 9">>) end),
        Holder ! release,
        ok = await_edit(Undo),
        ok = await_edit(Edit),
        Pending = beamtalk_workspace_changelog:active_entries(),
        [
            ?_assert(lists:member(later, live_methods(Name))),
            ?_assertEqual(
                [<<"later">>], [beamtalk_workspace_changelog:entry_selector(E) || E <- Pending]
            )
        ]
    end).

%% The rename's entry is under the other class's name; this class is only one of
%% the places it rewrote.
undoing_a_redefinition_is_refused_after_a_rename_that_rewrote_the_class(Ctx) ->
    #{tmp := Tmp, unique := U} = Ctx,
    with_edit_servers(fun() ->
        {Base, Name, _Path, Source} = class_that_sends_old(Tmp, "Sends" ++ U),
        ok = redefine(Name, <<"  go => self old + 1\n">>),
        _ = beamtalk_selector_refactor:classRenameSelector(
            instance_self(Base), old, newer
        ),
        Renamed = tracked_source(Name),
        Undo = fun(Class, Selector) ->
            beamtalk_workspace_interface_primitives:revert_method(Class, Selector)
        end,
        Refused = Undo(Name, <<"class-def">>),
        AfterRefusal = tracked_source(Name),
        %% Undoing the rename first, as the error says, clears the way.
        UndoneRename = Undo(Base, <<"newer">>),
        Undone = Undo(Name, <<"class-def">>),
        [
            ?_assertNotEqual(nomatch, binary:match(Renamed, <<"self newer + 1">>)),
            ?_assertMatch({error, #beamtalk_error{}}, Refused),
            ?_assertEqual(Renamed, AfterRefusal),
            ?_assertMatch({ok, _}, UndoneRename),
            ?_assertMatch({ok, _}, Undone),
            ?_assertEqual(Source, tracked_source(Name)),
            ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
        ]
    end).

%% A class with a method `old`, and a subclass whose method `go` sends it.
class_that_sends_old(Tmp, Tag) ->
    Base = list_to_binary("RedefBase" ++ Tag),
    {ok, _} = define_project_class(Tmp, Base, <<"  old => 1\n">>),
    Name = list_to_binary("RedefSub" ++ Tag),
    Path = filename:join(Tmp, binary_to_list(Name) ++ ".bt"),
    Source = <<Base/binary, " subclass: ", Name/binary, "\n  go => self old\n">>,
    ok = file:write_file(Path, Source),
    {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
    ok = beamtalk_workspace_meta:set_class_source(Name, binary_to_list(Source)),
    {Base, Name, Path, Source}.

%% Undoing an added method makes no entry of its own.
undoing_a_redefinition_does_not_bring_back_an_undone_method(Ctx) ->
    undo_method_then_redefinition(Ctx, "Kept", <<"  field: a = 1\n  f => 1\n  g => 2\n">>).

undoing_a_redefinition_that_dropped_an_undone_method_is_refused(Ctx) ->
    undo_method_then_redefinition(Ctx, "Dropped", <<"  field: a = 1\n  f => 1\n">>).

undo_method_then_redefinition(#{tmp := Tmp, unique := U}, Tag, Body) ->
    {Name, _Path, _Source} = saved_class(Tmp, "RedefUndone" ++ Tag ++ U),
    ok = edit(Name, <<"g">>, <<"g => 2">>),
    ok = redefine(Name, Body),
    ok = undone_since(Name, g),
    Refused = beamtalk_workspace_interface_primitives:revert_method(Name, <<"class-def">>),
    {error, #beamtalk_error{message = {beamtalk_string, Message}}} = Refused,
    [
        ?_assertNotEqual(nomatch, binary:match(Message, <<"undone since would come back: g">>)),
        ?_assertNot(lists:member(g, live_methods(Name))),
        ?_assertMatch(
            ['class-def'],
            [
                beamtalk_workspace_changelog:entry_kind(E)
             || E <- beamtalk_workspace_changelog:active_entries()
            ]
        )
    ].

%% Undoing an edit from before a definition is refused, so its entry is retired here.
undone_since(Name, Selector) ->
    _ =
        lists:member(Selector, live_methods(Name)) andalso
            ({ok, _} = beamtalk_repl_eval:remove_method(Name, Selector, instance)),
    beamtalk_workspace_changelog:retire_entries([
        beamtalk_workspace_changelog:entry_seq(E)
     || E <- active_entries_for(Name),
        beamtalk_workspace_changelog:entry_selector(E) =:= atom_to_binary(Selector)
    ]).

undoing_a_redefinition_after_a_method_was_undone_before_it(#{tmp := Tmp, unique := U}) ->
    {Name, _Path, _Source} = saved_class(Tmp, "RedefUndoneBefore" ++ U),
    ok = edit(Name, <<"g">>, <<"g => 2">>),
    {ok, _} = beamtalk_workspace_interface_primitives:revert_method(Name, <<"g">>),
    Before = tracked_source(Name),
    ok = redefine(Name, <<"  field: a = 1\n">>),
    _ = revert_row(Name, 'class-def'),
    [
        ?_assertEqual(Before, tracked_source(Name)),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
    ].

undoing_a_redefinition_leaves_an_earlier_rename_to_undo(#{tmp := Tmp, unique := U}) ->
    with_edit_servers(fun() ->
        {Base, Name, _Path, Source} = class_that_sends_old(Tmp, "Renamed" ++ U),
        _ = beamtalk_selector_refactor:classRenameSelector(
            instance_self(Base), old, newer
        ),
        Renamed = tracked_source(Name),
        ok = redefine(Name, <<"  more => 1\n">>),
        {ok, _} = beamtalk_workspace_interface_primitives:revert_method(Name, <<"class-def">>),
        Back = tracked_source(Name),
        {ok, _} = beamtalk_workspace_interface_primitives:revert_method(Base, <<"newer">>),
        [
            ?_assertNotEqual(nomatch, binary:match(Renamed, <<"self newer">>)),
            ?_assertEqual(Renamed, Back),
            ?_assertEqual(Source, tracked_source(Name))
        ]
    end).

%% Replaced, loaded from its file, rewritten by a rename, replaced again. The source
%% to go back to has the rename.
undoing_a_redefinition_keeps_a_rename_made_before_the_last_one(#{tmp := Tmp, unique := U}) ->
    with_edit_servers(fun() ->
        {Base, Name, Path, _Source} = class_that_sends_old(Tmp, "RenamedBetween" ++ U),
        ok = redefine(Name, <<"  more => 1\n">>),
        {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
        _ = beamtalk_selector_refactor:classRenameSelector(
            instance_self(Base), old, newer
        ),
        Renamed = tracked_source(Name),
        ok = redefine(Name, <<"  more => 2\n">>),
        Undone = beamtalk_workspace_interface_primitives:revert_method(Name, <<"class-def">>),
        [
            ?_assertNotEqual(nomatch, binary:match(Renamed, <<"self newer">>)),
            ?_assertMatch({ok, _}, Undone),
            ?_assertEqual(Renamed, tracked_source(Name)),
            ?_assertEqual(
                ['rename-method'],
                [
                    beamtalk_workspace_changelog:entry_kind(E)
                 || E <- beamtalk_workspace_changelog:active_entries()
                ]
            )
        ]
    end).

%% Replaced, loaded from its file, renamed; then a new class took the old name and was
%% replaced too. The first replacement is not one of the class that has the name now, so
%% it stays as it is (BT-7156).
undoing_a_redefinition_when_the_name_was_another_class_s(Ctx) ->
    #{tmp := Tmp, unique := U} = Ctx,
    with_edit_servers(fun() ->
        {Name, Path, _Source} = saved_class(Tmp, "RedefTaken" ++ U),
        ok = redefine(Name, <<"  field: a = 1\n">>),
        {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
        _ = beamtalk_class_refactor:classRenameTo(
            instance_self(Name), list_to_atom("RedefTakenAway" ++ U)
        ),
        Other = filename:join(Tmp, "redef_taken_other_" ++ U ++ ".bt"),
        ok = file:write_file(Other, <<"Value subclass: ", Name/binary, "\n  g => 1\n">>),
        {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Other),
        Before = tracked_source(Name),
        ok = redefine(Name, <<"  field: b = 2\n">>),
        Pending = pending_kinds(Name),
        Undone = beamtalk_workspace_interface_primitives:revert_method(Name, <<"class-def">>),
        [
            ?_assertEqual(['class-def', 'class-def'], Pending),
            ?_assertMatch({ok, _}, Undone),
            ?_assertEqual(Before, tracked_source(Name)),
            ?_assertEqual(['class-def'], pending_kinds(Name))
        ]
    end).

%% A rename row names its target `rename-class`, which is not the redefinition.
undoing_a_rename_does_not_undo_a_later_redefinition(#{tmp := Tmp, unique := U}) ->
    with_edit_servers(fun() ->
        OldName = list_to_binary("RedefOldName" ++ U),
        {ok, _} = define_project_class(Tmp, OldName, <<"  f => 1\n">>),
        New = list_to_binary("RedefNewName" ++ U),
        _ = beamtalk_class_refactor:classRenameTo(
            instance_self(OldName), binary_to_atom(New, utf8)
        ),
        ok = redefine(New, <<"  field: a = 1\n">>),
        Redefined = tracked_source(New),
        _ = beamtalk_workspace_interface_primitives:revert_method(New, <<"rename-class">>),
        Kinds = [
            beamtalk_workspace_changelog:entry_kind(E)
         || E <- beamtalk_workspace_changelog:active_entries()
        ],
        [
            ?_assertNotEqual(nomatch, binary:match(Redefined, <<"field: a">>)),
            ?_assert(lists:member('class-def', Kinds))
        ]
    end).

%% A class is removed, and another is created with its name elsewhere: both rows are
%% pending. Undo of the removal must not take the new class instead.
undoing_a_removal_leaves_a_later_class_of_that_name(#{tmp := Tmp, unique := U}) ->
    with_edit_servers(fun() ->
        Name = replaced_class(Tmp, "ReplacedKept" ++ U),
        Refused = beamtalk_workspace_interface_primitives:revert_method(
            Name, <<"remove-class">>
        ),
        [
            ?_assertMatch({error, #beamtalk_error{}}, Refused),
            ?_assertEqual([newer], live_methods(Name)),
            ?_assertEqual(['new-class', 'remove-class'], pending_kinds(Name))
        ]
    end).

undoing_a_new_class_leaves_the_removal_before_it(#{tmp := Tmp, unique := U}) ->
    with_edit_servers(fun() ->
        Name = replaced_class(Tmp, "ReplacedBack" ++ U),
        _ = revert_row(Name, 'new-class'),
        Gone = beamtalk_class_registry:class_exists(binary_to_atom(Name, utf8)),
        Pending = pending_kinds(Name),
        _ = revert_row(Name, 'remove-class'),
        [
            ?_assertNot(Gone),
            ?_assertEqual(['remove-class'], Pending),
            ?_assertEqual([older], live_methods(Name)),
            ?_assertEqual([], pending_kinds(Name))
        ]
    end).

%% A saved class that was removed, and a new one of the same name in another folder.
replaced_class(Tmp, NameStr) ->
    Name = list_to_binary(NameStr),
    {ok, _} = define_project_class(Tmp, Name, <<"  older => 1\n">>),
    _ = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(binary_to_atom(Name, utf8)),
    Folder = filename:join(Tmp, "elsewhere"),
    ok = filelib:ensure_path(Folder),
    {Name, _Path} = new_class(Folder, NameStr, <<"  newer => 1\n">>),
    Name.

pending_kinds(Name) ->
    lists:sort([
        beamtalk_workspace_changelog:entry_kind(E)
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= Name
    ]).

queue_edit(Fun) ->
    {Pid, Ref} = spawn_monitor(Fun),
    ok = beamtalk_test_wait:until(fun() ->
        lists:member(Pid, beamtalk_workspace_edit_executor:queued())
    end),
    {Pid, Ref}.

await_edit({Pid, Ref}) ->
    receive
        {'DOWN', Ref, process, Pid, normal} -> ok;
        {'DOWN', Ref, process, Pid, Reason} -> {error, Reason}
    after 5000 -> {error, timeout}
    end.

%%====================================================================
%% Undoing a set of entries (ADR 0169)
%%
%% The set is what an agent did; the other edits are a person's.
%%====================================================================

undoing_a_set_goes_back_to_before_its_first_edit(#{tmp := Tmp, unique := U}) ->
    {Name, _Path, Source} = saved_class(Tmp, "SetTwice" ++ U),
    ok = agent_edit(Name, <<"f">>, <<"f => 2">>),
    ok = agent_edit(Name, <<"f">>, <<"f => 3">>),
    ok = edit(Name, <<"other">>, <<"other => 9">>),
    Result = revert_agent_edits(),
    [
        ?_assertEqual({ok, #{reverted => 2, left => []}}, Result),
        ?_assertEqual(method_in(Source, Name, <<"f">>), live_text(Name, <<"f">>)),
        ?_assert(lists:member(other, live_methods(Name))),
        ?_assertEqual([<<"other">>], pending_selectors())
    ].

undoing_a_set_keeps_an_unsaved_edit_made_before_it(#{tmp := Tmp, unique := U}) ->
    {Name, Path, _Source} = saved_class(Tmp, "SetAfter" ++ U),
    ok = edit(Name, <<"f">>, <<"f => 2">>),
    ok = agent_edit(Name, <<"f">>, <<"f => 3">>),
    Result = revert_agent_edits(),
    Live = live_text(Name, <<"f">>),
    {ok, Flushed} = beamtalk_workspace_flush:flush(),
    {ok, Saved} = file:read_file(Path),
    [
        ?_assertEqual({ok, #{reverted => 1, left => []}}, Result),
        ?_assertEqual(<<"f => 2">>, Live),
        ?_assertMatch(#{flushed := 1, conflicts := []}, Flushed),
        ?_assertEqual(<<"f => 2">>, method_in(Saved, Name, <<"f">>))
    ].

undoing_a_set_keeps_an_unsaved_redefinition_made_before_it(#{tmp := Tmp, unique := U}) ->
    {Name, _Path, _Source} = saved_class(Tmp, "SetAfterDef" ++ U),
    ok = redefine(Name, <<"  f => 5\n">>),
    ok = agent_edit(Name, <<"f">>, <<"f => 6">>),
    ok = agent_edit(Name, <<"g">>, <<"g => 6">>),
    Result = revert_agent_edits(),
    [
        ?_assertEqual({ok, #{reverted => 2, left => []}}, Result),
        ?_assertEqual(<<"f => 5">>, live_text(Name, <<"f">>)),
        ?_assertEqual([f], live_methods(Name)),
        ?_assertMatch(
            ['class-def'],
            [
                beamtalk_workspace_changelog:entry_kind(E)
             || E <- beamtalk_workspace_changelog:active_entries()
            ]
        )
    ].

undoing_a_set_leaves_what_was_edited_after_it(#{tmp := Tmp, unique := U}) ->
    {Name, _Path, _Source} = saved_class(Tmp, "SetBefore" ++ U),
    ok = agent_edit(Name, <<"f">>, <<"f => 2">>),
    ok = agent_edit(Name, <<"g">>, <<"g => 2">>),
    ok = edit(Name, <<"f">>, <<"f => 3">>),
    {ok, #{reverted := Reverted, left := Left}} = revert_agent_edits(),
    [
        ?_assertEqual(1, Reverted),
        ?_assertMatch(
            [#{selector := f, reason := <<"it was edited after that">>, editedBy := human}], Left
        ),
        ?_assertEqual(<<"f => 3">>, live_text(Name, <<"f">>)),
        ?_assertNot(lists:member(g, live_methods(Name)))
    ].

undoing_a_set_restores_removed_methods_and_removes_added_ones(#{tmp := Tmp, unique := U}) ->
    {Name, Path, Source} = saved_class(Tmp, "SetMixed" ++ U),
    ok = as_agent(fun() -> remove(Name, f) end),
    ok = agent_edit(Name, <<"g">>, <<"g => 2">>),
    Between = live_methods(Name),
    Result = revert_agent_edits(),
    {ok, _} = beamtalk_workspace_flush:flush(),
    [
        ?_assertNot(lists:member(f, Between)),
        ?_assertEqual({ok, #{reverted => 2, left => []}}, Result),
        ?_assertEqual([f], live_methods(Name)),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries()),
        ?_assertEqual({ok, Source}, file:read_file(Path))
    ].

undoing_a_set_removes_the_classes_it_created(#{tmp := Tmp, unique := U}) ->
    {Name, _Path} = as_agent(fun() -> new_class(Tmp, "SetNew" ++ U, <<"  f => 1\n">>) end),
    ok = agent_edit(Name, <<"f">>, <<"f => 2">>),
    Result = revert_agent_edits(),
    [
        ?_assertEqual({ok, #{reverted => 2, left => []}}, Result),
        ?_assertNot(beamtalk_runtime_api:class_exists(binary_to_atom(Name, utf8))),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
    ].

undoing_a_set_leaves_a_created_class_that_was_edited_since(#{tmp := Tmp, unique := U}) ->
    {Name, _Path} = as_agent(fun() -> new_class(Tmp, "SetNewUsed" ++ U, <<"  f => 1\n">>) end),
    ok = edit(Name, <<"g">>, <<"g => 2">>),
    {ok, #{reverted := Reverted, left := Left}} = revert_agent_edits(),
    ClassName = binary_to_atom(Name, utf8),
    [
        ?_assertEqual(0, Reverted),
        ?_assertMatch([#{className := ClassName, selector := nil}], Left),
        ?_assertEqual([f, g], lists:sort(live_methods(Name)))
    ].

undoing_a_set_brings_a_removed_class_back(#{tmp := Tmp, unique := U}) ->
    {Name, _Path, Source} = saved_class(Tmp, "SetGone" ++ U),
    ok = as_agent(fun() -> remove_class(Name) end),
    Result = revert_agent_edits(),
    [
        ?_assertEqual({ok, #{reverted => 1, left => []}}, Result),
        ?_assertEqual(Source, tracked_source(Name)),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
    ].

undoing_a_set_brings_back_a_class_it_edited_and_removed(#{tmp := Tmp, unique := U}) ->
    {Name, Path, Source} = saved_class(Tmp, "SetEditGone" ++ U),
    ok = agent_edit(Name, <<"f">>, <<"f => 2">>),
    ok = agent_edit(Name, <<"g">>, <<"g => 2">>),
    ok = as_agent(fun() -> remove_class(Name) end),
    Result = revert_agent_edits(),
    [
        ?_assertEqual({ok, #{reverted => 3, left => []}}, Result),
        ?_assertEqual(Source, tracked_source(Name)),
        ?_assertEqual({ok, Source}, file:read_file(Path)),
        ?_assertEqual([f], live_methods(Name)),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
    ].

undoing_a_set_brings_back_a_class_it_redefined_and_removed(#{tmp := Tmp, unique := U}) ->
    {Name, Path, Source} = saved_class(Tmp, "SetDefGone" ++ U),
    ok = agent_edit(Name, <<"g">>, <<"g => 2">>),
    ok = as_agent(fun() -> redefine(Name, <<"  f => 5\n">>) end),
    ok = as_agent(fun() -> remove_class(Name) end),
    Result = revert_agent_edits(),
    [
        ?_assertEqual({ok, #{reverted => 3, left => []}}, Result),
        ?_assertEqual([f], live_methods(Name)),
        ?_assertEqual(
            list_to_binary(Path), beamtalk_repl_loader_changelog_entries:class_source_file(Name)
        ),
        ?_assertEqual(method_in(Source, Name, <<"f">>), live_text(Name, <<"f">>)),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
    ].

%% The person's edit was not saved when the agent removed the class.
undoing_a_set_brings_a_removed_class_back_with_a_persons_edit(#{tmp := Tmp, unique := U}) ->
    {Name, Path, _Source} = saved_class(Tmp, "SetGoneMine" ++ U),
    ok = agent_edit(Name, <<"g">>, <<"g => 2">>),
    ok = edit(Name, <<"f">>, <<"f => 3">>),
    ok = as_agent(fun() -> remove_class(Name) end),
    Result = revert_agent_edits(),
    Methods = live_methods(Name),
    Live = live_text(Name, <<"f">>),
    Pending = pending_selectors(),
    {ok, Flushed} = beamtalk_workspace_flush:flush(),
    {ok, Saved} = file:read_file(Path),
    [
        ?_assertEqual({ok, #{reverted => 2, left => []}}, Result),
        ?_assertEqual([f], Methods),
        ?_assertEqual(<<"f => 3">>, Live),
        ?_assertEqual([<<"f">>], Pending),
        ?_assertMatch(#{flushed := 1, conflicts := []}, Flushed),
        ?_assertEqual(<<"f => 3">>, method_in(Saved, Name, <<"f">>))
    ].

undoing_a_set_leaves_a_removed_class_whose_file_was_edited(#{tmp := Tmp, unique := U}) ->
    {Name, Path, Source} = saved_class(Tmp, "SetGoneDrift" ++ U),
    ok = agent_edit(Name, <<"f">>, <<"f => 2">>),
    ok = as_agent(fun() -> remove_class(Name) end),
    ok = file:write_file(Path, <<Source/binary, "  h => 8\n">>),
    Result = revert_agent_edits(),
    [
        ?_assertMatch({ok, #{reverted := 0, left := [_, _]}}, Result),
        ?_assertNot(beamtalk_runtime_api:class_exists(binary_to_atom(Name, utf8))),
        ?_assertEqual(2, length(beamtalk_workspace_changelog:active_entries()))
    ].

%% The first edit of the class is older than the superclass, its new definition is not.
undoing_a_set_removes_a_superclass_it_extracted(#{tmp := Tmp, unique := U}) ->
    {Name, _Path, Source} = saved_class(Tmp, "SetSub" ++ U),
    ok = agent_edit(Name, <<"f">>, <<"f => 2">>),
    {Base, _BasePath} = as_agent(fun() -> new_class(Tmp, "SetBase" ++ U, <<"  b => 1\n">>) end),
    ok = as_agent(fun() -> redefine(Name, Base, <<"  f => 2\n">>) end),
    Result = revert_agent_edits(),
    [
        ?_assertEqual({ok, #{reverted => 3, left => []}}, Result),
        ?_assertNot(beamtalk_runtime_api:class_exists(binary_to_atom(Base, utf8))),
        ?_assertEqual(method_in(Source, Name, <<"f">>), live_text(Name, <<"f">>)),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
    ].

undoing_a_set_undoes_a_rename_and_the_edits_around_it(#{tmp := Tmp, unique := U}) ->
    with_edit_servers(fun() ->
        {Old, _Path, Source} = saved_class(Tmp, "SetOldName" ++ U),
        New = list_to_binary("SetNewName" ++ U),
        ok = agent_edit(Old, <<"g">>, <<"g => 2">>),
        ok = as_agent(fun() ->
            _ = beamtalk_class_refactor:classRenameTo(
                instance_self(Old), binary_to_atom(New, utf8)
            ),
            ok
        end),
        ok = agent_edit(New, <<"h">>, <<"h => 3">>),
        Result = revert_agent_edits(),
        [
            ?_assertEqual({ok, #{reverted => 3, left => []}}, Result),
            ?_assertEqual([f], live_methods(Old)),
            ?_assertEqual(
                method_in(Source, Old, <<"f">>), live_text(Old, <<"f">>)
            ),
            ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
        ]
    end).

undoing_a_set_undoes_a_selector_rename_and_edits_it_did_not_touch(#{tmp := Tmp, unique := U}) ->
    with_edit_servers(fun() ->
        {Name, _Path, Source} = class_with_renamed_greet(Tmp, "SetSelRename" ++ U),
        ok = agent_edit(Name, <<"other">>, <<"other => 5">>),
        ok = agent_edit(Name, <<"added">>, <<"added => 6">>),
        Result = revert_agent_edits(),
        [
            ?_assertEqual({ok, #{reverted => 3, left => []}}, Result),
            ?_assertEqual([greet, other], lists:sort(live_methods(Name))),
            ?_assertEqual(method_in(Source, Name, <<"other">>), live_text(Name, <<"other">>)),
            ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
        ]
    end).

undoing_a_set_undoes_a_rename_between_two_edits_of_a_method(#{tmp := Tmp, unique := U}) ->
    with_edit_servers(fun() ->
        NameStr = "SetSelBetween" ++ U,
        Name = list_to_binary(NameStr),
        {_, _Path, Source} = class_with_renamed_greet(Tmp, NameStr, fun() ->
            ok = agent_edit(Name, <<"other">>, <<"other => 4">>)
        end),
        ok = agent_edit(Name, <<"other">>, <<"other => 5">>),
        Result = revert_agent_edits(),
        [
            ?_assertEqual({ok, #{reverted => 3, left => []}}, Result),
            ?_assertEqual([greet, other], lists:sort(live_methods(Name))),
            ?_assertEqual(method_in(Source, Name, <<"other">>), live_text(Name, <<"other">>)),
            ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
        ]
    end).

undoing_a_set_leaves_an_edit_whose_earlier_text_a_rename_changed(#{tmp := Tmp, unique := U}) ->
    with_edit_servers(fun() ->
        {Name, _Path, _Source} = class_with_renamed_greet(Tmp, "SetSelTouched" ++ U),
        ok = agent_edit(Name, <<"welcome">>, <<"welcome => 5">>),
        ClassName = binary_to_atom(Name, utf8),
        [
            ?_assertMatch(
                {ok, #{
                    reverted := 0,
                    left := [
                        #{selector := welcome, reason := <<"the class was edited after it">>},
                        #{
                            className := ClassName,
                            selector := welcome,
                            reason := <<"what it was before that is not known">>
                        }
                    ]
                }},
                revert_agent_edits()
            )
        ]
    end).

undoing_a_set_leaves_edits_from_before_someone_elses_rename(#{tmp := Tmp, unique := U}) ->
    with_edit_servers(fun() ->
        {Name, _Path, _Source} = saved_class(Tmp, "SetBeforeRename" ++ U),
        ok = agent_edit(Name, <<"f">>, <<"f => 3">>),
        ok = agent_edit(Name, <<"added">>, <<"added => 4">>),
        [
            beamtalk_selector_refactor:classRenameSelector(instance_self(Name), Old, New)
         || {Old, New} <- [{f, newF}, {added, newAdded}]
        ],
        Live = tracked_source(Name),
        Kinds = pending_kinds(Name),
        Result = revert_agent_edits(),
        [
            ?_assertMatch({ok, #{reverted := 0, left := [_, _]}}, Result),
            ?_assertEqual(Live, tracked_source(Name)),
            ?_assertEqual(Kinds, pending_kinds(Name))
        ]
    end).

undoing_a_set_leaves_another_class_that_has_the_name_now(#{tmp := Tmp, unique := U}) ->
    Rename = fun(Name) ->
        beamtalk_class_refactor:classRenameTo(
            instance_self(Name), binary_to_atom(<<Name/binary, "New">>, utf8)
        )
    end,
    with_edit_servers(fun() ->
        [
            begin
                {Name, _Path, _Source} = saved_class(Tmp, Tag ++ U),
                ok = agent_edit(Name, <<"f">>, <<"f => 3">>),
                ok = agent_edit(Name, <<"added">>, <<"added => 4">>),
                _ = Change(Name),
                ok = load_another_class(Tmp, Name, <<"  f => 7\n">>),
                Live = tracked_source(Name),
                Kinds = pending_kinds(Name),
                Result = revert_agent_edits(),
                After = {tracked_source(Name), pending_kinds(Name)},
                Tests = [
                    ?_assertMatch({Tag, {ok, #{reverted := 0, left := [_, _]}}}, {Tag, Result}),
                    ?_assertEqual({Tag, {Live, Kinds}}, {Tag, After})
                ],
                _ = beamtalk_workspace_changelog:clear(),
                Tests
            end
         || {Tag, Change} <- [
                {"SetNameRenamed", Rename},
                {"SetNameRemoved", fun remove_class/1},
                {"SetNameLoaded", fun(_Name) -> ok end}
            ]
        ]
    end).

class_with_renamed_greet(Tmp, NameStr) ->
    class_with_renamed_greet(Tmp, NameStr, fun() -> ok end).

class_with_renamed_greet(Tmp, NameStr, BeforeRename) ->
    Name = list_to_binary(NameStr),
    {ok, _} = define_project_class(Tmp, Name, <<"\n  greet => 1\n\n  other => 2\n">>),
    Path = binary_to_list(project_class_path(Tmp, Name)),
    {ok, Source} = file:read_file(Path),
    ok = BeforeRename(),
    ok = as_agent(fun() ->
        _ = beamtalk_selector_refactor:classRenameSelector(
            instance_self(Name), greet, welcome
        ),
        ok
    end),
    {Name, Path, Source}.

%% BT-6940: the recorded text of such a method starts with `Thing >>'.
undoing_a_set_restores_a_method_written_outside_its_class(#{tmp := Tmp, unique := U}) ->
    Name = list_to_binary("SetOutside" ++ U),
    {ok, _Pid} = define_project_class(Tmp, Name, <<"  g => 1\n\n", Name/binary, " >> f => 1\n">>),
    Path = project_class_path(Tmp, Name),
    {ok, Source} = file:read_file(Path),
    ok = agent_edit(Name, <<"f">>, <<"f => 2">>),
    ok = agent_edit(Name, <<"f">>, <<"f => 3">>),
    Result = revert_agent_edits(),
    {ok, _} = beamtalk_workspace_flush:flush(),
    [
        ?_assertEqual({ok, #{reverted => 2, left => []}}, Result),
        ?_assertMatch({match, _}, re:run(tracked_source(Name), <<"f => 1">>)),
        ?_assertEqual({ok, Source}, file:read_file(Path))
    ].

%% ADR 0105: the next edit is compared with what an undo put back.
undoing_a_set_records_the_restored_signatures(#{tmp := Tmp, unique := U}) ->
    _ = beamtalk_test_boot:ensure_server(beamtalk_workspace_signature_store),
    Name = list_to_binary("SetSignature" ++ U),
    {ok, _Pid} = define_project_class(Tmp, Name, <<"  f -> Integer => 1\n">>),
    Returns = fun(Selector) ->
        case beamtalk_workspace_signature_store:previous(Name, Selector, instance) of
            #{return_type := Type} -> Type;
            Other -> Other
        end
    end,
    ok = agent_edit(Name, <<"f">>, <<"f -> String => \"a\"">>),
    ok = agent_edit(Name, <<"g">>, <<"g -> String => \"a\"">>),
    Edited = {Returns(<<"f">>), Returns(<<"g">>)},
    Result = revert_agent_edits(),
    Restored = {Returns(<<"f">>), Returns(<<"g">>)},
    beamtalk_test_proc:stop_registered(beamtalk_workspace_signature_store),
    [
        ?_assertEqual({<<"String">>, <<"String">>}, Edited),
        ?_assertEqual({ok, #{reverted => 2, left => []}}, Result),
        ?_assertEqual({<<"Integer">>, removed}, Restored)
    ].

%% A flush does not go through the single writer, so it can save a class after the
%% set was found to be unsaved.
undoing_a_set_leaves_what_was_saved_meanwhile(#{tmp := Tmp, unique := U}) ->
    {Name, _Path, _Source} = saved_class(Tmp, "SetMeanwhile" ++ U),
    ok = agent_edit(Name, <<"f">>, <<"f => 2">>),
    Unit = beamtalk_workspace_changelog:active_entries(),
    {ok, _} = beamtalk_workspace_flush:flush(),
    Outcome = beamtalk_workspace_revert_set:undo_unit(Unit),
    [
        ?_assertMatch({[], [{_, <<"it was saved meanwhile">>}]}, Outcome),
        ?_assertMatch({match, _}, re:run(live_text(Name, <<"f">>), <<"=> 2">>))
    ].

%% The reason is the only report of a class that could not be put back.
undoing_a_set_says_what_went_wrong_test() ->
    Error = beamtalk_workspace_revert:ensure_revert_error(
        {compile_error, <<"unexpected end">>}, <<"Thing">>, undefined
    ),
    ?assertEqual(
        <<"revert: could not undo change for Thing: unexpected end">>,
        beamtalk_workspace_revert_set:message(Error)
    ).

undoing_a_set_undoes_a_redefinition_and_the_edits_around_it(#{tmp := Tmp, unique := U}) ->
    {Name, _Path, Source} = saved_class(Tmp, "SetRedef" ++ U),
    ok = agent_edit(Name, <<"g">>, <<"g => 2">>),
    ok = as_agent(fun() -> redefine(Name, <<"  field: a = 1\n\n  f => 5\n">>) end),
    ok = agent_edit(Name, <<"f">>, <<"f => self.a">>),
    Result = revert_agent_edits(),
    [
        ?_assertEqual({ok, #{reverted => 3, left => []}}, Result),
        ?_assertEqual([f], live_methods(Name)),
        ?_assertEqual(nomatch, binary:match(tracked_source(Name), <<"field: a">>)),
        ?_assertEqual(method_in(Source, Name, <<"f">>), live_text(Name, <<"f">>)),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
    ].

%% Undoing would leave the running class behind its file.
undoing_a_set_leaves_a_class_loaded_from_its_file_since(#{tmp := Tmp, unique := U}) ->
    {Name, Path, _Source} = saved_class(Tmp, "SetLoaded" ++ U),
    ok = as_agent(fun() -> redefine(Name, <<"  g => 2\n">>) end),
    ok = file:write_file(Path, <<"Value subclass: ", Name/binary, "\n  f => 5\n">>),
    {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
    {ok, #{reverted := Reverted, left := [#{reason := Reason}]}} = revert_agent_edits(),
    [
        ?_assertEqual(0, Reverted),
        ?_assertNotEqual(nomatch, binary:match(Reason, <<"Load that file">>)),
        ?_assertEqual(<<"f => 5">>, live_text(Name, <<"f">>))
    ].

undoing_a_set_goes_back_to_the_file_loaded_before_its_last_redefinition(Ctx) ->
    #{tmp := Tmp, unique := U} = Ctx,
    {Name, Path, _Source} = saved_class(Tmp, "SetLoadedBetween" ++ U),
    ok = as_agent(fun() -> redefine(Name, <<"  g => 2\n">>) end),
    ok = file:write_file(Path, <<"Value subclass: ", Name/binary, "\n  f => 5\n">>),
    {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
    Loaded = tracked_source(Name),
    ok = as_agent(fun() -> redefine(Name, <<"  g => 3\n">>) end),
    Result = revert_agent_edits(),
    [
        ?_assertEqual({ok, #{reverted => 2, left => []}}, Result),
        ?_assertEqual(Loaded, tracked_source(Name)),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
    ].

%% An edit from before the redefinition is taken back too, so what is live after the
%% first try is not the source that the redefinition replaced.
undoing_a_set_can_be_retried_after_a_failed_retire(Ctx) ->
    #{tmp := Tmp, unique := U, workspace_id := WorkspaceId} = Ctx,
    {Name, _Path, _Source} = saved_class(Tmp, "SetRetry" ++ U),
    ok = agent_edit(Name, <<"g">>, <<"g => 2">>),
    ok = as_agent(fun() -> redefine(Name, <<"  f => 5\n">>) end),
    {ok, #{reverted := Reverted, left := Left}} =
        with_unwritable_log(WorkspaceId, fun revert_agent_edits/0),
    Retried = revert_agent_edits(),
    [
        ?_assertEqual({0, 2}, {Reverted, length(Left)}),
        ?_assertEqual({ok, #{reverted => 2, left => []}}, Retried),
        ?_assertEqual([f], live_methods(Name)),
        ?_assertEqual(<<"f => 1">>, live_text(Name, <<"f">>)),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
    ].

%% The agent's definition was made over a method that the person has undone since.
undoing_a_set_does_not_bring_back_what_was_undone_since(#{tmp := Tmp, unique := U}) ->
    {Name, _Path, _Source} = saved_class(Tmp, "SetUndone" ++ U),
    ok = edit(Name, <<"g">>, <<"g => 2">>),
    ok = as_agent(fun() -> redefine(Name, <<"  field: a = 1\n  g => 2\n">>) end),
    ok = undone_since(Name, g),
    Result = revert_agent_edits(),
    [
        ?_assertMatch({ok, #{reverted := 0, left := [_]}}, Result),
        ?_assertNot(lists:member(g, live_methods(Name))),
        ?_assertNot(lists:member(f, live_methods(Name))),
        ?_assertEqual([undefined], pending_selectors())
    ].

undoing_a_set_with_a_saved_entry_undoes_nothing(#{tmp := Tmp, unique := U}) ->
    {Name, _Path, _Source} = saved_class(Tmp, "SetSaved" ++ U),
    ok = agent_edit(Name, <<"f">>, <<"f => 2">>),
    ok = agent_edit(Name, <<"g">>, <<"g => 2">>),
    {ok, _} = beamtalk_workspace_flush:flush_method(Name, <<"f">>, false),
    {error, #beamtalk_error{message = {beamtalk_string, Text}}} = revert_agent_edits(),
    [
        ?_assertNotEqual(nomatch, binary:match(Text, <<"saved already: ", Name/binary, ">>f.">>)),
        ?_assertEqual(<<"g => 2">>, live_text(Name, <<"g">>)),
        ?_assertEqual([<<"g">>], pending_selectors())
    ].

undoing_a_set_twice_has_nothing_left_to_undo(#{tmp := Tmp, unique := U}) ->
    {Name, _Path, _Source} = saved_class(Tmp, "SetAgain" ++ U),
    ok = agent_edit(Name, <<"f">>, <<"f => 2">>),
    {ok, _} = revert_agent_edits(),
    [?_assertMatch({error, #beamtalk_error{kind = revert_not_possible}}, revert_agent_edits())].

%% What `Workspace changes revertAll:` calls.
undoing_a_set_takes_a_list_of_change_entries(#{tmp := Tmp, unique := U}) ->
    {Name, _Path, _Source} = saved_class(Tmp, "SetValues" ++ U),
    ok = agent_edit(Name, <<"f">>, <<"f => 2">>),
    Entries = beamtalk_workspace_changelog_views:change_entries(),
    RevertAll = fun beamtalk_workspace_interface_primitives:changeLogRevertAll/1,
    ?assertBtError(type_error, RevertAll([42])),
    ?assertBtError(type_error, RevertAll(42)),
    Summary = RevertAll(Entries),
    [
        ?_assertEqual(#{reverted => 1, left => []}, Summary),
        ?_assertNotEqual(<<"f => 2">>, live_text(Name, <<"f">>))
    ].

agent_edit(ClassName, Selector, Source) ->
    {ok, _} = beamtalk_repl_eval:compile_method(
        ClassName, Selector, Source, durable, <<"agent-1">>, agent, instance
    ),
    ok.

%% Run `Fun` as a request submitted by an agent does.
%% White-box: plants the author stamp that such a request records its edits under.
as_agent(Fun) ->
    erlang:put('$beamtalk_author_kind', agent),
    erlang:put('$beamtalk_author', <<"agent-1">>),
    try
        Fun()
    after
        erlang:erase('$beamtalk_author_kind'),
        erlang:erase('$beamtalk_author')
    end.

revert_agent_edits() ->
    beamtalk_workspace_revert_set:revert_entries([
        beamtalk_workspace_changelog:entry_seq(E)
     || E <- beamtalk_workspace_changelog:entries(),
        beamtalk_workspace_changelog:entry_author_kind(E) =:= agent
    ]).

pending_selectors() ->
    [
        beamtalk_workspace_changelog:entry_selector(E)
     || E <- beamtalk_workspace_changelog:active_entries()
    ].

live_text(Name, Selector) ->
    method_in(tracked_source(Name), Name, Selector).

method_in(Source, Name, Selector) ->
    beamtalk_workspace_revert:method_text(Source, Name, Selector, instance).

%% Run `Fun` while a directory is in the place of the log, so that it cannot be rewritten.
with_unwritable_log(WorkspaceId, Fun) ->
    Log = filename:join(beamtalk_workspace_changelog_log:changes_dir(WorkspaceId), "changes.jsonl"),
    {ok, Logged} = file:read_file(Log),
    ok = file:delete(Log),
    ok = filelib:ensure_dir(filename:join(Log, "in_the_way")),
    ok = file:write_file(filename:join(Log, "in_the_way"), <<>>),
    try
        Fun()
    after
        ok = file:del_dir_r(Log),
        ok = file:write_file(Log, Logged)
    end.

saved_class(Tmp, NameStr) ->
    Name = list_to_binary(NameStr),
    {ok, _} = define_project_class(Tmp, Name, <<"  f => 1\n">>),
    Path = binary_to_list(project_class_path(Tmp, Name)),
    {ok, Source} = file:read_file(Path),
    {Name, Path, Source}.

%% Load a new definition of a class, as evaluating it does: the class has no file then.
redefine(Name, Body) ->
    [Superclass | _] = binary:split(tracked_source(Name), <<" ">>),
    redefine(Name, Superclass, Body).

redefine(Name, Superclass, Body) ->
    Source = binary_to_list(<<Superclass/binary, " subclass: ", Name/binary, "\n", Body/binary>>),
    {ok, Binary, Classes, Module} = beamtalk_repl_compiler:compile_file(
        Source, "", false, undefined
    ),
    {ok, _, no_trailing, _} = beamtalk_repl_loader:load_class_module(
        #{binary => Binary, module_name => Module, classes => Classes},
        Source,
        beamtalk_repl_state:new()
    ),
    ok.

revert_row(Name, Kind) ->
    beamtalk_workspace_interface_primitives:changeLogRevert(#{
        '$beamtalk_class' => 'ChangeEntry',
        className => binary_to_atom(Name, utf8),
        selector => nil,
        kind => Kind
    }).

tracked_source(Name) ->
    unicode:characters_to_binary(beamtalk_workspace_meta:get_class_source(Name)).

live_methods(Name) ->
    ClassName = binary_to_atom(Name, utf8),
    beamtalk_runtime_api:local_instance_methods(ClassName).

new_class(Tmp, NameStr, Methods) ->
    Name = list_to_binary(NameStr),
    Path = filename:join(Tmp, NameStr ++ ".bt"),
    Source = <<"Object subclass: ", Name/binary, "\n", Methods/binary>>,
    {ok, _} = beamtalk_repl_loader_newclass:new_class(Source, list_to_binary(Path)),
    {Name, Path}.

edit(ClassName, Selector, Source) ->
    {ok, _} = beamtalk_repl_eval:compile_method(
        ClassName, Selector, Source, durable, <<"sess">>, human, instance
    ),
    ok.

remove_class(Name) ->
    _ = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(binary_to_atom(Name, utf8)),
    ok.

remove(ClassName, Selector) ->
    _ = beamtalk_class_refactor:classRemoveSelector(instance_self(ClassName), Selector),
    ok.

%%====================================================================
%% remove_method/3,4 stdlib policy (ADR 0112 Phase 1)
%%====================================================================

%% remove_method/3 (the arity the revert-of-an-add path above uses) must keep
%% refusing stdlib classes exactly as before this issue — a real, already-
%% loaded stdlib class (ErlangModule) is used directly since this path never
%% reaches the recompile step, so nothing about the live class is mutated.
remove_method_default_still_refuses_stdlib(_) ->
    ?assert(beamtalk_runtime_api:class_exists('ErlangModule')),
    Result3 = beamtalk_repl_eval:remove_method(
        <<"ErlangModule">>, <<"doesNotUnderstand:args:">>, instance
    ),
    Result4Refuse = beamtalk_repl_eval:remove_method(
        <<"ErlangModule">>, <<"doesNotUnderstand:args:">>, instance, refuse_stdlib
    ),
    [
        ?_assertMatch({error, #beamtalk_error{kind = runtime_error}}, Result3),
        ?_assertMatch({error, #beamtalk_error{kind = runtime_error}}, Result4Refuse)
    ].

%% remove_method/4 with `allow_stdlib` must reach a stdlib class instead of
%% refusing it up front. Defines a throwaway class under a `stdlib/src/`
%% subdirectory of the isolated temp tree (real file, `reload_class_file`-
%% loaded — see `define_stdlib_class/3`) so `is_stdlib_path/1`'s path check
%% genuinely classifies it stdlib-mode, giving it a real `bt@stdlib@...`
%% module name — the exact condition `stdlib_class_module/1` checks for. This
%% never touches a real production stdlib class.
remove_method_allow_stdlib_removes_from_a_stdlib_class(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3184StdlibProbe" ++ U),
    {ok, Class} = define_stdlib_class(
        Tmp, ClassName, ["  class keep => 1\n", "  class probe => 2\n"]
    ),
    AfterAdd = beamtalk_runtime_api:local_class_methods(Class),
    Result = beamtalk_repl_eval:remove_method(ClassName, <<"probe">>, class, allow_stdlib),
    AfterRemove = beamtalk_runtime_api:local_class_methods(Class),
    %% `case_teardown/1` cannot: a stdlib class refuses `removeFromSystem`.
    ok = beamtalk_test_class:stop(Class),
    [
        ?_assert(lists:member(probe, AfterAdd)),
        ?_assertMatch({ok, _}, Result),
        ?_assertNot(lists:member(probe, AfterRemove)),
        %% The pre-existing method is untouched.
        ?_assert(lists:member(keep, AfterRemove))
    ].

%% An unrecognised `StdlibPolicy` atom must fail loudly (no matching case
%% clause) rather than silently falling through to the permissive
%% `allow_stdlib` path — guards against a future caller's typo reaching a real
%% stdlib class unintentionally.
remove_method_unknown_policy_fails_closed(_) ->
    ?assert(beamtalk_runtime_api:class_exists('ErlangModule')),
    [
        ?_assertError(
            {case_clause, _},
            beamtalk_repl_eval:remove_method(
                <<"ErlangModule">>, <<"doesNotUnderstand:args:">>, instance, bogus_policy
            )
        )
    ].

%%====================================================================
%% classRemoveSelector/2, classRemoveSelectorIfAbsent/3
%% (ADR 0112 Phase 2)
%%====================================================================

%% Instance-side: a project class's own local method disappears from its
%% local method table after removal. Functional re-exposure (an actual
%% dispatch to the inherited implementation) is covered by
%% remove_selector.btscript, which can spawn and message a real instance;
%% structurally this is the same "local table" assertion
%% revert_added_instance_method_removes_it/1 above already makes.
remove_selector_instance_side_removes_local_method(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3186Inst" ++ U),
    {ok, Class} = define_project_class(
        Tmp, ClassName, ["  base => 1\n", "  greet => 2\n"]
    ),
    Self = instance_self(ClassName),
    BeforeRemove = beamtalk_runtime_api:local_instance_methods(Class),
    Result = beamtalk_class_refactor:classRemoveSelector(Self, greet),
    AfterRemove = beamtalk_runtime_api:local_instance_methods(Class),
    [
        ?_assert(lists:member(greet, BeforeRemove)),
        ?_assertEqual(Self, Result),
        ?_assertNot(lists:member(greet, AfterRemove)),
        ?_assert(lists:member(base, AfterRemove))
    ].

%% Class-side: `Counter class removeSelector: #foo` (Self tagged 'Metaclass')
%% touches class_methods, not instance_methods.
remove_selector_class_side_removes_local_method(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3186Cls" ++ U),
    {ok, Class} = define_project_class(
        Tmp, ClassName, ["  class keep => 1\n", "  class build => 2\n"]
    ),
    Self = metaclass_self(Class),
    BeforeRemove = beamtalk_runtime_api:local_class_methods(Class),
    Result = beamtalk_class_refactor:classRemoveSelector(Self, build),
    AfterRemove = beamtalk_runtime_api:local_class_methods(Class),
    [
        ?_assert(lists:member(build, BeforeRemove)),
        ?_assertEqual(Self, Result),
        ?_assertNot(lists:member(build, AfterRemove)),
        ?_assert(lists:member(keep, AfterRemove))
    ].

%% Bare `removeSelector:` on a selector that is neither a local method nor an
%% extension raises `selector_not_found` — not `does_not_understand` (ADR
%% 0112 § Error behaviour on absent selector).
remove_selector_absent_raises_selector_not_found(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3186Absent" ++ U),
    {ok, _} = define_project_class(Tmp, ClassName, ["  base => 1\n"]),
    Self = instance_self(ClassName),
    [
        ?_test(
            ?assertBtError(
                selector_not_found, beamtalk_class_refactor:classRemoveSelector(Self, bogus)
            )
        )
    ].

%% `removeSelector:ifAbsent:` runs the block and returns its value instead of
%% raising when the selector is absent.
remove_selector_if_absent_returns_block_value_on_absence(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3186IfAbsMiss" ++ U),
    {ok, _} = define_project_class(Tmp, ClassName, ["  base => 1\n"]),
    Self = instance_self(ClassName),
    Result = beamtalk_class_refactor:classRemoveSelectorIfAbsent(
        Self, bogus, fun() -> not_found_marker end
    ),
    [?_assertEqual(not_found_marker, Result)].

%% `removeSelector:ifAbsent:` returns the receiver (not the block's value) on
%% success — the block never runs.
remove_selector_if_absent_returns_receiver_on_success(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3186IfAbsHit" ++ U),
    {ok, Class} = define_project_class(Tmp, ClassName, ["  gone => 1\n"]),
    Self = instance_self(ClassName),
    Result = beamtalk_class_refactor:classRemoveSelectorIfAbsent(
        Self, gone, fun() -> error(block_must_not_run) end
    ),
    AfterRemove = beamtalk_runtime_api:local_instance_methods(Class),
    [
        ?_assertEqual(Self, Result),
        ?_assertNot(lists:member(gone, AfterRemove))
    ].

%% ADR 0112 "Flushability, not refusal": removeSelector: installs
%% unconditionally, including on stdlib classes — unlike removeFromSystem,
%% there is no receiver-side stdlib refusal. Mirrors
%% remove_method_allow_stdlib_removes_from_a_stdlib_class/1 above, one layer
%% up (through the classRemoveSelector primitive rather than remove_method/4
%% directly), against the same throwaway `stdlib/src/`-pathed class.
remove_selector_allow_stdlib_removes_from_a_stdlib_class(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3186Stdlib" ++ U),
    {ok, Class} = define_stdlib_class(
        Tmp, ClassName, ["  class keep => 1\n", "  class probe => 2\n"]
    ),
    Self = metaclass_self(Class),
    BeforeRemove = beamtalk_runtime_api:local_class_methods(Class),
    Result = beamtalk_class_refactor:classRemoveSelector(Self, probe),
    AfterRemove = beamtalk_runtime_api:local_class_methods(Class),
    %% `case_teardown/1` cannot: a stdlib class refuses `removeFromSystem`.
    ok = beamtalk_test_class:stop(Class),
    [
        ?_assert(lists:member(probe, BeforeRemove)),
        ?_assertEqual(Self, Result),
        ?_assertNot(lists:member(probe, AfterRemove)),
        ?_assert(lists:member(keep, AfterRemove))
    ].

%%====================================================================
%% ADR 0112 Phase 3 — "remove-method" ChangeLog entries; the
%% (class, selector, side) flush-shadow-key and revert-side-resolution
%% required fix to ADR 0082's shipped flush/revert logic.
%%====================================================================

%% A successful instance-side removeSelector: appends a "remove-method" entry
%% with side = instance, flushable = true (an ordinary in-project class), and
%% sourceFile pointing at the class's own .bt file.
remove_selector_instance_side_logs_remove_method_changelog_entry(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3187LogInst" ++ U),
    {ok, _} = define_project_class(
        Tmp, ClassName, ["  base => 1\n", "  greet => 2\n"]
    ),
    Self = instance_self(ClassName),
    _ = beamtalk_class_refactor:classRemoveSelector(Self, greet),
    Entry = only_remove_method_entry(ClassName, <<"greet">>),
    [
        ?_assertEqual('remove-method', beamtalk_workspace_changelog:entry_kind(Entry)),
        ?_assertEqual(instance, beamtalk_workspace_changelog:entry_side(Entry)),
        ?_assert(beamtalk_workspace_changelog:entry_flushable(Entry)),
        ?_assertEqual(
            project_class_path(Tmp, ClassName),
            beamtalk_workspace_changelog:entry_source_file(Entry)
        )
    ].

%% Same as above for the class side: `Counter class removeSelector: #foo`
%% logs side = class.
remove_selector_class_side_logs_remove_method_changelog_entry(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3187LogCls" ++ U),
    {ok, Class} = define_project_class(
        Tmp, ClassName, ["  class keep => 1\n", "  class build => 2\n"]
    ),
    Self = metaclass_self(Class),
    _ = beamtalk_class_refactor:classRemoveSelector(Self, build),
    Entry = only_remove_method_entry(ClassName, <<"build">>),
    [
        ?_assertEqual('remove-method', beamtalk_workspace_changelog:entry_kind(Entry)),
        ?_assertEqual(class, beamtalk_workspace_changelog:entry_side(Entry)),
        ?_assert(beamtalk_workspace_changelog:entry_flushable(Entry)),
        ?_assertEqual(
            project_class_path(Tmp, ClassName),
            beamtalk_workspace_changelog:entry_source_file(Entry)
        )
    ].

with_edit_servers(Body) ->
    beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_install_job_sup),
    {ok, Sup} = beamtalk_workspace_install_job_sup:start_link(),
    {ok, Executor} = beamtalk_workspace_edit_executor:start_link(),
    try
        Body()
    after
        beamtalk_test_proc:shutdown(Executor),
        beamtalk_test_proc:shutdown(Sup)
    end.

%%====================================================================
%% ADR 0113 Phase 1 — "remove-class" ChangeLog entries for
%% `removeFromSystem`.
%%====================================================================

%% A successful `removeFromSystem` on an ordinary in-project class appends a
%% "remove-class" entry: no selector/side (class-level, not method-level),
%% flushable = true, sourceFile pointing at the class's own .bt file, and
%% prev_source_ref recovering the exact source that was on disk before the
%% removal (captured before class_removed/2's teardown purged it).
remove_from_system_logs_remove_class_changelog_entry(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3206RmClass" ++ U),
    {ok, _} = define_project_class(Tmp, ClassName, ["  base => 1\n"]),
    {ok, ExpectedSource} = file:read_file(project_class_path(Tmp, ClassName)),
    ClassAtom = binary_to_atom(ClassName, utf8),
    _ = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(ClassAtom),
    Entry = only_remove_class_entry(ClassName),
    PrevBody = beamtalk_workspace_changelog:read_prev_source_body(Entry),
    [
        ?_assertEqual('remove-class', beamtalk_workspace_changelog:entry_kind(Entry)),
        ?_assertEqual(undefined, beamtalk_workspace_changelog:entry_selector(Entry)),
        ?_assertEqual(undefined, beamtalk_workspace_changelog:entry_side(Entry)),
        ?_assertEqual(durable, beamtalk_workspace_changelog:entry_intent(Entry)),
        ?_assert(beamtalk_workspace_changelog:entry_flushable(Entry)),
        ?_assertEqual(
            project_class_path(Tmp, ClassName),
            beamtalk_workspace_changelog:entry_source_file(Entry)
        ),
        ?_assertEqual({ok, ExpectedSource}, PrevBody),
        %% The class is really gone — not just logged.
        ?_assertNot(beamtalk_class_registry:class_exists(ClassAtom))
    ].

%% A dynamically-created class (no backing `.bt` file — same shape
%% `beamtalk_behaviour_intrinsics_tests:bt1982_class_remove_success_when_registry_absent_test_/0`
%% uses: a freshly-compiled, freshly-loaded module registered directly via
%% `beamtalk_object_class:start/2` rather than compiled from a `.bt` file, so
%% `code:delete/1` succeeds during teardown but no `beamtalk_source` module
%% attribute — and therefore no sourceFile — ever exists) logs `flushable:
%% false, not_flushable_reason: "dynamic"` — never "stdlib" (removeFromSystem's
%% stdlib refusal, unchanged by this issue, means that case never reaches the
%% append point) and never a byte-span `sourceFile` that does not exist.
remove_from_system_dynamic_class_logs_not_flushable_dynamic(_Ctx) ->
    {ClassName, ClassNameBin} = define_dynamic_class("Bt3206RmDynamic"),
    _ = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(ClassName),
    Entry = only_remove_class_entry(ClassNameBin),
    [
        ?_assertEqual('remove-class', beamtalk_workspace_changelog:entry_kind(Entry)),
        ?_assertNot(beamtalk_workspace_changelog:entry_flushable(Entry)),
        ?_assertEqual(
            <<"dynamic">>, beamtalk_workspace_changelog:entry_not_flushable_reason(Entry)
        ),
        ?_assertEqual(undefined, beamtalk_workspace_changelog:entry_source_file(Entry))
    ].

%% The required fix itself: an instance-side durable patch of `Counter >>
%% #foo` and a class-side `Counter class removeSelector: #foo` share
%% `(class, selector)` but target different method tables — the
%% `(class, selector, side)` shadow key must keep both as survivors (neither
%% shadows the other), unlike the pre-ADR-0112 `(class, selector)`-only key
%% which would have collapsed them to one.
remove_selector_and_instance_patch_do_not_shadow_across_sides(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3187Shadow" ++ U),
    {ok, Class} = define_project_class(
        Tmp, ClassName, ["  foo => 1\n", "  class foo => 2\n"]
    ),
    {ok, _} = beamtalk_repl_eval:compile_method(
        ClassName, <<"foo">>, <<"^ 99">>, durable, <<"sess">>, human, instance
    ),
    Self = metaclass_self(Class),
    _ = beamtalk_class_refactor:classRemoveSelector(Self, foo),
    Targeted = [
        E
     || E <- beamtalk_workspace_changelog:entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= ClassName,
        beamtalk_workspace_changelog:entry_selector(E) =:= <<"foo">>
    ],
    {Applied, Shadowed} = beamtalk_workspace_flush:shadow_duplicates(Targeted),
    [
        ?_assertEqual(2, length(Targeted)),
        ?_assertEqual(2, length(Applied)),
        ?_assertEqual([], Shadowed)
    ].

%% Reverting a "remove-method" ChangeEntry re-installs the removed body on the
%% SAME side it was removed from — exercising `revert_side/1`'s
%% `entry_side/1`-based resolution (which no longer only understands
%% `instance`/`class` kinds) against a real `'remove-method'` entry, not just
%% the legacy instance/class-kind patches the pre-existing revert tests above
%% already cover.
revert_remove_method_entry_restores_removed_instance_method(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3187RevertInst" ++ U),
    {ok, Class} = define_project_class(
        Tmp, ClassName, ["  base => 1\n", "  greet => 2\n"]
    ),
    Self = instance_self(ClassName),
    _ = beamtalk_class_refactor:classRemoveSelector(Self, greet),
    AfterRemove = beamtalk_runtime_api:local_instance_methods(Class),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(ClassName, <<"greet">>),
    AfterRevert = beamtalk_runtime_api:local_instance_methods(Class),
    [
        ?_assertNot(lists:member(greet, AfterRemove)),
        ?_assertMatch({ok, _}, RevertResult),
        ?_assert(lists:member(greet, AfterRevert))
    ].

%% Class-side counterpart: the removed method is restored as a class-side
%% method, not accidentally re-installed instance-side.
revert_remove_method_entry_restores_removed_class_side_method(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3187RevertCls" ++ U),
    {ok, Class} = define_project_class(
        Tmp, ClassName, ["  class keep => 1\n", "  class build => 2\n"]
    ),
    Self = metaclass_self(Class),
    _ = beamtalk_class_refactor:classRemoveSelector(Self, build),
    AfterRemove = beamtalk_runtime_api:local_class_methods(Class),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(ClassName, <<"build">>),
    AfterRevert = beamtalk_runtime_api:local_class_methods(Class),
    [
        ?_assertNot(lists:member(build, AfterRemove)),
        ?_assertMatch({ok, _}, RevertResult),
        ?_assert(lists:member(build, AfterRevert))
    ].

%% The required fix itself, on the revert side: an instance-side durable patch
%% of `Counter >> #foo` (P1) and a later class-side `Counter class
%% removeSelector: #foo` (R1, same selector name, higher seq) are
%% indistinguishable to `find_revert_target/2`'s `(class, selector)`-only key
%% — it would pick R1 (the higher-seq candidate) regardless of which entry the
%% caller actually meant to revert. `Workspace changes revert: p1Entry`
%% (`changeLogRevert/1`) must resolve the entry to revert by
%% `(class, selector, side)`, using the `side` field carried on the
%% ChangeEntry the caller passed in — reverting the instance-side patch must
%% NOT touch the (unrelated, still-live) class-side removal.
revert_selects_correct_side_entry_when_both_sides_have_entries(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3187RevertPickSide" ++ U),
    {ok, Class} = define_project_class(
        Tmp, ClassName, ["  foo => 1\n", "  class foo => 2\n"]
    ),
    %% P1: instance-side durable patch to #foo.
    {ok, _} = beamtalk_repl_eval:compile_method(
        ClassName, <<"foo">>, <<"^ 99">>, durable, <<"sess">>, human, instance
    ),
    %% R1: class-side removal of #foo, logged after P1 (higher seq).
    ClassSelf = metaclass_self(Class),
    _ = beamtalk_class_refactor:classRemoveSelector(ClassSelf, foo),
    BeforeRevertClassMethods = beamtalk_runtime_api:local_class_methods(Class),
    BeforeRevertInstanceMethods = beamtalk_runtime_api:local_instance_methods(Class),
    %% Revert P1 via the ChangeEntry-based surface (`Workspace changes revert:
    %% p1Entry`), passing the instance side explicitly — exactly the map shape
    %% `entry_to_value/2` builds for a ChangeEntry row.
    ClassAtom = binary_to_atom(ClassName, utf8),
    P1Entry = #{
        '$beamtalk_class' => 'ChangeEntry',
        className => ClassAtom,
        selector => foo,
        side => instance
    },
    _ = beamtalk_workspace_interface_primitives:changeLogRevert(P1Entry),
    AfterRevertClassMethods = beamtalk_runtime_api:local_class_methods(Class),
    AfterRevertInstanceMethods = beamtalk_runtime_api:local_instance_methods(Class),
    [
        %% Sanity on the fixture: class-side foo is gone, instance-side foo is
        %% still there (patched to 99) before the revert.
        ?_assertNot(lists:member(foo, BeforeRevertClassMethods)),
        ?_assert(lists:member(foo, BeforeRevertInstanceMethods)),
        %% The class-side removal (R1) must be untouched by reverting P1 — the
        %% bug this regression guards against re-installed R1's class-side foo
        %% instead, because side-blind selection picked the higher-seq entry.
        ?_assertNot(lists:member(foo, AfterRevertClassMethods)),
        %% The instance-side method is still present (P1's revert re-installs
        %% its prior body in place, it does not remove the method).
        ?_assert(lists:member(foo, AfterRevertInstanceMethods))
    ].

%% ADR 0112 required fix: `revert_method/2` — the LiveView "Workspace
%% changes" ChangeLog viewer's *only* revert entry point
%% (`BtAttach.Workspace.revert/2,3` calls `revert_method/3`) — must resolve the
%% same way the ChangeEntry-based `changeLogRevert/1` surface above does when
%% given an explicit side, not stay side-blind. Same fixture as
%% `revert_selects_correct_side_entry_when_both_sides_have_entries/1` above
%% (an instance-side durable patch to `#foo`, then a higher-seq class-side
%% `removeSelector: #foo`), but driven through `revert_method/3` with the
%% *binary* side a `phx-value-side` attribute arrives as (not a ChangeEntry
%% map) — exactly the LiveView row → RPC path.
revert_method_selects_correct_side_entry_when_both_sides_have_entries(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3187RevertMethodPickSide" ++ U),
    {ok, Class} = define_project_class(
        Tmp, ClassName, ["  foo => 1\n", "  class foo => 2\n"]
    ),
    %% P1: instance-side durable patch to #foo.
    {ok, _} = beamtalk_repl_eval:compile_method(
        ClassName, <<"foo">>, <<"^ 99">>, durable, <<"sess">>, human, instance
    ),
    %% R1: class-side removal of #foo, logged after P1 (higher seq).
    ClassSelf = metaclass_self(Class),
    _ = beamtalk_class_refactor:classRemoveSelector(ClassSelf, foo),
    BeforeRevertClassMethods = beamtalk_runtime_api:local_class_methods(Class),
    BeforeRevertInstanceMethods = beamtalk_runtime_api:local_instance_methods(Class),
    %% Revert P1 via `revert_method/3` with `<<"instance">>` — the (class,
    %% selector, side) triple the LiveView row's revert button now sends,
    %% instead of the old side-blind `revert_method/2`.
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(
        ClassName, <<"foo">>, <<"instance">>
    ),
    AfterRevertClassMethods = beamtalk_runtime_api:local_class_methods(Class),
    AfterRevertInstanceMethods = beamtalk_runtime_api:local_instance_methods(Class),
    [
        %% Sanity on the fixture: class-side foo is gone, instance-side foo is
        %% still there (patched to 99) before the revert.
        ?_assertNot(lists:member(foo, BeforeRevertClassMethods)),
        ?_assert(lists:member(foo, BeforeRevertInstanceMethods)),
        ?_assertMatch({ok, _}, RevertResult),
        %% The class-side removal (R1) must be untouched by reverting P1 — the
        %% wrong-side bug this regression guards against re-installed R1's
        %% class-side foo instead, because side-blind selection picked the
        %% higher-seq entry regardless of which row was clicked.
        ?_assertNot(lists:member(foo, AfterRevertClassMethods)),
        %% The instance-side method is still present (P1's revert re-installs
        %% its prior body in place, it does not remove the method).
        ?_assert(lists:member(foo, AfterRevertInstanceMethods))
    ].

%% `revert_method/2` (no side argument) stays side-agnostic on purpose — it is
%% `revert_method/3(Class, Selector, undefined)` — for callers with no side
%% information. Same fixture as the two tests above, but asserts the
%% *intentional* highest-seq fallback: with no side given, `revert_method/2`
%% picks R1 (the class-side removal, higher seq) over P1 (the instance-side
%% patch), re-installing the class-side `foo` R1 removed rather than restoring
%% P1's prior instance-side body. This documents the still-supported
%% side-agnostic contract so a future change doesn't silently alter it.
revert_method_side_agnostic_fallback_still_picks_highest_seq(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3187RevertMethodNoSide" ++ U),
    {ok, Class} = define_project_class(
        Tmp, ClassName, ["  foo => 1\n", "  class foo => 2\n"]
    ),
    %% P1: instance-side durable patch to #foo.
    {ok, _} = beamtalk_repl_eval:compile_method(
        ClassName, <<"foo">>, <<"^ 99">>, durable, <<"sess">>, human, instance
    ),
    %% R1: class-side removal of #foo, logged after P1 (higher seq).
    ClassSelf = metaclass_self(Class),
    _ = beamtalk_class_refactor:classRemoveSelector(ClassSelf, foo),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(ClassName, <<"foo">>),
    AfterRevertClassMethods = beamtalk_runtime_api:local_class_methods(Class),
    [
        ?_assertMatch({ok, _}, RevertResult),
        %% Side-agnostic fallback picked R1 (highest seq) — the class-side
        %% removal is undone, re-installing class-side foo.
        ?_assert(lists:member(foo, AfterRevertClassMethods))
    ].

%% ADR 0112 required fix: `recover_prev_from_disk/1` — the fallback
%% `find_revert_target/3` reaches when an entry's recorded `prev_source_ref`
%% body file cannot be read (a rotation/cleanup race; here simulated by
%% deleting it out from under a genuine `'remove-method'` entry) — must resolve
%% the on-disk method span using `entry_side(Entry)`, not the entry's raw
%% `kind`. `kind` for a `'remove-method'` entry is the atom `'remove-method'`,
%% which `beamtalk_compiler:resolve_method_span/4` rejects outright (its `Side`
%% guard only accepts `instance`/`class`), so pre-fix this always failed with
%% `bad_argument` — surfacing as `{error, no_prev_source}` — even though the
%% class-side method `build` is still sitting right there on disk (the removal
%% was never flushed).
recover_prev_from_disk_resolves_remove_method_entry_via_entry_side(#{
    tmp := Tmp, unique := U, workspace_id := WorkspaceId
}) ->
    ClassName = list_to_binary("Bt3187RecoverDisk" ++ U),
    {ok, Class} = define_project_class(
        Tmp, ClassName, ["  class keep => 1\n", "  class build => 2\n"]
    ),
    Self = metaclass_self(Class),
    _ = beamtalk_class_refactor:classRemoveSelector(Self, build),
    Entry = only_remove_method_entry(ClassName, <<"build">>),
    %% Sanity on the fixture: the entry recorded a real prior body (the normal
    %% flow — `resolve_removal_span_entry/6` found `build` on disk and
    %% captured it), so this test exercises the "body file unreadable" fallback
    %% specifically, not the (already-covered) "never recorded" one.
    PrevRef = beamtalk_workspace_changelog:entry_prev_source_ref(Entry),
    true = is_binary(PrevRef),
    %% Simulate the rotation/cleanup race: the recorded prior-body file is gone,
    %% but the class's own on-disk source (still containing `build`, since the
    %% removal was never flushed) is untouched.
    SourcesDir = filename:join(
        beamtalk_workspace_changelog_log:changes_dir(WorkspaceId), "sources"
    ),
    PrevBodyPath = filename:join(SourcesDir, binary_to_list(PrevRef)),
    ok = file:delete(PrevBodyPath),
    Result = beamtalk_workspace_changelog:find_revert_target(ClassName, <<"build">>),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(ClassName, <<"build">>),
    AfterRevert = beamtalk_runtime_api:local_class_methods(Class),
    [
        %% Recovered from disk (the class-side kind resolved via entry_side/1),
        %% not the `{error, no_prev_source}` the raw-`kind` bug produced.
        ?_assertMatch({ok, _Body, _Entry}, Result),
        ?_assertMatch({ok, _}, RevertResult),
        ?_assert(lists:member(build, AfterRevert))
    ].

%%====================================================================
%% ADR 0113 Phase 3 — `revert:` extended to `"remove-class"`
%% entries, and both `"remove-method"`/`"remove-class"` revert degrading to
%% "nothing to revert" once flushed.
%%====================================================================

%% Reverting a pending "remove-class" ChangeEntry recompiles and reinstalls
%% the whole class from its recorded `prev_source_ref`, reusing the
%% `newClass:at:` install path. An entry of a whole class has no selector, so its
%% kind names it.
%% The class comes back with both its methods intact and is live (dispatch-
%% capable) again — not just present in the ChangeLog.
revert_remove_class_entry_reinstalls_the_class(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3208RevertClass" ++ U),
    {ok, _} = define_project_class(
        Tmp, ClassName, ["  base => 1\n", "  greet => 2\n"]
    ),
    ClassAtom = binary_to_atom(ClassName, utf8),
    _ = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(ClassAtom),
    LoadedAfterRemove = beamtalk_class_registry:class_exists(ClassAtom),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(
        ClassName, <<"remove-class">>
    ),
    LoadedAfterRevert = beamtalk_class_registry:class_exists(ClassAtom),
    AfterRevertMethods =
        case LoadedAfterRevert of
            false -> [];
            true -> beamtalk_runtime_api:local_instance_methods(ClassAtom)
        end,
    [
        %% Sanity on the fixture: the class is really gone before the revert.
        ?_assertNot(LoadedAfterRemove),
        ?_assertMatch({ok, _}, RevertResult),
        ?_assert(LoadedAfterRevert),
        ?_assert(lists:member(base, AfterRevertMethods)),
        ?_assert(lists:member(greet, AfterRevertMethods))
    ].

%% ADR 0113: reverting a "remove-class" entry must not leave the class
%% permanently stuck as a phantom pending "new-class" — the reverted file was
%% never deleted, so its content already matches disk. `new_class_install/7`
%% must not unconditionally emit a fresh 'new-class' ChangeEntry on every
%% revert: `method_delta/1` hardcodes that as always-pending and
%% `beamtalk_workspace_flush:prepare_new_class/3` treats any existing file as
%% an unresolvable `target_exists` conflict, so the class could never flush
%% cleanly again. Verifies both: no active entry remains for the class, and
%% an ordinary flush reports nothing pending/no conflicts.
revert_remove_class_entry_leaves_no_phantom_pending_entry(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3208RevertNoPhantom" ++ U),
    {ok, _} = define_project_class(Tmp, ClassName, ["  base => 1\n"]),
    ClassAtom = binary_to_atom(ClassName, utf8),
    _ = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(ClassAtom),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(
        ClassName, <<"remove-class">>
    ),
    ?assertMatch({ok, _}, RevertResult),
    ActiveForClass = [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= ClassName
    ],
    {ok, FlushSummary} = beamtalk_workspace_flush:flush(),
    FlushSkippedForClass = [
        S
     || S <- maps:get(skipped, FlushSummary),
        maps:get(class, S, undefined) =:= ClassName
    ],
    FlushConflictsForClass = [
        C
     || C <- maps:get(conflicts, FlushSummary),
        maps:get(class, C, undefined) =:= ClassName
    ],
    [
        ?_assertEqual([], ActiveForClass),
        ?_assertEqual([], FlushSkippedForClass),
        ?_assertEqual([], FlushConflictsForClass)
    ].

%% A dynamically-created class's `"remove-class"` entry has no recorded
%% `sourceFile` (`flushable: false, not_flushable_reason: "dynamic"`)
%% — there is nothing on disk to recompile+reinstall from, so revert fails
%% loudly with a structured error rather than silently no-op'ing.
revert_remove_class_entry_dynamic_class_has_no_source_to_reinstall_from(_Ctx) ->
    {ClassName, ClassNameBin} = define_dynamic_class("Bt3208RmDynamic"),
    _ = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(ClassName),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(
        ClassNameBin, <<"remove-class">>
    ),
    [
        ?_assertMatch({error, #beamtalk_error{}}, RevertResult)
    ].

%% The method-level counterpart, through the evaluation that the IDE uses: the entry
%% itself has the method's text, because no file does (BT-6989).
removing_a_method_of_an_eval_defined_class_can_be_undone(#{unique := U}) ->
    ClassName = list_to_binary("Bt3231EvalRm" ++ U),
    ClassSrc = binary_to_list(<<"Value subclass: ", ClassName/binary, "\n  greeting => 1\n">>),
    {ok, _ClassNameOut, _DefOutput, _DefWarnings, State1} =
        beamtalk_repl_eval:do_eval(ClassSrc, beamtalk_repl_state:new()),
    Before = tracked_source(ClassName),
    RemoveExpr = binary_to_list(<<ClassName/binary, " removeSelector: #greeting">>),
    {ok, _RemoveValue, _RemoveOutput, _RemoveWarnings, _State2} =
        beamtalk_repl_eval:do_eval(RemoveExpr, State1),
    Between = live_methods(ClassName),
    Undone = beamtalk_workspace_interface_primitives:revert_method(
        ClassName, <<"greeting">>, instance
    ),
    [
        ?_assertEqual([], Between),
        ?_assertMatch({ok, _}, Undone),
        ?_assertEqual(code_of(Before), code_of(tracked_source(ClassName)))
    ].

%% An entry that says nothing about the method before it: the method may have been
%% there, so the undo must not take it for an added one and remove it.
undoing_an_entry_of_an_older_build_is_refused_without_a_file(#{unique := U}) ->
    Name = typed_class("Older" ++ U, <<"  f => 1\n">>),
    [
        begin
            {ok, _} = beamtalk_workspace_changelog:append(#{
                class => Name,
                selector => <<"f">>,
                kind => Kind,
                side => instance,
                source => <<"f => 1">>,
                intent => durable,
                flushable => false,
                not_flushable_reason => <<"dynamic">>,
                author => <<"sess">>,
                author_kind => human
            }),
            {error, #beamtalk_error{message = {beamtalk_string, Message}}} =
                beamtalk_workspace_interface_primitives:revert_method(Name, <<"f">>, instance),
            Live = live_methods(Name),
            ok = beamtalk_workspace_changelog:clear(),
            [
                ?_assertNotEqual(
                    nomatch, binary:match(Message, <<"prior body could not be recovered">>)
                ),
                ?_assertEqual([f], Live)
            ]
        end
     || Kind <- [instance, 'remove-method']
    ].

%% Every way to change a method of a class without a file, on both sides: undoing it
%% gives the class the source it had before the first change.
undoing_an_edit_without_a_file(#{tmp := Tmp, unique := U}) ->
    Cases = [
        {"Changed", [{save, f, 5}]},
        {"ChangedTwice", [{save, f, 5}, {save, f, 6}]},
        {"Added", [{save, g, 5}]},
        {"AddedTwice", [{save, g, 5}, {save, g, 6}]},
        {"Removed", [{remove, f}]},
        {"ChangedAndRemoved", [{save, f, 5}, {remove, f}]},
        {"RemovedAndAdded", [{remove, f}, {save, f, 5}]},
        {"ChangedAfterUndo", [{save, f, 5}, {undo, f}, {save, f, 6}]},
        {"AddedAfterUndo", [{save, g, 5}, {undo, g}, {save, g, 6}]},
        {"Tried", [{try_it, f, 5}]},
        {"TriedNew", [{try_it, g, 5}]},
        {"SavedAfterTrial", [{try_it, f, 5}, {save, f, 6}]}
    ],
    [
        begin
            Name = typed_class(Tag ++ atom_to_list(Side) ++ U, both_sides()),
            Before = tracked_source(Name),
            [ok = trial_step(Tmp, Name, Side, Step) || Step <- Steps],
            Between = tracked_source(Name),
            Selector = element(2, lists:last(Steps)),
            ok = trial_step(Tmp, Name, Side, {undo, Selector}),
            [
                {Tag, ?_assertNotEqual(Before, Between)},
                {Tag, ?_assertEqual(code_of(Before), code_of(tracked_source(Name)))}
            ]
        end
     || {Tag, Steps} <- Cases, Side <- [instance, class]
    ].

undoing_a_trial_without_a_file(#{tmp := Tmp, unique := U}) ->
    [
        begin
            Name = typed_class("TrialOver" ++ atom_to_list(Side) ++ U, both_sides()),
            ok = trial_step(Tmp, Name, Side, {save, f, 5}),
            Saved = tracked_source(Name),
            ok = trial_step(Tmp, Name, Side, {try_it, f, 6}),
            ok = trial_step(Tmp, Name, Side, {undo, f}),
            [
                ?_assertEqual(code_of(Saved), code_of(tracked_source(Name))),
                ?_assertEqual([Side], pending_kinds(Name))
            ]
        end
     || Side <- [instance, class]
    ].

%% The class had a file, an evaluated definition replaced it, and a method was changed.
undoing_an_edit_and_then_the_replacement(#{tmp := Tmp, unique := U}) ->
    [
        begin
            {Name, Path, Source} = saved_class(Tmp, "ReplacedEdit" ++ Tag ++ U),
            ok = redefine(Name, <<"  f => 7\n\n  h => 8\n">>),
            Replaced = tracked_source(Name),
            ok = trial_step(Tmp, Name, instance, Step),
            ok = trial_step(Tmp, Name, instance, {undo, element(2, Step)}),
            AfterFirst = tracked_source(Name),
            _ = revert_row(Name, 'class-def'),
            {ok, _} = beamtalk_workspace_flush:flush(),
            [
                {Tag, ?_assertEqual(code_of(Replaced), code_of(AfterFirst))},
                {Tag, ?_assertEqual(Source, tracked_source(Name))},
                {Tag, ?_assertEqual({ok, Source}, file:read_file(Path))},
                {Tag, ?_assertEqual([], pending_kinds(Name))}
            ]
        end
     || {Tag, Step} <- [
            {"Changed", {save, f, 9}}, {"Added", {save, g, 9}}, {"Removed", {remove, h}}
        ]
    ].

%% The first edit is part of the class that undoing the replacement brings back, whether
%% the second one is undone or the method is removed.
undoing_an_edit_leaves_one_from_before_the_replacement(#{tmp := Tmp, unique := U}) ->
    [
        {
            lists:flatten(io_lib:format("~p ~p", [Side, How])),
            fun() -> edit_from_before_the_replacement_stays(Tmp, U, Side, How) end
        }
     || Side <- [instance, class], How <- [undo, remove]
    ].

edit_from_before_the_replacement_stays(Tmp, U, Side, How) ->
    beamtalk_workspace_changelog:clear(),
    Tag = lists:concat(["EditedReplaced", U, Side, How]),
    {Name, Path, _Source} = saved_class(Tmp, Tag),
    ok = trial_step(Tmp, Name, Side, {save, g, 2}),
    Edited = tracked_source(Name),
    ok = redefine(Name, <<"  field: a = 1\n">>),
    ok = trial_step(Tmp, Name, Side, {save, g, 3}),
    ok = trial_step(Tmp, Name, Side, {How, g}),
    ?assertEqual(nomatch, binary:match(tracked_source(Name), <<"g =>">>)),
    _ = revert_row(Name, 'class-def'),
    ?assertEqual(Edited, tracked_source(Name)),
    {ok, _} = beamtalk_workspace_flush:flush(),
    {ok, Written} = file:read_file(Path),
    ?assertEqual(code_of(Edited), code_of(Written)),
    ?assertEqual([], beamtalk_workspace_changelog:active_entries()).

%% Loaded from its file again, the class has neither edit: a method that was added since
%% and taken back must not come from the older edit at the flush.
taking_back_an_edit_after_the_file_was_loaded_again(#{tmp := Tmp, unique := U}) ->
    [
        {
            lists:flatten(io_lib:format("~p ~p", [Side, How])),
            fun() ->
                beamtalk_workspace_changelog:clear(),
                Tag = lists:concat(["EditedReloaded", U, Side, How]),
                {Name, Path, Source} = saved_class(Tmp, Tag),
                ok = trial_step(Tmp, Name, Side, {save, g, 2}),
                ok = redefine(Name, <<"  field: a = 1\n">>),
                {ok, _} = beamtalk_repl_eval:reload_file(Path),
                ok = trial_step(Tmp, Name, Side, {save, g, 3}),
                ok = trial_step(Tmp, Name, Side, {How, g}),
                {ok, _} = beamtalk_workspace_flush:flush(),
                ?assertEqual({ok, Source}, file:read_file(Path))
            end
        }
     || Side <- [instance, class], How <- [undo, remove]
    ].

%% What an edit without a file recorded says nothing about the class that its file, or
%% another definition, brought since.
undoing_an_edit_from_before_the_file_was_loaded_is_refused(#{tmp := Tmp, unique := U}) ->
    [
        {
            lists:flatten(io_lib:format("~p ~p", [Side, Case])),
            fun() ->
                beamtalk_workspace_changelog:clear(),
                {Name, Path, _} = saved_class(Tmp, lists:concat(["Stale", U, Side, Case])),
                Text = iolist_to_binary([
                    <<"Value subclass: ">>, Name, <<"\n">>, on_side(Side), <<"f => 1\n">>
                ]),
                ok = file:write_file(Path, Text),
                {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
                ok = redefine(Name, evaluated(Case, Side)),
                ok = trial_step(Tmp, Name, Side, edit_step(Case)),
                {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
                Message = refused_undo(Name, <<"f">>, Side),
                ?assertNotEqual(nomatch, binary:match(Message, <<"Load that file">>)),
                %% As a set (`revertAll:`).
                [Edit] = [
                    E
                 || E <- beamtalk_workspace_changelog:active_entries(),
                    beamtalk_workspace_changelog:entry_selector(E) =:= <<"f">>
                ],
                {ok, Summary} = beamtalk_workspace_revert_set:revert_entries([
                    beamtalk_workspace_changelog:entry_seq(Edit)
                ]),
                ?assertMatch(#{reverted := 0, left := [_]}, Summary),
                ?assertEqual(Text, tracked_source(Name)),
                ?assert(lists:member(f, methods_on(Name, Side))),
                {ok, _} = beamtalk_workspace_flush:flush(),
                ?assertEqual({ok, Text}, file:read_file(Path))
            end
        }
     || Side <- [instance, class], Case <- [changed, added, removed]
    ].

undoing_an_edit_from_before_a_new_definition_is_refused(#{tmp := Tmp, unique := U}) ->
    [
        {
            lists:flatten(io_lib:format("~p ~p ~p", [Kind, Side, Case])),
            fun() ->
                beamtalk_workspace_changelog:clear(),
                Name = class_of_kind(
                    Kind,
                    Tmp,
                    lists:concat(["twice", U, Side, Case]),
                    evaluated(Case, Side)
                ),
                First = tracked_source(Name),
                ok = trial_step(Tmp, Name, Side, edit_step(Case)),
                Edited = tracked_source(Name),
                ok = redefine(Name, iolist_to_binary([on_side(Side), <<"f => 5\n">>])),
                Second = tracked_source(Name),
                Message = refused_undo(Name, <<"f">>, Side),
                ?assertNotEqual(nomatch, binary:match(Message, <<"Undo that first">>)),
                ?assertEqual(Second, tracked_source(Name)),
                ?assert(lists:member(f, methods_on(Name, Side))),
                %% Doing what the message says.
                _ = revert_row(Name, 'class-def'),
                ?assertEqual(code_of(Edited), code_of(tracked_source(Name))),
                ok = trial_step(Tmp, Name, Side, {undo, f}),
                ?assertEqual(code_of(First), code_of(tracked_source(Name)))
            end
        }
     || Kind <- [typed, saved], Side <- [instance, class], Case <- [changed, added, removed]
    ].

class_of_kind(typed, _Tmp, Tag, Body) ->
    typed_class(Tag, Body);
class_of_kind(saved, Tmp, Tag, Body) ->
    Name = list_to_binary("Saved" ++ string:titlecase(Tag)),
    {ok, _} = define_project_class(Tmp, Name, Body),
    Name.

%% What was done while the class had no file is still pending when its file is loaded, but
%% it is no part of the class any more: undoing a later change, on its own or as a set,
%% goes back to what the file has.
undoing_a_change_goes_back_to_the_file_loaded_before_it(#{tmp := Tmp, unique := U}) ->
    [
        {
            lists:flatten(io_lib:format("~p ~p ~p", [Side, Before, How])),
            fun() ->
                Tag = lists:concat(["Older", U, Side, Before, How]),
                {Name, Path, _} = saved_class(Tmp, Tag),
                Text = iolist_to_binary([
                    <<"Value subclass: ">>, Name, <<"\n">>, on_side(Side), <<"f => 1\n">>
                ]),
                ok = file:write_file(Path, Text),
                %% One class for all changes, as making one for each took most of the time.
                %% Each starts with an empty log and does `Before` again. `How` is a test of its
                %% own: both in one came near the time limit late in a run of the whole suite.
                [
                    begin
                        beamtalk_workspace_changelog:clear(),
                        ok = redefine(Name, evaluated(Before, Side)),
                        Before =:= defined orelse
                            (ok = trial_step(Tmp, Name, Side, edit_step(Before))),
                        {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
                        Older = pending_seqs(),
                        {Now, Target} = later_change(Tmp, Name, Side, Change),
                        ok = undo_later(How, Now, Side, Target, pending_seqs() -- Older),
                        Live = code_of(tracked_source(Name)),
                        {ok, _} = beamtalk_workspace_flush:flush_including_destructive(),
                        {ok, Written} = file:read_file(Path),
                        ?assertEqual(
                            {Change, How, code_of(Text), code_of(Text)},
                            {Change, How, Live, code_of(Written)}
                        )
                    end
                 || Change <- [
                        tried, saved, removed, removed_class, defined, renamed, renamed_class
                    ]
                ]
            end
        }
     || Side <- [instance, class],
        Before <- [defined, changed, added, removed],
        How <- [alone, as_set]
    ].

%% Replaced, loaded from its changed file, replaced again. No entry was made with the
%% file there, but the second definition says that it took one away.
undoing_a_set_after_the_file_was_loaded_between_two_definitions(Ctx) ->
    #{tmp := Tmp, unique := U} = Ctx,
    [
        {
            lists:flatten(io_lib:format("~p ~p", [Side, Change])),
            fun() ->
                beamtalk_workspace_changelog:clear(),
                {Name, Path, _} = saved_class(Tmp, lists:concat(["Between", U, Side, Change])),
                ok = redefine(Name, evaluated(changed, Side)),
                Text = iolist_to_binary([
                    <<"Value subclass: ">>, Name, <<"\n">>, on_side(Side), <<"f => 5\n">>
                ]),
                ok = file:write_file(Path, Text),
                {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
                Older = pending_seqs(),
                ok = redefine(Name, iolist_to_binary([on_side(Side), <<"f => 8\n">>])),
                _ = Change =:= none orelse later_change(Tmp, Name, Side, Change),
                {ok, #{left := []}} =
                    beamtalk_workspace_revert_set:revert_entries(pending_seqs() -- Older),
                ?assertEqual(code_of(Text), code_of(tracked_source(Name))),
                {ok, _} = beamtalk_workspace_flush:flush_including_destructive(),
                {ok, Written} = file:read_file(Path),
                ?assertEqual(code_of(Text), code_of(Written))
            end
        }
     || Side <- [instance, class],
        Change <- [none, tried, saved, removed, removed_class, defined]
    ].

%% The rename is of a class with a file, and is an entry of the class without one as well.
a_rename_of_another_class_is_no_load(#{tmp := Tmp, unique := U}) ->
    with_edit_servers(fun() ->
        {Used, _Path, _Source} = saved_class(Tmp, "UsedByTyped" ++ U),
        Name = typed_class("user" ++ U, <<"  go => ", Used/binary, " new\n  f => 1\n">>),
        ok = trial_step(Tmp, Name, instance, {save, f, 2}),
        _ = beamtalk_class_refactor:classRenameTo(
            instance_self(Used), binary_to_atom(<<Used/binary, "New">>)
        ),
        Renamed = tracked_source(Name),
        Older = pending_seqs(),
        ok = trial_step(Tmp, Name, instance, {save, f, 3}),
        Result = beamtalk_workspace_revert_set:revert_entries(pending_seqs() -- Older),
        [
            ?_assertNotEqual(nomatch, binary:match(Renamed, <<Used/binary, "New">>)),
            ?_assertMatch({ok, #{left := []}}, Result),
            ?_assertEqual(code_of(Renamed), code_of(tracked_source(Name)))
        ]
    end).

%% Change the class, and answer its name now and what an undo names.
later_change(Tmp, Name, Side, tried) ->
    {trial_step(Tmp, Name, Side, {try_it, f, 3}) =:= ok andalso Name, f};
later_change(Tmp, Name, Side, saved) ->
    {trial_step(Tmp, Name, Side, {save, f, 3}) =:= ok andalso Name, f};
later_change(Tmp, Name, Side, removed) ->
    {trial_step(Tmp, Name, Side, {remove, f}) =:= ok andalso Name, f};
later_change(_Tmp, Name, _Side, removed_class) ->
    {remove_class(Name) =:= ok andalso Name, 'remove-class'};
later_change(_Tmp, Name, Side, defined) ->
    {
        redefine(Name, iolist_to_binary([on_side(Side), <<"f => 5\n">>])) =:= ok andalso Name,
        'class-def'
    };
later_change(Tmp, Name, Side, renamed) ->
    {trial_step(Tmp, Name, Side, {rename, f, k}) =:= ok andalso Name, k};
later_change(_Tmp, Name, _Side, renamed_class) ->
    New = <<Name/binary, "New">>,
    _ = beamtalk_class_refactor:classRenameTo(instance_self(Name), binary_to_atom(New)),
    {New, 'rename-class'}.

undo_later(as_set, _Name, _Side, _Target, Seqs) ->
    {ok, #{left := []}} = beamtalk_workspace_revert_set:revert_entries(Seqs),
    ok;
undo_later(alone, Name, Side, Selector, _Seqs) when Selector =:= f; Selector =:= k ->
    {ok, _} = beamtalk_workspace_interface_primitives:revert_method(
        Name, atom_to_binary(Selector), Side
    ),
    ok;
undo_later(alone, Name, _Side, Kind, _Seqs) ->
    _ = revert_row(Name, Kind),
    ok.

pending_seqs() ->
    [
        beamtalk_workspace_changelog:entry_seq(E)
     || E <- beamtalk_workspace_changelog:active_entries()
    ].

evaluated(added, _Side) -> <<"  field: a = 1\n">>;
evaluated(_, Side) -> iolist_to_binary([on_side(Side), <<"f => 7\n">>]).

edit_step(removed) -> {remove, f};
edit_step(_) -> {save, f, 9}.

refused_undo(Name, Selector, Side) ->
    {error, #beamtalk_error{kind = revert_not_possible, message = {beamtalk_string, Message}}} =
        beamtalk_workspace_interface_primitives:revert_method(Name, Selector, Side),
    Message.

methods_on(Name, Side) -> local_methods(binary_to_atom(Name), Side).

%% A class as evaluating its definition leaves it: without a file.
typed_class(Tag, Body) ->
    Name = list_to_binary("Typed" ++ string:titlecase(Tag)),
    ok = redefine(Name, <<"Value">>, Body),
    Name.

both_sides() -> <<"  class f => 1\n\n  class h => 2\n\n  f => 1\n\n  h => 2\n">>.

code_of(Source) ->
    lists:sort([
        string:trim(Line)
     || Line <- binary:split(Source, <<"\n">>, [global]), string:trim(Line) =/= <<>>
    ]).

%% Mirrors `recover_prev_from_disk_resolves_remove_method_entry_via_entry_side/1`
%% for a class-level target: when the recorded `prev_source_ref` body for a
%% "remove-class" entry is unreadable (ChangeLog rotation pruned `sources/`,
%% or a rare fs race), revert falls back to reading the class's own on-disk
%% `sourceFile` directly (`recover_class_prev_from_disk/1`) — no span to
%% resolve, unlike the method case, since a class removal excises the whole
%% file, not a byte range within it.
revert_remove_class_entry_recovers_prev_source_from_disk_when_changelog_copy_missing(#{
    tmp := Tmp, unique := U, workspace_id := WorkspaceId
}) ->
    ClassName = list_to_binary("Bt3208RecoverDisk" ++ U),
    {ok, _} = define_project_class(
        Tmp, ClassName, ["  base => 1\n", "  greet => 2\n"]
    ),
    ClassAtom = binary_to_atom(ClassName, utf8),
    _ = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(ClassAtom),
    Entry = only_remove_class_entry(ClassName),
    %% Sanity on the fixture: the entry recorded a real prior body (the normal
    %% flow), so this test exercises the "body file unreadable" fallback
    %% specifically, not the (already-covered) "never recorded" one.
    PrevRef = beamtalk_workspace_changelog:entry_prev_source_ref(Entry),
    true = is_binary(PrevRef),
    %% Simulate the rotation/cleanup race: the recorded prior-body file is
    %% gone, but the class's own on-disk source (untouched, since the removal
    %% was never flushed) is still there.
    SourcesDir = filename:join(
        beamtalk_workspace_changelog_log:changes_dir(WorkspaceId), "sources"
    ),
    PrevBodyPath = filename:join(SourcesDir, binary_to_list(PrevRef)),
    ok = file:delete(PrevBodyPath),
    Result = beamtalk_workspace_changelog:find_revert_target(ClassName, <<"remove-class">>),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(
        ClassName, <<"remove-class">>
    ),
    LoadedAfterRevert = beamtalk_class_registry:class_exists(ClassAtom),
    [
        %% Recovered from disk, not the `{error, no_prev_source}` a missing
        %% fallback would have produced.
        ?_assertMatch({reinstall_class, _Body, _Entry}, Result),
        ?_assertMatch({ok, _}, RevertResult),
        ?_assert(LoadedAfterRevert)
    ].

%%====================================================================
%% `reinstall_reverted_class/5`
%% must detect drift between the recorded `prev_source_ref` snapshot and the
%% current on-disk file before treating a pending "remove-class" entry as
%% cleanly reverted (`check_no_external_drift/3`).
%%====================================================================

%% Regression: with no out-of-band edit, revert behaves exactly as expected
%% — the class comes back live and the original "remove-class" entry is
%% retired (no phantom pending entry left behind). Same shape as
%% `revert_remove_class_entry_reinstalls_the_class/1` /
%% `revert_remove_class_entry_leaves_no_phantom_pending_entry/1` above, but
%% named explicitly for this issue's acceptance criteria: "no drift -> revert
%% succeeds as before".
revert_remove_class_entry_no_drift_reverts_as_before(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3213NoDrift" ++ U),
    {ok, _} = define_project_class(
        Tmp, ClassName, ["  base => 1\n", "  greet => 2\n"]
    ),
    ClassAtom = binary_to_atom(ClassName, utf8),
    _ = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(ClassAtom),
    LoadedAfterRemove = beamtalk_class_registry:class_exists(ClassAtom),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(
        ClassName, <<"remove-class">>
    ),
    LoadedAfterRevert = beamtalk_class_registry:class_exists(ClassAtom),
    AfterRevertMethods =
        case LoadedAfterRevert of
            false -> [];
            true -> beamtalk_runtime_api:local_instance_methods(ClassAtom)
        end,
    ActiveForClass = [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= ClassName
    ],
    [
        ?_assertNot(LoadedAfterRemove),
        ?_assertMatch({ok, _}, RevertResult),
        ?_assert(LoadedAfterRevert),
        ?_assert(lists:member(base, AfterRevertMethods)),
        ?_assert(lists:member(greet, AfterRevertMethods)),
        %% The original "remove-class" entry was retired, not left phantom.
        ?_assertEqual([], ActiveForClass)
    ].

%% Drift detected: the recorded `sourceFile` was edited out-of-band (another
%% session, git, an editor) while the "remove-class" removal sat pending.
%% `classRemoveFromSystemByName` never touches disk itself (Tier 2 deletion
%% only happens on an explicit `flushIncludingDestructive`, ADR 0113), so
%% writing to the same path here genuinely simulates a concurrent external
%% edit landing on the still-present file. Revert must fail loudly instead of
%% silently reinstalling the stale `prev_source_ref` snapshot over that edit:
%% the class stays removed, the external edit on disk is untouched, and the
%% original entry stays pending (not retired) so nothing is lost.
revert_remove_class_entry_detects_external_drift_and_refuses_to_reinstall(#{
    tmp := Tmp, unique := U
}) ->
    ClassName = list_to_binary("Bt3213Drift" ++ U),
    {ok, _} = define_project_class(
        Tmp, ClassName, ["  base => 1\n"]
    ),
    ClassAtom = binary_to_atom(ClassName, utf8),
    Path = project_class_path(Tmp, ClassName),
    _ = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(ClassAtom),
    LoadedAfterRemove = beamtalk_class_registry:class_exists(ClassAtom),
    ExternalEdit = iolist_to_binary([
        <<"Value subclass: ">>, ClassName, <<"\n  base => 999\n">>
    ]),
    ok = file:write_file(Path, ExternalEdit),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(
        ClassName, <<"remove-class">>
    ),
    LoadedAfterRevert = beamtalk_class_registry:class_exists(ClassAtom),
    OnDiskAfterRevert = file:read_file(Path),
    ActiveForClass = [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= ClassName
    ],
    [
        ?_assertNot(LoadedAfterRemove),
        %% The revert fails loudly instead of silently discarding the edit.
        ?_assertMatch({error, #beamtalk_error{}}, RevertResult),
        %% The class stays removed — the stale snapshot was NOT reinstalled
        %% over the external edit.
        ?_assertNot(LoadedAfterRevert),
        %% The external edit on disk is untouched — nothing was overwritten.
        ?_assertEqual({ok, ExternalEdit}, OnDiskAfterRevert),
        %% The original "remove-class" entry stays pending/active — revert
        %% did not succeed, so it must not be retired.
        ?_assertEqual(1, length(ActiveForClass))
    ].

%% The edits of a class before its removal are no external edit (BT-7156), whether they are
%% still pending or were undone: the class comes back as it was, what was pending is so
%% again, and a flush then writes just that. Its source differs from the file in the edits, and
%% in blank lines once an edit was undone.
revert_remove_class_entry_after_edits_of_the_class(Ctx) ->
    [revert_removal_after(Ctx, Case) || Case <- edits_before_a_removal()].

%% {name, edits, whether each is undone before the removal, lines of the file after a flush}
edits_before_a_removal() ->
    Change = {<<"base">>, <<"base => 2">>, instance},
    Add = {<<"extra">>, <<"extra => 3">>, instance},
    AddClassSide = {<<"make">>, <<"make => 4">>, class},
    Remove = {<<"base">>, remove, instance},
    Unchanged = [<<"base => 1">>, <<"other => 5">>],
    [
        {"change", [Change], pending, [<<"base => 2">>, <<"other => 5">>]},
        {"add", [Add], pending, Unchanged ++ [<<"extra => 3">>]},
        {"class side", [AddClassSide], pending, Unchanged ++ [<<"class make => 4">>]},
        {"two", [Change, Add], pending, [
            <<"base => 2">>, <<"other => 5">>, <<"extra => 3">>
        ]},
        {"undone change", [Change], undone, Unchanged},
        {"undone add", [Add], undone, Unchanged},
        {"undone class side", [AddClassSide], undone, Unchanged},
        %% The first of two methods, so that putting it back at the end shows.
        {"removed", [Remove], pending, [<<"other => 5">>]},
        {"undone removed", [Remove], undone, Unchanged},
        {"removed and added", [Remove, Add], pending, [<<"other => 5">>, <<"extra => 3">>]}
    ].

revert_removal_after(#{tmp := Tmp, unique := U}, {Name, Edits, State, Expected}) ->
    ClassName = iolist_to_binary(["Bt7156", string:replace(Name, " ", "", all), U]),
    %% No blank line after the header, which the source has once a method was edited.
    {ok, ClassAtom} = define_project_class(Tmp, ClassName, ["  base => 1\n", "  other => 5\n"]),
    lists:foreach(
        fun({Selector, Source, Side}) ->
            case Source of
                remove ->
                    beamtalk_class_refactor:classRemoveSelector(
                        beamtalk_class_object:new(ClassAtom), binary_to_atom(Selector)
                    );
                _ ->
                    {ok, _} = beamtalk_repl_eval:compile_method(
                        ClassName, Selector, Source, durable, <<"sess">>, human, Side
                    )
            end,
            _ = [
                beamtalk_workspace_interface_primitives:revert_method(ClassName, Selector, Side)
             || State =:= undone
            ]
        end,
        Edits
    ),
    Pending = pending_of(ClassName),
    Live = beamtalk_workspace_meta:get_class_source(ClassName),
    _ = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(ClassAtom),
    Reverted = beamtalk_workspace_interface_primitives:revert_method(
        ClassName, <<"remove-class">>
    ),
    Back = beamtalk_workspace_meta:get_class_source(ClassName),
    PendingAfter = pending_of(ClassName),
    {ok, #{conflicts := Conflicts}} = beamtalk_workspace_flush:flush(),
    {ok, File} = file:read_file(project_class_path(Tmp, ClassName)),
    {Name, [
        ?_assertMatch({ok, _}, Reverted),
        ?_assert(beamtalk_class_registry:class_exists(ClassAtom)),
        ?_assertEqual(code_lines(Live), code_lines(Back)),
        ?_assertEqual(Pending, PendingAfter),
        ?_assertEqual([], Conflicts),
        ?_assertEqual(Expected, tl(code_lines(File))),
        ?_assertEqual([], pending_of(ClassName))
    ]}.

%% An edit of a method that shares its line gives it a line of its own in the class's source.
revert_remove_class_entry_after_edits_on_a_shared_line(#{tmp := Tmp, unique := U}) ->
    [
        begin
            ClassName = iolist_to_binary(["Bt7156Shared", Name, U]),
            {ok, ClassAtom} = define_project_class(Tmp, ClassName, [
                "  /// One.\n  base => 1. other => 5\n", "  last => 6\n"
            ]),
            ok = edit(ClassName, Selector, <<Selector/binary, " => 2">>),
            _ = [
                beamtalk_workspace_interface_primitives:revert_method(ClassName, Selector, instance)
             || Name =:= "Undone"
            ],
            Live = beamtalk_workspace_meta:get_class_source(ClassName),
            _ = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(ClassAtom),
            Reverted = beamtalk_workspace_interface_primitives:revert_method(
                ClassName, <<"remove-class">>
            ),
            Back = beamtalk_workspace_meta:get_class_source(ClassName),
            {Name, [
                ?_assertMatch({ok, _}, Reverted),
                ?_assertEqual(code_lines(Live), code_lines(Back))
            ]}
        end
     || {Name, Selector} <- [
            {"First", <<"base">>}, {"Second", <<"other">>}, {"Undone", <<"other">>}
        ]
    ].

%% The same lines in another order are other code.
revert_remove_class_entry_after_the_file_was_reordered(#{tmp := Tmp, unique := U}) ->
    Statements = ["  base =>\n    self one.\n    self two\n", "  one => 1\n", "  two => 2\n"],
    [
        begin
            ClassName = iolist_to_binary(["Bt7156Order", Name, U]),
            {ok, ClassAtom} = define_project_class(Tmp, ClassName, Statements),
            _ = [ok = edit(ClassName, <<"one">>, <<"one => 3">>) || Edited],
            _ = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(ClassAtom),
            Path = project_class_path(Tmp, ClassName),
            {ok, Before} = file:read_file(Path),
            ok = file:write_file(
                Path,
                binary:replace(
                    Before,
                    <<"    self one.\n    self two\n">>,
                    <<"    self two\n    self one.\n">>
                )
            ),
            Reverted = beamtalk_workspace_interface_primitives:revert_method(
                ClassName, <<"remove-class">>
            ),
            {Name, [
                ?_assertMatch({error, #beamtalk_error{}}, Reverted),
                ?_assertNot(beamtalk_class_registry:class_exists(ClassAtom))
            ]}
        end
     || {Name, Edited} <- [{"Plain", false}, {"Edited", true}]
    ].

%% The class has a blank line that its file lacks, from an edit that is saved.
revert_remove_class_entry_with_a_pending_rename(#{tmp := Tmp, unique := U}) ->
    with_edit_servers(fun() ->
        ClassName = iolist_to_binary(["Bt7156Renamed", U]),
        {ok, ClassAtom} = define_project_class(Tmp, ClassName, ["  base => 1\n", "  other => 5\n"]),
        ok = edit(ClassName, <<"base">>, <<"base => 2">>),
        {ok, #{flushed := 1}} = beamtalk_workspace_flush:flush(),
        _ = beamtalk_selector_refactor:classRenameSelector(
            instance_self(ClassName), other, another
        ),
        Pending = pending_of(ClassName),
        Live = beamtalk_workspace_meta:get_class_source(ClassName),
        _ = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(ClassAtom),
        Reverted = beamtalk_workspace_interface_primitives:revert_method(
            ClassName, <<"remove-class">>
        ),
        Back = beamtalk_workspace_meta:get_class_source(ClassName),
        PendingAfter = pending_of(ClassName),
        {ok, #{conflicts := Conflicts}} = beamtalk_workspace_flush:flush_including_destructive(),
        {ok, File} = file:read_file(project_class_path(Tmp, ClassName)),
        [
            ?_assertMatch({ok, _}, Reverted),
            ?_assertEqual(code_lines(Live), code_lines(Back)),
            ?_assertEqual(Pending, PendingAfter),
            ?_assertEqual([], Conflicts),
            ?_assertEqual([<<"base => 2">>, <<"another => 5">>], tl(code_lines(File)))
        ]
    end).

pending_of(ClassName) ->
    [
        beamtalk_workspace_changelog:entry_seq(E)
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= ClassName
    ].

code_lines(Text) ->
    Lines = binary:split(unicode:characters_to_binary(Text), <<"\n">>, [global]),
    [string:trim(L) || L <- Lines, string:trim(L) =/= <<>>].

%% The `enoent` branch of `check_no_external_drift/3`: the recorded
%% `sourceFile` was deleted out-of-band (not via `flushIncludingDestructive`,
%% since the removal never reached that step) while the removal sat pending.
%% An even bigger divergence than an edited-but-present file — must also be a
%% loud structured error, never "file's gone, so there's nothing to conflict
%% with, just recreate it silently".
revert_remove_class_entry_detects_file_deleted_externally(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3213DeletedExternally" ++ U),
    {ok, _} = define_project_class(Tmp, ClassName, ["  base => 1\n"]),
    ClassAtom = binary_to_atom(ClassName, utf8),
    Path = project_class_path(Tmp, ClassName),
    _ = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(ClassAtom),
    LoadedAfterRemove = beamtalk_class_registry:class_exists(ClassAtom),
    %% Simulate the file being deleted out-of-band (not via `flush`/
    %% `flushIncludingDestructive` — the removal never reached that step).
    ok = file:delete(Path),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(
        ClassName, <<"remove-class">>
    ),
    LoadedAfterRevert = beamtalk_class_registry:class_exists(ClassAtom),
    ActiveForClass = [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:entry_class(E) =:= ClassName
    ],
    [
        ?_assertNot(LoadedAfterRemove),
        %% The revert fails loudly instead of silently recreating the file
        %% from the stale snapshot with no trace anything was amiss.
        ?_assertMatch({error, #beamtalk_error{}}, RevertResult),
        ?_assertNot(LoadedAfterRevert),
        %% The original "remove-class" entry stays pending — revert did not
        %% succeed, so it must not be retired.
        ?_assertEqual(1, length(ActiveForClass))
    ].

%% Once a "remove-method" entry has been flushed (Tier 1 — an ordinary
%% `flush/0` already applies pending "remove-method" entries, ADR 0113), it
%% drops out of the active ChangeLog view (`is_active/1`) and `revert:`
%% reports "nothing to revert" instead of attempting to reconstruct or
%% reinstall anything — ADR 0082/0113's documented "best-effort, pre-flush
%% semantics only" contract.
revert_remove_method_entry_after_flush_is_unsupported(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3208FlushedMethod" ++ U),
    {ok, _} = define_project_class(
        Tmp, ClassName, ["  base => 1\n", "  greet => 2\n"]
    ),
    Self = instance_self(ClassName),
    _ = beamtalk_class_refactor:classRemoveSelector(Self, greet),
    {ok, _Summary} = beamtalk_workspace_flush:flush(),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(ClassName, <<"greet">>),
    [
        ?_assertMatch({error, #beamtalk_error{}}, RevertResult)
    ].

%% BT-7555: a save between the undo and the way back changes nothing, unless it wrote a later edit.
an_undone_edit_is_put_back_after_a_save(#{tmp := Tmp, unique := U}) ->
    {Name, Path, Source} = saved_class(Tmp, "PutBackSaved" ++ U),
    Undo = fun() ->
        {ok, Seqs} = beamtalk_workspace_revert:undo_method(Name, <<"f">>, instance),
        Seqs
    end,
    PutBack = fun(Seqs) ->
        {ok, #{put_back := Count}} = beamtalk_workspace_revert_set:put_back_entries(Seqs),
        {ok, _} = beamtalk_workspace_flush:flush(),
        {Count, file:read_file(Path)}
    end,
    ok = edit(Name, <<"f">>, <<"f => 22">>),
    First = Undo(),
    {ok, _} = beamtalk_workspace_flush:flush(),
    AfterUndo = file:read_file(Path),
    Back = PutBack(First),
    ok = edit(Name, <<"f">>, <<"f => 33">>),
    Second = Undo(),
    ok = edit(Name, <<"f">>, <<"f => 44">>),
    {ok, _} = beamtalk_workspace_flush:flush(),
    {ok, Later} = file:read_file(Path),
    [
        ?_assertEqual({ok, Source}, AfterUndo),
        ?_assertMatch({1, {ok, _}}, Back),
        ?_assertNotEqual(nomatch, binary:match(element(2, element(2, Back)), <<"f => 22">>)),
        ?_assertNotEqual(nomatch, binary:match(Later, <<"f => 44">>)),
        ?_assertEqual({0, {ok, Later}}, PutBack(Second))
    ].

%% Same "nothing to revert" degrade for a `"remove-class"` entry once
%% `flushIncludingDestructive/0` (Tier 2) has actually deleted the file —
%% post-flush undo is out of scope by design (git, or a fresh corrective
%% operation from the archived `prev_source_ref`), not a revert responsibility.
revert_remove_class_entry_after_flush_is_unsupported(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("Bt3208FlushedClass" ++ U),
    {ok, _} = define_project_class(Tmp, ClassName, ["  base => 1\n"]),
    ClassAtom = binary_to_atom(ClassName, utf8),
    _ = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(ClassAtom),
    {ok, _Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(
        ClassName, <<"remove-class">>
    ),
    [
        ?_assertMatch({error, #beamtalk_error{}}, RevertResult)
    ].

%%====================================================================
%% Helpers
%%====================================================================

%% Define a class backed by a real in-project `.bt` file and load it into the
%% live image so its source is recorded (flushable + revertable) and its method
%% spans resolve against disk. `Methods` is a list of method-line iolists (each
%% already indented). Returns `{ok, ClassAtom}`.
define_project_class(Tmp, ClassNameBin, Methods) ->
    Path = filename:join(Tmp, binary_to_list(ClassNameBin) ++ ".bt"),
    Source = iolist_to_binary([
        <<"Value subclass: ">>, ClassNameBin, <<"\n">>, Methods
    ]),
    ok = file:write_file(Path, Source),
    {ok, _ClassNames} = beamtalk_repl_loader_reload:reload_class_file(Path),
    %% Record the class source in workspace_meta so live patches resolve their
    %% span (the stateful REPL load path does this; the stateless reload does not).
    ok = beamtalk_workspace_meta:set_class_source(ClassNameBin, binary_to_list(Source)),
    ClassAtom = binary_to_atom(ClassNameBin, utf8),
    ok = wait_for_class(ClassAtom, 50),
    {ok, ClassAtom}.

%% A dynamically-created class with no backing `.bt` file — a
%% freshly-compiled, freshly-loaded module registered directly via
%% `beamtalk_object_class:start/2` rather than compiled from a `.bt` file, so
%% `code:delete/1` succeeds during teardown but no `beamtalk_source` module
%% attribute — and therefore no sourceFile — ever exists (same shape
%% `beamtalk_behaviour_intrinsics_tests:
%% bt1982_class_remove_success_when_registry_absent_test_/0` uses). Shared by
%% the "logs not_flushable: dynamic" test and the "nothing to
%% reinstall from" revert test below. Returns `{ClassName, ClassNameBin}`.
define_dynamic_class(NamePrefix) ->
    Unique = beamtalk_test_unique:id(),
    ModAtom = list_to_atom("bt_rm_dynamic_mod_" ++ Unique),
    Forms = [
        {attribute, 1, module, ModAtom},
        {attribute, 2, export, []}
    ],
    {ModAtom, Bin} = beamtalk_test_module:compile(Forms),
    %% An empty filename (rather than a fake ".erl" path) is what makes
    %% `code:which/1` answer `[]` — the "loaded from binary with no file"
    %% signal `no_source_reason/1` reads as `"dynamic"` rather than "stdlib"
    %% (see that function's doc).
    {module, ModAtom} = code:load_binary(ModAtom, "", Bin),
    ClassName = list_to_atom(NamePrefix ++ Unique),
    ClassNameBin = atom_to_binary(ClassName, utf8),
    ClassInfo = #{
        name => ClassName,
        module => ModAtom,
        superclass => none,
        instance_methods => #{},
        class_methods => #{}
    },
    {ok, _Pid} = beamtalk_object_class:start(ClassName, ClassInfo),
    {ClassName, ClassNameBin}.

%% The instance-side #beamtalk_object{} for a class object built by
%% define_project_class/3 / define_stdlib_class/3 — the receiver shape
%% `classRemoveSelector/2` expects for `Counter removeSelector: #foo`. Mirrors
%% `beamtalk_class_registry:atom_to_class_object/1`'s construction.
instance_self(ClassNameBin) ->
    ClassAtom = binary_to_atom(ClassNameBin, utf8),
    beamtalk_class_object:new(ClassAtom).

%% The metaclass-tagged #beamtalk_object{} for a class built by
%% define_project_class/3 / define_stdlib_class/3 — the receiver shape
%% `classRemoveSelector/2` expects for `Counter class removeSelector: #foo`.
%% Mirrors `beamtalk_behaviour_intrinsics:classClass/1`'s construction.
metaclass_self(Class) ->
    beamtalk_class_object:new_meta(Class).

%% The absolute `.bt` path `define_project_class/3` wrote
%% `ClassNameBin` to, as the binary a ChangeEntry's `entry_source_file/1`
%% is expected to record.
project_class_path(Tmp, ClassNameBin) ->
    list_to_binary(filename:join(Tmp, binary_to_list(ClassNameBin) ++ ".bt")).

%% The sole `"remove-method"` ChangeLog entry logged for
%% `(ClassNameBin, SelectorBin)` in the current (fresh, per-test) workspace.
%% Pattern-matches to exactly one — a test scenario that produces more (or
%% zero) indicates a bug in the scenario itself, not a case to degrade
%% gracefully for.
only_remove_method_entry(ClassNameBin, SelectorBin) ->
    [Entry] = [
        E
     || E <- beamtalk_workspace_changelog:entries(),
        beamtalk_workspace_changelog:entry_kind(E) =:= 'remove-method',
        beamtalk_workspace_changelog:entry_class(E) =:= ClassNameBin,
        beamtalk_workspace_changelog:entry_selector(E) =:= SelectorBin
    ],
    Entry.

%% The sole "remove-class" ChangeLog entry logged for ClassNameBin in
%% the current (fresh, per-test) workspace.
only_remove_class_entry(ClassNameBin) ->
    [Entry] = [
        E
     || E <- beamtalk_workspace_changelog:entries(),
        beamtalk_workspace_changelog:entry_kind(E) =:= 'remove-class',
        beamtalk_workspace_changelog:entry_class(E) =:= ClassNameBin
    ],
    Entry.

%% Like define_project_class/3, but writes the file under a `stdlib/src/`
%% subdirectory of the temp tree instead of directly in it. `is_stdlib_path/1`
%% (`beamtalk_repl_loader`) matches on the `/stdlib/src/` path substring alone,
%% so this drives the real compiler through its stdlib-mode branch and yields
%% a genuine `bt@stdlib@...` module name — without writing anything
%% into the real `stdlib/src/` tree or touching a real stdlib class.
define_stdlib_class(Tmp, ClassNameBin, Methods) ->
    Dir = filename:join([Tmp, "stdlib", "src"]),
    ok = filelib:ensure_path(Dir),
    Path = filename:join(Dir, binary_to_list(ClassNameBin) ++ ".bt"),
    Source = iolist_to_binary([
        <<"Object subclass: ">>, ClassNameBin, <<"\n">>, Methods
    ]),
    ok = file:write_file(Path, Source),
    {ok, _ClassNames} = beamtalk_repl_loader_reload:reload_class_file(Path),
    ok = beamtalk_workspace_meta:set_class_source(ClassNameBin, binary_to_list(Source)),
    ClassAtom = binary_to_atom(ClassNameBin, utf8),
    ok = wait_for_class(ClassAtom, 50),
    {ok, ClassAtom}.

%% Poll for the class registration (reload is synchronous, but registration can
%% lag a few ms behind module load).
wait_for_class(ClassAtom, N) ->
    try
        ok = beamtalk_test_wait:class(ClassAtom, N * 20)
    catch
        error:{class_not_registered, _} -> error(class_not_registered)
    end.

stop_existing(Name) ->
    case whereis(Name) of
        undefined -> ok;
        Pid -> beamtalk_test_proc:shutdown(Pid)
    end.
