%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_flush_tests).

-moduledoc """
Unit tests for `beamtalk_workspace_flush` (ADR 0082 Phase 2;
destructive tiering ADR 0113 Phase 2).

Covers:
- single-method splice writes via `<file>.tmp` + atomic rename
- multi-method splice in seq order; descending-span application keeps offsets stable
- new-class entries write the full source to a non-existing target
- external-edit conflict detection (prev_source no longer matches the recorded span)
- target-already-exists conflict for new-class entries
- per-file isolation: a conflict on one file leaves siblings unwritten
- `flush:` filter by class and by file
- entries are marked flushed after a successful flush (excluded from active view)
- pure `splice/3` helper round-trip
- ADR 0113: `'remove-method'` flushes under ordinary `flush/0` with no gate
  (Tier 1); `'remove-class'` is reported `skipped: destructive` unless
  `ConfirmDestructive`/`flush_including_destructive/0` is used (Tier 2);
  staged-delete Phase A/B, including mid-delete crash recovery and the
  external-deletion soft success; a Phase A abort restores a staged delete
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%====================================================================
%% Fixtures
%%====================================================================

flush_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun empty_log_returns_empty_summary/1,
        fun single_method_splice_writes_atomically/1,
        fun doc_commented_method_flush_preserves_indent_and_doc/1,
        fun shadowed_entry_is_marked_flushed/1,
        fun multi_method_splice_in_one_file/1,
        fun multiple_files_each_flushed/1,
        fun new_class_writes_file/1,
        fun new_class_target_exists_is_conflict/1,
        fun external_edit_is_conflict/1,
        fun conflict_leaves_no_tmp_files/1,
        fun conflict_does_not_mark_entries_flushed/1,
        fun mark_flushed_excludes_from_active/1,
        fun filter_by_class/1,
        fun filter_by_file/1,
        fun filter_by_new_class_selector/1,
        %% ADR 0082 Phase 4: flushKinds: surface
        fun flush_kinds_by_entry_kind/1,
        fun flush_kinds_by_author_kind/1,
        fun flush_kinds_combined_dimensions_intersect/1,
        fun flush_kinds_empty_set_is_rejected/1,
        fun flush_kinds_unknown_kind_is_rejected/1,
        %% Additional coverage (BT runtime coverage push)
        fun selector_not_found_appends_method/1,
        fun selector_not_found_appends_to_file_without_trailing_newline/1,
        fun source_file_unreadable_is_conflict/1,
        fun filter_by_class_object/1,
        fun filter_by_class_object_non_class_is_error/1,
        fun filter_by_selector_symbol/1,
        fun flush_kinds_by_class_entry_kind/1,
        %% classify_kind('class-def') -> entry, plus the generic
        %% splice path handling a whole-class (no-selector) entry correctly.
        fun flush_kinds_by_class_def_entry_kind/1,
        fun flush_kinds_by_human_author_kind/1,
        fun filter_dict_with_list_file/1,
        fun filter_dict_missing_file_key_is_error/1,
        fun filter_non_class_object_atom_lowercase_is_selector/1,
        fun bad_filter_type_is_error/1,
        fun flush_kinds_non_list_is_error/1,
        fun flush_kinds_non_symbol_element_is_error/1,
        fun filter_by_binary_class_name/1,
        fun append_into_empty_file/1,
        fun splice_that_would_break_the_file_is_conflict/1,
        fun flush_without_the_compiler_writes_nothing/1,
        fun new_class_that_does_not_parse_is_conflict/1,
        fun splice_into_a_broken_file_is_written/1,
        fun mixed_span_and_appended_method_in_one_file/1,
        fun missing_source_body_is_hard_error/1,
        fun missing_prev_source_body_is_hard_error/1,
        %% ADR 0112 required fix: flush must not resurrect a method
        %% already removed from the live image.
        fun flush_does_not_resurrect_removed_method_with_stale_patch/1,
        %% ADR 0113 Phase 2: destructive-tier flush
        fun remove_method_flushes_under_ordinary_flush_with_no_gate/1,
        fun remove_class_flush_without_confirm_is_skipped_destructive/1,
        fun remove_class_flush_including_destructive_deletes_file/1,
        fun remove_class_flush_two_confirm_true_deletes_file/1,
        fun remove_class_flush_two_confirm_false_is_skipped/1,
        fun filter_by_remove_class_selector/1,
        fun filter_by_remove_method_selector/1,
        fun flush_kinds_remove_class_requires_confirm/1,
        fun flush_kinds_remove_class_with_confirm_deletes_file/1,
        fun remove_class_already_gone_is_soft_success/1,
        fun remove_class_mixed_with_patch_is_conflict/1,
        fun new_class_not_shadowed_by_later_class_def/1,
        fun new_class_not_shadowed_by_later_remove_class/1,
        fun flush_shadow_key_agrees_with_changelog/1,
        fun remove_class_abort_restores_staged_file_on_other_file_conflict/1,
        fun remove_class_staged_delete_crash_recovery/1,
        %% ADR 0114 Phase 2: rename-class multi-file destructive flush
        fun rename_class_flush_without_confirm_is_skipped_destructive/1,
        fun rename_class_moves_file_rewrites_declaration_and_reference/1,
        fun rename_class_new_path_exists_as_unrelated_file_is_conflict/1,
        fun rename_class_self_reference_folds_into_move/1,
        fun rename_class_self_reference_move_noop_after_old_path_gone/1,
        fun rename_class_external_edit_on_declaration_aborts_with_no_partial_writes/1,
        fun rename_class_external_edit_on_reference_site_aborts_with_no_partial_writes/1,
        fun rename_class_mixed_with_ordinary_patch_is_conflict/1,
        fun rename_class_two_renames_colliding_on_new_path_is_conflict/1,
        fun rename_class_new_path_collides_with_other_rename_old_path_is_conflict/1,
        fun rename_class_same_class_chain_before_flush_is_distinct_conflict/1,
        fun rename_class_three_hop_chain_before_flush_all_report_distinct_conflict/1,
        fun rename_class_reused_freed_name_is_generic_conflict_not_chain/1,
        fun rename_class_resumes_after_simulated_partial_phase_b/1,
        %% ADR 0114 Phase 3: rename-method multi-file destructive flush
        fun rename_method_flush_without_confirm_is_skipped_destructive/1,
        fun rename_method_rewrites_definition_and_confirmed_senders/1,
        fun rename_method_candidate_sites_are_never_written/1,
        fun rename_method_external_edit_on_confirmed_site_aborts_whole_batch/1,
        fun rename_method_mixed_with_ordinary_patch_is_conflict/1,
        fun rename_method_after_rename_class_in_one_file/1,
        fun rename_class_after_rename_method_in_one_file_is_conflict/1,
        fun rename_method_two_entries_merge_in_same_file/1,
        %% flushKinds:/flush: surface for rename-class/
        %% rename-method — classify_kind/1 and filter_entries/2's
        %% selector-marker clause must recognise both kinds, same as
        %% remove-class/remove-method already do.
        fun filter_by_rename_class_selector/1,
        fun filter_by_rename_method_selector/1,
        fun flush_kinds_rename_class_requires_confirm/1,
        fun flush_kinds_rename_class_with_confirm_moves_file/1,
        fun flush_kinds_rename_method_requires_confirm/1,
        fun flush_kinds_rename_method_with_confirm_rewrites/1,
        fun flush_two_rejects_non_boolean_confirm/1,
        fun flush_kinds_two_rejects_non_boolean_confirm/1,
        %% ADR 0113 LSP follow-up: per-file operation kind on the
        %% `FlushCompleted` wire payload
        fun flush_announces_file_kinds_for_mixed_entries/1,
        %% ADR 0114 LSP follow-up: `oldFile` on a `'rename-class'`
        %% move, and per-site `'rename-method'` kinds, on the same payload
        fun flush_announces_old_file_for_rename_class_move/1,
        fun flush_announces_rename_method_kind_for_confirmed_sites/1
    ]}.

unit_test_() ->
    [
        fun splice_is_pure_byte_replace/0,
        fun splice_at_start_of_file/0,
        fun splice_at_end_of_file/0,
        fun group_by_file_preserves_seq_order/0,
        fun filter_shadowed_keeps_only_renamed_survivors/0,
        fun filter_shadowed_drops_unrenamed_survivors/0,
        fun entry_tier_classifies_remove_class_as_tier2/0,
        fun entry_tier_classifies_other_kinds_as_tier1/0,
        %% ADR 0114 Phase 2
        fun entry_tier_classifies_rename_class_as_tier2/0,
        %% ADR 0114 Phase 3
        fun entry_tier_classifies_rename_method_as_tier2/0,
        fun resolve_new_path_prefers_recorded_value/0,
        fun resolve_new_path_derives_exact_style_from_old_path/0,
        fun resolve_new_path_derives_snake_case_style_from_old_path/0,
        %% Windows regression (filename:join/2 drive-letter case bug)
        fun resolve_new_path_preserves_drive_letter_case/0,
        %% Nightly Windows regression: filename:dirname/1 normalizes `\` to `/`
        fun resolve_new_path_preserves_backslash_separators/0,
        fun resolve_new_path_derives_path_with_no_directory/0,
        fun resolve_new_path_derives_path_at_filesystem_root/0
    ].

new_class_directory_target_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun new_class_target_is_directory_is_conflict/1}.

%% BT-5016: creating a class and removing it before any flush cancels out.
new_class_then_remove_cancels_out_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun new_class_then_remove_cancels_out/1}.

mark_flushed_failure_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun mark_flushed_failure_is_reported/1}.

%% Regression coverage: a REAL compiled class (not a
%% ChangeLog-entry fixture) is required here, unlike every other test in this
%% module — the bug is specifically that a rename-class flush commit never
%% recompiled the renamed class, leaving its compiled module's `beamtalk_source`
%% attribute pointing at the pre-move path. Heavier suite-level setup mirrors
%% `beamtalk_workspace_revert_tests.erl`'s own `suite_setup/0` /
%% `case_setup/0` split (start the compiler + runtime once; an isolated
%% workspace + temp HOME per case).
rename_class_reload_test_() ->
    {setup, fun reload_suite_setup/0, fun reload_suite_teardown/1,
        {foreach, fun reload_case_setup/0, fun reload_case_teardown/1, [
            fun rename_class_move_commit_refreshes_stale_source_attribute/1,
            fun rename_class_sequential_rename_after_flush_succeeds/1
        ]}}.

reload_suite_setup() ->
    beamtalk_test_boot:compiler(),
    ok = ensure_beamtalk_runtime_started(),
    %% Let the runtime register bootstrap classes before compiling user code
    %% (mirrors beamtalk_workspace_revert_tests:suite_setup/0).
    ok = beamtalk_test_wait:class('Object'),
    ok.
%% The runtime must be up with its bootstrap and stdlib classes. `start_app/1`
%% restarts the application and reloads the stdlib classes if an earlier suite
%% left it without `Object`, and stops a stray standalone child (for example
%% `beamtalk_announcements`, which this module's own lightweight tests may bring
%% up) that would block the supervised start (BT-4934).
ensure_beamtalk_runtime_started() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok.

reload_suite_teardown(_) ->
    _ = application:stop(beamtalk_compiler),
    ok.

reload_case_setup() ->
    {WorkspaceId, Tmp, OldHome} = beamtalk_test_fs:changelog_workspace(),
    ProjDir = filename:join(Tmp, "proj"),
    ok = filelib:ensure_path(filename:join(ProjDir, "src")),
    {ok, ClogPid} = start_changelog(WorkspaceId),
    {ok, MetaPid} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WorkspaceId,
        project_path => list_to_binary(ProjDir),
        created_at => erlang:system_time(second),
        last_activity => erlang:system_time(second)
    }),
    #{
        clog_pid => ClogPid,
        meta_pid => MetaPid,
        workspace_id => WorkspaceId,
        tmp_home => Tmp,
        old_home => OldHome,
        proj_dir => ProjDir
    }.

reload_case_teardown(#{
    clog_pid := ClogPid, meta_pid := MetaPid, tmp_home := Tmp, old_home := OldHome
}) ->
    beamtalk_test_proc:shutdown(MetaPid),
    beamtalk_test_proc:shutdown(ClogPid),
    beamtalk_test_fs:restore_home(OldHome),
    beamtalk_test_fs:rm_rf(Tmp),
    ok.

%% Compile+load a real, in-project-backed class from `Path` (reusing the
%% tested `beamtalk_repl_loader_reload:reload_class_file/1` path directly, the same
%% mechanism `Counter reload`/`:reload` and `beamtalk_workspace_revert_tests:
%% define_project_class/3` use) so its compiled module carries a real
%% `beamtalk_source` attribute pointing at `Path`.
compile_project_class(Path, Source) ->
    ok = file:write_file(Path, Source),
    {ok, _ClassNames} = beamtalk_repl_loader_reload:reload_class_file(Path),
    ok.

%% The live source of a renamed class, as `renameTo:` leaves it. The flush compiles
%% the class again from it.
record_renamed_source(New, OldSource, Old) ->
    beamtalk_workspace_meta:set_class_source(
        New,
        binary_to_list(iolist_to_binary(string:replace(OldSource, Old, New)))
    ).

%% THE root-cause regression test. Before the fix, `beamtalk_repl_loader:
%% class_source_file/1` for the renamed class (`Bar`) still returns
%% `OldPath` after a successful `flush_including_destructive/0` — the
%% compiled module was never recompiled, so its embedded `beamtalk_source`
%% attribute is stale even though the file has genuinely moved to `NewPath`
%% on disk. After the fix (`maybe_reload_renamed_class_source/1`), it
%% correctly reads `NewPath`.
rename_class_move_commit_refreshes_stale_source_attribute(#{proj_dir := ProjDir}) ->
    OldPath = filename:join([ProjDir, "src", "foo.bt"]),
    NewPath = filename:join([ProjDir, "src", "bar.bt"]),
    OldSource = <<"Object subclass: Foo\n  greet => 1\n">>,
    ok = compile_project_class(OldPath, OldSource),
    %% Precondition: the freshly-compiled class's attribute matches reality —
    %% the bug only manifests once the file has moved out from under it.
    PreSourceFile = beamtalk_repl_loader_changelog_entries:class_source_file(<<"Foo">>),
    {DeclStart, DeclEnd, _} = locate(OldSource, <<"Foo">>),
    DeclSite = rename_site(list_to_binary(OldPath), DeclStart, DeclEnd, <<"Bar">>, <<"Foo">>),
    {ok, _Seq} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Bar">>, <<"Foo">>, list_to_binary(OldPath), list_to_binary(NewPath), [DeclSite]
        )
    ),
    ok = record_renamed_source(<<"Bar">>, OldSource, "Foo"),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    PostSourceFile = beamtalk_repl_loader_changelog_entries:class_source_file(<<"Bar">>),
    [
        ?_assertEqual(list_to_binary(OldPath), PreSourceFile),
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual([], maps:get(conflicts, Summary)),
        ?_assertEqual(false, filelib:is_regular(OldPath)),
        ?_assertEqual(true, filelib:is_regular(NewPath)),
        %% THE fix: the renamed class's own sourceFile attribute now reflects
        %% where the file actually lives, not the pre-move path.
        ?_assertEqual(list_to_binary(NewPath), PostSourceFile)
    ].

%% The full sequential-rename scenario at the flush level:
%% `OldPath2` is read from the class's REAL, current `class_source_file/1`
%% attribute — exactly what `beamtalk_class_refactor:classRenameTo/2`'s
%% `capture_class_removal_snapshot/1` reads in production — rather than a
%% value hardcoded by the test. Before the fix that attribute is stale
%% (`OldPath1`, already deleted by the first flush's move-commit) and this
%% second flush would hit the unresolvable `source_missing` conflict the
%% Blocker describes; after the fix it correctly reads `NewPath1` (still
%% present) and the second flush completes cleanly. This is what makes the
%% test a genuine regression test for the ROOT CAUSE rather than one that
%% tests around it — it exercises the same read path the bug is about,
%% even though it does not
%% go through `classRenameTo/2` itself.
rename_class_sequential_rename_after_flush_succeeds(#{proj_dir := ProjDir}) ->
    OldPath1 = filename:join([ProjDir, "src", "foo.bt"]),
    NewPath1 = filename:join([ProjDir, "src", "bar.bt"]),
    NewPath2 = filename:join([ProjDir, "src", "baz.bt"]),
    OldSource = <<"Object subclass: Foo\n  greet => 1\n">>,
    ok = compile_project_class(OldPath1, OldSource),
    {Decl1Start, Decl1End, _} = locate(OldSource, <<"Foo">>),
    DeclSite1 = rename_site(list_to_binary(OldPath1), Decl1Start, Decl1End, <<"Bar">>, <<"Foo">>),
    {ok, _Seq1} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Bar">>, <<"Foo">>, list_to_binary(OldPath1), list_to_binary(NewPath1), [DeclSite1]
        )
    ),
    ok = record_renamed_source(<<"Bar">>, OldSource, "Foo"),
    {ok, Summary1} = beamtalk_workspace_flush:flush_including_destructive(),
    %% The class's REAL current sourceFile — correct (NewPath1) after the
    %% fix, stale (OldPath1, already deleted) without it. Coerced to `<<>>`
    %% on a non-binary result (the class was never even reloaded, i.e. the
    %% fix never ran) so this constructs a well-formed, if wrong, ChangeLog
    %% entry rather than crashing on `binary_to_list(nil)` below — the
    %% second flush then reports a clean `source_missing` conflict instead
    %% of an opaque test-body exception, and either way `Summary2` fails the
    %% "flushed with no conflicts" assertions below.
    OldPath2 =
        case beamtalk_repl_loader_changelog_entries:class_source_file(<<"Bar">>) of
            Bin when is_binary(Bin) -> Bin;
            _NotReloaded -> <<>>
        end,
    {ok, BarBodyOnDisk} = file:read_file(NewPath1),
    {Decl2Start, Decl2End, _} = locate(BarBodyOnDisk, <<"Bar">>),
    DeclSite2 = rename_site(OldPath2, Decl2Start, Decl2End, <<"Baz">>, <<"Bar">>),
    {ok, _Seq2} = beamtalk_workspace_changelog:append(
        rename_class_input(<<"Baz">>, <<"Bar">>, OldPath2, list_to_binary(NewPath2), [DeclSite2])
    ),
    ok = record_renamed_source(<<"Baz">>, OldSource, "Foo"),
    {ok, Summary2} = beamtalk_workspace_flush:flush_including_destructive(),
    [
        ?_assertEqual(1, maps:get(flushed, Summary1)),
        ?_assertEqual([], maps:get(conflicts, Summary1)),
        %% The precise assertion this whole scenario is about: the second
        %% rename's old_path (read from the live class, as production code
        %% does) must be the CURRENT file (NewPath1), not the already-deleted
        %% OldPath1.
        ?_assertEqual(list_to_binary(NewPath1), OldPath2),
        ?_assertEqual(1, maps:get(flushed, Summary2)),
        ?_assertEqual([], maps:get(conflicts, Summary2)),
        ?_assertEqual(false, filelib:is_regular(NewPath1)),
        ?_assertEqual(true, filelib:is_regular(NewPath2)),
        ?_assertEqual(
            {ok, <<"Object subclass: Baz\n  greet => 1\n">>}, file:read_file(NewPath2)
        )
    ].

%% A flush asks the compiler where a new method goes, and whether the text it is
%% about to write parses.
start_changelog(WorkspaceId) ->
    beamtalk_test_boot:compiler(),
    beamtalk_workspace_changelog:start_link(#{workspace_id => WorkspaceId}).

setup() ->
    {WorkspaceId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    {ok, Pid} = start_changelog(WorkspaceId),
    ProjDir = filename:join(TmpHome, "proj"),
    ok = filelib:ensure_path(filename:join(ProjDir, "src")),
    #{
        pid => Pid,
        workspace_id => WorkspaceId,
        tmp_home => TmpHome,
        old_home => OldHome,
        proj_dir => ProjDir
    }.

cleanup(#{pid := Pid, tmp_home := TmpHome, old_home := OldHome}) ->
    beamtalk_test_proc:shutdown(Pid),
    beamtalk_test_fs:restore_home(OldHome),
    beamtalk_test_fs:rm_rf(TmpHome),
    ok.

%%====================================================================
%% Tests — flush()
%%====================================================================

empty_log_returns_empty_summary(_Ctx) ->
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assertEqual([], maps:get(files, Summary)),
        ?_assertEqual([], maps:get(conflicts, Summary))
    ].

single_method_splice_writes_atomically(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  value => 0\n">>,
    ok = file:write_file(File, Original),
    %% Span covers `value => 0\n` — find it dynamically.
    {Start, End, OldBody} = locate(Original, <<"value => 0\n">>),
    NewBody = <<"value => 42\n">>,
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>, <<"value">>, NewBody, OldBody, list_to_binary(File), Start, End
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    {ok, Final} = file:read_file(File),
    Expected = <<"Object subclass: Counter\n  value => 42\n">>,
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual([list_to_binary(File)], maps:get(files, Summary)),
        ?_assertEqual([], maps:get(conflicts, Summary)),
        ?_assertEqual(Expected, Final),
        %% No .tmp left over after rename.
        ?_assertEqual(false, has_staging_file(File))
    ].

%% Regression: editing a doc-commented, indented method and flushing must
%% preserve the file indentation and the single doc comment — not duplicate the
%% doc or dedent the method. The stored ChangeLog body is the on-disk
%% byte-span shape (`source_ref == disk[span]` by construction — the install hook
%% reshaped the compiler's canonical body via `reindent_method_source`), so flush
%% splices it verbatim with no reshaping.
doc_commented_method_flush_preserves_indent_and_doc(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<
        "Actor subclass: Counter\n"
        "  /// Decrease by one.\n"
        "  decrement -> Integer => self.value := self.value - 1\n"
        "\n"
        "  /// The next thing.\n"
        "  next => 2\n"
    >>,
    ok = file:write_file(File, Original),
    %% The span covers the verbatim doc-inclusive, indented slice.
    Slice = <<"  /// Decrease by one.\n  decrement -> Integer => self.value := self.value - 1\n">>,
    {Start, End, OldBody} = locate(Original, Slice),
    %% The stored ChangeLog body is already in the on-disk byte-span
    %% shape (file-indented), a drop-in for `disk[span]`.
    NewBody =
        <<"  /// Decrease by one.\n  decrement -> Integer => self.value := self.value - 2\n">>,
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>, <<"decrement">>, NewBody, OldBody, list_to_binary(File), Start, End
        )
    ),
    {ok, _Summary} = beamtalk_workspace_flush:flush(),
    {ok, Final} = file:read_file(File),
    Expected = <<
        "Actor subclass: Counter\n"
        "  /// Decrease by one.\n"
        "  decrement -> Integer => self.value := self.value - 2\n"
        "\n"
        "  /// The next thing.\n"
        "  next => 2\n"
    >>,
    [
        ?_assertEqual(Expected, Final),
        %% The doc comment is not duplicated.
        ?_assertEqual(1, length(binary:matches(Final, <<"/// Decrease by one.">>))),
        %% The following method is untouched.
        ?_assertNotEqual(nomatch, binary:match(Final, <<"  /// The next thing.\n  next => 2\n">>))
    ].

%%====================================================================
%% Verbatim splice
%%====================================================================

%% The stored body is already disk-shaped, so the splice is a verbatim
%% byte replacement. A doc-inclusive, file-indented body splices in unchanged.
verbatim_splice_replaces_span_exactly_test() ->
    Body = <<
        "Actor subclass: Counter\n"
        "  /// doc\n"
        "  decrement => self.v - 1\n"
    >>,
    Slice = <<"  /// doc\n  decrement => self.v - 1\n">>,
    Start = byte_size(<<"Actor subclass: Counter\n">>),
    End = Start + byte_size(Slice),
    DiskShaped = <<"  /// doc\n  decrement => self.v - 2\n">>,
    ?assertEqual(
        <<
            "Actor subclass: Counter\n"
            "  /// doc\n"
            "  decrement => self.v - 2\n"
        >>,
        beamtalk_workspace_flush:splice(Body, {Start, End}, DiskShaped)
    ).

shadowed_entry_is_marked_flushed(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  value => 0\n">>,
    ok = file:write_file(File, Original),
    {Start, End, OldBody} = locate(Original, <<"value => 0\n">>),
    %% Two appends to the same (Counter, value): first 42, then 99.
    {ok, Seq0} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>,
            <<"value">>,
            <<"value => 42\n">>,
            OldBody,
            list_to_binary(File),
            Start,
            End
        )
    ),
    {ok, Seq1} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>,
            <<"value">>,
            <<"value => 99\n">>,
            OldBody,
            list_to_binary(File),
            Start,
            End
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    {ok, Final} = file:read_file(File),
    %% After flush both seqs are marked flushed; the active view is empty.
    Active = beamtalk_workspace_changelog:active_entries(),
    [
        %% Only one *applied* entry counts (the survivor); the shadow drops out.
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual(<<"Object subclass: Counter\n  value => 99\n">>, Final),
        ?_assertEqual([], Active),
        %% Both entries are recorded flushed on disk.
        ?_assertEqual(
            true,
            entry_flushed(Seq0) andalso entry_flushed(Seq1)
        )
    ].

multi_method_splice_in_one_file(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<
        "Object subclass: Counter\n"
        "  value => 0\n"
        "  step => 1\n"
    >>,
    ok = file:write_file(File, Original),
    {S0, E0, B0} = locate(Original, <<"value => 0\n">>),
    {S1, E1, B1} = locate(Original, <<"step => 1\n">>),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>, <<"value">>, <<"value => 42\n">>, B0, list_to_binary(File), S0, E0
        )
    ),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>, <<"step">>, <<"step => 7\n">>, B1, list_to_binary(File), S1, E1
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    {ok, Final} = file:read_file(File),
    Expected = <<
        "Object subclass: Counter\n"
        "  value => 42\n"
        "  step => 7\n"
    >>,
    [
        ?_assertEqual(2, maps:get(flushed, Summary)),
        ?_assertEqual([list_to_binary(File)], maps:get(files, Summary)),
        ?_assertEqual(Expected, Final)
    ].

multiple_files_each_flushed(#{proj_dir := ProjDir}) ->
    File1 = filename:join([ProjDir, "src", "counter.bt"]),
    File2 = filename:join([ProjDir, "src", "widget.bt"]),
    Source1 = <<"Object subclass: Counter\n  value => 0\n">>,
    Source2 = <<"Object subclass: Widget\n  render => nil\n">>,
    ok = file:write_file(File1, Source1),
    ok = file:write_file(File2, Source2),
    {Start1, End1, Old1} = locate(Source1, <<"value => 0\n">>),
    {Start2, End2, Old2} = locate(Source2, <<"render => nil\n">>),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>,
            <<"value">>,
            <<"value => 1\n">>,
            Old1,
            list_to_binary(File1),
            Start1,
            End1
        )
    ),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Widget">>,
            <<"render">>,
            <<"render => 42\n">>,
            Old2,
            list_to_binary(File2),
            Start2,
            End2
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    {ok, Final1} = file:read_file(File1),
    {ok, Final2} = file:read_file(File2),
    Files = maps:get(files, Summary),
    [
        ?_assertEqual(2, maps:get(flushed, Summary)),
        ?_assertEqual(2, length(Files)),
        ?_assert(lists:member(list_to_binary(File1), Files)),
        ?_assert(lists:member(list_to_binary(File2), Files)),
        ?_assertEqual(<<"Object subclass: Counter\n  value => 1\n">>, Final1),
        ?_assertEqual(<<"Object subclass: Widget\n  render => 42\n">>, Final2)
    ].

new_class_writes_file(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "greeter.bt"]),
    NewSource = <<"Object subclass: Greeter\n  hi => 7\n">>,
    {ok, _} = beamtalk_workspace_changelog:append(
        new_class_input(
            <<"Greeter">>, NewSource, list_to_binary(File)
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    {ok, Final} = file:read_file(File),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual(1, maps:get(newClasses, Summary)),
        ?_assertEqual(NewSource, Final)
    ].

new_class_target_exists_is_conflict(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "greeter.bt"]),
    ok = file:write_file(File, <<"Object subclass: Greeter\n  // external\n">>),
    NewSource = <<"Object subclass: Greeter\n  hi => 7\n">>,
    {ok, Seq} = beamtalk_workspace_changelog:append(
        new_class_input(
            <<"Greeter">>, NewSource, list_to_binary(File)
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    Conflicts = maps:get(conflicts, Summary),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assertEqual(1, length(Conflicts)),
        ?_assertEqual(<<"target_exists">>, maps:get(reason, hd(Conflicts))),
        ?_assert(lists:member(Seq, maps:get(seqs, hd(Conflicts)))),
        %% Disk unchanged.
        ?_assertEqual(
            {ok, <<"Object subclass: Greeter\n  // external\n">>}, file:read_file(File)
        )
    ].

external_edit_is_conflict(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  value => 0\n">>,
    ok = file:write_file(File, Original),
    {Start, End, OldBody} = locate(Original, <<"value => 0\n">>),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>,
            <<"value">>,
            <<"value => 42\n">>,
            OldBody,
            list_to_binary(File),
            Start,
            End
        )
    ),
    %% Simulate an external edit: someone changed the bytes inside the span
    %% out from under us.
    Edited = <<"Object subclass: Counter\n  value => 9\n">>,
    ok = file:write_file(File, Edited),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    Conflicts = maps:get(conflicts, Summary),
    %% Conflict is detected either as external_edit (when sizes still match)
    %% or as span_out_of_range (when the edit changed the span's length).
    Reasons = [maps:get(reason, C) || C <- Conflicts],
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assertEqual(1, length(Conflicts)),
        ?_assert(
            lists:member(<<"external_edit">>, Reasons) orelse
                lists:member(<<"span_out_of_range">>, Reasons)
        ),
        %% Disk unchanged.
        ?_assertEqual({ok, Edited}, file:read_file(File))
    ].

conflict_leaves_no_tmp_files(#{proj_dir := ProjDir}) ->
    File1 = filename:join([ProjDir, "src", "counter.bt"]),
    File2 = filename:join([ProjDir, "src", "widget.bt"]),
    Original1 = <<"Object subclass: Counter\n  value => 0\n">>,
    Original2 = <<"Object subclass: Widget\n  render => nil\n">>,
    ok = file:write_file(File1, Original1),
    ok = file:write_file(File2, Original2),
    {S1, E1, B1} = locate(Original1, <<"value => 0\n">>),
    {S2, E2, B2} = locate(Original2, <<"render => nil\n">>),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>,
            <<"value">>,
            <<"value => 1\n">>,
            B1,
            list_to_binary(File1),
            S1,
            E1
        )
    ),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Widget">>,
            <<"render">>,
            <<"render => 42\n">>,
            B2,
            list_to_binary(File2),
            S2,
            E2
        )
    ),
    %% Edit File2 externally so its splice fails Phase A.
    ok = file:write_file(File2, <<"Object subclass: Widget\n  render => '!'\n">>),
    {ok, _Summary} = beamtalk_workspace_flush:flush(),
    [
        ?_assertEqual(false, has_staging_file(File1)),
        ?_assertEqual(false, has_staging_file(File2)),
        %% File1 must be unchanged because the *whole flush* aborted in Phase A.
        ?_assertEqual({ok, Original1}, file:read_file(File1))
    ].

conflict_does_not_mark_entries_flushed(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  value => 0\n">>,
    ok = file:write_file(File, Original),
    {Start, End, OldBody} = locate(Original, <<"value => 0\n">>),
    {ok, _Seq} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>,
            <<"value">>,
            <<"value => 1\n">>,
            OldBody,
            list_to_binary(File),
            Start,
            End
        )
    ),
    %% External edit so flush conflicts.
    ok = file:write_file(File, <<"Object subclass: Counter\n  value => 9\n">>),
    {ok, _Summary} = beamtalk_workspace_flush:flush(),
    Active = beamtalk_workspace_changelog:active_entries(),
    [
        ?_assertEqual(1, length(Active))
    ].

mark_flushed_excludes_from_active(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  value => 0\n">>,
    ok = file:write_file(File, Original),
    {Start, End, OldBody} = locate(Original, <<"value => 0\n">>),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>,
            <<"value">>,
            <<"value => 42\n">>,
            OldBody,
            list_to_binary(File),
            Start,
            End
        )
    ),
    BeforeActive = length(beamtalk_workspace_changelog:active_entries()),
    {ok, _Summary} = beamtalk_workspace_flush:flush(),
    AfterActive = length(beamtalk_workspace_changelog:active_entries()),
    AllEntries = length(beamtalk_workspace_changelog:entries()),
    [
        ?_assertEqual(1, BeforeActive),
        ?_assertEqual(0, AfterActive),
        %% Entry stays in the log for audit.
        ?_assertEqual(1, AllEntries)
    ].

filter_by_class(#{proj_dir := ProjDir}) ->
    File1 = filename:join([ProjDir, "src", "counter.bt"]),
    File2 = filename:join([ProjDir, "src", "widget.bt"]),
    Original1 = <<"Object subclass: Counter\n  value => 0\n">>,
    Original2 = <<"Object subclass: Widget\n  render => nil\n">>,
    ok = file:write_file(File1, Original1),
    ok = file:write_file(File2, Original2),
    {S1, E1, B1} = locate(Original1, <<"value => 0\n">>),
    {S2, E2, B2} = locate(Original2, <<"render => nil\n">>),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>, <<"value">>, <<"value => 1\n">>, B1, list_to_binary(File1), S1, E1
        )
    ),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Widget">>, <<"render">>, <<"render => 42\n">>, B2, list_to_binary(File2), S2, E2
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush('Counter'),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        %% Counter is flushed; Widget remains pending.
        ?_assertEqual(
            {ok, <<"Object subclass: Counter\n  value => 1\n">>}, file:read_file(File1)
        ),
        ?_assertEqual({ok, Original2}, file:read_file(File2))
    ].

filter_by_file(#{proj_dir := ProjDir}) ->
    File1 = filename:join([ProjDir, "src", "counter.bt"]),
    File2 = filename:join([ProjDir, "src", "widget.bt"]),
    Original1 = <<"Object subclass: Counter\n  value => 0\n">>,
    Original2 = <<"Object subclass: Widget\n  render => nil\n">>,
    ok = file:write_file(File1, Original1),
    ok = file:write_file(File2, Original2),
    {S1, E1, B1} = locate(Original1, <<"value => 0\n">>),
    {S2, E2, B2} = locate(Original2, <<"render => nil\n">>),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>, <<"value">>, <<"value => 1\n">>, B1, list_to_binary(File1), S1, E1
        )
    ),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Widget">>, <<"render">>, <<"render => 42\n">>, B2, list_to_binary(File2), S2, E2
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(#{file => list_to_binary(File2)}),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual({ok, Original1}, file:read_file(File1)),
        ?_assertEqual(
            {ok, <<"Object subclass: Widget\n  render => 42\n">>}, file:read_file(File2)
        )
    ].

filter_by_new_class_selector(#{proj_dir := ProjDir}) ->
    File1 = filename:join([ProjDir, "src", "counter.bt"]),
    File2 = filename:join([ProjDir, "src", "greeter.bt"]),
    Original1 = <<"Object subclass: Counter\n  value => 0\n">>,
    ok = file:write_file(File1, Original1),
    {Start, End, OldBody} = locate(Original1, <<"value => 0\n">>),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>,
            <<"value">>,
            <<"value => 1\n">>,
            OldBody,
            list_to_binary(File1),
            Start,
            End
        )
    ),
    NewSource = <<"Object subclass: Greeter\n  hi => 7\n">>,
    {ok, _} = beamtalk_workspace_changelog:append(
        new_class_input(
            <<"Greeter">>, NewSource, list_to_binary(File2)
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush('new-class'),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual(1, maps:get(newClasses, Summary)),
        %% Counter is left untouched.
        ?_assertEqual({ok, Original1}, file:read_file(File1)),
        ?_assertEqual({ok, NewSource}, file:read_file(File2))
    ].

%%====================================================================
%% Tests — additional conflict-detection edge cases
%%====================================================================

%% Fix #2: target path that already exists *as a directory* must surface as
%% a `target_exists` conflict during Phase A, not as a `rename_failed` later
%% on. Mirrors the equivalent fix in beamtalk_repl_loader_newclass:validate_target_path/1.
new_class_then_remove_cancels_out(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "ghost.bt"]),
    Source = <<"Object subclass: Ghost\n  hi => 7\n">>,
    ok = beamtalk_repl_loader_changelog_entries:emit_new_class_entry(
        <<"Ghost">>, Source, list_to_binary(File)
    ),
    ok = beamtalk_repl_loader_changelog_entries:emit_remove_class_change_entry(
        <<"Ghost">>,
        #{flushable => true, source_file => list_to_binary(File), prev_source => Source},
        <<"repl">>,
        human
    ),
    {ok, Plain} = beamtalk_workspace_flush:flush(),
    {ok, Destructive} = beamtalk_workspace_flush:flush_including_destructive(),
    [
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries()),
        ?_assertEqual(0, maps:get(flushed, Plain)),
        ?_assertEqual(0, maps:get(flushed, Destructive)),
        ?_assertNot(filelib:is_file(File))
    ].

new_class_target_is_directory_is_conflict(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "greeter.bt"]),
    %% Create a directory *at the target path*. filelib:is_regular/1 would
    %% return false (so the old code would proceed and later fail rename);
    %% file:read_file_info/1 returns {ok, FileInfo} so we catch it up front.
    ok = filelib:ensure_path(File),
    ?assertEqual(true, filelib:is_dir(File)),
    NewSource = <<"Object subclass: Greeter\n  hi => 7\n">>,
    {ok, Seq} = beamtalk_workspace_changelog:append(
        new_class_input(<<"Greeter">>, NewSource, list_to_binary(File))
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    Conflicts = maps:get(conflicts, Summary),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assertEqual(1, length(Conflicts)),
        ?_assertEqual(<<"target_exists">>, maps:get(reason, hd(Conflicts))),
        ?_assert(lists:member(Seq, maps:get(seqs, hd(Conflicts)))),
        %% Directory remains as-is — no .tmp left behind either.
        ?_assertEqual(true, filelib:is_dir(File)),
        ?_assertEqual(false, has_staging_file(File))
    ].

%% Fix #3: when mark_flushed/1 returns {error, _} after successful renames,
%% the success summary must surface that failure (as a conflict-like entry)
%% rather than silently swallowing it. Otherwise disk has moved on but the
%% ChangeLog still shows the entries as pending — next flush hits
%% external_edit on its own writes.
mark_flushed_failure_is_reported(#{proj_dir := ProjDir, pid := Pid}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  value => 0\n">>,
    ok = file:write_file(File, Original),
    {Start, End, OldBody} = locate(Original, <<"value => 0\n">>),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>,
            <<"value">>,
            <<"value => 42\n">>,
            OldBody,
            list_to_binary(File),
            Start,
            End
        )
    ),
    %% Simulate a marker failure by routing through the exported
    %% complete_flush/6 helper with seqs that the (live) ChangeLog server
    %% cannot mark — pass a manually-crafted scenario by killing the
    %% ChangeLog gen_server before calling mark_flushed.
    beamtalk_test_proc:shutdown(Pid),
    %% Without a live ChangeLog server, mark_flushed/1 errors via the
    %% gen_server:call mechanism. complete_flush/6 must wrap that into the
    %% summary as a flush_marker_failed conflict.
    Files = [list_to_binary(File)],
    Renamed = [],
    Failed = [],
    Seqs = [1],
    Skipped = [],
    %% Trap exits so the failed gen_server:call does not nuke this test
    %% process — complete_flush/6 should catch the exit and turn it into
    %% the marker conflict.
    process_flag(trap_exit, true),
    Result =
        try
            beamtalk_workspace_flush:complete_flush(
                Files, Renamed, Failed, Seqs, {#{}, #{}}, Skipped
            )
        catch
            exit:_ -> caller_did_not_handle
        end,
    [
        ?_assertMatch({ok, _}, Result),
        ?_assert(
            case Result of
                {ok, S} ->
                    Conflicts = maps:get(conflicts, S),
                    lists:any(
                        fun(C) ->
                            maps:get(reason, C, undefined) =:= <<"flush_marker_failed">>
                        end,
                        Conflicts
                    );
                _ ->
                    false
            end
        )
    ].

%% Fix #1: when Phase B aborts mid-loop, shadowed entries whose survivor
%% never reached disk must be excluded from the mark-flushed set. The pure
%% helpers `renamed_target_keys/1` and `filter_shadowed_by_survivor/2` are
%% the seam — exercise them directly with synthetic entries.
filter_shadowed_keeps_only_renamed_survivors() ->
    %% Set up via the real changelog so the entries have the right shape.
    {WorkspaceId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    {ok, Pid} = start_changelog(WorkspaceId),
    try
        %% Two entries for (Counter, value): the survivor (newer) and a shadow.
        %% One unrelated entry for (Widget, render) that never gets renamed.
        File1 = <<"/proj/src/counter.bt">>,
        File2 = <<"/proj/src/widget.bt">>,
        {ok, _} = beamtalk_workspace_changelog:append(
            method_input(
                <<"Counter">>, <<"value">>, <<"new1">>, <<"old1">>, File1, 0, 4
            )
        ),
        {ok, _} = beamtalk_workspace_changelog:append(
            method_input(
                <<"Counter">>, <<"value">>, <<"new2">>, <<"old2">>, File1, 0, 4
            )
        ),
        {ok, _} = beamtalk_workspace_changelog:append(
            method_input(
                <<"Widget">>, <<"render">>, <<"new3">>, <<"old3">>, File2, 0, 4
            )
        ),
        AllPending = beamtalk_workspace_changelog:flushable_pending(),
        %% Survivor for (Counter, value) is the newest one. Build "renamed
        %% survivor" set as if File1 was renamed but File2 was not.
        CounterEntries = [
            E
         || E <- AllPending,
            beamtalk_workspace_changelog:entry_class(E) =:= <<"Counter">>
        ],
        RenamedSurvivor =
            hd(
                lists:sort(
                    fun(A, B) ->
                        beamtalk_workspace_changelog:entry_seq(A) >
                            beamtalk_workspace_changelog:entry_seq(B)
                    end,
                    CounterEntries
                )
            ),
        Shadowed = [
            E
         || E <- CounterEntries,
            beamtalk_workspace_changelog:entry_seq(E) =/=
                beamtalk_workspace_changelog:entry_seq(RenamedSurvivor)
        ],
        ?assertEqual(1, length(Shadowed)),
        Keys = beamtalk_workspace_flush:renamed_target_keys([RenamedSurvivor]),
        Kept = beamtalk_workspace_flush:filter_shadowed_by_survivor(Shadowed, Keys),
        ?assertEqual(1, length(Kept))
    after
        beamtalk_test_proc:shutdown(Pid),
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

filter_shadowed_drops_unrenamed_survivors() ->
    {WorkspaceId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    {ok, Pid} = start_changelog(WorkspaceId),
    try
        File2 = <<"/proj/src/widget.bt">>,
        {ok, _} = beamtalk_workspace_changelog:append(
            method_input(
                <<"Widget">>, <<"render">>, <<"new1">>, <<"old1">>, File2, 0, 4
            )
        ),
        {ok, _} = beamtalk_workspace_changelog:append(
            method_input(
                <<"Widget">>, <<"render">>, <<"new2">>, <<"old2">>, File2, 0, 4
            )
        ),
        AllPending = beamtalk_workspace_changelog:flushable_pending(),
        Sorted = lists:sort(
            fun(A, B) ->
                beamtalk_workspace_changelog:entry_seq(A) >
                    beamtalk_workspace_changelog:entry_seq(B)
            end,
            AllPending
        ),
        [_Survivor | Shadowed] = Sorted,
        ?assertEqual(1, length(Shadowed)),
        %% No survivor was renamed: the empty set must exclude the shadow.
        EmptyKeys = beamtalk_workspace_flush:renamed_target_keys([]),
        Kept = beamtalk_workspace_flush:filter_shadowed_by_survivor(Shadowed, EmptyKeys),
        ?assertEqual([], Kept)
    after
        beamtalk_test_proc:shutdown(Pid),
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

%%====================================================================
%% ADR 0082 Phase 4: flushKinds: filter
%%====================================================================
%% Each test sets up multiple ChangeEntries with mixed kinds and author_kinds,
%% calls `flush_kinds/1` with a Symbol set, and asserts that exactly the
%% matching entries were written to disk and the others remain pending.

flush_kinds_by_entry_kind(#{proj_dir := ProjDir}) ->
    %% One method-patch entry (`instance` kind) + one new-class entry.
    %% `flushKinds: #{#instance}` must write only the method patch.
    InstanceFile = filename:join([ProjDir, "src", "counter.bt"]),
    NewClassFile = filename:join([ProjDir, "src", "greeter.bt"]),
    Original = <<"Object subclass: Counter\n  value => 0\n">>,
    ok = file:write_file(InstanceFile, Original),
    {S, E, Old} = locate(Original, <<"value => 0\n">>),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>,
            <<"value">>,
            <<"value => 1\n">>,
            Old,
            list_to_binary(InstanceFile),
            S,
            E
        )
    ),
    NewSource = <<"Object subclass: Greeter\n  hi => 7\n">>,
    {ok, _} = beamtalk_workspace_changelog:append(
        new_class_input(<<"Greeter">>, NewSource, list_to_binary(NewClassFile))
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_kinds([instance]),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        %% The new-class file is NOT written because its kind is `'new-class'`.
        ?_assertEqual(false, filelib:is_regular(NewClassFile)),
        ?_assertEqual(
            {ok, <<"Object subclass: Counter\n  value => 1\n">>},
            file:read_file(InstanceFile)
        ),
        %% The new-class entry remains pending after a partial flush.
        ?_assertEqual(1, length(beamtalk_workspace_changelog:active_entries()))
    ].

flush_kinds_by_author_kind(#{proj_dir := ProjDir}) ->
    %% Two method patches against different files, one human-authored, one
    %% agent-authored. `flushKinds: #{#agent}` must write only the agent entry.
    HumanFile = filename:join([ProjDir, "src", "counter.bt"]),
    AgentFile = filename:join([ProjDir, "src", "widget.bt"]),
    Original1 = <<"Object subclass: Counter\n  value => 0\n">>,
    Original2 = <<"Object subclass: Widget\n  render => nil\n">>,
    ok = file:write_file(HumanFile, Original1),
    ok = file:write_file(AgentFile, Original2),
    {S1, E1, B1} = locate(Original1, <<"value => 0\n">>),
    {S2, E2, B2} = locate(Original2, <<"render => nil\n">>),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>,
            <<"value">>,
            <<"value => 1\n">>,
            B1,
            list_to_binary(HumanFile),
            S1,
            E1
        )
    ),
    AgentEntry = (method_input(
        <<"Widget">>,
        <<"render">>,
        <<"render => 42\n">>,
        B2,
        list_to_binary(AgentFile),
        S2,
        E2
    ))#{
        author_kind => agent, author => <<"agent-1">>
    },
    {ok, _} = beamtalk_workspace_changelog:append(AgentEntry),
    {ok, Summary} = beamtalk_workspace_flush:flush_kinds([agent]),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual({ok, Original1}, file:read_file(HumanFile)),
        ?_assertEqual(
            {ok, <<"Object subclass: Widget\n  render => 42\n">>},
            file:read_file(AgentFile)
        )
    ].

flush_kinds_combined_dimensions_intersect(#{proj_dir := ProjDir}) ->
    %% `flushKinds: #{#agent, #'new-class'}` must select only entries that are
    %% BOTH agent-authored AND new-class — a per-dimension AND of constraints.
    AgentInstanceFile = filename:join([ProjDir, "src", "counter.bt"]),
    HumanNewClassFile = filename:join([ProjDir, "src", "widget.bt"]),
    AgentNewClassFile = filename:join([ProjDir, "src", "greeter.bt"]),
    Original = <<"Object subclass: Counter\n  value => 0\n">>,
    ok = file:write_file(AgentInstanceFile, Original),
    {S, E, Old} = locate(Original, <<"value => 0\n">>),
    %% (1) Agent + instance — fails the new-class dimension.
    AgentInstance = (method_input(
        <<"Counter">>,
        <<"value">>,
        <<"value => 1\n">>,
        Old,
        list_to_binary(AgentInstanceFile),
        S,
        E
    ))#{
        author_kind => agent, author => <<"agent">>
    },
    {ok, _} = beamtalk_workspace_changelog:append(AgentInstance),
    %% (2) Human + new-class — fails the author-kind dimension.
    HumanNewSrc = <<"Object subclass: Widget\n  render => nil\n">>,
    HumanNewClass = (new_class_input(
        <<"Widget">>, HumanNewSrc, list_to_binary(HumanNewClassFile)
    ))#{
        author_kind => human, author => <<"human">>
    },
    {ok, _} = beamtalk_workspace_changelog:append(HumanNewClass),
    %% (3) Agent + new-class — passes both dimensions.
    AgentNewSrc = <<"Object subclass: Greeter\n  hi => 7\n">>,
    AgentNewClass = (new_class_input(
        <<"Greeter">>, AgentNewSrc, list_to_binary(AgentNewClassFile)
    ))#{
        author_kind => agent, author => <<"agent">>
    },
    {ok, _} = beamtalk_workspace_changelog:append(AgentNewClass),
    {ok, Summary} = beamtalk_workspace_flush:flush_kinds([agent, 'new-class']),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual(1, maps:get(newClasses, Summary)),
        ?_assertEqual({ok, Original}, file:read_file(AgentInstanceFile)),
        ?_assertEqual(false, filelib:is_regular(HumanNewClassFile)),
        ?_assertEqual({ok, AgentNewSrc}, file:read_file(AgentNewClassFile))
    ].

flush_kinds_empty_set_is_rejected(_Ctx) ->
    Result = beamtalk_workspace_flush:flush_kinds([]),
    [
        ?_assertMatch({error, #beamtalk_error{kind = type_error}}, Result)
    ].

flush_kinds_unknown_kind_is_rejected(_Ctx) ->
    Result = beamtalk_workspace_flush:flush_kinds([bogus, also_bogus]),
    [
        ?_assertMatch({error, #beamtalk_error{kind = type_error}}, Result)
    ].

%%====================================================================
%% Additional coverage: selector_not_found append path + filter shapes
%%====================================================================

%% A splice entry with span = undefined (the install hook recorded
%% `selector_not_found` — a brand-new method added live). flush must append the
%% new body after a blank-line separator rather than overwrite a span.
selector_not_found_appends_method(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    %% File already ends in a single trailing newline.
    Original = <<"Object subclass: Counter\n  value => 0\n">>,
    ok = file:write_file(File, Original),
    %% No span, no prev_source ⇒ append path.
    {ok, _} = beamtalk_workspace_changelog:append(
        append_method_input(
            <<"Counter">>, <<"step">>, <<"step => 1\n">>, list_to_binary(File)
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    {ok, Final} = file:read_file(File),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual([], maps:get(conflicts, Summary)),
        %% Trailing newlines collapse to one, then a blank line, then the body.
        ?_assertEqual(
            <<"Object subclass: Counter\n  value => 0\n\nstep => 1\n">>, Final
        )
    ].

%% The file has NO trailing newline: the class's last line gets one.
selector_not_found_appends_to_file_without_trailing_newline(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  value => 0">>,
    ok = file:write_file(File, Original),
    %% New body also has no trailing newline ⇒ ensure_trailing_newline adds one.
    {ok, _} = beamtalk_workspace_changelog:append(
        append_method_input(
            <<"Counter">>, <<"step">>, <<"step => 1">>, list_to_binary(File)
        )
    ),
    {ok, _Summary} = beamtalk_workspace_flush:flush(),
    {ok, Final} = file:read_file(File),
    [
        ?_assertEqual(
            <<"Object subclass: Counter\n  value => 0\n\nstep => 1\n">>, Final
        )
    ].

%% prepare_splice on a file that does not exist on disk ⇒ source_file_unreadable
%% conflict (the read fails with enoent).
source_file_unreadable_is_conflict(#{proj_dir := ProjDir}) ->
    %% Reference a file that was never written to disk.
    File = filename:join([ProjDir, "src", "missing.bt"]),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>,
            <<"value">>,
            <<"value => 1\n">>,
            <<"value => 0\n">>,
            list_to_binary(File),
            0,
            11
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    Conflicts = maps:get(conflicts, Summary),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assertEqual(1, length(Conflicts)),
        ?_assertEqual(<<"source_file_unreadable">>, maps:get(reason, hd(Conflicts)))
    ].

%% Filter by a class *object* (`{?BT_CLASS_OBJECT_TAG, 'Counter'}`):
%% normalise_filter reads the class name from the tuple and matches the entry's
%% class.
filter_by_class_object(#{proj_dir := ProjDir}) ->
    File1 = filename:join([ProjDir, "src", "counter.bt"]),
    File2 = filename:join([ProjDir, "src", "widget.bt"]),
    Original1 = <<"Object subclass: Counter\n  value => 0\n">>,
    Original2 = <<"Object subclass: Widget\n  render => nil\n">>,
    ok = file:write_file(File1, Original1),
    ok = file:write_file(File2, Original2),
    {S1, E1, B1} = locate(Original1, <<"value => 0\n">>),
    {S2, E2, B2} = locate(Original2, <<"render => nil\n">>),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>, <<"value">>, <<"value => 1\n">>, B1, list_to_binary(File1), S1, E1
        )
    ),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Widget">>, <<"render">>, <<"render => 42\n">>, B2, list_to_binary(File2), S2, E2
        )
    ),
    ClassObj = beamtalk_class_object:new('Counter'),
    {ok, Summary} = beamtalk_workspace_flush:flush(ClassObj),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual(
            {ok, <<"Object subclass: Counter\n  value => 1\n">>}, file:read_file(File1)
        ),
        ?_assertEqual({ok, Original2}, file:read_file(File2))
    ].

%% A `#beamtalk_object{}` whose class atom is NOT a class-object name (no
%% " class" suffix) is rejected with a structured error.
filter_by_class_object_non_class_is_error(_Ctx) ->
    NonClass = #beamtalk_object{class = plain_atom, class_mod = m, pid = self()},
    Result = beamtalk_workspace_flush:flush(NonClass),
    [
        ?_assertMatch({error, #beamtalk_error{kind = type_error}}, Result)
    ].

%% Filter by a selector Symbol (a lowercase atom): selects entries whose
%% selector matches, regardless of class.
filter_by_selector_symbol(#{proj_dir := ProjDir}) ->
    File1 = filename:join([ProjDir, "src", "counter.bt"]),
    File2 = filename:join([ProjDir, "src", "widget.bt"]),
    Original1 = <<"Object subclass: Counter\n  value => 0\n">>,
    Original2 = <<"Object subclass: Widget\n  render => nil\n">>,
    ok = file:write_file(File1, Original1),
    ok = file:write_file(File2, Original2),
    {S1, E1, B1} = locate(Original1, <<"value => 0\n">>),
    {S2, E2, B2} = locate(Original2, <<"render => nil\n">>),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>, <<"value">>, <<"value => 1\n">>, B1, list_to_binary(File1), S1, E1
        )
    ),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Widget">>, <<"render">>, <<"render => 42\n">>, B2, list_to_binary(File2), S2, E2
        )
    ),
    %% `render` is a lowercase atom ⇒ treated as a selector filter.
    {ok, Summary} = beamtalk_workspace_flush:flush(render),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual({ok, Original1}, file:read_file(File1)),
        ?_assertEqual(
            {ok, <<"Object subclass: Widget\n  render => 42\n">>}, file:read_file(File2)
        )
    ].

%% classify_kind(class) -> entry: exercise the `#class` entry-kind branch.
flush_kinds_by_class_entry_kind(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  value => 0\n">>,
    ok = file:write_file(File, Original),
    {S, E, Old} = locate(Original, <<"value => 0\n">>),
    %% A class-side method patch (kind => class).
    ClassEntry = (method_input(
        <<"Counter">>, <<"value">>, <<"value => 1\n">>, Old, list_to_binary(File), S, E
    ))#{
        kind => class
    },
    {ok, _} = beamtalk_workspace_changelog:append(ClassEntry),
    {ok, Summary} = beamtalk_workspace_flush:flush_kinds([class]),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual(
            {ok, <<"Object subclass: Counter\n  value => 1\n">>}, file:read_file(File)
        )
    ].

%% classify_kind('class-def') -> entry: exercise the `#'class-def'`
%% entry-kind branch and confirm the generic splice path (prepare_splice/
%% apply_splices/replacement_for) handles a no-selector, class-level entry
%% exactly like a method patch, purely at the flush layer.
%%
%% This test constructs a synthetic flushable entry directly (bypassing the
%% loader) so the flush layer's own `'class-def'` handling has focused
%% coverage independent of `beamtalk_repl_loader`'s classification logic.
%% The real entries are covered by `beamtalk_repl_loader_redefine_tests`.
flush_kinds_by_class_def_entry_kind(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"/// Doc.\nObject subclass: Counter\n  state: value = 0\n">>,
    ok = file:write_file(File, Original),
    {S, E, Old} = locate(Original, <<"Object subclass: Counter\n  state: value = 0\n">>),
    ClassDefEntry = class_def_input(
        <<"Counter">>,
        <<"Object subclass: Counter\n  state: value = 1\n">>,
        Old,
        list_to_binary(File),
        S,
        E
    ),
    {ok, _} = beamtalk_workspace_changelog:append(ClassDefEntry),
    {ok, Summary} = beamtalk_workspace_flush:flush_kinds(['class-def']),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual(
            {ok, <<"/// Doc.\nObject subclass: Counter\n  state: value = 1\n">>},
            file:read_file(File)
        )
    ].

%% classify_kind(human) -> author: exercise the `#human` author-kind branch.
flush_kinds_by_human_author_kind(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  value => 0\n">>,
    ok = file:write_file(File, Original),
    {S, E, Old} = locate(Original, <<"value => 0\n">>),
    %% method_input defaults author_kind => human.
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>, <<"value">>, <<"value => 1\n">>, Old, list_to_binary(File), S, E
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_kinds([human]),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual(
            {ok, <<"Object subclass: Counter\n  value => 1\n">>}, file:read_file(File)
        )
    ].

%% Dictionary filter where the file value is a *list* (string), not a binary.
filter_dict_with_list_file(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  value => 0\n">>,
    ok = file:write_file(File, Original),
    {S, E, Old} = locate(Original, <<"value => 0\n">>),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>, <<"value">>, <<"value => 1\n">>, Old, list_to_binary(File), S, E
        )
    ),
    %% file => File as a *string* (list of chars), not a binary.
    {ok, Summary} = beamtalk_workspace_flush:flush(#{file => File}),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual(
            {ok, <<"Object subclass: Counter\n  value => 1\n">>}, file:read_file(File)
        )
    ].

%% Dictionary filter missing the `file` key is rejected.
filter_dict_missing_file_key_is_error(_Ctx) ->
    Result = beamtalk_workspace_flush:flush(#{not_file => <<"x">>}),
    [
        ?_assertMatch({error, #beamtalk_error{kind = type_error}}, Result)
    ].

%% A lowercase atom that is not a class name is treated as a selector — with no
%% matching entries the flush is an empty (but successful) no-op.
filter_non_class_object_atom_lowercase_is_selector(_Ctx) ->
    {ok, Summary} = beamtalk_workspace_flush:flush(someselector),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assertEqual([], maps:get(conflicts, Summary))
    ].

%% A filter that is neither class/symbol/binary/map/object is rejected.
bad_filter_type_is_error(_Ctx) ->
    Result = beamtalk_workspace_flush:flush(12345),
    [
        ?_assertMatch({error, #beamtalk_error{kind = type_error}}, Result)
    ].

%% flush_kinds/1 with a non-list argument is rejected.
flush_kinds_non_list_is_error(_Ctx) ->
    Result = beamtalk_workspace_flush:flush_kinds(not_a_list),
    [
        ?_assertMatch({error, #beamtalk_error{kind = type_error}}, Result)
    ].

%% flush_kinds/1 with a non-Symbol element (e.g. a binary) is rejected.
flush_kinds_non_symbol_element_is_error(_Ctx) ->
    Result = beamtalk_workspace_flush:flush_kinds([<<"instance">>]),
    [
        ?_assertMatch({error, #beamtalk_error{kind = type_error}}, Result)
    ].

%% Filter by a binary class name (the `normalise_filter(Bin)` clause).
filter_by_binary_class_name(#{proj_dir := ProjDir}) ->
    File1 = filename:join([ProjDir, "src", "counter.bt"]),
    File2 = filename:join([ProjDir, "src", "widget.bt"]),
    Original1 = <<"Object subclass: Counter\n  value => 0\n">>,
    Original2 = <<"Object subclass: Widget\n  render => nil\n">>,
    ok = file:write_file(File1, Original1),
    ok = file:write_file(File2, Original2),
    {S1, E1, B1} = locate(Original1, <<"value => 0\n">>),
    {S2, E2, B2} = locate(Original2, <<"render => nil\n">>),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>, <<"value">>, <<"value => 1\n">>, B1, list_to_binary(File1), S1, E1
        )
    ),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Widget">>, <<"render">>, <<"render => 42\n">>, B2, list_to_binary(File2), S2, E2
        )
    ),
    %% Pass the class name as a binary directly.
    {ok, Summary} = beamtalk_workspace_flush:flush(<<"Counter">>),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual(
            {ok, <<"Object subclass: Counter\n  value => 1\n">>}, file:read_file(File1)
        ),
        ?_assertEqual({ok, Original2}, file:read_file(File2))
    ].

%% The class is no longer in its file (here the file is empty): there is no place
%% for the method, and nothing is written.
append_into_empty_file(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "empty.bt"]),
    ok = file:write_file(File, <<>>),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        append_method_input(
            <<"Empty">>, <<"go">>, <<"go => 1\n">>, list_to_binary(File)
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    [
        ?_assertMatch(
            [#{reason := <<"external_edit">>, seqs := [Seq]}], maps:get(conflicts, Summary)
        ),
        ?_assertEqual({ok, <<>>}, file:read_file(File)),
        ?_assertNot(entry_flushed(Seq))
    ].

%% BT-6940: whatever an entry holds, a flush does not turn a file that compiles into
%% one that does not. The entry stays pending and the file keeps its bytes.
splice_that_would_break_the_file_is_conflict(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  value => 0\n">>,
    ok = file:write_file(File, Original),
    {S, E, Old} = locate(Original, <<"value => 0\n">>),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>, <<"value">>, <<"value => (\n">>, Old, list_to_binary(File), S, E
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assertMatch(
            [#{reason := <<"result_does_not_parse">>, seqs := [Seq]}],
            maps:get(conflicts, Summary)
        ),
        ?_assertEqual({ok, Original}, file:read_file(File)),
        ?_assertNot(entry_flushed(Seq)),
        ?_assertNot(has_staging_file(File))
    ].

%% Without the compiler a flush cannot tell whether the file stays whole: it says so,
%% writes nothing and keeps the edit for the next flush.
flush_without_the_compiler_writes_nothing(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  value => 0\n">>,
    ok = file:write_file(File, Original),
    {S, E, Old} = locate(Original, <<"value => 0\n">>),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>, <<"value">>, <<"value => 1\n">>, Old, list_to_binary(File), S, E
        )
    ),
    ok = beamtalk_test_boot:no_compiler(),
    Result =
        try
            beamtalk_workspace_flush:flush()
        after
            ok = beamtalk_test_boot:compiler()
        end,
    {ok, After} = file:read_file(File),
    Pending = not entry_flushed(Seq),
    {error, #beamtalk_error{message = {beamtalk_string, Message}}} = Result,
    {ok, Retry} = beamtalk_workspace_flush:flush(),
    [
        ?_assertMatch({error, #beamtalk_error{kind = flush_io_error}}, Result),
        ?_assertNotEqual(
            nomatch,
            string:find(
                Message,
                <<"Compiler server is not available. Nothing was written; the edits are still pending">>
            )
        ),
        ?_assertEqual(Original, After),
        ?_assert(Pending),
        ?_assertNot(has_staging_file(File)),
        ?_assertEqual(1, maps:get(flushed, Retry))
    ].

%% The same for a new class: no file is made.
new_class_that_does_not_parse_is_conflict(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "greeter.bt"]),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        new_class_input(
            <<"Greeter">>, <<"Object subclass: Greeter\n  hi => (\n">>, list_to_binary(File)
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    [
        ?_assertMatch(
            [#{reason := <<"result_does_not_parse">>, seqs := [Seq]}],
            maps:get(conflicts, Summary)
        ),
        ?_assertEqual({error, enoent}, file:read_file(File)),
        ?_assertNot(entry_flushed(Seq))
    ].

%% A file that did not parse before the flush is not the edit's fault; the edit is
%% still written.
splice_into_a_broken_file_is_written(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  value => 0\n\n  other => (\n">>,
    ok = file:write_file(File, Original),
    {S, E, Old} = locate(Original, <<"value => 0\n">>),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>, <<"value">>, <<"value => 1\n">>, Old, list_to_binary(File), S, E
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    [
        ?_assertEqual([], maps:get(conflicts, Summary)),
        ?_assertEqual(
            {ok, <<"Object subclass: Counter\n  value => 1\n\n  other => (\n">>},
            file:read_file(File)
        )
    ].

%% One file with both a span-based splice entry AND a span=undefined appended
%% method entry. Both positions are offsets in the file as it was; the later one is
%% applied first.
mixed_span_and_appended_method_in_one_file(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  value => 0\n">>,
    ok = file:write_file(File, Original),
    {S, E, Old} = locate(Original, <<"value => 0\n">>),
    %% Splice entry (has a span).
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>, <<"value">>, <<"value => 9\n">>, Old, list_to_binary(File), S, E
        )
    ),
    %% Appended-method entry against the same file (no span).
    {ok, _} = beamtalk_workspace_changelog:append(
        append_method_input(
            <<"Counter">>, <<"step">>, <<"step => 1\n">>, list_to_binary(File)
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    {ok, Final} = file:read_file(File),
    [
        ?_assertEqual(2, maps:get(flushed, Summary)),
        ?_assertEqual([], maps:get(conflicts, Summary)),
        %% The span splice replaced `value => 0`, and the new method follows the
        %% class's last one after a blank line.
        ?_assertEqual(
            <<"Object subclass: Counter\n  value => 9\n\nstep => 1\n">>, Final
        )
    ].

%% When the recorded patch body in sources/ is unreadable (deleted out from
%% under us), flush surfaces a hard {error, #beamtalk_error{}} via
%% source_body_error/2. Exercise the append (span=undefined)
%% path so read_source_body is the first read that fails.
missing_source_body_is_hard_error(#{workspace_id := WsId, proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    ok = file:write_file(File, <<"Object subclass: Counter\n">>),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        append_method_input(
            <<"Counter">>, <<"step">>, <<"step => 1\n">>, list_to_binary(File)
        )
    ),
    %% Delete the recorded source body so read_source_body/1 fails with enoent.
    ChangesDir = beamtalk_workspace_changelog_log:changes_dir(WsId),
    SourceBody = filename:join([ChangesDir, "sources", source_ref_name(Seq, "-source.bt")]),
    ok = file:delete(SourceBody),
    Result = beamtalk_workspace_flush:flush(),
    [
        ?_assertMatch({error, #beamtalk_error{kind = source_body_unreadable}}, Result)
    ].

%% When the recorded *prior* body in sources/ is unreadable, a span splice
%% surfaces a hard {error, #beamtalk_error{}} via prev_source_error/2.
missing_prev_source_body_is_hard_error(#{workspace_id := WsId, proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  value => 0\n">>,
    ok = file:write_file(File, Original),
    {Start, End, OldBody} = locate(Original, <<"value => 0\n">>),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>,
            <<"value">>,
            <<"value => 1\n">>,
            OldBody,
            list_to_binary(File),
            Start,
            End
        )
    ),
    %% Delete the recorded prev body so read_prev_source_body/1 fails.
    ChangesDir = beamtalk_workspace_changelog_log:changes_dir(WsId),
    PrevBody = filename:join([ChangesDir, "sources", source_ref_name(Seq, "-prev.bt")]),
    ok = file:delete(PrevBody),
    Result = beamtalk_workspace_flush:flush(),
    [
        ?_assertMatch({error, #beamtalk_error{kind = prev_source_unreadable}}, Result)
    ].

%%====================================================================
%% ADR 0112 / ADR 0113 Phase 2 — flush must not
%% resurrect a removed method, and 'remove-method' is Tier 1
%%====================================================================

%% Regression for the flush-side of ADR 0112's required fix: an older,
%% never-flushed patch (P1) to `Counter >> #foo` and a later `'remove-method'`
%% entry (R1, same `(class, selector, side)` target, higher seq) from
%% `Counter removeSelector: #foo` must shadow correctly — P1 must NOT be
%% spliced back onto disk.
%%
%% ADR 0113 Phase 2 reclassified `'remove-method'` as Tier 1 (no gate,
%% unblocking the ADR 0112-era backlog per the ADR's *Migration Path*):
%% `shadow_duplicates/1` sees both entries, correctly picks R1 (higher seq)
%% as the survivor for the target, and `flush/0` now actually excises R1's
%% recorded span — mechanically identical to a patch whose new body is empty.
%% The net effect: the file loses the `foo` method entirely (neither P1's
%% stale body nor any trace of the original survives), and *both* entries are
%% marked flushed — R1 as the applied survivor, P1 as the shadow whose
%% survivor reached disk.
flush_does_not_resurrect_removed_method_with_stale_patch(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  foo => 1\n">>,
    ok = file:write_file(File, Original),
    {Start, End, OldBody} = locate(Original, <<"foo => 1\n">>),
    %% P1: `Counter compile: #foo source: "^ 2"` (durable, flushable) — never
    %% flushed before the removal below.
    {ok, Seq0} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>, <<"foo">>, <<"foo => 2\n">>, OldBody, list_to_binary(File), Start, End
        )
    ),
    %% R1: `Counter removeSelector: #foo`, logged after P1 (higher seq), same
    %% (class, selector, side) target.
    {ok, Seq1} = beamtalk_workspace_changelog:append(
        remove_method_input(
            <<"Counter">>, <<"foo">>, instance, list_to_binary(File), Start, End, OldBody
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    {ok, Final} = file:read_file(File),
    [
        %% The span is excised — P1's stale body was never spliced back in,
        %% and R1's removal is now actually applied (Tier 1, no gate). The
        %% splice is a mechanical byte excision (no reformatting): the
        %% method's leading two-space indent is left behind.
        ?_assertEqual(<<"Object subclass: Counter\n  ">>, Final),
        ?_assertEqual(nomatch, binary:match(Final, <<"foo => 2">>)),
        ?_assertEqual(nomatch, binary:match(Final, <<"foo => 1">>)),
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual([list_to_binary(File)], maps:get(files, Summary)),
        %% Both entries are marked flushed: R1 (the applied survivor) and P1
        %% (the shadow whose survivor's removal did reach disk this time).
        ?_assert(entry_flushed(Seq0)),
        ?_assert(entry_flushed(Seq1))
    ].

%%====================================================================
%% ADR 0113 Phase 2 — destructive-tier flush
%%====================================================================

%% Tier 1: a bare `remove-method` entry now excises its recorded span under
%% ordinary `flush/0`, with no gate — the entry is marked flushed and the
%% method text is gone, but the rest of the file is untouched.
remove_method_flushes_under_ordinary_flush_with_no_gate(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  foo => 1\n  bar => 2\n">>,
    ok = file:write_file(File, Original),
    {Start, End, OldBody} = locate(Original, <<"foo => 1\n">>),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        remove_method_input(
            <<"Counter">>, <<"foo">>, instance, list_to_binary(File), Start, End, OldBody
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    {ok, Final} = file:read_file(File),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual([], maps:get(skipped, Summary)),
        ?_assertEqual([], maps:get(conflicts, Summary)),
        ?_assertEqual(nomatch, binary:match(Final, <<"foo => 1">>)),
        ?_assertNotEqual(nomatch, binary:match(Final, <<"bar => 2">>)),
        ?_assert(entry_flushed(Seq))
    ].

%% Tier 2: an ordinary `flush/0` never applies a pending `remove-class`
%% entry — it is reported `skipped: destructive` and the file (and the entry)
%% are left untouched.
remove_class_flush_without_confirm_is_skipped_destructive(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  foo => 1\n">>,
    ok = file:write_file(File, Original),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        remove_class_input(<<"Counter">>, Original, list_to_binary(File))
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    Skipped = maps:get(skipped, Summary),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assertEqual(1, length(Skipped)),
        ?_assertEqual(<<"destructive">>, maps:get(reason, hd(Skipped))),
        ?_assertEqual(Seq, maps:get(seq, hd(Skipped))),
        ?_assertEqual(<<"Counter">>, maps:get(class, hd(Skipped))),
        ?_assertEqual({ok, Original}, file:read_file(File)),
        ?_assertNot(entry_flushed(Seq))
    ].

%% `flush_including_destructive/0` applies a pending `remove-class` entry:
%% the file is deleted, no `.tmp`/`.tmp-delete-*` artefact is left behind, and
%% the entry is marked flushed.
remove_class_flush_including_destructive_deletes_file(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  foo => 1\n">>,
    ok = file:write_file(File, Original),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        remove_class_input(<<"Counter">>, Original, list_to_binary(File))
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual(1, maps:get(removedClasses, Summary)),
        ?_assertEqual([], maps:get(skipped, Summary)),
        ?_assertEqual([], maps:get(conflicts, Summary)),
        ?_assertEqual([list_to_binary(File)], maps:get(files, Summary)),
        ?_assertEqual(false, filelib:is_regular(File)),
        ?_assertEqual([], filelib:wildcard(File ++ ".tmp-delete-*")),
        ?_assert(entry_flushed(Seq))
    ].

%% `flush: aClass confirmDestructive: true` applies Tier 2 scoped to that class.
remove_class_flush_two_confirm_true_deletes_file(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  foo => 1\n">>,
    ok = file:write_file(File, Original),
    {ok, _Seq} = beamtalk_workspace_changelog:append(
        remove_class_input(<<"Counter">>, Original, list_to_binary(File))
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush('Counter', true),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual(false, filelib:is_regular(File))
    ].

%% `flush: aClass confirmDestructive: false` is equivalent to `flush: aClass`
%% — the Tier 2 entry is still withheld and reported skipped.
remove_class_flush_two_confirm_false_is_skipped(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  foo => 1\n">>,
    ok = file:write_file(File, Original),
    {ok, _Seq} = beamtalk_workspace_changelog:append(
        remove_class_input(<<"Counter">>, Original, list_to_binary(File))
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush('Counter', false),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assertEqual(1, length(maps:get(skipped, Summary))),
        ?_assertEqual(true, filelib:is_regular(File))
    ].

%% `flush: #'remove-class' confirmDestructive: true` — the bare-symbol form of
%% `flush:confirmDestructive:` — filters on kind, not selector (a `'remove-class'`
%% entry's selector is always null, so matching on entry_selector/1 would
%% silently match zero entries and report `flushed: 0` with nothing skipped).
filter_by_remove_class_selector(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  foo => 1\n">>,
    ok = file:write_file(File, Original),
    {ok, _Seq} = beamtalk_workspace_changelog:append(
        remove_class_input(<<"Counter">>, Original, list_to_binary(File))
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush('remove-class', true),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual(false, filelib:is_regular(File))
    ].

%% `flush: #'remove-method'` (Tier 1, no confirm needed) filters on kind, not
%% selector — unlike `'new-class'`/`'remove-class'`, a `'remove-method'` entry
%% carries the real removed selector (here `#foo`, not `#'remove-method'`), so
%% this specifically guards against re-introducing an `entry_selector/1`
%% match that would only work by the atom-name coincidence, never in practice.
filter_by_remove_method_selector(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  foo => 1\n">>,
    ok = file:write_file(File, Original),
    {Start, End, OldBody} = locate(Original, <<"foo => 1\n">>),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        remove_method_input(
            <<"Counter">>, <<"foo">>, instance, list_to_binary(File), Start, End, OldBody
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush('remove-method'),
    {ok, Final} = file:read_file(File),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual(nomatch, binary:match(Final, <<"foo => 1">>)),
        ?_assert(entry_flushed(Seq))
    ].

%% `flush: #'rename-class' confirmDestructive: true` — the
%% bare-symbol form — filters on kind, not selector, mirroring
%% `filter_by_remove_class_selector/1`. A `'rename-class'` entry's selector is
%% always null, so matching on `entry_selector/1` would silently match zero
%% entries.
filter_by_rename_class_selector(#{proj_dir := ProjDir}) ->
    OldPath = filename:join([ProjDir, "src", "counter.bt"]),
    NewPath = filename:join([ProjDir, "src", "accumulator.bt"]),
    OldSource = <<"Object subclass: Counter\n">>,
    ok = file:write_file(OldPath, OldSource),
    {DeclStart, DeclEnd, _} = locate(OldSource, <<"Counter">>),
    DeclSite = rename_site(
        list_to_binary(OldPath), DeclStart, DeclEnd, <<"Accumulator">>, <<"Counter">>
    ),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Accumulator">>,
            <<"Counter">>,
            list_to_binary(OldPath),
            list_to_binary(NewPath),
            [DeclSite]
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush('rename-class', true),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual(false, filelib:is_regular(OldPath)),
        ?_assert(entry_flushed(Seq))
    ].

%% `flush: #'rename-method' confirmDestructive: true` filters
%% on kind, not selector — unlike `'rename-class'`, a `'rename-method'` entry
%% carries the real new selector (here `#incrementBy`, not
%% `#'rename-method'`), guarding against re-introducing an `entry_selector/1`
%% match that would only work by atom-name coincidence.
filter_by_rename_method_selector(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Source = <<"Object subclass: Counter\n  increment => self.value := self.value + 1\n">>,
    ok = file:write_file(File, Source),
    {DefStart, DefEnd, _} = locate(Source, <<"increment">>),
    DefSite = rename_site(
        list_to_binary(File), DefStart, DefEnd, <<"incrementBy">>, <<"increment">>
    ),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        rename_method_input(
            <<"Counter">>, <<"incrementBy">>, <<"increment">>, instance, [DefSite], []
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush('rename-method', true),
    {ok, Final} = file:read_file(File),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual(nomatch, binary:match(Final, <<"increment =>">>)),
        ?_assert(entry_flushed(Seq))
    ].

%% `flushKinds: #{#'remove-class'}` (no confirm) leaves the destructive entry
%% pending — `confirmDestructive` composes as an independent filter dimension,
%% not implied by selecting the kind.
flush_kinds_remove_class_requires_confirm(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  foo => 1\n">>,
    ok = file:write_file(File, Original),
    {ok, _Seq} = beamtalk_workspace_changelog:append(
        remove_class_input(<<"Counter">>, Original, list_to_binary(File))
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_kinds(['remove-class']),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assertEqual(1, length(maps:get(skipped, Summary))),
        ?_assertEqual(true, filelib:is_regular(File))
    ].

%% `flushKinds: #{#'remove-class'} confirmDestructive: true` applies it.
flush_kinds_remove_class_with_confirm_deletes_file(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  foo => 1\n">>,
    ok = file:write_file(File, Original),
    {ok, _Seq} = beamtalk_workspace_changelog:append(
        remove_class_input(<<"Counter">>, Original, list_to_binary(File))
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_kinds(['remove-class'], true),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual(1, maps:get(removedClasses, Summary)),
        ?_assertEqual(false, filelib:is_regular(File))
    ].

%% `flushKinds: #{#'rename-class'}` (no confirm) leaves the destructive
%% rename entry pending, exactly like `#'remove-class'` above.
%% `classify_kind('rename-class')` must not fall through to `unknown`
%% (which would raise `unknown_kind_error` instead of scoping).
flush_kinds_rename_class_requires_confirm(#{proj_dir := ProjDir}) ->
    OldPath = filename:join([ProjDir, "src", "counter.bt"]),
    NewPath = filename:join([ProjDir, "src", "accumulator.bt"]),
    OldSource = <<"Object subclass: Counter\n">>,
    ok = file:write_file(OldPath, OldSource),
    {DeclStart, DeclEnd, _} = locate(OldSource, <<"Counter">>),
    DeclSite = rename_site(
        list_to_binary(OldPath), DeclStart, DeclEnd, <<"Accumulator">>, <<"Counter">>
    ),
    {ok, _Seq} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Accumulator">>,
            <<"Counter">>,
            list_to_binary(OldPath),
            list_to_binary(NewPath),
            [DeclSite]
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_kinds(['rename-class']),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assertEqual(1, length(maps:get(skipped, Summary))),
        ?_assertEqual(true, filelib:is_regular(OldPath)),
        ?_assertEqual(false, filelib:is_regular(NewPath))
    ].

%% `flushKinds: #{#'rename-class'} confirmDestructive: true` applies it,
%% scoped correctly to the rename-class entry — moving the file and
%% rewriting its declaration.
flush_kinds_rename_class_with_confirm_moves_file(#{proj_dir := ProjDir}) ->
    OldPath = filename:join([ProjDir, "src", "counter.bt"]),
    NewPath = filename:join([ProjDir, "src", "accumulator.bt"]),
    OldSource = <<"Object subclass: Counter\n">>,
    ok = file:write_file(OldPath, OldSource),
    {DeclStart, DeclEnd, _} = locate(OldSource, <<"Counter">>),
    DeclSite = rename_site(
        list_to_binary(OldPath), DeclStart, DeclEnd, <<"Accumulator">>, <<"Counter">>
    ),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Accumulator">>,
            <<"Counter">>,
            list_to_binary(OldPath),
            list_to_binary(NewPath),
            [DeclSite]
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_kinds(['rename-class'], true),
    {ok, NewBody} = file:read_file(NewPath),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual([], maps:get(skipped, Summary)),
        ?_assertEqual(false, filelib:is_regular(OldPath)),
        ?_assertEqual(<<"Object subclass: Accumulator\n">>, NewBody),
        ?_assert(entry_flushed(Seq))
    ].

%% `flushKinds: #{#'rename-method'}` (no confirm) leaves the destructive
%% rename entry pending, mirroring `flush_kinds_rename_class_requires_confirm/1`.
flush_kinds_rename_method_requires_confirm(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Source = <<"Object subclass: Counter\n  increment => self.value := self.value + 1\n">>,
    ok = file:write_file(File, Source),
    {DefStart, DefEnd, _} = locate(Source, <<"increment">>),
    DefSite = rename_site(
        list_to_binary(File), DefStart, DefEnd, <<"incrementBy">>, <<"increment">>
    ),
    {ok, _Seq} = beamtalk_workspace_changelog:append(
        rename_method_input(
            <<"Counter">>, <<"incrementBy">>, <<"increment">>, instance, [DefSite], []
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_kinds(['rename-method']),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assertEqual(1, length(maps:get(skipped, Summary))),
        ?_assertEqual({ok, Source}, file:read_file(File))
    ].

%% `flushKinds: #{#'rename-method'} confirmDestructive: true` applies it,
%% scoped correctly to the rename-method entry — rewriting the definition site.
flush_kinds_rename_method_with_confirm_rewrites(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Source = <<"Object subclass: Counter\n  increment => self.value := self.value + 1\n">>,
    ok = file:write_file(File, Source),
    {DefStart, DefEnd, _} = locate(Source, <<"increment">>),
    DefSite = rename_site(
        list_to_binary(File), DefStart, DefEnd, <<"incrementBy">>, <<"increment">>
    ),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        rename_method_input(
            <<"Counter">>, <<"incrementBy">>, <<"increment">>, instance, [DefSite], []
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_kinds(['rename-method'], true),
    {ok, Final} = file:read_file(File),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual([], maps:get(skipped, Summary)),
        ?_assertEqual(
            <<"Object subclass: Counter\n  incrementBy => self.value := self.value + 1\n">>,
            Final
        ),
        ?_assert(entry_flushed(Seq))
    ].

%% External-edit conflict table (ADR 0113): the target file was already
%% deleted externally before this flush ran. Phase A's `stat` fails with no
%% matching staged file, so this is a soft success — the entry is pruned
%% without any further disk I/O.
remove_class_already_gone_is_soft_success(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  foo => 1\n">>,
    ok = file:write_file(File, Original),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        remove_class_input(<<"Counter">>, Original, list_to_binary(File))
    ),
    %% Something else (git, another tool) deletes the file before flush runs.
    ok = file:delete(File),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual([], maps:get(conflicts, Summary)),
        ?_assertEqual(false, filelib:is_regular(File)),
        ?_assert(entry_flushed(Seq))
    ].

%% BT-4859: whole-class entries (`new-class`, `class-def`, `remove-class`)
%% carry no selector. Flush must key them by kind (the changelog's
%% `shadow_key/1`), so a later `class-def`/`remove-class` never shadows an
%% older, still-pending `new-class` for the same class.
new_class_not_shadowed_by_later_class_def(#{proj_dir := ProjDir}) ->
    File = list_to_binary(filename:join([ProjDir, "src", "greeter.bt"])),
    {ok, NewSeq} = beamtalk_workspace_changelog:append(
        new_class_input(<<"Greeter">>, <<"Object subclass: Greeter\n">>, File)
    ),
    {ok, DefSeq} = beamtalk_workspace_changelog:append(
        class_def_input(<<"Greeter">>, <<"Object subclass: Greeter\n">>, <<>>, File, 0, 0)
    ),
    {Applied, Shadowed} = beamtalk_workspace_flush:shadow_duplicates(
        beamtalk_workspace_changelog:entries()
    ),
    Seqs = fun(Es) -> [beamtalk_workspace_changelog:entry_seq(E) || E <- Es] end,
    [
        ?_assertEqual([NewSeq, DefSeq], Seqs(Applied)),
        ?_assertEqual([], Shadowed)
    ].

new_class_not_shadowed_by_later_remove_class(#{proj_dir := ProjDir}) ->
    File = list_to_binary(filename:join([ProjDir, "src", "greeter.bt"])),
    Src = <<"Object subclass: Greeter\n">>,
    {ok, NewSeq} = beamtalk_workspace_changelog:append(new_class_input(<<"Greeter">>, Src, File)),
    {ok, RemSeq} = beamtalk_workspace_changelog:append(
        remove_class_input(<<"Greeter">>, Src, File)
    ),
    {Applied, Shadowed} = beamtalk_workspace_flush:shadow_duplicates(
        beamtalk_workspace_changelog:entries()
    ),
    Seqs = fun(Es) -> [beamtalk_workspace_changelog:entry_seq(E) || E <- Es] end,
    [
        ?_assertEqual([NewSeq, RemSeq], Seqs(Applied)),
        ?_assertEqual([], Shadowed)
    ].

%% Flush shadowing and the pending-changes view share one key function.
flush_shadow_key_agrees_with_changelog(#{proj_dir := ProjDir}) ->
    File = list_to_binary(filename:join([ProjDir, "src", "greeter.bt"])),
    {ok, _} = beamtalk_workspace_changelog:append(
        new_class_input(<<"Greeter">>, <<"Object subclass: Greeter\n">>, File)
    ),
    {ok, _} = beamtalk_workspace_changelog:append(
        remove_class_input(<<"Greeter">>, <<"Object subclass: Greeter\n">>, File)
    ),
    {_, Shadowed} = beamtalk_workspace_flush:shadow_duplicates(
        beamtalk_workspace_changelog:entries()
    ),
    Views = beamtalk_workspace_changelog_views:change_entries(),
    ViewShadowed = [V || V <- Views, maps:get(shadowed, V) =:= true],
    [?_assertEqual([], Shadowed), ?_assertEqual([], ViewShadowed)].

%% Defensive: a `remove-class` entry sharing a `sourceFile` group with an
%% un-shadowed patch (different target_key — the removal's own key has no
%% selector) surfaces as a conflict rather than writing a patch to a file
%% about to be deleted. Both entries stay pending.
remove_class_mixed_with_patch_is_conflict(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  foo => 1\n">>,
    ok = file:write_file(File, Original),
    {Start, End, OldBody} = locate(Original, <<"foo => 1\n">>),
    {ok, PatchSeq} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>, <<"foo">>, <<"foo => 2\n">>, OldBody, list_to_binary(File), Start, End
        )
    ),
    {ok, RemoveSeq} = beamtalk_workspace_changelog:append(
        remove_class_input(<<"Counter">>, Original, list_to_binary(File))
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    Conflicts = maps:get(conflicts, Summary),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assertEqual(1, length(Conflicts)),
        ?_assertEqual(<<"mixed_remove_class_and_splice">>, maps:get(reason, hd(Conflicts))),
        ?_assertEqual({ok, Original}, file:read_file(File)),
        ?_assertNot(entry_flushed(PatchSeq)),
        ?_assertNot(entry_flushed(RemoveSeq))
    ].

%% Delete atomicity, abort path: a Phase A conflict on an unrelated file
%% aborts the whole flush, including the remove-class entry whose own Phase A
%% step (the stage-rename) already succeeded. The abort must restore the
%% staged file to its original location — never leave it stuck as
%% `.tmp-delete-*`, and never proceed to the unlink.
remove_class_abort_restores_staged_file_on_other_file_conflict(#{proj_dir := ProjDir}) ->
    File1 = filename:join([ProjDir, "src", "counter.bt"]),
    File2 = filename:join([ProjDir, "src", "widget.bt"]),
    Original1 = <<"Object subclass: Counter\n  foo => 1\n">>,
    Original2 = <<"Object subclass: Widget\n  render => nil\n">>,
    ok = file:write_file(File1, Original1),
    ok = file:write_file(File2, Original2),
    {ok, RemoveSeq} = beamtalk_workspace_changelog:append(
        remove_class_input(<<"Counter">>, Original1, list_to_binary(File1))
    ),
    {S2, E2, B2} = locate(Original2, <<"render => nil\n">>),
    {ok, PatchSeq} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Widget">>, <<"render">>, <<"render => 42\n">>, B2, list_to_binary(File2), S2, E2
        )
    ),
    %% External edit on File2 so its Phase A conflicts.
    ok = file:write_file(File2, <<"Object subclass: Widget\n  render => '!'\n">>),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    Conflicts = maps:get(conflicts, Summary),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assert(length(Conflicts) >= 1),
        %% File1 is restored — the remove-class entry's stage-rename was
        %% undone, not left as a stray `.tmp-delete-*` file.
        ?_assertEqual({ok, Original1}, file:read_file(File1)),
        ?_assertEqual([], filelib:wildcard(File1 ++ ".tmp-delete-*")),
        ?_assertNot(entry_flushed(RemoveSeq)),
        ?_assertNot(entry_flushed(PatchSeq))
    ].

%% Delete atomicity, crash-recovery path (ADR 0113 required EUnit coverage):
%% simulate a crash between Phase A's stage-rename and Phase B's unlink by
%% performing the rename a real flush attempt would have done, then calling
%% flush again. Phase A must recognise the staged file matching this entry's
%% own epoch/seq and resume directly at the unlink, rather than treating the
%% missing original path as an external deletion.
remove_class_staged_delete_crash_recovery(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Original = <<"Object subclass: Counter\n  foo => 1\n">>,
    ok = file:write_file(File, Original),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        remove_class_input(<<"Counter">>, Original, list_to_binary(File))
    ),
    [Entry] = beamtalk_workspace_changelog:flushable_pending(),
    Epoch = beamtalk_workspace_changelog:entry_epoch(Entry),
    StagedPath = beamtalk_workspace_flush:delete_staging_path(File, Epoch, Seq),
    %% Perform the Phase A stage-rename a real flush attempt would have done,
    %% then stop — no unlink, no mark_flushed. This is the "crash between the
    %% two phases" scenario from the ADR's delete-atomicity table.
    ok = file:rename(File, StagedPath),
    ?assertEqual(false, filelib:is_regular(File)),
    ?assertEqual(true, filelib:is_regular(StagedPath)),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual([], maps:get(conflicts, Summary)),
        ?_assertEqual(false, filelib:is_regular(File)),
        ?_assertEqual(false, filelib:is_regular(StagedPath)),
        ?_assert(entry_flushed(Seq))
    ].

%%====================================================================
%% Tests — rename-class multi-file destructive flush (ADR 0114)
%%====================================================================

%% Tier 2 gating, mirroring `remove_class_flush_without_confirm_is_skipped_
%% destructive/1`: an ordinary `flush/0` never applies a pending
%% `rename-class` entry — neither `old_path` nor `new_path` is touched.
rename_class_flush_without_confirm_is_skipped_destructive(#{proj_dir := ProjDir}) ->
    OldPath = filename:join([ProjDir, "src", "counter.bt"]),
    NewPath = filename:join([ProjDir, "src", "accumulator.bt"]),
    OldSource = <<"Object subclass: Counter\n">>,
    ok = file:write_file(OldPath, OldSource),
    {DeclStart, DeclEnd, _} = locate(OldSource, <<"Counter">>),
    DeclSite = rename_site(
        list_to_binary(OldPath), DeclStart, DeclEnd, <<"Accumulator">>, <<"Counter">>
    ),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Accumulator">>,
            <<"Counter">>,
            list_to_binary(OldPath),
            list_to_binary(NewPath),
            [DeclSite]
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    Skipped = maps:get(skipped, Summary),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assertEqual(1, length(Skipped)),
        ?_assertEqual(<<"destructive">>, maps:get(reason, hd(Skipped))),
        ?_assertEqual(true, filelib:is_regular(OldPath)),
        ?_assertEqual(false, filelib:is_regular(NewPath)),
        ?_assertNot(entry_flushed(Seq))
    ].

%% BUnit acceptance-criteria coverage (this module's own EUnit-level slice —
%% the real `Counter renameTo: #Accumulator` + `Workspace
%% flushIncludingDestructive` round trip needs a real, in-project-classified
%% compiled class and lives in `tests/repl-protocol/cases/`, since BUnit's
%% `beamtalk test` runner has no project configured — see
%% `stdlib/test/rename_to_test.bt`'s own doc comment). Exercises this
%% module's actual flush mechanics directly: the moved file exists with its
%% declaration rewritten (rest byte-identical), the old file is gone, and a
%% cross-file reference is rewritten too.
rename_class_moves_file_rewrites_declaration_and_reference(#{proj_dir := ProjDir}) ->
    OldPath = filename:join([ProjDir, "src", "counter.bt"]),
    NewPath = filename:join([ProjDir, "src", "accumulator.bt"]),
    RefPath = filename:join([ProjDir, "src", "widget.bt"]),
    OldSource = <<"Object subclass: Counter\n  value => 0\n">>,
    RefSource = <<"Object subclass: Widget\n  makeCounter => Counter new\n">>,
    ok = file:write_file(OldPath, OldSource),
    ok = file:write_file(RefPath, RefSource),
    {DeclStart, DeclEnd, _} = locate(OldSource, <<"Counter">>),
    DeclSite = rename_site(
        list_to_binary(OldPath), DeclStart, DeclEnd, <<"Accumulator">>, <<"Counter">>
    ),
    {RefStart, RefEnd, _} = locate(RefSource, <<"Counter new">>),
    RefSite = rename_site(
        list_to_binary(RefPath), RefStart, RefEnd, <<"Accumulator new">>, <<"Counter new">>
    ),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Accumulator">>,
            <<"Counter">>,
            list_to_binary(OldPath),
            list_to_binary(NewPath),
            [DeclSite, RefSite]
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    {ok, NewBody} = file:read_file(NewPath),
    {ok, RefBody} = file:read_file(RefPath),
    Files = maps:get(files, Summary),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual([], maps:get(conflicts, Summary)),
        ?_assertEqual([], maps:get(skipped, Summary)),
        ?_assertEqual(false, filelib:is_regular(OldPath)),
        ?_assertEqual(<<"Object subclass: Accumulator\n  value => 0\n">>, NewBody),
        ?_assertEqual(
            <<"Object subclass: Widget\n  makeCounter => Accumulator new\n">>, RefBody
        ),
        ?_assert(lists:member(list_to_binary(NewPath), Files)),
        ?_assert(lists:member(list_to_binary(RefPath), Files)),
        ?_assert(entry_flushed(Seq)),
        ?_assertEqual(false, has_staging_file(NewPath)),
        ?_assertEqual(false, has_staging_file(RefPath))
    ].

%% Regression: `new_path` already existing as an
%% UNRELATED file (never touched by any pending rename entry — a plain
%% pre-existing scratch file, not a resumed prior attempt) must refuse the
%% flush rather than silently overwriting it once Phase B's bare
%% `file:rename/2` replaces whatever is already there. Mirrors
%% `prepare_new_class/3`'s `target_exists` guard.
rename_class_new_path_exists_as_unrelated_file_is_conflict(#{proj_dir := ProjDir}) ->
    OldPath = filename:join([ProjDir, "src", "counter.bt"]),
    NewPath = filename:join([ProjDir, "src", "accumulator.bt"]),
    OldSource = <<"Object subclass: Counter\n  value => 0\n">>,
    UnrelatedContent = <<"this file has nothing to do with the rename\n">>,
    ok = file:write_file(OldPath, OldSource),
    ok = file:write_file(NewPath, UnrelatedContent),
    {DeclStart, DeclEnd, _} = locate(OldSource, <<"Counter">>),
    DeclSite = rename_site(
        list_to_binary(OldPath), DeclStart, DeclEnd, <<"Accumulator">>, <<"Counter">>
    ),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Accumulator">>, <<"Counter">>, list_to_binary(OldPath), list_to_binary(NewPath), [
                DeclSite
            ]
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    Conflicts = maps:get(conflicts, Summary),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assert(length(Conflicts) >= 1),
        ?_assertEqual(<<"rename_target_exists">>, maps:get(reason, hd(Conflicts))),
        %% The unrelated file at new_path is completely untouched, old_path
        %% is untouched too (whole batch aborted), and no .tmp is left behind.
        ?_assertEqual({ok, UnrelatedContent}, file:read_file(NewPath)),
        ?_assertEqual({ok, OldSource}, file:read_file(OldPath)),
        ?_assertEqual(false, has_staging_file(NewPath)),
        ?_assertNot(entry_flushed(Seq))
    ].

%% A site whose OWN file equals `old_path` (a class referencing its own name
%% inside one of its own methods) must fold into the SAME `new_path.tmp`
%% write, never an independent `old_path.tmp` — `old_path` is being unlinked
%% as part of this same operation, so a separate write-then-rename targeting
%% it would race the move's own unlink (ADR 0114 § "Atomicity (class
%% rename)").
rename_class_self_reference_folds_into_move(#{proj_dir := ProjDir}) ->
    OldPath = filename:join([ProjDir, "src", "counter.bt"]),
    NewPath = filename:join([ProjDir, "src", "accumulator.bt"]),
    OldSource = <<"Object subclass: Counter\n  self2 => Counter new\n">>,
    ok = file:write_file(OldPath, OldSource),
    {DeclStart, DeclEnd, _} = locate(OldSource, <<"Counter">>),
    DeclSite = rename_site(
        list_to_binary(OldPath), DeclStart, DeclEnd, <<"Accumulator">>, <<"Counter">>
    ),
    {SelfStart, SelfEnd, _} = locate(OldSource, <<"Counter new">>),
    SelfSite = rename_site(
        list_to_binary(OldPath), SelfStart, SelfEnd, <<"Accumulator new">>, <<"Counter new">>
    ),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Accumulator">>,
            <<"Counter">>,
            list_to_binary(OldPath),
            list_to_binary(NewPath),
            [DeclSite, SelfSite]
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    {ok, NewBody} = file:read_file(NewPath),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual([], maps:get(conflicts, Summary)),
        ?_assertEqual(false, filelib:is_regular(OldPath)),
        ?_assertEqual(
            <<"Object subclass: Accumulator\n  self2 => Accumulator new\n">>, NewBody
        ),
        %% Exactly one file was written for this whole entry (the two sites
        %% merged into one splice) — never a spurious second `old_path`
        %% write.
        ?_assertEqual([list_to_binary(NewPath)], maps:get(files, Summary)),
        ?_assert(entry_flushed(Seq))
    ].

%% `all_units_already_applied/2` (the
%% "old_path already gone" recovery check) must account for the cumulative
%% byte-length shift a same-file self-reference site picks up from an
%% EARLIER (lower-offset) site's own splice — checking each unit's raw
%% recorded offset independently against the fully-spliced final body
%% misreads a genuinely-completed rename as unresolvable once the class
%% name changes length (the common case: "Counter" (7) -> "Accumulator"
%% (11)). Mirrors `rename_class_resumes_after_simulated_partial_phase_b`'s
%% own technique — construct the "already fully moved, crashed before
%% mark_flushed" on-disk state directly, without going through
%% `beamtalk_workspace_flush` at all — but for the self-reference-folded
%% single-file move shape `rename_class_self_reference_folds_into_move/1`
%% covers on the happy path, not the multi-file shape `rename_class_
%% resumes_after_simulated_partial_phase_b/1` already covers.
rename_class_self_reference_move_noop_after_old_path_gone(#{proj_dir := ProjDir}) ->
    OldPath = filename:join([ProjDir, "src", "counter.bt"]),
    NewPath = filename:join([ProjDir, "src", "accumulator.bt"]),
    OldSource = <<"Object subclass: Counter\n  self2 => Counter new\n">>,
    {DeclStart, DeclEnd, _} = locate(OldSource, <<"Counter">>),
    DeclSite = rename_site(
        list_to_binary(OldPath), DeclStart, DeclEnd, <<"Accumulator">>, <<"Counter">>
    ),
    {SelfStart, SelfEnd, _} = locate(OldSource, <<"Counter new">>),
    SelfSite = rename_site(
        list_to_binary(OldPath), SelfStart, SelfEnd, <<"Accumulator new">>, <<"Counter new">>
    ),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Accumulator">>,
            <<"Counter">>,
            list_to_binary(OldPath),
            list_to_binary(NewPath),
            [DeclSite, SelfSite]
        )
    ),
    %% `old_path` is never created — this simulates a Phase B `move` commit
    %% that already succeeded (renamed `<new_path>.tmp` into place, unlinked
    %% `old_path`) and crashed before `mark_flushed` landed, exactly the
    %% recovery state `resolve_missing_rename_source/4` must recognise as
    %% `move_noop`, not a conflict.
    ExpectedBody = <<"Object subclass: Accumulator\n  self2 => Accumulator new\n">>,
    ok = file:write_file(NewPath, ExpectedBody),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    {ok, NewBodyAfter} = file:read_file(NewPath),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual([], maps:get(conflicts, Summary)),
        %% Already-correct content is left byte-identical, not corrupted by
        %% a redundant re-splice against the wrong (unshifted) offset.
        ?_assertEqual(ExpectedBody, NewBodyAfter),
        ?_assert(entry_flushed(Seq)),
        ?_assertEqual(false, has_staging_file(NewPath))
    ].

%% Forced Phase A staleness on the declaration span: a Phase A failure
%% aborts the whole batch before any Phase B write happens — neither file is
%% touched, no `.tmp` is left behind, and the entry stays pending.
rename_class_external_edit_on_declaration_aborts_with_no_partial_writes(#{proj_dir := ProjDir}) ->
    OldPath = filename:join([ProjDir, "src", "counter.bt"]),
    NewPath = filename:join([ProjDir, "src", "accumulator.bt"]),
    RefPath = filename:join([ProjDir, "src", "widget.bt"]),
    OldSource = <<"Object subclass: Counter\n">>,
    RefSource = <<"Object subclass: Widget\n  makeCounter => Counter new\n">>,
    ok = file:write_file(OldPath, OldSource),
    ok = file:write_file(RefPath, RefSource),
    {DeclStart, DeclEnd, _} = locate(OldSource, <<"Counter">>),
    DeclSite = rename_site(
        list_to_binary(OldPath), DeclStart, DeclEnd, <<"Accumulator">>, <<"Counter">>
    ),
    {RefStart, RefEnd, _} = locate(RefSource, <<"Counter new">>),
    RefSite = rename_site(
        list_to_binary(RefPath), RefStart, RefEnd, <<"Accumulator new">>, <<"Counter new">>
    ),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Accumulator">>,
            <<"Counter">>,
            list_to_binary(OldPath),
            list_to_binary(NewPath),
            [DeclSite, RefSite]
        )
    ),
    %% Forced Phase A staleness: edit the declaration span externally between
    %% the rename and the flush. A run of `X`s is long enough to cover the
    %% recorded span regardless of its exact offset and cannot coincidentally
    %% match either the recorded prior text or the rewritten new text.
    ExternalEdit = binary:copy(<<"X">>, 80),
    ok = file:write_file(OldPath, ExternalEdit),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    Conflicts = maps:get(conflicts, Summary),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assert(length(Conflicts) >= 1),
        ?_assertEqual(<<"external_edit">>, maps:get(reason, hd(Conflicts))),
        ?_assertEqual(false, filelib:is_regular(NewPath)),
        ?_assertEqual(false, has_staging_file(NewPath)),
        ?_assertEqual(false, has_staging_file(RefPath)),
        ?_assertEqual({ok, ExternalEdit}, file:read_file(OldPath)),
        ?_assertEqual({ok, RefSource}, file:read_file(RefPath)),
        ?_assertNot(entry_flushed(Seq))
    ].

%% Same shape, staleness on the OTHER (non-declaration) site instead —
%% exercises `prepare_rename_site_group/2`'s own conflict path, and confirms
%% the move's own (already-valid) declaration splice is still rolled back
%% (no `.tmp` left over) when a SIBLING site conflicts.
rename_class_external_edit_on_reference_site_aborts_with_no_partial_writes(#{
    proj_dir := ProjDir
}) ->
    OldPath = filename:join([ProjDir, "src", "counter.bt"]),
    NewPath = filename:join([ProjDir, "src", "accumulator.bt"]),
    RefPath = filename:join([ProjDir, "src", "widget.bt"]),
    OldSource = <<"Object subclass: Counter\n">>,
    RefSource = <<"Object subclass: Widget\n  makeCounter => Counter new\n">>,
    ok = file:write_file(OldPath, OldSource),
    ok = file:write_file(RefPath, RefSource),
    {DeclStart, DeclEnd, _} = locate(OldSource, <<"Counter">>),
    DeclSite = rename_site(
        list_to_binary(OldPath), DeclStart, DeclEnd, <<"Accumulator">>, <<"Counter">>
    ),
    {RefStart, RefEnd, _} = locate(RefSource, <<"Counter new">>),
    RefSite = rename_site(
        list_to_binary(RefPath), RefStart, RefEnd, <<"Accumulator new">>, <<"Counter new">>
    ),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Accumulator">>,
            <<"Counter">>,
            list_to_binary(OldPath),
            list_to_binary(NewPath),
            [DeclSite, RefSite]
        )
    ),
    ExternalEdit = binary:copy(<<"Y">>, 80),
    ok = file:write_file(RefPath, ExternalEdit),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    Conflicts = maps:get(conflicts, Summary),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assert(length(Conflicts) >= 1),
        ?_assertEqual(<<"external_edit">>, maps:get(reason, hd(Conflicts))),
        %% The move's OWN splice was valid — it must still be rolled back
        %% (no `.tmp`, `old_path` untouched) once the sibling site conflicts.
        ?_assertEqual(false, filelib:is_regular(NewPath)),
        ?_assertEqual(false, has_staging_file(NewPath)),
        ?_assertEqual({ok, OldSource}, file:read_file(OldPath)),
        ?_assertEqual({ok, ExternalEdit}, file:read_file(RefPath)),
        ?_assertNot(entry_flushed(Seq))
    ].

%% Cross-pipeline collision guard: a rename-class entry sharing a target
%% file with a pending ORDINARY patch aborts the whole flush rather than
%% racing "rewrite this file" against "this file is moving away".
rename_class_mixed_with_ordinary_patch_is_conflict(#{proj_dir := ProjDir}) ->
    OldPath = filename:join([ProjDir, "src", "counter.bt"]),
    NewPath = filename:join([ProjDir, "src", "accumulator.bt"]),
    RefPath = filename:join([ProjDir, "src", "widget.bt"]),
    OldSource = <<"Object subclass: Counter\n">>,
    RefSource = <<"Object subclass: Widget\n  foo => 1\n">>,
    ok = file:write_file(OldPath, OldSource),
    ok = file:write_file(RefPath, RefSource),
    {DeclStart, DeclEnd, _} = locate(OldSource, <<"Counter">>),
    DeclSite = rename_site(
        list_to_binary(OldPath), DeclStart, DeclEnd, <<"Accumulator">>, <<"Counter">>
    ),
    %% The rename ALSO touches RefPath (a reference site) — the same file an
    %% independent, unrelated patch below is targeting. This is the actual
    %% collision: without the guard, both pipelines would stage a `.tmp` for
    %% RefPath and Phase B would apply only whichever happened to commit
    %% last, silently discarding the other.
    RefSite = rename_site(
        list_to_binary(RefPath), 0, byte_size(<<"Object subclass: Widget">>), <<"ref">>, <<"ref">>
    ),
    {ok, RenameSeq} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Accumulator">>,
            <<"Counter">>,
            list_to_binary(OldPath),
            list_to_binary(NewPath),
            [DeclSite, RefSite]
        )
    ),
    {PatchStart, PatchEnd, PatchOld} = locate(RefSource, <<"foo => 1\n">>),
    {ok, PatchSeq} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Widget">>,
            <<"foo">>,
            <<"foo => 2\n">>,
            PatchOld,
            list_to_binary(RefPath),
            PatchStart,
            PatchEnd
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    Conflicts = maps:get(conflicts, Summary),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assert(length(Conflicts) >= 1),
        ?_assertEqual(true, filelib:is_regular(OldPath)),
        ?_assertEqual(false, filelib:is_regular(NewPath)),
        ?_assertEqual({ok, RefSource}, file:read_file(RefPath)),
        ?_assertNot(entry_flushed(RenameSeq)),
        ?_assertNot(entry_flushed(PatchSeq))
    ].

%% Two INDEPENDENT rename-class entries (different
%% classes, different `old_path`s) whose `new_path`s happen to coincide must
%% conflict the same way a rename-vs-ordinary-patch collision does — a `.tmp`
%% write from one would otherwise silently clobber the other's. Unreachable
%% via the real `classRenameTo/2` primitive today (its own collision refusal
%% prevents two co-pending renames targeting the same class name), but
%% `resolve_new_path/1` explicitly records `new_path` when the entry itself
%% supplies one, so a future producer that does could construct exactly this
%% shape — constructed directly here the same way `resolve_new_path_prefers_
%% recorded_value/0` does.
rename_class_two_renames_colliding_on_new_path_is_conflict(#{proj_dir := ProjDir}) ->
    OldPath1 = filename:join([ProjDir, "src", "foo.bt"]),
    OldPath2 = filename:join([ProjDir, "src", "bar.bt"]),
    SharedNewPath = filename:join([ProjDir, "src", "shared.bt"]),
    OldSource1 = <<"Object subclass: Foo\n">>,
    OldSource2 = <<"Object subclass: Bar\n">>,
    ok = file:write_file(OldPath1, OldSource1),
    ok = file:write_file(OldPath2, OldSource2),
    {DeclStart1, DeclEnd1, _} = locate(OldSource1, <<"Foo">>),
    DeclSite1 = rename_site(list_to_binary(OldPath1), DeclStart1, DeclEnd1, <<"X">>, <<"Foo">>),
    {DeclStart2, DeclEnd2, _} = locate(OldSource2, <<"Bar">>),
    DeclSite2 = rename_site(list_to_binary(OldPath2), DeclStart2, DeclEnd2, <<"Y">>, <<"Bar">>),
    {ok, Seq1} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"X">>,
            <<"Foo">>,
            list_to_binary(OldPath1),
            list_to_binary(SharedNewPath),
            [DeclSite1]
        )
    ),
    {ok, Seq2} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Y">>,
            <<"Bar">>,
            list_to_binary(OldPath2),
            list_to_binary(SharedNewPath),
            [DeclSite2]
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    Conflicts = maps:get(conflicts, Summary),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assert(length(Conflicts) >= 1),
        ?_assertEqual(<<"mixed_rename_and_rename_edit">>, maps:get(reason, hd(Conflicts))),
        %% Whole batch aborted — neither original file moved, and the shared
        %% target was never written.
        ?_assertEqual(true, filelib:is_regular(OldPath1)),
        ?_assertEqual(true, filelib:is_regular(OldPath2)),
        ?_assertEqual(false, filelib:is_regular(SharedNewPath)),
        ?_assertEqual(false, has_staging_file(SharedNewPath)),
        ?_assertNot(entry_flushed(Seq1)),
        ?_assertNot(entry_flushed(Seq2))
    ].

%% The write-vs-write guard above does not
%% catch the more dangerous shape — entry A's `new_path` equal to entry B's
%% `old_path`. Phase B's `move` commit unlinks `old_path` only AFTER its own
%% `new_path.tmp` rename succeeds, so committing A (writes `bar.bt`) then B
%% (unlinks its own `old_path`, `bar.bt`) would silently destroy the content
%% A just wrote there — both entries would still report as cleanly flushed.
%% This must be refused up front, exactly like the write-vs-write case.
rename_class_new_path_collides_with_other_rename_old_path_is_conflict(#{proj_dir := ProjDir}) ->
    OldPath1 = filename:join([ProjDir, "src", "foo.bt"]),
    SharedPath = filename:join([ProjDir, "src", "bar.bt"]),
    NewPath2 = filename:join([ProjDir, "src", "baz.bt"]),
    OldSource1 = <<"Object subclass: Foo\n">>,
    OldSource2 = <<"Object subclass: Bar\n">>,
    ok = file:write_file(OldPath1, OldSource1),
    ok = file:write_file(SharedPath, OldSource2),
    {DeclStart1, DeclEnd1, _} = locate(OldSource1, <<"Foo">>),
    %% Entry A: Foo (foo.bt) -> X, writing its new content to SharedPath.
    DeclSite1 = rename_site(list_to_binary(OldPath1), DeclStart1, DeclEnd1, <<"X">>, <<"Foo">>),
    {DeclStart2, DeclEnd2, _} = locate(OldSource2, <<"Bar">>),
    %% Entry B: Bar (SharedPath) -> Y, moving AWAY from the exact file A is
    %% about to write into.
    DeclSite2 = rename_site(list_to_binary(SharedPath), DeclStart2, DeclEnd2, <<"Y">>, <<"Bar">>),
    {ok, Seq1} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"X">>, <<"Foo">>, list_to_binary(OldPath1), list_to_binary(SharedPath), [DeclSite1]
        )
    ),
    {ok, Seq2} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Y">>, <<"Bar">>, list_to_binary(SharedPath), list_to_binary(NewPath2), [DeclSite2]
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    Conflicts = maps:get(conflicts, Summary),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assert(length(Conflicts) >= 1),
        ?_assertEqual(<<"mixed_rename_and_rename_edit">>, maps:get(reason, hd(Conflicts))),
        %% Whole batch aborted — neither original file touched, and Bar's
        %% real content (at SharedPath) was never clobbered or moved.
        ?_assertEqual(true, filelib:is_regular(OldPath1)),
        ?_assertEqual({ok, OldSource2}, file:read_file(SharedPath)),
        ?_assertEqual(false, filelib:is_regular(NewPath2)),
        ?_assertEqual(false, has_staging_file(SharedPath)),
        ?_assertNot(entry_flushed(Seq1)),
        ?_assertNot(entry_flushed(Seq2))
    ].

%% Renaming the SAME class TWICE before any intervening flush
%% (`Foo renameTo: #Bar` then, with no flush, `Bar renameTo: #Baz`) produces
%% two `'rename-class'` entries that both compute `old_path = foo.bt` —
%% `classRenameTo/2` reads `old_path` from the class's compiled
%% `beamtalk_source` module attribute, which is only refreshed by a flush
%% COMMIT (`maybe_reload_renamed_class_source/1`), so the second rename's
%% entry is built before that attribute has ever changed. This genuinely
%% shares a file with the first entry (both have `old_path = foo.bt`), so
%% `rename_entry_rename_collisions/1` correctly refuses the whole batch —
%% but must NOT reuse the generic `mixed_rename_and_rename_edit` wording,
%% which implies two unrelated classes collided. It must report the
%% distinct `same_class_rename_chain_needs_flush` reason instead, since
%% `Baz`'s `old_class` (`Bar`) traces straight back to `Bar`'s own `class`
%% (also `Bar`) — this IS the same underlying class, not a coincidence.
%% Contrast with `rename_class_new_path_collides_with_other_rename_old_path_
%% is_conflict/1` just above, which constructs a superficially similar
%% file-collision shape but between two genuinely UNRELATED classes (Foo,
%% Bar) and must keep reporting the generic reason.
rename_class_same_class_chain_before_flush_is_distinct_conflict(#{proj_dir := ProjDir}) ->
    OldPath = filename:join([ProjDir, "src", "foo.bt"]),
    NewPath1 = filename:join([ProjDir, "src", "bar.bt"]),
    NewPath2 = filename:join([ProjDir, "src", "baz.bt"]),
    OldSource = <<"Object subclass: Foo\n">>,
    ok = file:write_file(OldPath, OldSource),
    {DeclStart, DeclEnd, _} = locate(OldSource, <<"Foo">>),
    %% Entry 1: Foo -> Bar.
    DeclSite1 = rename_site(list_to_binary(OldPath), DeclStart, DeclEnd, <<"Bar">>, <<"Foo">>),
    {ok, Seq1} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Bar">>, <<"Foo">>, list_to_binary(OldPath), list_to_binary(NewPath1), [DeclSite1]
        )
    ),
    %% Entry 2: Bar -> Baz, appended before any flush — its `old_path` is
    %% STILL `OldPath` (`foo.bt`), matching the real staleness `classRenameTo/2`
    %% would compute, not `NewPath1` (`bar.bt`, the file Bar would actually be
    %% at once flushed).
    DeclSite2 = rename_site(list_to_binary(OldPath), DeclStart, DeclEnd, <<"Baz">>, <<"Bar">>),
    {ok, Seq2} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Baz">>, <<"Bar">>, list_to_binary(OldPath), list_to_binary(NewPath2), [DeclSite2]
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    Conflicts = maps:get(conflicts, Summary),
    Detail = maps:get(detail, hd(Conflicts)),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assert(length(Conflicts) >= 1),
        ?_assertEqual(
            <<"same_class_rename_chain_needs_flush">>, maps:get(reason, hd(Conflicts))
        ),
        %% Not the generic, unrelated-class-implying wording.
        ?_assertEqual(nomatch, binary:match(Detail, <<"mixed_rename_and_rename_edit">>)),
        ?_assert(binary:match(Detail, <<"same class">>) =/= nomatch),
        %% Whole batch aborted cleanly — no partial writes, both entries
        %% stay pending.
        ?_assertEqual(true, filelib:is_regular(OldPath)),
        ?_assertEqual(false, filelib:is_regular(NewPath1)),
        ?_assertEqual(false, filelib:is_regular(NewPath2)),
        ?_assertNot(entry_flushed(Seq1)),
        ?_assertNot(entry_flushed(Seq2))
    ].

%% The SAME class renamed THREE times before any
%% flush (`Foo renameTo: #Bar`, `Bar renameTo: #Baz`, `Baz renameTo: #Qux`)
%% — every entry's stale `old_path` computation means all three entries
%% share `old_path = foo.bt`, so the pairwise collision walk finds a
%% collision for EVERY consecutive pair (Foo->Bar vs Bar->Baz, then
%% Bar->Baz vs Baz->Qux — `rename_entry_rename_collision_with/3` stops at
%% the first colliding partner it finds for a given entry, so entry 1 is
%% never directly compared against entry 3). Every one of those pairs must
%% still be recognised as a same-class chain, not just the first: multi-hop
%% chains are not a special case `same_class_rename_chain/2` needs to know
%% about — its one-directional, per-pair check is exactly why they fall out
%% correctly for free.
rename_class_three_hop_chain_before_flush_all_report_distinct_conflict(#{proj_dir := ProjDir}) ->
    OldPath = filename:join([ProjDir, "src", "foo.bt"]),
    NewPath1 = filename:join([ProjDir, "src", "bar.bt"]),
    NewPath2 = filename:join([ProjDir, "src", "baz.bt"]),
    NewPath3 = filename:join([ProjDir, "src", "qux.bt"]),
    OldSource = <<"Object subclass: Foo\n">>,
    ok = file:write_file(OldPath, OldSource),
    {DeclStart, DeclEnd, _} = locate(OldSource, <<"Foo">>),
    DeclSite1 = rename_site(list_to_binary(OldPath), DeclStart, DeclEnd, <<"Bar">>, <<"Foo">>),
    {ok, Seq1} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Bar">>, <<"Foo">>, list_to_binary(OldPath), list_to_binary(NewPath1), [DeclSite1]
        )
    ),
    %% Entries 2 and 3 both still compute `old_path = foo.bt` too — the same
    %% staleness as entry 2 in the two-hop test above, unresolved by either
    %% intervening rename since neither flushed.
    DeclSite2 = rename_site(list_to_binary(OldPath), DeclStart, DeclEnd, <<"Baz">>, <<"Bar">>),
    {ok, Seq2} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Baz">>, <<"Bar">>, list_to_binary(OldPath), list_to_binary(NewPath2), [DeclSite2]
        )
    ),
    DeclSite3 = rename_site(list_to_binary(OldPath), DeclStart, DeclEnd, <<"Qux">>, <<"Baz">>),
    {ok, Seq3} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Qux">>, <<"Baz">>, list_to_binary(OldPath), list_to_binary(NewPath3), [DeclSite3]
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    Conflicts = maps:get(conflicts, Summary),
    Reasons = [maps:get(reason, C) || C <- Conflicts],
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assertEqual(2, length(Conflicts)),
        ?_assertEqual(
            [<<"same_class_rename_chain_needs_flush">>, <<"same_class_rename_chain_needs_flush">>],
            Reasons
        ),
        ?_assertEqual(true, filelib:is_regular(OldPath)),
        ?_assertEqual(false, filelib:is_regular(NewPath1)),
        ?_assertEqual(false, filelib:is_regular(NewPath2)),
        ?_assertEqual(false, filelib:is_regular(NewPath3)),
        ?_assertNot(entry_flushed(Seq1)),
        ?_assertNot(entry_flushed(Seq2)),
        ?_assertNot(entry_flushed(Seq3))
    ].

%% A class that RENAMES AWAY frees its old name,
%% and a later, wholly UNRELATED class can legitimately reuse that freed
%% name (`Foo renameTo: #Bar` frees `Foo`; some independent `X renameTo:
%% #Foo` may then reclaim it — `ensure_rename_collision_free/2` allows this,
%% since `Foo` is no longer registered). If the newly-reclaiming rename's
%% `new_path` happens to collide with the FIRST rename's vacated `old_path`
%% (exactly this shape: `Foo`'s old file gets reused as `X`'s new file),
%% that is a genuine cross-class file collision — `X`'s incoming write vs.
%% `Foo`'s outgoing move — and must keep reporting the generic
%% `mixed_rename_and_rename_edit` reason, NOT `same_class_rename_chain_
%% needs_flush`. `same_class_rename_chain/2` only compares `Other`'s
%% `old_class` against `Entry`'s `class` (one direction) for exactly this
%% reason: naively also checking the reverse (`Entry`'s `old_class` against
%% `Other`'s `class`) would misfire on this shape, since `Entry`'s
%% `old_class` (`Foo`) coincidentally equals `Other`'s `class` (`Foo`) even
%% though `Entry` and `Other` rename two completely different classes.
rename_class_reused_freed_name_is_generic_conflict_not_chain(#{proj_dir := ProjDir}) ->
    OldPath1 = filename:join([ProjDir, "src", "foo.bt"]),
    NewPath1 = filename:join([ProjDir, "src", "bar.bt"]),
    OldPath2 = filename:join([ProjDir, "src", "x.bt"]),
    OldSource1 = <<"Object subclass: Foo\n">>,
    OldSource2 = <<"Object subclass: X\n">>,
    ok = file:write_file(OldPath1, OldSource1),
    ok = file:write_file(OldPath2, OldSource2),
    {DeclStart1, DeclEnd1, _} = locate(OldSource1, <<"Foo">>),
    %% Entry 1: Foo -> Bar (vacates the name "Foo" and the file OldPath1).
    DeclSite1 = rename_site(list_to_binary(OldPath1), DeclStart1, DeclEnd1, <<"Bar">>, <<"Foo">>),
    {ok, Seq1} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Bar">>, <<"Foo">>, list_to_binary(OldPath1), list_to_binary(NewPath1), [DeclSite1]
        )
    ),
    {DeclStart2, DeclEnd2, _} = locate(OldSource2, <<"X">>),
    %% Entry 2: X -> Foo, an UNRELATED class reclaiming the just-freed name
    %% "Foo" — its `new_path` is deliberately set to OldPath1 (Foo's OWN
    %% vacated file), the exact collision shape under test.
    DeclSite2 = rename_site(list_to_binary(OldPath2), DeclStart2, DeclEnd2, <<"Foo">>, <<"X">>),
    {ok, Seq2} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Foo">>, <<"X">>, list_to_binary(OldPath2), list_to_binary(OldPath1), [DeclSite2]
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    Conflicts = maps:get(conflicts, Summary),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assert(length(Conflicts) >= 1),
        %% The generic reason — NOT the same-class-chain one — since Foo and
        %% X are genuinely different classes.
        ?_assertEqual(<<"mixed_rename_and_rename_edit">>, maps:get(reason, hd(Conflicts))),
        ?_assertEqual(true, filelib:is_regular(OldPath1)),
        ?_assertEqual(true, filelib:is_regular(OldPath2)),
        ?_assertEqual(false, filelib:is_regular(NewPath1)),
        ?_assertNot(entry_flushed(Seq1)),
        ?_assertNot(entry_flushed(Seq2))
    ].

%% Crash-recovery / partial-Phase-B-then-retry (ADR 0114 § "Atomicity (class
%% rename)"): simulate a flush attempt that committed the move and ONE of two
%% reference sites, then crashed before committing the second site or
%% marking the entry flushed (the entry is still pending — exactly what a
%% `flush_marker_failed`/mid-loop Phase B stop leaves behind). Re-issuing
%% `flushIncludingDestructive` must recognise the already-done work as a
%% no-op (not `external_edit`), finish the remaining site, and mark the
%% entry flushed — "retries only what's left", not "fails forever".
rename_class_resumes_after_simulated_partial_phase_b(#{proj_dir := ProjDir}) ->
    OldPath = filename:join([ProjDir, "src", "counter.bt"]),
    NewPath = filename:join([ProjDir, "src", "accumulator.bt"]),
    RefPath1 = filename:join([ProjDir, "src", "widget.bt"]),
    RefPath2 = filename:join([ProjDir, "src", "gadget.bt"]),
    OldSource = <<"Object subclass: Counter\n  value => 0\n">>,
    RefSource1 = <<"Object subclass: Widget\n  makeCounter => Counter new\n">>,
    RefSource2 = <<"Object subclass: Gadget\n  makeCounter => Counter new\n">>,
    ok = file:write_file(OldPath, OldSource),
    ok = file:write_file(RefPath1, RefSource1),
    ok = file:write_file(RefPath2, RefSource2),
    {DeclStart, DeclEnd, _} = locate(OldSource, <<"Counter">>),
    DeclSite = rename_site(
        list_to_binary(OldPath), DeclStart, DeclEnd, <<"Accumulator">>, <<"Counter">>
    ),
    {Ref1Start, Ref1End, _} = locate(RefSource1, <<"Counter new">>),
    RefSite1 = rename_site(
        list_to_binary(RefPath1), Ref1Start, Ref1End, <<"Accumulator new">>, <<"Counter new">>
    ),
    {Ref2Start, Ref2End, _} = locate(RefSource2, <<"Counter new">>),
    RefSite2 = rename_site(
        list_to_binary(RefPath2), Ref2Start, Ref2End, <<"Accumulator new">>, <<"Counter new">>
    ),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Accumulator">>,
            <<"Counter">>,
            list_to_binary(OldPath),
            list_to_binary(NewPath),
            [DeclSite, RefSite1, RefSite2]
        )
    ),
    %% Simulate a flush attempt that committed the move and RefPath1, then
    %% crashed before RefPath2 and before `mark_flushed` — WITHOUT going
    %% through `beamtalk_workspace_flush` at all, so this is a pure on-disk
    %% state fixture, not a call into the code under test.
    NewBodyExpected = <<"Object subclass: Accumulator\n  value => 0\n">>,
    ok = file:write_file(NewPath, NewBodyExpected),
    ok = file:delete(OldPath),
    RefBody1Expected = <<"Object subclass: Widget\n  makeCounter => Accumulator new\n">>,
    ok = file:write_file(RefPath1, RefBody1Expected),
    %% RefPath2 is left exactly as it was — this is the "what's left" half.
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    {ok, NewBodyAfter} = file:read_file(NewPath),
    {ok, RefBody1After} = file:read_file(RefPath1),
    {ok, RefBody2After} = file:read_file(RefPath2),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual([], maps:get(conflicts, Summary)),
        %% Already-correct files are left byte-identical, not corrupted by a
        %% redundant re-splice.
        ?_assertEqual(NewBodyExpected, NewBodyAfter),
        ?_assertEqual(RefBody1Expected, RefBody1After),
        %% The one file that was genuinely left behind is now correct too.
        ?_assertEqual(
            <<"Object subclass: Gadget\n  makeCounter => Accumulator new\n">>, RefBody2After
        ),
        ?_assert(entry_flushed(Seq)),
        ?_assertEqual(false, has_staging_file(NewPath)),
        ?_assertEqual(false, has_staging_file(RefPath1)),
        ?_assertEqual(false, has_staging_file(RefPath2))
    ].

%%====================================================================
%% Tests — rename-method multi-file destructive flush (ADR 0114)
%%====================================================================

%% Tier 2 gating, mirroring `rename_class_flush_without_confirm_is_skipped_
%% destructive/1`: an ordinary `flush/0` never applies a pending
%% `rename-method` entry — neither the definition nor any confirmed sender
%% site is touched.
rename_method_flush_without_confirm_is_skipped_destructive(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Source = <<"Object subclass: Counter\n  increment => self.value := self.value + 1\n">>,
    ok = file:write_file(File, Source),
    {DefStart, DefEnd, _} = locate(Source, <<"increment">>),
    DefSite = rename_site(
        list_to_binary(File), DefStart, DefEnd, <<"incrementBy">>, <<"increment">>
    ),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        rename_method_input(
            <<"Counter">>, <<"incrementBy">>, <<"increment">>, instance, [DefSite], []
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    Skipped = maps:get(skipped, Summary),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assertEqual(1, length(Skipped)),
        ?_assertEqual(<<"destructive">>, maps:get(reason, hd(Skipped))),
        ?_assertEqual({ok, Source}, file:read_file(File)),
        ?_assertNot(entry_flushed(Seq))
    ].

%% BUnit acceptance-criteria coverage (this module's own EUnit-level
%% slice — the real `Counter renameSelector: #increment to: #incrementBy` +
%% `flush: Counter confirmDestructive: true` round trip against a real,
%% in-project-classified compiled class lives in `tests/repl-protocol/cases/`,
%% mirroring `rename_class_moves_file_rewrites_declaration_and_reference/1`'s
%% own documented reason for the same split — BUnit's `beamtalk test` runner
%% has no project configured). Exercises this module's actual flush mechanics
%% directly: the fixture graph named in the ADR's own Phase 3 acceptance
%% criteria — a definition plus a same-file confirmed self-send plus a
%% cross-file confirmed super-send — all rewritten in one flush, with
%% `candidate_sites` left completely untouched on disk.
rename_method_rewrites_definition_and_confirmed_senders(#{proj_dir := ProjDir}) ->
    DefFile = filename:join([ProjDir, "src", "counter.bt"]),
    SubFile = filename:join([ProjDir, "src", "sub_counter.bt"]),
    DefSource = <<
        "Object subclass: Counter\n"
        "  increment => self.value := self.value + 1\n"
        "  bump => self increment\n"
    >>,
    SubSource = <<
        "Counter subclass: SubCounter\n"
        "  bumpTwice => super increment\n"
    >>,
    ok = file:write_file(DefFile, DefSource),
    ok = file:write_file(SubFile, SubSource),
    {DefStart, DefEnd, _} = locate(DefSource, <<"increment">>),
    DefSite = rename_site(
        list_to_binary(DefFile), DefStart, DefEnd, <<"incrementBy">>, <<"increment">>
    ),
    {SelfStart, SelfEnd, _} = locate(DefSource, <<"self increment">>),
    SelfSite = rename_site(
        list_to_binary(DefFile), SelfStart, SelfEnd, <<"self incrementBy">>, <<"self increment">>
    ),
    {SuperStart, SuperEnd, _} = locate(SubSource, <<"super increment">>),
    SuperSite = rename_site(
        list_to_binary(SubFile),
        SuperStart,
        SuperEnd,
        <<"super incrementBy">>,
        <<"super increment">>
    ),
    %% An unrelated candidate site — an arbitrary-receiver send of the same
    %% selector name that must never be auto-rewritten. No source_ref/
    %% prev_source_ref: candidate sites are reported, never spliced.
    CandidatePath = filename:join([ProjDir, "src", "widget.bt"]),
    CandidateSource = <<"Object subclass: Widget\n  bump => aCounter increment\n">>,
    ok = file:write_file(CandidatePath, CandidateSource),
    {CandStart, CandEnd, _} = locate(CandidateSource, <<"increment">>),
    CandidateSite = candidate_site(list_to_binary(CandidatePath), CandStart, CandEnd),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        rename_method_input(
            <<"Counter">>,
            <<"incrementBy">>,
            <<"increment">>,
            instance,
            [DefSite, SelfSite, SuperSite],
            [CandidateSite]
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    {ok, DefBody} = file:read_file(DefFile),
    {ok, SubBody} = file:read_file(SubFile),
    {ok, CandidateBody} = file:read_file(CandidatePath),
    Files = maps:get(files, Summary),
    [
        ?_assertEqual(1, maps:get(flushed, Summary)),
        ?_assertEqual([], maps:get(conflicts, Summary)),
        ?_assertEqual([], maps:get(skipped, Summary)),
        ?_assertEqual(
            <<
                "Object subclass: Counter\n"
                "  incrementBy => self.value := self.value + 1\n"
                "  bump => self incrementBy\n"
            >>,
            DefBody
        ),
        ?_assertEqual(
            <<
                "Counter subclass: SubCounter\n"
                "  bumpTwice => super incrementBy\n"
            >>,
            SubBody
        ),
        %% The candidate site's file is completely untouched — `#increment`
        %% verbatim, never rewritten to `#incrementBy`.
        ?_assertEqual(CandidateSource, CandidateBody),
        ?_assert(lists:member(list_to_binary(DefFile), Files)),
        ?_assert(lists:member(list_to_binary(SubFile), Files)),
        ?_assertNot(lists:member(list_to_binary(CandidatePath), Files)),
        ?_assert(entry_flushed(Seq)),
        ?_assertEqual(false, has_staging_file(DefFile)),
        ?_assertEqual(false, has_staging_file(SubFile))
    ].

%% Explicit acceptance-criteria coverage: `candidate_sites` must never be
%% staged, written, or otherwise touched by flush "under any circumstance" —
%% verified directly against a `.tmp` check, not just the final body, so a
%% regression that stages-then-cleans-up a candidate site would still be
%% caught mid-flush by an equivalent test with a forced abort (see the next
%% test) even though the happy-path test above cannot observe an intermediate
%% `.tmp`.
rename_method_candidate_sites_are_never_written(#{proj_dir := ProjDir}) ->
    DefFile = filename:join([ProjDir, "src", "counter.bt"]),
    DefSource = <<"Object subclass: Counter\n  increment => self.value := self.value + 1\n">>,
    ok = file:write_file(DefFile, DefSource),
    {DefStart, DefEnd, _} = locate(DefSource, <<"increment">>),
    DefSite = rename_site(
        list_to_binary(DefFile), DefStart, DefEnd, <<"incrementBy">>, <<"increment">>
    ),
    CandidatePath = filename:join([ProjDir, "src", "widget.bt"]),
    CandidateSource = <<"Object subclass: Widget\n  bump => aCounter increment\n">>,
    ok = file:write_file(CandidatePath, CandidateSource),
    {CandStart, CandEnd, _} = locate(CandidateSource, <<"increment">>),
    CandidateSite = candidate_site(list_to_binary(CandidatePath), CandStart, CandEnd),
    {ok, _Seq} = beamtalk_workspace_changelog:append(
        rename_method_input(
            <<"Counter">>, <<"incrementBy">>, <<"increment">>, instance, [DefSite], [CandidateSite]
        )
    ),
    {ok, _Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    [
        ?_assertEqual({ok, CandidateSource}, file:read_file(CandidatePath)),
        ?_assertEqual(false, has_staging_file(CandidatePath))
    ].

%% Acceptance criterion: "A Phase A failure (a confirmed site's span no
%% longer resolves) aborts the whole batch". Externally edit the cross-file
%% confirmed sender site so its recorded span no longer matches, then verify
%% neither file was written — not even the definition site's file, which
%% would have staged cleanly on its own.
rename_method_external_edit_on_confirmed_site_aborts_whole_batch(#{proj_dir := ProjDir}) ->
    DefFile = filename:join([ProjDir, "src", "counter.bt"]),
    SubFile = filename:join([ProjDir, "src", "sub_counter.bt"]),
    DefSource = <<"Object subclass: Counter\n  increment => self.value := self.value + 1\n">>,
    SubSource = <<"Counter subclass: SubCounter\n  bumpTwice => super increment\n">>,
    ok = file:write_file(DefFile, DefSource),
    ok = file:write_file(SubFile, SubSource),
    {DefStart, DefEnd, _} = locate(DefSource, <<"increment">>),
    DefSite = rename_site(
        list_to_binary(DefFile), DefStart, DefEnd, <<"incrementBy">>, <<"increment">>
    ),
    {SuperStart, SuperEnd, _} = locate(SubSource, <<"super increment">>),
    SuperSite = rename_site(
        list_to_binary(SubFile),
        SuperStart,
        SuperEnd,
        <<"super incrementBy">>,
        <<"super increment">>
    ),
    {ok, Seq} = beamtalk_workspace_changelog:append(
        rename_method_input(
            <<"Counter">>, <<"incrementBy">>, <<"increment">>, instance, [DefSite, SuperSite], []
        )
    ),
    %% Externally edit SubFile so the recorded span no longer matches.
    ok = file:write_file(
        SubFile, <<"Counter subclass: SubCounter\n  bumpTwice => super somethingElse\n">>
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    Conflicts = maps:get(conflicts, Summary),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assert(length(Conflicts) >= 1),
        %% The whole batch aborted: DefFile is untouched even though its own
        %% splice would have staged cleanly in isolation.
        ?_assertEqual({ok, DefSource}, file:read_file(DefFile)),
        ?_assertEqual(false, has_staging_file(DefFile)),
        ?_assertEqual(false, has_staging_file(SubFile)),
        ?_assertNot(entry_flushed(Seq))
    ].

%% Collision guard: a `'rename-method'` entry sharing a target file with a
%% pending ordinary patch aborts the whole flush rather than racing the two
%% splice mechanisms — mirrors `rename_class_mixed_with_ordinary_patch_is_
%% conflict/1`.
rename_method_mixed_with_ordinary_patch_is_conflict(#{proj_dir := ProjDir}) ->
    DefFile = filename:join([ProjDir, "src", "counter.bt"]),
    DefSource = <<
        "Object subclass: Counter\n"
        "  increment => self.value := self.value + 1\n"
        "  other => 1\n"
    >>,
    ok = file:write_file(DefFile, DefSource),
    {DefStart, DefEnd, _} = locate(DefSource, <<"increment">>),
    DefSite = rename_site(
        list_to_binary(DefFile), DefStart, DefEnd, <<"incrementBy">>, <<"increment">>
    ),
    {ok, RenameSeq} = beamtalk_workspace_changelog:append(
        rename_method_input(
            <<"Counter">>, <<"incrementBy">>, <<"increment">>, instance, [DefSite], []
        )
    ),
    {PatchStart, PatchEnd, PatchOld} = locate(DefSource, <<"other => 1\n">>),
    {ok, PatchSeq} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>,
            <<"other">>,
            <<"other => 2\n">>,
            PatchOld,
            list_to_binary(DefFile),
            PatchStart,
            PatchEnd
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    Conflicts = maps:get(conflicts, Summary),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assert(length(Conflicts) >= 1),
        ?_assertEqual(<<"mixed_rename_method_and_pending_edit">>, maps:get(reason, hd(Conflicts))),
        ?_assertEqual({ok, DefSource}, file:read_file(DefFile)),
        ?_assertNot(entry_flushed(RenameSeq)),
        ?_assertNot(entry_flushed(PatchSeq))
    ].

%% A `'rename-method'` entry and a `'rename-class'` entry rewrite the same file:
%% `widget.bt` names `Counter`, a class being renamed, and has a method of its own
%% being renamed. The class rename first: both are written, in that order (BT-6963).
rename_method_after_rename_class_in_one_file(#{proj_dir := ProjDir}) ->
    #{class := AppendClass, method := AppendMethod, ref := RefPath, old := OldPath, new := NewPath} =
        two_renames_in_one_file(ProjDir),
    RefSource = widget_source(<<"Counter">>, <<"poke">>),
    ClassRenameSeq = AppendClass(RefSource),
    %% Its offsets are those of the text the class rename leaves.
    MethodRenameSeq = AppendMethod(widget_source(<<"Accumulator">>, <<"poke">>)),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    [
        ?_assertEqual(2, maps:get(flushed, Summary)),
        ?_assertEqual([], maps:get(conflicts, Summary)),
        ?_assertEqual(false, filelib:is_regular(OldPath)),
        ?_assertEqual({ok, <<"Object subclass: Accumulator\n">>}, file:read_file(NewPath)),
        ?_assertEqual(
            {ok, widget_source(<<"Accumulator">>, <<"poked">>)}, file:read_file(RefPath)
        ),
        ?_assert(entry_flushed(ClassRenameSeq)),
        ?_assert(entry_flushed(MethodRenameSeq))
    ].

%% The method rename first: it has to be flushed before the class rename, and nothing
%% is written.
rename_class_after_rename_method_in_one_file_is_conflict(#{proj_dir := ProjDir}) ->
    #{class := AppendClass, method := AppendMethod, ref := RefPath, old := OldPath, new := NewPath} =
        two_renames_in_one_file(ProjDir),
    RefSource = widget_source(<<"Counter">>, <<"poke">>),
    MethodRenameSeq = AppendMethod(RefSource),
    ClassRenameSeq = AppendClass(widget_source(<<"Counter">>, <<"poked">>)),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    [
        ?_assertEqual(0, maps:get(flushed, Summary)),
        ?_assertMatch(
            [#{reason := <<"mixed_rename_method_and_pending_edit">>}], maps:get(conflicts, Summary)
        ),
        ?_assertEqual({ok, <<"Object subclass: Counter\n">>}, file:read_file(OldPath)),
        ?_assertEqual({ok, RefSource}, file:read_file(RefPath)),
        ?_assertEqual(false, filelib:is_regular(NewPath)),
        ?_assertNot(entry_flushed(ClassRenameSeq)),
        ?_assertNot(entry_flushed(MethodRenameSeq))
    ].

widget_source(Counter, Poke) ->
    <<"Object subclass: Widget\n  bump => ", Counter/binary, " new\n  ", Poke/binary, " => 1\n">>.

%% The files, and a function per rename that appends it as found in the given text of
%% `widget.bt` and answers its seq.
two_renames_in_one_file(ProjDir) ->
    [OldPath, NewPath, RefPath] = [
        list_to_binary(filename:join([ProjDir, "src", F]))
     || F <- ["counter.bt", "accumulator.bt", "widget.bt"]
    ],
    OldSource = <<"Object subclass: Counter\n">>,
    ok = file:write_file(OldPath, OldSource),
    ok = file:write_file(RefPath, widget_source(<<"Counter">>, <<"poke">>)),
    Site = fun(File, Text, New, Old) ->
        {Start, End, _} = locate(Text, Old),
        rename_site(File, Start, End, New, Old)
    end,
    Append = fun(Input) ->
        {ok, Seq} = beamtalk_workspace_changelog:append(Input),
        Seq
    end,
    #{
        old => OldPath,
        new => NewPath,
        ref => RefPath,
        class => fun(RefText) ->
            Append(
                rename_class_input(<<"Accumulator">>, <<"Counter">>, OldPath, NewPath, [
                    Site(OldPath, OldSource, <<"Accumulator">>, <<"Counter">>),
                    Site(RefPath, RefText, <<"Accumulator new">>, <<"Counter new">>)
                ])
            )
        end,
        method => fun(RefText) ->
            Append(
                rename_method_input(
                    <<"Widget">>,
                    <<"poked">>,
                    <<"poke">>,
                    instance,
                    [Site(RefPath, RefText, <<"poked">>, <<"poke">>)],
                    []
                )
            )
        end
    }.

%% Two DIFFERENT `'rename-method'` entries whose confirmed sites both land in
%% the same file are NOT a collision (unlike `'rename-class'`, which guards
%% rename-vs-rename because a move can race another move's own unlink) — they
%% are applied one after the other (BT-6910). The second rename's span is taken
%% from the text the first one left, as `renameSelector:to:` records it.
rename_method_two_entries_merge_in_same_file(#{proj_dir := ProjDir}) ->
    File = filename:join([ProjDir, "src", "counter.bt"]),
    Source = <<
        "Object subclass: Counter\n"
        "  increment => 1\n"
        "  decrement => 2\n"
    >>,
    ok = file:write_file(File, Source),
    {IncStart, IncEnd, _} = locate(Source, <<"increment">>),
    IncSite = rename_site(
        list_to_binary(File), IncStart, IncEnd, <<"incrementBy">>, <<"increment">>
    ),
    AfterFirst = binary:replace(Source, <<"increment">>, <<"incrementBy">>),
    {DecStart, DecEnd, _} = locate(AfterFirst, <<"decrement">>),
    DecSite = rename_site(
        list_to_binary(File), DecStart, DecEnd, <<"decrementBy">>, <<"decrement">>
    ),
    {ok, Seq1} = beamtalk_workspace_changelog:append(
        rename_method_input(
            <<"Counter">>, <<"incrementBy">>, <<"increment">>, instance, [IncSite], []
        )
    ),
    {ok, Seq2} = beamtalk_workspace_changelog:append(
        rename_method_input(
            <<"Counter">>, <<"decrementBy">>, <<"decrement">>, instance, [DecSite], []
        )
    ),
    {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    {ok, FinalBody} = file:read_file(File),
    [
        ?_assertEqual(2, maps:get(flushed, Summary)),
        ?_assertEqual([], maps:get(conflicts, Summary)),
        ?_assertEqual([list_to_binary(File)], maps:get(files, Summary)),
        ?_assertEqual(
            <<
                "Object subclass: Counter\n"
                "  incrementBy => 1\n"
                "  decrementBy => 2\n"
            >>,
            FinalBody
        ),
        ?_assert(entry_flushed(Seq1)),
        ?_assert(entry_flushed(Seq2))
    ].

%% `confirmDestructive` must be a literal Boolean at both `flush/2` and
%% `flush_kinds/2` — anything else is a structured type error, never coerced.
flush_two_rejects_non_boolean_confirm(_Ctx) ->
    Result = beamtalk_workspace_flush:flush('Counter', not_a_bool),
    [
        ?_assertMatch({error, #beamtalk_error{kind = type_error}}, Result)
    ].

flush_kinds_two_rejects_non_boolean_confirm(_Ctx) ->
    Result = beamtalk_workspace_flush:flush_kinds([instance], not_a_bool),
    [
        ?_assertMatch({error, #beamtalk_error{kind = type_error}}, Result)
    ].

%%====================================================================
%% Pure helpers
%%====================================================================

%% Tier classification (ADR 0113): `'remove-class'` is Tier 2; every other
%% kind (patch, `'new-class'`, `'remove-method'`) is Tier 1.
entry_tier_classifies_remove_class_as_tier2() ->
    {WorkspaceId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    {ok, Pid} = start_changelog(WorkspaceId),
    try
        {ok, _} = beamtalk_workspace_changelog:append(
            remove_class_input(
                <<"Counter">>, <<"Object subclass: Counter\n">>, <<"/proj/src/counter.bt">>
            )
        ),
        [Entry] = beamtalk_workspace_changelog:flushable_pending(),
        ?assertEqual(tier2, beamtalk_workspace_flush:entry_tier(Entry))
    after
        beamtalk_test_proc:shutdown(Pid),
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

entry_tier_classifies_other_kinds_as_tier1() ->
    {WorkspaceId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    {ok, Pid} = start_changelog(WorkspaceId),
    try
        {ok, _} = beamtalk_workspace_changelog:append(
            method_input(
                <<"Counter">>, <<"value">>, <<"new">>, <<"old">>, <<"/proj/src/counter.bt">>, 0, 4
            )
        ),
        {ok, _} = beamtalk_workspace_changelog:append(
            new_class_input(
                <<"Greeter">>, <<"Object subclass: Greeter\n">>, <<"/proj/src/greeter.bt">>
            )
        ),
        {ok, _} = beamtalk_workspace_changelog:append(
            remove_method_input(
                <<"Counter">>, <<"foo">>, instance, <<"/proj/src/counter.bt">>, 5, 9, <<"old2">>
            )
        ),
        Entries = beamtalk_workspace_changelog:flushable_pending(),
        Tiers = [beamtalk_workspace_flush:entry_tier(E) || E <- Entries],
        ?assertEqual([tier1, tier1, tier1], Tiers)
    after
        beamtalk_test_proc:shutdown(Pid),
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

%% ADR 0114 Phase 2: `'rename-class'` joins `'remove-class'` in
%% Tier 2 — a destructive flush gate, since it moves (and unlinks) a file.
entry_tier_classifies_rename_class_as_tier2() ->
    {WorkspaceId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    {ok, Pid} = start_changelog(WorkspaceId),
    try
        {ok, _} = beamtalk_workspace_changelog:append(
            rename_class_input(
                <<"Accumulator">>,
                <<"Counter">>,
                <<"/proj/src/counter.bt">>,
                <<"/proj/src/accumulator.bt">>,
                [rename_site(<<"/proj/src/counter.bt">>, 0, 7, <<"Accumulator">>, <<"Counter">>)]
            )
        ),
        [Entry] = beamtalk_workspace_changelog:flushable_pending(),
        ?assertEqual(tier2, beamtalk_workspace_flush:entry_tier(Entry))
    after
        beamtalk_test_proc:shutdown(Pid),
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

%% ADR 0114 Phase 3: `'rename-method'` joins `'remove-class'`/
%% `'rename-class'` in Tier 2 — a destructive flush gate, since it rewrites
%% every confirmed sender site across the project, not just the definition.
entry_tier_classifies_rename_method_as_tier2() ->
    {WorkspaceId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    {ok, Pid} = start_changelog(WorkspaceId),
    try
        {ok, _} = beamtalk_workspace_changelog:append(
            rename_method_input(
                <<"Counter">>,
                <<"incrementBy">>,
                <<"increment">>,
                instance,
                [rename_site(<<"/proj/src/counter.bt">>, 0, 9, <<"incrementBy">>, <<"increment">>)],
                []
            )
        ),
        [MethodEntry] = beamtalk_workspace_changelog:flushable_pending(),
        ?assertEqual(tier2, beamtalk_workspace_flush:entry_tier(MethodEntry))
    after
        beamtalk_test_proc:shutdown(Pid),
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

%% `resolve_new_path/1` prefers a recorded `new_path` verbatim over deriving
%% one — forward-compatible with a future producer (e.g. `moveClass:to:`)
%% that records an explicit target path.
resolve_new_path_prefers_recorded_value() ->
    {WorkspaceId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    {ok, Pid} = start_changelog(WorkspaceId),
    try
        {ok, _} = beamtalk_workspace_changelog:append(
            rename_class_input(
                <<"Accumulator">>,
                <<"Counter">>,
                <<"/proj/src/counter.bt">>,
                <<"/proj/src/somewhere_else.bt">>,
                [rename_site(<<"/proj/src/counter.bt">>, 0, 7, <<"Accumulator">>, <<"Counter">>)]
            )
        ),
        [Entry] = beamtalk_workspace_changelog:flushable_pending(),
        ?assertEqual(
            <<"/proj/src/somewhere_else.bt">>,
            beamtalk_workspace_flush_rename:resolve_new_path(Entry)
        )
    after
        beamtalk_test_proc:shutdown(Pid),
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

%% `resolve_new_path/1` derives a target path when the entry itself did not
%% record one (today's only producer, `classRenameTo/2`, always logs
%% `new_path => undefined`) — preserving an EXACT-match old basename style
%% (`Counter.bt`) for the new one (`Accumulator.bt`), not forcing snake_case.
resolve_new_path_derives_exact_style_from_old_path() ->
    {WorkspaceId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    {ok, Pid} = start_changelog(WorkspaceId),
    try
        Input = rename_class_input(
            <<"Accumulator">>,
            <<"Counter">>,
            <<"/proj/src/Counter.bt">>,
            undefined,
            [rename_site(<<"/proj/src/Counter.bt">>, 0, 7, <<"Accumulator">>, <<"Counter">>)]
        ),
        {ok, _} = beamtalk_workspace_changelog:append(Input),
        [Entry] = beamtalk_workspace_changelog:flushable_pending(),
        ?assertEqual(
            <<"/proj/src/Accumulator.bt">>, beamtalk_workspace_flush_rename:resolve_new_path(Entry)
        )
    after
        beamtalk_test_proc:shutdown(Pid),
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

%% Same, but the old file used the snake_case convention (`counter.bt`) — the
%% derived new path follows suit (`accumulator.bt`), not `Accumulator.bt`.
resolve_new_path_derives_snake_case_style_from_old_path() ->
    {WorkspaceId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    {ok, Pid} = start_changelog(WorkspaceId),
    try
        Input = rename_class_input(
            <<"Accumulator">>,
            <<"Counter">>,
            <<"/proj/src/counter.bt">>,
            undefined,
            [rename_site(<<"/proj/src/counter.bt">>, 0, 7, <<"Accumulator">>, <<"Counter">>)]
        ),
        {ok, _} = beamtalk_workspace_changelog:append(Input),
        [Entry] = beamtalk_workspace_changelog:flushable_pending(),
        ?assertEqual(
            <<"/proj/src/accumulator.bt">>, beamtalk_workspace_flush_rename:resolve_new_path(Entry)
        )
    after
        beamtalk_test_proc:shutdown(Pid),
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

%% Windows regression: a derived new path must preserve the exact
%% drive-letter case of `old_path` (e.g. `C:` stays `C:`, never lower-cased
%% to `c:`) — `filename:join/2` mangles this on win32, which is why
%% `derive_new_path/3` deliberately no longer uses it. This assertion holds
%% on any host, since the fix replaced `filename:join/2` with plain string
%% concatenation that is not win32-mode-dependent.
resolve_new_path_preserves_drive_letter_case() ->
    {WorkspaceId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    {ok, Pid} = start_changelog(WorkspaceId),
    try
        Input = rename_class_input(
            <<"Accumulator">>,
            <<"Counter">>,
            <<"C:/proj/src/Counter.bt">>,
            undefined,
            [rename_site(<<"C:/proj/src/Counter.bt">>, 0, 7, <<"Accumulator">>, <<"Counter">>)]
        ),
        {ok, _} = beamtalk_workspace_changelog:append(Input),
        [Entry] = beamtalk_workspace_changelog:flushable_pending(),
        ?assertEqual(
            <<"C:/proj/src/Accumulator.bt">>,
            beamtalk_workspace_flush_rename:resolve_new_path(Entry)
        )
    after
        beamtalk_test_proc:shutdown(Pid),
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

%% Nightly Windows regression: a derived new path must preserve `old_path`'s
%% backslash directory separators verbatim (e.g. `C:\proj\src` stays
%% `C:\proj\src`, never rewritten to `C:/proj/src`) — `filename:dirname/1`
%% always normalizes `\` to `/` in its output (per its own implementation
%% and doc example: `filename:dirname("\\usr\\src/kalle.erl")` returns
%% `"/usr/src"`), which is why `derive_new_path/3` uses the OS-independent
%% `raw_dirname/1` instead. This assertion holds on any host, since
%% `raw_dirname/1` recognizes both `/` and `\` as separators unconditionally
%% rather than only when `os:type/0` reports `win32`.
resolve_new_path_preserves_backslash_separators() ->
    {WorkspaceId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    {ok, Pid} = start_changelog(WorkspaceId),
    try
        Input = rename_class_input(
            <<"Accumulator">>,
            <<"Counter">>,
            <<"C:\\proj\\src\\Counter.bt">>,
            undefined,
            [rename_site(<<"C:\\proj\\src\\Counter.bt">>, 0, 7, <<"Accumulator">>, <<"Counter">>)]
        ),
        {ok, _} = beamtalk_workspace_changelog:append(Input),
        [Entry] = beamtalk_workspace_changelog:flushable_pending(),
        ?assertEqual(
            <<"C:\\proj\\src/Accumulator.bt">>,
            beamtalk_workspace_flush_rename:resolve_new_path(Entry)
        )
    after
        beamtalk_test_proc:shutdown(Pid),
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

%% `old_path` with no directory component (`filename:dirname/1` returns
%% `"."`) derives a bare filename, not a `"./"`-prefixed one.
resolve_new_path_derives_path_with_no_directory() ->
    {WorkspaceId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    {ok, Pid} = start_changelog(WorkspaceId),
    try
        Input = rename_class_input(
            <<"Accumulator">>,
            <<"Counter">>,
            <<"Counter.bt">>,
            undefined,
            [rename_site(<<"Counter.bt">>, 0, 7, <<"Accumulator">>, <<"Counter">>)]
        ),
        {ok, _} = beamtalk_workspace_changelog:append(Input),
        [Entry] = beamtalk_workspace_changelog:flushable_pending(),
        ?assertEqual(<<"Accumulator.bt">>, beamtalk_workspace_flush_rename:resolve_new_path(Entry))
    after
        beamtalk_test_proc:shutdown(Pid),
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

%% `old_path` at the filesystem root (`filename:dirname/1` returns the
%% trailing-slash `"/"`) must not produce a doubled separator (`"//..."`).
resolve_new_path_derives_path_at_filesystem_root() ->
    {WorkspaceId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    {ok, Pid} = start_changelog(WorkspaceId),
    try
        Input = rename_class_input(
            <<"Accumulator">>,
            <<"Counter">>,
            <<"/Counter.bt">>,
            undefined,
            [rename_site(<<"/Counter.bt">>, 0, 7, <<"Accumulator">>, <<"Counter">>)]
        ),
        {ok, _} = beamtalk_workspace_changelog:append(Input),
        [Entry] = beamtalk_workspace_changelog:flushable_pending(),
        ?assertEqual(<<"/Accumulator.bt">>, beamtalk_workspace_flush_rename:resolve_new_path(Entry))
    after
        beamtalk_test_proc:shutdown(Pid),
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

splice_is_pure_byte_replace() ->
    Body = <<"hello world">>,
    Result = beamtalk_workspace_flush:splice(Body, {6, 11}, <<"there">>),
    ?assertEqual(<<"hello there">>, Result).

splice_at_start_of_file() ->
    Body = <<"abcdef">>,
    Result = beamtalk_workspace_flush:splice(Body, {0, 3}, <<"XYZ">>),
    ?assertEqual(<<"XYZdef">>, Result).

splice_at_end_of_file() ->
    Body = <<"abcdef">>,
    Result = beamtalk_workspace_flush:splice(Body, {3, 6}, <<"XYZ">>),
    ?assertEqual(<<"abcXYZ">>, Result).

group_by_file_preserves_seq_order() ->
    %% Append two entries against File1, one against File2; after grouping the
    %% File1 group should list them in seq-ascending order.
    {WorkspaceId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    {ok, Pid} = start_changelog(WorkspaceId),
    try
        File1 = <<"/proj/src/counter.bt">>,
        File2 = <<"/proj/src/widget.bt">>,
        {ok, _} = beamtalk_workspace_changelog:append(
            method_input(
                <<"Counter">>, <<"inc">>, <<"new1">>, <<"old1">>, File1, 0, 4
            )
        ),
        {ok, _} = beamtalk_workspace_changelog:append(
            method_input(
                <<"Widget">>, <<"render">>, <<"new2">>, <<"old2">>, File2, 0, 4
            )
        ),
        {ok, _} = beamtalk_workspace_changelog:append(
            method_input(
                <<"Counter">>, <<"dec">>, <<"new3">>, <<"old3">>, File1, 5, 9
            )
        ),
        Entries = beamtalk_workspace_changelog:flushable_pending(),
        Groups = beamtalk_workspace_flush:group_by_file(Entries),
        {value, {_, F1Entries}} = lists:search(
            fun({F, _}) -> F =:= File1 end, Groups
        ),
        Selectors = [beamtalk_workspace_changelog:entry_selector(E) || E <- F1Entries],
        ?assertEqual([<<"inc">>, <<"dec">>], Selectors)
    after
        beamtalk_test_proc:shutdown(Pid),
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

%%====================================================================
%% Helpers
%%====================================================================

method_input(Class, Selector, NewBody, OldBody, File, Start, End) ->
    #{
        class => Class,
        selector => Selector,
        kind => instance,
        source => NewBody,
        prev_source => OldBody,
        intent => durable,
        flushable => true,
        author => <<"sess-test">>,
        author_kind => human,
        source_file => File,
        span => #{start => Start, 'end' => End}
    }.

%% A flushable `'remove-method'` entry (ADR 0112), shaped like
%% `beamtalk_repl_loader:emit_remove_change_entry/6` +
%% `resolve_removal_span_entry/6` actually build: `side` explicit, a resolved
%% `span`/`prev_source` against the on-disk body it would excise (the
%% loader's job, not flush's), and no `source` (a removal has no new body to splice in).
remove_method_input(Class, Selector, Side, File, Start, End, PrevBody) ->
    #{
        class => Class,
        selector => Selector,
        kind => 'remove-method',
        side => Side,
        intent => durable,
        flushable => true,
        author => <<"sess-test">>,
        author_kind => human,
        source_file => File,
        span => #{start => Start, 'end' => End},
        prev_source => PrevBody
    }.

%% A method entry recorded by the install hook as `selector_not_found`: a
%% brand-new method added live, with no span and no prev_source. flush appends
%% it to the file rather than splicing over an existing definition.
append_method_input(Class, Selector, NewBody, File) ->
    #{
        class => Class,
        selector => Selector,
        kind => instance,
        source => NewBody,
        intent => durable,
        flushable => true,
        author => <<"sess-test">>,
        author_kind => human,
        source_file => File
    }.

new_class_input(ClassName, Source, File) ->
    #{
        class => ClassName,
        kind => 'new-class',
        source => Source,
        intent => durable,
        flushable => true,
        author => <<"sess-test">>,
        author_kind => agent,
        source_file => File
    }.

%% A synthetic *flushable* `'class-def'` entry (ADR 0082 extension) —
%% no `selector`/`side` (a class-level redefinition, not a single method), a
%% `span`/`prev_source` against the on-disk region it replaces. Exercises the
%% flush layer's `'class-def'` handling directly, independent of
%% `beamtalk_repl_loader`'s own classification logic (`add_class_def_
%% flushability/2`, covered end-to-end via the loader in
%% `beamtalk_repl_loader_tests.erl`).
class_def_input(Class, NewSource, OldSource, File, Start, End) ->
    #{
        class => Class,
        kind => 'class-def',
        source => NewSource,
        prev_source => OldSource,
        intent => durable,
        flushable => true,
        author => <<"sess-test">>,
        author_kind => human,
        source_file => File,
        span => #{start => Start, 'end' => End}
    }.

%% A flushable `'remove-class'` entry (ADR 0113), shaped like
%% `beamtalk_repl_loader:do_emit_remove_class_change_entry/4` actually builds:
%% no `selector`/`side`/`span`/`source` (a whole-file removal, nothing
%% replaces the deleted text), `prev_source` carries the class's full prior
%% source for `revert:` (a later phase) and for flush's own `already gone`
%% soft-success bookkeeping.
remove_class_input(ClassName, PrevSource, File) ->
    #{
        class => ClassName,
        kind => 'remove-class',
        intent => durable,
        flushable => true,
        author => <<"sess-test">>,
        author_kind => human,
        source_file => File,
        prev_source => PrevSource
    }.

%% A flushable `'rename-class'` append_input (ADR 0114):
%% `sites[0]` is always the class's own declaration site, whose `sourceFile`
%% is `OldPath` — matching what `beamtalk_class_refactor:classRenameTo/2`
%% actually records (`capture_class_removal_snapshot/1` captures the OLD
%% class's source file BEFORE any rename happens), NOT `NewPath` — see
%% `beamtalk_workspace_flush`'s own "Atomicity (class rename)" moduledoc
%% section for why this matters (the declaration's own splice reads from
%% `OldPath`, not `NewPath`, since the file hasn't moved yet at flush time).
rename_class_input(NewClass, OldClass, OldPath, NewPath, Sites) ->
    #{
        class => NewClass,
        kind => 'rename-class',
        old_class => OldClass,
        old_path => OldPath,
        new_path => NewPath,
        sites => Sites,
        intent => durable,
        flushable => true,
        author => <<"sess-test">>,
        author_kind => human
    }.

%% A move whose two paths name one file, as 0.9.0 could record it for a project that is
%% reached through a link, keeps the file. So does one by a junction, or in another case on
%% a disk that ignores case (BT-7024). A name that this platform doesn't have is left out.
move_onto_the_same_file_keeps_it_test_() ->
    [
        {setup, fun beamtalk_test_fs:start_changelog_workspace/0,
            fun beamtalk_test_fs:stop_changelog_workspace/1, fun(_) ->
                move_onto_the_same_file(Name)
            end}
     || Name <- [link, junction, directory_case, file_case]
    ].

move_onto_the_same_file(Name) ->
    beamtalk_test_boot:compiler(),
    Dir = beamtalk_test_fs:tmp_dir("flush_same_file"),
    Link = Dir ++ "-link",
    File = "moved_onto_itself.bt",
    {Made, SamePath} =
        case Name of
            link ->
                {file:make_symlink(Dir, Link), filename:join(Link, File)};
            junction ->
                {
                    element(1, os:type()) =:= win32 andalso
                        beamtalk_test_fs:mklink("/J", Link, Dir),
                    filename:join(Link, File)
                };
            directory_case ->
                Upper = string:uppercase(filename:basename(Dir)),
                {ok, filename:join([filename:dirname(Dir), Upper, File])};
            file_case ->
                {ok, filename:join(Dir, string:uppercase(File))}
        end,
    Source = <<"Value subclass: MovedOntoItself\n\n  one => 1\n">>,
    Path = list_to_binary(filename:join(Dir, File)),
    ok = file:write_file(Path, Source),
    Header = <<"Value subclass: MovedOntoItself">>,
    Site = rename_site(Path, 0, byte_size(Header), Header, Header),
    {ok, _} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"MovedOntoItself">>, <<"MovedOntoItself">>, Path, list_to_binary(SamePath), [Site]
        )
    ),
    Same = filelib:is_file(SamePath),
    Result = [beamtalk_workspace_flush:flush_including_destructive() || Same],
    After = file:read_file(Path),
    Files = filelib:wildcard("*", Dir),
    beamtalk_test_fs:rm_rf(Link),
    beamtalk_test_fs:rm_rf(Dir),
    {atom_to_list(Name), [
        %% Windows may not give the privilege to make links.
        ?_assert(Made =:= ok orelse Name =:= junction orelse element(1, os:type()) =:= win32),
        ?_assert(lists:all(fun({ok, #{flushed := N}}) -> N =:= 1 end, Result)),
        ?_assertEqual({ok, Source}, After),
        ?_assertMatch([_], Files)
    ]}.

%% One `site()` map for a `'rename-class'`/`'rename-method'` entry, with its
%% `source_ref`/`prev_source_ref` bodies actually persisted to the ChangeLog's
%% `sources/` directory (via `store_site_body/1`) so `beamtalk_workspace_flush`
%% can read them back through `read_site_body/1` — unlike
%% `beamtalk_workspace_changelog_tests.erl`'s own `site_map/2` fixture, which
%% is schema-only and leaves both refs `undefined` (it never round-trips
%% through flush).
rename_site(SourceFile, Start, End, NewText, PrevText) ->
    {ok, NewRef} = beamtalk_workspace_changelog:store_site_body(NewText),
    {ok, PrevRef} = beamtalk_workspace_changelog:store_site_body(PrevText),
    #{
        source_file => SourceFile,
        span => #{start => Start, 'end' => End},
        source_ref => NewRef,
        prev_source_ref => PrevRef
    }.

%% A flushable `'rename-method'` append_input (ADR 0114):
%% `sites[0]` is always the definition site, `sites[1..]` are every
%% *confirmed* self/super sender site; `CandidateSites` are reported-only —
%% flush must never stage, write, or otherwise touch them.
rename_method_input(Class, NewSelector, OldSelector, Side, Sites, CandidateSites) ->
    #{
        class => Class,
        selector => NewSelector,
        old_selector => OldSelector,
        kind => 'rename-method',
        side => Side,
        sites => Sites,
        candidate_sites => CandidateSites,
        intent => durable,
        flushable => true,
        author => <<"sess-test">>,
        author_kind => human
    }.

%% One `candidate_site()` map (ADR 0114): reported for human/agent
%% review, never spliced — no `source_ref`/`prev_source_ref`.
candidate_site(SourceFile, Start, End) ->
    #{
        source_file => SourceFile,
        span => #{start => Start, 'end' => End}
    }.

%% Build the sources/ filename for a seq (mirrors the changelog's zero-padded
%% naming): "000042-source.bt" / "000042-prev.bt".
source_ref_name(Seq, Suffix) ->
    lists:flatten(io_lib:format("~6..0b~s", [Seq, Suffix])).

%% Find Needle in Haystack; return {Start, End, ActualBytes}. Crashes if not
%% found so the test fails loudly rather than silently miscomputing offsets.
locate(Haystack, Needle) ->
    {Start, Len} = binary:match(Haystack, Needle),
    {Start, Start + Len, Needle}.

%% Look up an entry by seq and report its flushed flag.
entry_flushed(Seq) ->
    [Entry] = [
        E
     || E <- beamtalk_workspace_changelog:entries(),
        beamtalk_workspace_changelog:entry_seq(E) =:= Seq
    ],
    beamtalk_workspace_changelog:entry_flushed(Entry).

%%====================================================================
%% FlushCompleted announcement (ADR 0093 §2)
%%====================================================================

%% `announce_flush_completed/2` publishes the typed FlushCompleted event on the
%% SystemAnnouncer bus with the flushed files and their per-file kinds — the
%% sole flush-completion push source; the legacy `beamtalk_flush_events`
%% broadcast no longer exists. Subscribed with a fun handler so
%% the veneer async dispatch invokes it and we can assert on the typed event
%% map.
announce_flush_completed_emits_typed_event_test() ->
    ok = beamtalk_announcements:ensure_started(),
    Collector = self(),
    {ok, SubRef} = beamtalk_announcements:subscribe(
        'FlushCompleted', self(), fun(E) -> Collector ! {flush_evt, E} end, false
    ),
    Files = [<<"/ws/src/Foo.bt">>, <<"/ws/src/Bar.bt">>],
    FileKinds = [
        #{file => <<"/ws/src/Foo.bt">>, kind => 'new-class'},
        #{file => <<"/ws/src/Bar.bt">>, kind => instance}
    ],
    try
        ok = beamtalk_workspace_flush:announce_flush_completed(Files, FileKinds),
        ?awaitMessage({flush_evt, Event}, 1000),
        ?assertMatch(
            #{
                '$beamtalk_class' := 'FlushCompleted',
                files := Files,
                fileKinds := FileKinds
            },
            Event
        )
    after
        beamtalk_announcements:unsubscribe(SubRef)
    end.

%% End-to-end (ADR 0113 LSP follow-up): a real `flush_including_
%% destructive/0` round trip covering all three LSP-relevant buckets in one
%% pass — a `new-class` creation, an ordinary `instance` patch, and a
%% (confirmed) `remove-class` deletion — announces a `fileKinds` entry per
%% file whose `kind` matches that file's own `ChangeEntry.kind` verbatim, so
%% a subscriber (the LSP) can bucket `CreateFile`/`DeleteFile`/patch without
%% an on-disk existence check.
flush_announces_file_kinds_for_mixed_entries(#{proj_dir := ProjDir}) ->
    ok = beamtalk_announcements:ensure_started(),
    Collector = self(),
    {ok, SubRef} = beamtalk_announcements:subscribe(
        'FlushCompleted', self(), fun(E) -> Collector ! {flush_evt, E} end, false
    ),
    NewClassFile = filename:join([ProjDir, "src", "greeter.bt"]),
    NewSource = <<"Object subclass: Greeter\n  hi => 7\n">>,
    PatchFile = filename:join([ProjDir, "src", "counter.bt"]),
    PatchOriginal = <<"Object subclass: Counter\n  foo => 1\n">>,
    ok = file:write_file(PatchFile, PatchOriginal),
    RemoveFile = filename:join([ProjDir, "src", "widget.bt"]),
    RemoveOriginal = <<"Object subclass: Widget\n  render => nil\n">>,
    ok = file:write_file(RemoveFile, RemoveOriginal),
    {Start, End, OldBody} = locate(PatchOriginal, <<"foo => 1\n">>),
    {ok, _} = beamtalk_workspace_changelog:append(
        new_class_input(<<"Greeter">>, NewSource, list_to_binary(NewClassFile))
    ),
    {ok, _} = beamtalk_workspace_changelog:append(
        method_input(
            <<"Counter">>,
            <<"foo">>,
            <<"foo => 2\n">>,
            OldBody,
            list_to_binary(PatchFile),
            Start,
            End
        )
    ),
    {ok, _} = beamtalk_workspace_changelog:append(
        remove_class_input(<<"Widget">>, RemoveOriginal, list_to_binary(RemoveFile))
    ),
    try
        {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
        Event =
            begin
                ?awaitMessage({flush_evt, E}, 1000),
                E
            end,
        FileKinds = maps:get(fileKinds, Event),
        KindOf = fun(FilePath) ->
            [Kind] = [
                maps:get(kind, M)
             || M <- FileKinds, maps:get(file, M) =:= list_to_binary(FilePath)
            ],
            Kind
        end,
        [
            ?_assertEqual(3, maps:get(flushed, Summary)),
            ?_assertEqual('new-class', KindOf(NewClassFile)),
            ?_assertEqual(instance, KindOf(PatchFile)),
            ?_assertEqual('remove-class', KindOf(RemoveFile))
        ]
    after
        beamtalk_announcements:unsubscribe(SubRef)
    end.

%% ADR 0114 LSP follow-up: a real `'rename-class'` flush's
%% `fileKinds` entries distinguish the moved declaration file (kind
%% `'rename-class'` PLUS `oldFile`, the file `file_kind_map/1` builds from the
%% one `op = move` `#prepared{}` record) from the ordinary same-batch
%% reference-rewrite file (kind `'rename-class'`, no `oldFile` — its own
%% `#prepared{}` record has `op = write`) — the only signal on the wire that
%% lets the LSP tell "this file needs a `RenameFile`" apart from "this file
%% needs an ordinary patch" when both share the same entry kind.
flush_announces_old_file_for_rename_class_move(#{proj_dir := ProjDir}) ->
    OldPath = filename:join([ProjDir, "src", "counter.bt"]),
    NewPath = filename:join([ProjDir, "src", "accumulator.bt"]),
    RefPath = filename:join([ProjDir, "src", "widget.bt"]),
    OldSource = <<"Object subclass: Counter\n  value => 0\n">>,
    RefSource = <<"Object subclass: Widget\n  makeCounter => Counter new\n">>,
    ok = file:write_file(OldPath, OldSource),
    ok = file:write_file(RefPath, RefSource),
    {DeclStart, DeclEnd, _} = locate(OldSource, <<"Counter">>),
    DeclSite = rename_site(
        list_to_binary(OldPath), DeclStart, DeclEnd, <<"Accumulator">>, <<"Counter">>
    ),
    {RefStart, RefEnd, _} = locate(RefSource, <<"Counter new">>),
    RefSite = rename_site(
        list_to_binary(RefPath), RefStart, RefEnd, <<"Accumulator new">>, <<"Counter new">>
    ),
    ok = beamtalk_announcements:ensure_started(),
    Collector = self(),
    {ok, SubRef} = beamtalk_announcements:subscribe(
        'FlushCompleted', self(), fun(E) -> Collector ! {flush_evt, E} end, false
    ),
    {ok, _Seq} = beamtalk_workspace_changelog:append(
        rename_class_input(
            <<"Accumulator">>,
            <<"Counter">>,
            list_to_binary(OldPath),
            list_to_binary(NewPath),
            [DeclSite, RefSite]
        )
    ),
    try
        {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
        Event =
            begin
                ?awaitMessage({flush_evt, E}, 1000),
                E
            end,
        FileKinds = maps:get(fileKinds, Event),
        EntryFor = fun(FilePath) ->
            [M] = [M || M <- FileKinds, maps:get(file, M) =:= list_to_binary(FilePath)],
            M
        end,
        MovedEntry = EntryFor(NewPath),
        RefEntry = EntryFor(RefPath),
        [
            ?_assertEqual(1, maps:get(flushed, Summary)),
            ?_assertEqual('rename-class', maps:get(kind, MovedEntry)),
            ?_assertEqual(list_to_binary(OldPath), maps:get(oldFile, MovedEntry)),
            ?_assertEqual('rename-class', maps:get(kind, RefEntry)),
            ?_assertNot(maps:is_key(oldFile, RefEntry))
        ]
    after
        beamtalk_announcements:unsubscribe(SubRef)
    end.

%% ADR 0114 LSP follow-up: a real `'rename-method'` flush's
%% `fileKinds` carries a `'rename-method'` entry for the definition site and
%% every CONFIRMED sender site — never for a `candidate_sites` entry, which
%% is never staged/written at all and so can never appear in `Files`/
%% `fileKinds` in the first place.
flush_announces_rename_method_kind_for_confirmed_sites(#{proj_dir := ProjDir}) ->
    DefFile = filename:join([ProjDir, "src", "counter.bt"]),
    SubFile = filename:join([ProjDir, "src", "sub_counter.bt"]),
    CandidatePath = filename:join([ProjDir, "src", "widget.bt"]),
    DefSource = <<
        "Object subclass: Counter\n"
        "  increment => self.value := self.value + 1\n"
        "  bump => self increment\n"
    >>,
    SubSource = <<
        "Counter subclass: SubCounter\n"
        "  bumpTwice => super increment\n"
    >>,
    CandidateSource = <<"Object subclass: Widget\n  bump => aCounter increment\n">>,
    ok = file:write_file(DefFile, DefSource),
    ok = file:write_file(SubFile, SubSource),
    ok = file:write_file(CandidatePath, CandidateSource),
    {DefStart, DefEnd, _} = locate(DefSource, <<"increment">>),
    DefSite = rename_site(
        list_to_binary(DefFile), DefStart, DefEnd, <<"incrementBy">>, <<"increment">>
    ),
    {SuperStart, SuperEnd, _} = locate(SubSource, <<"super increment">>),
    SuperSite = rename_site(
        list_to_binary(SubFile),
        SuperStart,
        SuperEnd,
        <<"super incrementBy">>,
        <<"super increment">>
    ),
    {CandStart, CandEnd, _} = locate(CandidateSource, <<"increment">>),
    CandidateSite = candidate_site(list_to_binary(CandidatePath), CandStart, CandEnd),
    ok = beamtalk_announcements:ensure_started(),
    Collector = self(),
    {ok, SubRef} = beamtalk_announcements:subscribe(
        'FlushCompleted', self(), fun(E) -> Collector ! {flush_evt, E} end, false
    ),
    {ok, _Seq} = beamtalk_workspace_changelog:append(
        rename_method_input(
            <<"Counter">>,
            <<"incrementBy">>,
            <<"increment">>,
            instance,
            [DefSite, SuperSite],
            [CandidateSite]
        )
    ),
    try
        {ok, Summary} = beamtalk_workspace_flush:flush_including_destructive(),
        Event =
            begin
                ?awaitMessage({flush_evt, E}, 1000),
                E
            end,
        FileKinds = maps:get(fileKinds, Event),
        KindsByFile = [{maps:get(file, M), maps:get(kind, M)} || M <- FileKinds],
        [
            ?_assertEqual(1, maps:get(flushed, Summary)),
            ?_assertEqual(
                {'rename-method', 'rename-method'},
                {
                    proplists:get_value(list_to_binary(DefFile), KindsByFile),
                    proplists:get_value(list_to_binary(SubFile), KindsByFile)
                }
            ),
            ?_assertEqual(
                undefined, proplists:get_value(list_to_binary(CandidatePath), KindsByFile)
            )
        ]
    after
        beamtalk_announcements:unsubscribe(SubRef)
    end.

%% An empty file list announces nothing (parity with the legacy broadcast's
%% empty-rename skip).
announce_flush_completed_empty_is_silent_test() ->
    ok = beamtalk_announcements:ensure_started(),
    Collector = self(),
    {ok, SubRef} = beamtalk_announcements:subscribe(
        'FlushCompleted', self(), fun(E) -> Collector ! {flush_evt_empty, E} end, false
    ),
    try
        ok = beamtalk_workspace_flush:announce_flush_completed([], []),
        %% sleep: proves an empty flush announces nothing
        receive
            {flush_evt_empty, _} -> ?assert(false)
        after 200 -> ok
        end
    after
        beamtalk_announcements:unsubscribe(SubRef)
    end.

has_staging_file_sees_unique_and_legacy_names_test() ->
    Dir = "has_staging_file_test_dir",
    ok = filelib:ensure_path(Dir),
    File = filename:join(Dir, "a.bt"),
    try
        ?assertEqual(false, has_staging_file(File)),
        ok = file:write_file(File ++ ".bt-staging.42.tmp", <<>>),
        ?assert(has_staging_file(File)),
        ok = file:delete(File ++ ".bt-staging.42.tmp"),
        ok = file:write_file(File ++ ".tmp", <<>>),
        ?assert(has_staging_file(File))
    after
        _ = file:del_dir_r(Dir)
    end.

%% True when a write to `File` left a staging file behind: the legacy fixed
%% `<File>.tmp` or a `beamtalk_workspace_file` unique `<File>.bt-staging.<N>.tmp`
%% (BT-4683). Checking only `<File>.tmp` can no longer fail now that staging
%% uses unique names.
has_staging_file(File) ->
    filelib:is_regular(File ++ ".tmp") orelse
        filelib:wildcard(filename:basename(File) ++ ".bt-staging.*.tmp", filename:dirname(File)) =/=
            [].

%% A rejected element is quoted without the fields of a value whose class is not
%% known here (BT-6812).
flush_kinds_error_hides_the_fields_of_a_value_test() ->
    Value = #{?BT_CLASS_TAG_KEY => 'Bt6812FlushKind', key => <<"zqxv-flush-marker">>},
    {error, Error} = beamtalk_workspace_flush:flush_kinds([Value], false),
    Text = beamtalk_error:format(Error),
    ?assertMatch({_, _}, binary:match(Text, <<"Bt6812FlushKind">>)),
    ?assertEqual(nomatch, binary:match(Text, <<"zqxv-flush-marker">>)).
