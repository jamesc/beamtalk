%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_changelog_tests).

-moduledoc """
Unit tests for beamtalk_workspace_changelog (ADR 0082 Phase 1).

Covers:
- append + sequence assignment + ETS state
- two-part on-disk layout (changes.jsonl metadata + sources/*.bt bodies)
- crash-safety (no .tmp leftovers; metadata references existing bodies)
- JSON round-trip of the ChangeEntry schema
- restart semantics: fresh epoch, prior-epoch tagging, orphan tagging
- bounded ring rotation with archive segments
- run-mode (no workspace_id): memory-only, no disk artifacts
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%====================================================================
%% Fixtures
%%====================================================================

%% Each test runs against a fresh temp workspace dir so disk state is isolated.
%% We drive the gen_server with a synthetic workspace_id and point HOME at the
%% temp dir, mirroring how a real workspace resolves <home>/.beamtalk/...
changelog_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun append_assigns_sequential_seqs/1,
        fun append_writes_two_part_layout/1,
        fun append_metadata_line_bounded_regardless_of_body_size/1,
        fun append_no_tmp_leftovers/1,
        fun append_new_class_has_no_prev_or_span/1,
        fun json_round_trip/1,
        fun json_round_trip_of_a_method_in_a_site/1,
        fun changed_code_since_an_entry/1,
        fun active_excludes_nothing_in_fresh_session/1,
        fun change_entries_builds_tagged_maps/1,
        fun change_log_wraps_all_entries/1,
        fun change_entries_marks_active_flag/1,
        fun change_entries_marks_shadowed/1,
        fun change_entries_limit_keeps_newest/1,
        fun change_entries_limit_keeps_pending_first/1,
        fun class_def_entry_does_not_shadow_pending_new_class_entry/1,
        fun dirty_methods_groups_active_by_class/1,
        fun dirty_methods_uses_new_class_placeholder/1,
        fun append_returns_error_on_unwritable_dir/1,
        fun clear_empties_log/1,
        %% ADR 0082 Phase 4
        fun find_revert_target_returns_prev_body/1,
        fun find_revert_target_no_entry_when_unknown/1,
        fun find_revert_target_picks_most_recent_entry/1,
        fun find_revert_target_skips_flushed_entries/1,
        fun find_revert_target_rejects_new_class/1,
        %% Revert completeness. The compiler-dependent
        %% add-method-removal case (a method present in memory but absent from the
        %% on-disk source) is covered end-to-end in the eval/primitives suites,
        %% which set up the full compiler port; here we cover the
        %% no-compiler-needed outcomes (dynamic method, new class, missing file,
        %% class-side modify).
        fun find_revert_target_error_for_sourceless_class/1,
        fun find_revert_target_remove_for_new_class/1,
        fun find_revert_target_error_when_modify_file_missing/1,
        fun find_revert_target_modify_returns_ok_for_class_side/1,
        %% Additional coverage (BT runtime coverage push)
        fun find_revert_target_accepts_binary_selector/1,
        fun find_revert_target_no_prev_source_when_ref_absent/1,
        fun entry_accessors_expose_all_fields/1,
        fun read_prev_source_body_none_for_new_class/1,
        fun mark_flushed_empty_is_noop/1,
        fun mark_flushed_unknown_seqs_is_noop/1,
        fun unknown_call_returns_error/1,
        fun unknown_cast_is_ignored/1,
        fun unknown_info_is_ignored/1,
        fun code_change_returns_state/1,
        fun new_class_value_has_nil_source_file/1,
        %% ADR 0114: rename-class / rename-method schema
        fun rename_class_json_round_trip/1,
        fun added_without_a_file_json_round_trip/1,
        fun rename_method_json_round_trip/1,
        fun written_sites_survive_a_restart/1,
        fun rename_method_decode_drops_malformed_candidate_site/1,
        fun rename_class_entry_accessors_expose_fields/1,
        fun rename_method_entry_accessors_expose_fields/1,
        fun rename_class_does_not_shadow_pending_new_class_entry/1,
        fun dirty_methods_uses_rename_class_placeholder/1,
        fun change_entries_of_a_class_without_a_file/1,
        fun change_entries_handles_rename_class_without_crashing/1,
        fun change_entries_handles_rename_method_without_crashing/1,
        fun target_key_single_element_for_ordinary_kind/1,
        fun target_key_distinct_per_site_for_rename_class/1,
        fun target_key_distinct_per_site_for_rename_method/1,
        fun target_key_skips_null_site_for_dynamic_class_rename/1,
        fun target_key_distinguishes_independent_renames_sharing_a_file/1
    ]}.

%% A write is announced once a reader can see it (BT-6951).
announce_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        {with, [fun(Ctx) -> subscribed(fun() -> Test(Ctx) end) end]}
     || Test <- [
            fun held_back_append_is_announced_when_written/1,
            fun flush_and_clear_are_announced/1,
            fun failed_append_is_not_announced/1
        ]
    ]}.

%% As the IDE is: it reads the ChangeLog on the messages of the `classes` stream.
subscribed(Test) ->
    Bus = beamtalk_test_boot:ensure_server(beamtalk_announcements),
    ok = beamtalk_repl_subscriptions:subscribe(classes),
    try
        Test()
    after
        ok = beamtalk_repl_subscriptions:unsubscribe(classes),
        beamtalk_test_boot:stop_server(Bus)
    end.

%% FFI surface with no gen_server started: must degrade to empty, not crash.
ffi_no_server_test_() ->
    [
        fun change_entries_empty_when_table_absent/0,
        fun change_log_empty_when_table_absent/0,
        fun dirty_methods_empty_when_table_absent/0
    ].

%% These run with no gen_server started so they exercise the table-absent guards.
no_server_test_() ->
    [
        fun entries_returns_empty_when_table_absent/0,
        fun size_returns_zero_when_table_absent/0
    ].

setup() ->
    {WorkspaceId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    {ok, Pid} = beamtalk_workspace_changelog:start_link(#{workspace_id => WorkspaceId}),
    #{pid => Pid, workspace_id => WorkspaceId, tmp_home => TmpHome, old_home => OldHome}.

cleanup(#{pid := Pid, tmp_home := TmpHome, old_home := OldHome}) ->
    beamtalk_test_proc:shutdown(Pid),
    beamtalk_test_fs:restore_home(OldHome),
    beamtalk_test_fs:rm_rf(TmpHome),
    ok.

%%====================================================================
%% append
%%====================================================================

append_assigns_sequential_seqs(_Ctx) ->
    {ok, S0} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"inc">>)),
    {ok, S1} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"dec">>)),
    {ok, S2} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"reset">>)),
    [
        ?_assertEqual(0, S0),
        ?_assertEqual(1, S1),
        ?_assertEqual(2, S2),
        ?_assertEqual(3, beamtalk_workspace_changelog:size())
    ].

append_writes_two_part_layout(#{workspace_id := WsId}) ->
    {ok, Seq} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"inc">>)),
    Dir = beamtalk_workspace_changelog_log:changes_dir(WsId),
    LogPath = filename:join(Dir, "changes.jsonl"),
    SourcePath = filename:join([Dir, "sources", seq_file(Seq, "-source.bt")]),
    PrevPath = filename:join([Dir, "sources", seq_file(Seq, "-prev.bt")]),
    {ok, LogBin} = file:read_file(LogPath),
    [Line | _] = binary:split(LogBin, <<"\n">>, [global, trim_all]),
    Decoded = json:decode(Line),
    [
        ?_assert(filelib:is_regular(SourcePath)),
        ?_assert(filelib:is_regular(PrevPath)),
        ?_assertEqual({ok, <<"^ self value + 1">>}, file:read_file(SourcePath)),
        ?_assertEqual({ok, <<"^ self value">>}, file:read_file(PrevPath)),
        ?_assertEqual(<<"Counter">>, maps:get(<<"class">>, Decoded)),
        ?_assertEqual(<<"inc">>, maps:get(<<"selector">>, Decoded)),
        ?_assertEqual(<<"instance">>, maps:get(<<"kind">>, Decoded)),
        ?_assertEqual(<<"durable">>, maps:get(<<"intent">>, Decoded)),
        ?_assertEqual(true, maps:get(<<"flushable">>, Decoded)),
        ?_assertEqual(<<"human">>, maps:get(<<"author_kind">>, Decoded))
    ].

%% The two-part layout's core invariant: the metadata line size is independent
%% of the method body size (bodies live in sources/, not in the JSON line). A
%% 50 KB body must not bloat the metadata line.
append_metadata_line_bounded_regardless_of_body_size(#{workspace_id := WsId}) ->
    HugeBody = binary:copy(<<"x">>, 50000),
    Input = (durable_input(<<"Counter">>, <<"inc">>))#{source => HugeBody},
    {ok, _} = beamtalk_workspace_changelog:append(Input),
    Dir = beamtalk_workspace_changelog_log:changes_dir(WsId),
    {ok, LogBin} = file:read_file(filename:join(Dir, "changes.jsonl")),
    [Line | _] = binary:split(LogBin, <<"\n">>, [global, trim_all]),
    SourcePath = filename:join([Dir, "sources", seq_file(0, "-source.bt")]),
    [
        %% Metadata line stays small even with a 50 KB method body.
        ?_assert(byte_size(Line) < 500),
        %% ...and the full body is preserved in sources/.
        ?_assertEqual({ok, HugeBody}, file:read_file(SourcePath))
    ].

append_no_tmp_leftovers(#{workspace_id := WsId}) ->
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"inc">>)),
    Dir = beamtalk_workspace_changelog_log:changes_dir(WsId),
    {ok, SourceFiles} = file:list_dir(filename:join(Dir, "sources")),
    Tmps = [F || F <- SourceFiles, lists:suffix(".tmp", F)],
    [?_assertEqual([], Tmps)].

append_new_class_has_no_prev_or_span(#{workspace_id := WsId}) ->
    Input = #{
        class => <<"NewThing">>,
        kind => 'new-class',
        source => <<"class NewThing\nend">>,
        intent => durable,
        flushable => true,
        author => <<"sess-1">>,
        author_kind => human,
        source_file => <<"/proj/src/new_thing.bt">>
    },
    {ok, Seq} = beamtalk_workspace_changelog:append(Input),
    Dir = beamtalk_workspace_changelog_log:changes_dir(WsId),
    PrevPath = filename:join([Dir, "sources", seq_file(Seq, "-prev.bt")]),
    {ok, LogBin} = file:read_file(filename:join(Dir, "changes.jsonl")),
    [Line | _] = binary:split(LogBin, <<"\n">>, [global, trim_all]),
    Decoded = json:decode(Line),
    [
        ?_assertNot(filelib:is_regular(PrevPath)),
        ?_assertEqual(null, maps:get(<<"prev_source_ref">>, Decoded)),
        ?_assertEqual(null, maps:get(<<"span">>, Decoded)),
        ?_assertEqual(null, maps:get(<<"selector">>, Decoded)),
        ?_assertEqual(<<"new-class">>, maps:get(<<"kind">>, Decoded))
    ].

%%====================================================================
%% body_delta/2 — net-vs-disk clean check + diff
%%====================================================================

%% Bodies that match modulo a trailing newline are clean (no net change) — the
%% revert-to-disk case that should drop out of the pending view.
body_delta_clean_modulo_trailing_whitespace_test() ->
    ?assertEqual(
        {true, undefined},
        beamtalk_workspace_changelog_views:body_delta(
            <<"inc => self.v + 1\n">>, <<"inc => self.v + 1">>
        )
    ).

%% A real content change is dirty and carries the on-disk → in-memory diff.
body_delta_dirty_emits_diff_test() ->
    {Clean, Diff} = beamtalk_workspace_changelog_views:body_delta(
        <<"inc => self.v + 1">>, <<"inc => self.v + 2">>
    ),
    ?assertEqual(false, Clean),
    ?assertNotEqual(nomatch, binary:match(Diff, <<"- inc => self.v + 1">>)),
    ?assertNotEqual(nomatch, binary:match(Diff, <<"+ inc => self.v + 2">>)).

%% The on-disk span is file-indented and doc-inclusive; the stored body
%% is the compiler's column-0 form. Same content modulo indentation → clean (so
%% "disappear when clean" fires for real doc-commented, indented methods).
body_delta_clean_modulo_indentation_test() ->
    ?assertEqual(
        {true, undefined},
        beamtalk_workspace_changelog_views:body_delta(
            <<"  /// Increase by one.\n  inc => self.v + 1\n">>,
            <<"/// Increase by one.\ninc => self.v + 1">>
        )
    ).

%% A brand-new method (no on-disk body) diffs as all-added.
body_delta_new_method_all_added_test() ->
    ?assertEqual(
        {false, <<"+ doubled => self.v * 2\n">>},
        beamtalk_workspace_changelog_views:body_delta(<<>>, <<"doubled => self.v * 2">>)
    ).

%%====================================================================
%% Unsaved edits, as the command line reads them from the log (BT-7095)
%%====================================================================

unsaved_edits_match_the_shared_conformance_fixture_test() ->
    #{<<"cases">> := Cases} = beamtalk_test_corpus:load_json_fixture([
        "tests", "conformance", "unsaved_edits_conformance.json"
    ]),
    ?assert(length(Cases) > 0),
    lists:foreach(
        fun(#{<<"name">> := Name, <<"entry">> := Json, <<"unsaved">> := Unsaved}) ->
            Entry = beamtalk_workspace_changelog_codec:entry_from_json(
                iolist_to_binary(json:encode(Json))
            ),
            ?assertEqual(
                {Name, Unsaved},
                {Name, beamtalk_workspace_changelog:is_durable_pending(Entry)}
            )
        end,
        Cases
    ).

%%====================================================================
%% JSON round-trip
%%====================================================================

json_round_trip(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"inc">>)),
    [Entry] = beamtalk_workspace_changelog:entries(),
    Json = beamtalk_workspace_changelog_codec:entry_to_json(Entry),
    Decoded = beamtalk_workspace_changelog_codec:entry_from_json(Json),
    Reencoded = beamtalk_workspace_changelog_codec:entry_to_json(Decoded),
    [?_assertEqual(Json, Reencoded)].

%% An entry from before BT-7154 has no `indent`.
json_round_trip_of_a_method_in_a_site(_Ctx) ->
    Method = #{class => <<"Widget">>, selector => <<"go">>, side => instance, start => 40},
    [
        begin
            Site = site_map(<<"/proj/src/widget.bt">>, #{start => 42, 'end' => 55}),
            {ok, Seq} = beamtalk_workspace_changelog:append(
                (rename_class_input())#{sites => [Site#{method => Written}]}
            ),
            [Entry] = [
                E
             || E <- beamtalk_workspace_changelog:entries(),
                beamtalk_workspace_changelog:entry_seq(E) =:= Seq
            ],
            Decoded = beamtalk_workspace_changelog_codec:entry_from_json(
                beamtalk_workspace_changelog_codec:entry_to_json(Entry)
            ),
            ?_assertMatch(
                [#{method := Written}], beamtalk_workspace_changelog:entry_sites(Decoded)
            )
        end
     || Written <- [Method, Method#{indent => 2}]
    ].

%% Also when read back from the log.
changed_code_since_an_entry(_Ctx) ->
    [Undone, Kept, Middle, LaterUndone, Later] = [
        begin
            {ok, Seq} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, Selector)),
            Seq
        end
     || Selector <- [<<"a">>, <<"b">>, <<"c">>, <<"d">>, <<"e">>]
    ],
    ok = beamtalk_workspace_changelog:retire_entries([Undone, LaterUndone]),
    %% Only the first time counts.
    ok = beamtalk_workspace_changelog:retire_entries([Undone]),
    Changed = [
        beamtalk_workspace_changelog:entry_seq(E)
     || Entry <- beamtalk_workspace_changelog:entries(),
        E <- [
            beamtalk_workspace_changelog_codec:entry_from_json(
                beamtalk_workspace_changelog_codec:entry_to_json(Entry)
            )
        ],
        beamtalk_workspace_changelog:changed_code_since(E, Middle)
    ],
    [
        ?_assertNot(lists:member(Kept, Changed)),
        ?_assertEqual([Undone, Later], lists:sort(Changed))
    ].

%%====================================================================
%% active vs all
%%====================================================================

active_excludes_nothing_in_fresh_session(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"inc">>)),
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"dec">>)),
    [
        ?_assertEqual(2, length(beamtalk_workspace_changelog:active_entries())),
        ?_assertEqual(2, length(beamtalk_workspace_changelog:entries()))
    ].

%%====================================================================
%% Beamtalk FFI surface (ADR 0082 Phase 1)
%%====================================================================

change_entries_builds_tagged_maps(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"inc">>)),
    [Entry] = beamtalk_workspace_changelog_views:change_entries(),
    [
        ?_assertEqual('ChangeEntry', maps:get('$beamtalk_class', Entry)),
        ?_assertEqual('Counter', maps:get(className, Entry)),
        ?_assertEqual(inc, maps:get(selector, Entry)),
        ?_assertEqual(instance, maps:get(kind, Entry)),
        ?_assertEqual(durable, maps:get(intent, Entry)),
        ?_assertEqual(true, maps:get(flushable, Entry)),
        ?_assertEqual(human, maps:get(authorKind, Entry)),
        ?_assertEqual(<<"/proj/src/counter.bt">>, maps:get(sourceFile, Entry)),
        ?_assertEqual(false, maps:get(orphan, Entry)),
        ?_assertEqual(false, maps:get(priorEpoch, Entry)),
        ?_assertEqual(true, maps:get(active, Entry)),
        %% A lone entry has no newer sibling, so it is never shadowed.
        ?_assertEqual(false, maps:get(shadowed, Entry))
    ].

change_log_wraps_all_entries(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"inc">>)),
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"dec">>)),
    Log = beamtalk_workspace_changelog_views:changeLog(),
    Entries = maps:get(entries, Log),
    [
        ?_assertEqual('ChangeLog', maps:get('$beamtalk_class', Log)),
        ?_assertEqual(2, length(Entries)),
        %% Oldest-first ordering preserved.
        ?_assertEqual(inc, maps:get(selector, hd(Entries)))
    ].

%% new-class entries surface a nil selector (not undefined) so Beamtalk reads it
%% as the nil object.
change_entries_marks_active_flag(_Ctx) ->
    NewClassInput = #{
        class => <<"NewThing">>,
        kind => 'new-class',
        source => <<"class NewThing\nend">>,
        intent => durable,
        flushable => true,
        author => <<"sess-1">>,
        author_kind => agent,
        source_file => <<"/proj/src/new_thing.bt">>
    },
    {ok, _} = beamtalk_workspace_changelog:append(NewClassInput),
    [Entry] = beamtalk_workspace_changelog_views:change_entries(),
    [
        ?_assertEqual(nil, maps:get(selector, Entry)),
        ?_assertEqual('new-class', maps:get(kind, Entry)),
        ?_assertEqual(agent, maps:get(authorKind, Entry)),
        ?_assertEqual(true, maps:get(active, Entry))
    ].

%% A method patched twice — or patched then reverted, since a revert is itself a
%% patch (ADR 0082 "Undo") — yields multiple active entries for the same
%% (class, selector). Only the most recent survives the pending view; the older
%% one is tagged `shadowed` so `ChangeLog>>activeEntries` collapses to one row
%% per method. A different selector is never shadowed.
change_entries_marks_shadowed(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"inc">>)),
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"inc">>)),
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"dec">>)),
    [E0, E1, E2] = beamtalk_workspace_changelog_views:change_entries(),
    [
        %% Oldest Counter>>inc: active but shadowed by the newer inc entry.
        ?_assertEqual(0, maps:get(seq, E0)),
        ?_assertEqual(true, maps:get(active, E0)),
        ?_assertEqual(true, maps:get(shadowed, E0)),
        %% Newest Counter>>inc: the survivor.
        ?_assertEqual(1, maps:get(seq, E1)),
        ?_assertEqual(true, maps:get(active, E1)),
        ?_assertEqual(false, maps:get(shadowed, E1)),
        %% A different selector is never shadowed.
        ?_assertEqual(2, maps:get(seq, E2)),
        ?_assertEqual(dec, maps:get(selector, E2)),
        ?_assertEqual(false, maps:get(shadowed, E2)),
        %% dirtyMethods is unchanged: the Set already collapses inc to one entry.
        ?_assertEqual(
            [dec, inc],
            maps:get(
                elements, maps:get('Counter', beamtalk_workspace_changelog_views:dirtyMethods())
            )
        )
    ].

%% BT-5728: `change_entries/1` builds at most `Limit` entries (still oldest
%% first) and says whether it left any out. All three are pending here, so the
%% newest are kept.
change_entries_limit_keeps_newest(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"inc">>)),
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"dec">>)),
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"inc">>)),
    {Two, TwoCut} = beamtalk_workspace_changelog_views:change_entries(2),
    {Three, ThreeCut} = beamtalk_workspace_changelog_views:change_entries(3),
    {None, NoneCut} = beamtalk_workspace_changelog_views:change_entries(0),
    [
        ?_assertEqual([1, 2], [maps:get(seq, E) || E <- Two]),
        ?_assertEqual(true, TwoCut),
        ?_assertEqual([0, 1, 2], [maps:get(seq, E) || E <- Three]),
        ?_assertEqual(false, ThreeCut),
        ?_assertEqual([], None),
        ?_assertEqual(true, NoneCut),
        %% The kept entries match the full view's.
        ?_assertEqual(
            lists:nthtail(1, beamtalk_workspace_changelog_views:change_entries()), Two
        )
    ].

%% A cut keeps a pending entry before a newer flushed one.
change_entries_limit_keeps_pending_first(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"inc">>)),
    {ok, Flushed} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"dec">>)),
    ok = beamtalk_workspace_changelog:mark_flushed([Flushed]),
    {Kept, Cut} = beamtalk_workspace_changelog_views:change_entries(1),
    [
        ?_assertEqual(true, Cut),
        ?_assertEqual([0], [maps:get(seq, E) || E <- Kept])
    ].

%% A `'class-def'` redefinition and a still-pending `'new-class'` creation for
%% the SAME class both have `selector = undefined`, so they must not collide
%% on the same shadow key: the newer `'class-def'` entry (always
%% `flushable: false`) must never shadow — hide from the pending view — the
%% older `'new-class'` entry, which is what `Workspace flush` actually still
%% acts on. Neither may shadow the other: both must stay visible so the
%% CHANGES dock never misrepresents what a flush is about to write.
class_def_entry_does_not_shadow_pending_new_class_entry(_Ctx) ->
    NewClassInput = #{
        class => <<"Widget">>,
        kind => 'new-class',
        source => <<"Object subclass: Widget\n  state: count = 0\n">>,
        intent => durable,
        flushable => true,
        author => <<"sess-1">>,
        author_kind => human,
        source_file => <<"/proj/src/widget.bt">>
    },
    ClassDefInput = #{
        class => <<"Widget">>,
        kind => 'class-def',
        source => <<"Object subclass: Widget\n  state: count = 1\n">>,
        prev_source => <<"Object subclass: Widget\n  state: count = 0\n">>,
        intent => durable,
        flushable => false,
        not_flushable_reason => <<"class_def_flush_not_yet_supported">>,
        author => <<"sess-1">>,
        author_kind => human,
        source_file => <<"/proj/src/widget.bt">>
    },
    {ok, _} = beamtalk_workspace_changelog:append(NewClassInput),
    {ok, _} = beamtalk_workspace_changelog:append(ClassDefInput),
    [NewClassEntry, ClassDefEntry] = beamtalk_workspace_changelog_views:change_entries(),
    [
        ?_assertEqual('new-class', maps:get(kind, NewClassEntry)),
        ?_assertEqual(false, maps:get(shadowed, NewClassEntry)),
        ?_assertEqual('class-def', maps:get(kind, ClassDefEntry)),
        ?_assertEqual(false, maps:get(shadowed, ClassDefEntry))
    ].

dirty_methods_groups_active_by_class(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"inc">>)),
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"dec">>)),
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Widget">>, <<"render">>)),
    Dirty = beamtalk_workspace_changelog_views:dirtyMethods(),
    CounterSet = maps:get('Counter', Dirty),
    WidgetSet = maps:get('Widget', Dirty),
    [
        ?_assertEqual(2, map_size(Dirty)),
        %% Each value is a Beamtalk Set (tagged map with ordset elements).
        ?_assertEqual('Set', maps:get('$beamtalk_class', CounterSet)),
        ?_assertEqual([dec, inc], maps:get(elements, CounterSet)),
        ?_assertEqual([render], maps:get(elements, WidgetSet))
    ].

dirty_methods_uses_new_class_placeholder(_Ctx) ->
    NewClassInput = #{
        class => <<"DoubleCounter">>,
        kind => 'new-class',
        source => <<"class DoubleCounter\nend">>,
        intent => durable,
        flushable => true,
        author => <<"sess-1">>,
        author_kind => agent,
        source_file => <<"/proj/src/double_counter.bt">>
    },
    {ok, _} = beamtalk_workspace_changelog:append(NewClassInput),
    Dirty = beamtalk_workspace_changelog_views:dirtyMethods(),
    Set = maps:get('DoubleCounter', Dirty),
    [
        ?_assertEqual(['new-class'], maps:get(elements, Set))
    ].

change_entries_empty_when_table_absent() ->
    ok = ensure_no_changelog_table(),
    ?assertEqual([], beamtalk_workspace_changelog_views:change_entries()).

change_log_empty_when_table_absent() ->
    ok = ensure_no_changelog_table(),
    Log = beamtalk_workspace_changelog_views:changeLog(),
    ?assertEqual('ChangeLog', maps:get('$beamtalk_class', Log)),
    ?assertEqual([], maps:get(entries, Log)).

dirty_methods_empty_when_table_absent() ->
    ok = ensure_no_changelog_table(),
    ?assertEqual(#{}, beamtalk_workspace_changelog_views:dirtyMethods()).

%%====================================================================
%% error path
%%====================================================================

append_returns_error_on_unwritable_dir(#{pid := Pid, workspace_id := WsId}) ->
    %% Make the sources dir a regular file so ensure_path fails.
    Dir = beamtalk_workspace_changelog_log:changes_dir(WsId),
    ok = filelib:ensure_dir(filename:join(Dir, "dummy")),
    SourcesPath = filename:join(Dir, "sources"),
    ok = file:write_file(SourcesPath, <<"not a dir">>),
    Result = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"inc">>)),
    %% Server survives the error.
    Alive = is_process_alive(Pid),
    [
        ?_assertMatch({error, #beamtalk_error{kind = changelog_write_error}}, Result),
        ?_assert(Alive)
    ].

clear_empties_log(#{workspace_id := WsId}) ->
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"inc">>)),
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"dec">>)),
    ok = beamtalk_workspace_changelog:clear(),
    Dir = beamtalk_workspace_changelog_log:changes_dir(WsId),
    {ok, LogBin} = file:read_file(filename:join(Dir, "changes.jsonl")),
    [
        ?_assertEqual(0, beamtalk_workspace_changelog:size()),
        ?_assertEqual(<<>>, LogBin)
    ].

%%====================================================================
%% announcements
%%====================================================================

held_back_append_is_announced_when_written(#{pid := Pid}) ->
    Self = self(),
    ok = sys:suspend(Pid),
    spawn_link(fun() ->
        Self ! {appended, beamtalk_workspace_changelog:append(durable_input(<<"C">>, <<"inc">>))}
    end),
    ok = beamtalk_test_wait:until(fun() ->
        {message_queue_len, N} = process_info(Pid, message_queue_len),
        N > 0
    end),
    ?assertEqual({0, 0}, {announced(), beamtalk_workspace_changelog:size()}),
    ok = sys:resume(Pid),
    receive
        {beamtalk_announcement, _, 'ChangeLogChanged', _, _} ->
            ?assertMatch([_], beamtalk_workspace_changelog:active_entries())
    after 2000 -> error(not_announced)
    end,
    receive
        {appended, Appended} -> ?assertMatch({ok, _}, Appended)
    after 2000 -> error(not_appended)
    end,
    ?assertEqual(0, announced()).

flush_and_clear_are_announced(_Ctx) ->
    {ok, Seq} = beamtalk_workspace_changelog:append(durable_input(<<"C">>, <<"inc">>)),
    ?assertEqual(1, announced()),
    ok = beamtalk_workspace_changelog:mark_flushed([Seq]),
    ?assertEqual(1, announced()),
    ok = beamtalk_workspace_changelog:clear(),
    ?assertEqual(1, announced()).

failed_append_is_not_announced(#{workspace_id := WsId}) ->
    Dir = beamtalk_workspace_changelog_log:changes_dir(WsId),
    ok = filelib:ensure_path(Dir),
    ok = file:write_file(filename:join(Dir, "sources"), <<"not a dir">>),
    ?assertMatch(
        {error, _}, beamtalk_workspace_changelog:append(durable_input(<<"C">>, <<"inc">>))
    ),
    ?assertEqual(0, announced()).

%% How many announcements have arrived. One is sent before the write's caller has its answer.
announced() ->
    receive
        {beamtalk_announcement, _, 'ChangeLogChanged', _, _} -> 1 + announced()
    after 0 -> 0
    end.

%%====================================================================
%% find_revert_target/2 (ADR 0082 Phase 4)
%%====================================================================
%% Used by `ChangeLog>>revert:` to recover the prior body for a method.
%% The lookup walks the active entries (current epoch, not orphaned, not
%% already flushed), keeps only entries for the requested `(class, selector)`,
%% picks the highest-seq survivor, and reads its recorded prev_source body.

find_revert_target_returns_prev_body(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(
        durable_input(<<"Counter">>, <<"inc">>)
    ),
    Result = beamtalk_workspace_changelog:find_revert_target(<<"Counter">>, inc),
    [
        ?_assertMatch({ok, <<"^ self value">>, _Entry}, Result)
    ].

find_revert_target_no_entry_when_unknown(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(
        durable_input(<<"Counter">>, <<"inc">>)
    ),
    %% Class matches but selector does not.
    NoSel = beamtalk_workspace_changelog:find_revert_target(<<"Counter">>, never),
    %% Selector matches but class does not.
    NoClass = beamtalk_workspace_changelog:find_revert_target(<<"Other">>, inc),
    [
        ?_assertEqual({error, no_entry}, NoSel),
        ?_assertEqual({error, no_entry}, NoClass)
    ].

find_revert_target_picks_most_recent_entry(_Ctx) ->
    %% Two patches against the same method — revert must return the most recent
    %% prev body, because that is the state immediately before the latest patch.
    %% In our fixture every append uses `prev_source = <<"^ self value">>`, so
    %% we vary the body via a custom input to make the comparison meaningful.
    Input1 = (durable_input(<<"Counter">>, <<"inc">>))#{
        source => <<"^ 1">>,
        prev_source => <<"^ 0">>
    },
    Input2 = (durable_input(<<"Counter">>, <<"inc">>))#{
        source => <<"^ 2">>,
        prev_source => <<"^ 1">>
    },
    {ok, _} = beamtalk_workspace_changelog:append(Input1),
    {ok, _} = beamtalk_workspace_changelog:append(Input2),
    Result = beamtalk_workspace_changelog:find_revert_target(<<"Counter">>, inc),
    [
        ?_assertMatch({ok, <<"^ 1">>, _}, Result)
    ].

find_revert_target_skips_flushed_entries(_Ctx) ->
    %% A flushed entry must not be reverted — it has been written to disk and
    %% is therefore not part of the active dirty set any more.
    {ok, Seq} = beamtalk_workspace_changelog:append(
        durable_input(<<"Counter">>, <<"inc">>)
    ),
    ok = beamtalk_workspace_changelog:mark_flushed([Seq]),
    Result = beamtalk_workspace_changelog:find_revert_target(<<"Counter">>, inc),
    [
        ?_assertEqual({error, no_entry}, Result)
    ].

find_revert_target_rejects_new_class(_Ctx) ->
    %% A new-class entry has `selector = undefined`, so the regular
    %% `find_revert_target(Class, SomeSelector)` lookup never matches it —
    %% the rejection of new-class reverts is enforced at the FFI boundary
    %% (`extract_revert_target_from_map/1`) rather than here. From the
    %% perspective of this lower-level API, a method-selector lookup on a
    %% new-class-only entry returns `{error, no_entry}`.
    NewClassInput = #{
        class => <<"NewThing">>,
        kind => 'new-class',
        source => <<"Object subclass: NewThing\nend\n">>,
        intent => durable,
        flushable => true,
        author => <<"sess-1">>,
        author_kind => human,
        source_file => <<"/proj/src/new_thing.bt">>
    },
    {ok, _} = beamtalk_workspace_changelog:append(NewClassInput),
    NoEntry = beamtalk_workspace_changelog:find_revert_target(<<"NewThing">>, anything),
    [
        ?_assertEqual({error, no_entry}, NoEntry)
    ].

%% Safety: a patch on a dynamic / source-less class (no source_file,
%% no prev_source) cannot be told apart from a modify — there is no disk body to
%% probe for the selector — so revert refuses loudly rather than risk deleting a
%% method that existed before. Positive add-removal needs `selector_not_found`
%% against a readable source file (the new-method-on-a-project-class case).
find_revert_target_error_for_sourceless_class(_Ctx) ->
    Input = #{
        class => <<"Dyn">>,
        selector => <<"greet">>,
        kind => instance,
        source => <<"^ 'hi'">>,
        intent => durable,
        flushable => false,
        author => <<"sess-1">>,
        author_kind => human
        %% No source_file, no prev_source.
    },
    {ok, _} = beamtalk_workspace_changelog:append(Input),
    Result = beamtalk_workspace_changelog:find_revert_target(<<"Dyn">>, greet),
    [
        ?_assertEqual({error, no_prev_source}, Result)
    ].

%% A new-class entry resolves via the `new-class` placeholder selector
%% to a {remove, Entry} outcome so the caller removes the just-created class.
find_revert_target_remove_for_new_class(_Ctx) ->
    NewClassInput = #{
        class => <<"NewThing">>,
        kind => 'new-class',
        source => <<"class NewThing\nend\n">>,
        intent => durable,
        flushable => true,
        author => <<"sess-1">>,
        author_kind => human,
        source_file => <<"/proj/src/new_thing.bt">>
    },
    {ok, _} = beamtalk_workspace_changelog:append(NewClassInput),
    ByPlaceholder =
        beamtalk_workspace_changelog:find_revert_target(<<"NewThing">>, 'new-class'),
    ByBinary =
        beamtalk_workspace_changelog:find_revert_target(<<"NewThing">>, <<"new-class">>),
    [
        ?_assertMatch({remove, _Entry}, ByPlaceholder),
        ?_assertMatch({remove, _Entry}, ByBinary)
    ].

%% A *modify* (no prev_source recorded) whose source file is GONE is
%% genuinely unrecoverable — it must surface a loud error, never a silent delete.
find_revert_target_error_when_modify_file_missing(#{tmp_home := TmpHome}) ->
    MissingFile = filename:join(TmpHome, "does_not_exist.bt"),
    Input = #{
        class => <<"Counter">>,
        selector => <<"inc">>,
        kind => instance,
        source => <<"^ 1">>,
        intent => durable,
        flushable => true,
        author => <<"sess-1">>,
        author_kind => human,
        source_file => list_to_binary(MissingFile),
        span => #{start => 0, 'end' => 3}
    },
    {ok, _} = beamtalk_workspace_changelog:append(Input),
    Result = beamtalk_workspace_changelog:find_revert_target(<<"Counter">>, inc),
    [
        ?_assertEqual({error, no_prev_source}, Result)
    ].

%% A class-side *modify* with a recorded prior body returns it for
%% re-install — the entry's kind (`class`) carries the side to the caller.
find_revert_target_modify_returns_ok_for_class_side(_Ctx) ->
    Input = #{
        class => <<"Counter">>,
        selector => <<"create">>,
        kind => class,
        source => <<"^ self new">>,
        prev_source => <<"^ self basicNew">>,
        intent => durable,
        flushable => true,
        author => <<"sess-1">>,
        author_kind => human,
        source_file => <<"/proj/src/counter.bt">>,
        span => #{start => 0, 'end' => 10}
    },
    {ok, _} = beamtalk_workspace_changelog:append(Input),
    Result = beamtalk_workspace_changelog:find_revert_target(<<"Counter">>, create),
    [
        ?_assertMatch({ok, <<"^ self basicNew">>, _Entry}, Result),
        ?_assertMatch(
            {ok, _, _},
            Result
        ),
        ?_assertEqual(
            class,
            beamtalk_workspace_changelog:entry_kind(element(3, Result))
        )
    ].

%% revert_selector_binary/1 accepts a binary selector (not just an atom).
find_revert_target_accepts_binary_selector(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(
        durable_input(<<"Counter">>, <<"inc">>)
    ),
    %% Pass the selector as a binary rather than an atom.
    Result = beamtalk_workspace_changelog:find_revert_target(<<"Counter">>, <<"inc">>),
    [
        ?_assertMatch({ok, <<"^ self value">>, _Entry}, Result)
    ].

%% A method entry with no prev_source ⇒ prev_source_ref = undefined ⇒
%% find_revert_target returns {error, no_prev_source} (line 392 branch).
find_revert_target_no_prev_source_when_ref_absent(_Ctx) ->
    Input = #{
        class => <<"Counter">>,
        selector => <<"inc">>,
        kind => instance,
        source => <<"^ 1">>,
        intent => durable,
        flushable => true,
        author => <<"sess-1">>,
        author_kind => human,
        source_file => <<"/proj/src/counter.bt">>,
        span => #{start => 0, 'end' => 3}
    },
    {ok, _} = beamtalk_workspace_changelog:append(Input),
    Result = beamtalk_workspace_changelog:find_revert_target(<<"Counter">>, inc),
    [
        ?_assertEqual({error, no_prev_source}, Result)
    ].

%% Exercise the remaining entry accessors that other tests do not touch.
entry_accessors_expose_all_fields(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(
        durable_input(<<"Counter">>, <<"inc">>)
    ),
    [Entry] = beamtalk_workspace_changelog:entries(),
    [
        ?_assertEqual(durable, beamtalk_workspace_changelog:entry_intent(Entry)),
        ?_assertEqual(true, beamtalk_workspace_changelog:entry_flushable(Entry)),
        ?_assertEqual(false, beamtalk_workspace_changelog:entry_is_prior_epoch(Entry)),
        ?_assertEqual(human, beamtalk_workspace_changelog:entry_author_kind(Entry)),
        ?_assertEqual(<<"000000-source.bt">>, beamtalk_workspace_changelog:entry_source_ref(Entry)),
        ?_assertEqual(
            <<"000000-prev.bt">>, beamtalk_workspace_changelog:entry_prev_source_ref(Entry)
        ),
        ?_assertEqual(
            #{start => 0, 'end' => 10}, beamtalk_workspace_changelog:entry_span(Entry)
        )
    ].

%% read_prev_source_body/1 returns {error, no_prev_source} for a new-class entry
%% (which has prev_source_ref = undefined).
read_prev_source_body_none_for_new_class(_Ctx) ->
    NewClassInput = #{
        class => <<"NewThing">>,
        kind => 'new-class',
        source => <<"Object subclass: NewThing\nend\n">>,
        intent => durable,
        flushable => true,
        author => <<"sess-1">>,
        author_kind => human,
        source_file => <<"/proj/src/new_thing.bt">>
    },
    {ok, _} = beamtalk_workspace_changelog:append(NewClassInput),
    [Entry] = beamtalk_workspace_changelog:entries(),
    [
        ?_assertEqual(
            {error, no_prev_source}, beamtalk_workspace_changelog:read_prev_source_body(Entry)
        )
    ].

%% mark_flushed([]) is a successful no-op handled before the gen_server call.
mark_flushed_empty_is_noop(_Ctx) ->
    [
        ?_assertEqual(ok, beamtalk_workspace_changelog:mark_flushed([]))
    ].

%% mark_flushed with seqs not in the log is a successful no-op (idempotent).
mark_flushed_unknown_seqs_is_noop(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(
        durable_input(<<"Counter">>, <<"inc">>)
    ),
    [
        ?_assertEqual(ok, beamtalk_workspace_changelog:mark_flushed([999, 1000]))
    ].

%% An unknown gen_server call returns {error, unknown_request}.
unknown_call_returns_error(#{pid := Pid}) ->
    [
        ?_assertEqual(
            {error, unknown_request}, gen_server:call(Pid, some_bogus_request)
        )
    ].

%% An unknown cast must not crash the server.
unknown_cast_is_ignored(#{pid := Pid}) ->
    gen_server:cast(Pid, some_bogus_cast),
    ok = beamtalk_test_wait:sync(Pid),
    [?_assert(is_process_alive(Pid))].

%% An unknown info message must not crash the server.
unknown_info_is_ignored(#{pid := Pid}) ->
    Pid ! some_bogus_info,
    ok = beamtalk_test_wait:sync(Pid),
    [?_assert(is_process_alive(Pid))].

%% code_change/3 returns the state unchanged.
code_change_returns_state(#{pid := Pid}) ->
    %% White-box: `code_change/3` takes the raw gen_server state, which only `sys` returns.
    Result = sys:get_state(Pid),
    %% Drive code_change directly via the module export with a synthetic state.
    {ok, _} = beamtalk_workspace_changelog:code_change(old_vsn, Result, extra),
    [?_assert(is_process_alive(Pid))].

%% source_file_value(undefined) -> nil: a new-class entry with no source_file
%% surfaces sourceFile => nil in the value-object map.
new_class_value_has_nil_source_file(_Ctx) ->
    NewClassInput = #{
        class => <<"NewThing">>,
        kind => 'new-class',
        source => <<"Object subclass: NewThing\nend\n">>,
        intent => durable,
        flushable => true,
        author => <<"sess-1">>,
        author_kind => human
        %% No source_file key ⇒ source_file = undefined.
    },
    {ok, _} = beamtalk_workspace_changelog:append(NewClassInput),
    [Entry] = beamtalk_workspace_changelog_views:change_entries(),
    [
        ?_assertEqual(nil, maps:get(sourceFile, Entry))
    ].

%%====================================================================
%% ADR 0114: rename-class / rename-method schema
%%====================================================================

%% JSON round-trip for the new multi-site `'rename-class'` kind, mirroring
%% `json_round_trip/1`'s existing single-file-kind coverage.
rename_class_json_round_trip(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(rename_class_input()),
    [Entry] = beamtalk_workspace_changelog:entries(),
    Json = beamtalk_workspace_changelog_codec:entry_to_json(Entry),
    Decoded = beamtalk_workspace_changelog_codec:entry_from_json(Json),
    Reencoded = beamtalk_workspace_changelog_codec:entry_to_json(Decoded),
    [
        ?_assertEqual(Json, Reencoded),
        ?_assertEqual('rename-class', beamtalk_workspace_changelog:entry_kind(Decoded)),
        ?_assertEqual(<<"Counter">>, beamtalk_workspace_changelog:entry_old_class(Decoded)),
        ?_assertEqual(2, length(beamtalk_workspace_changelog:entry_sites(Decoded)))
    ].

%% JSON round-trip for the new multi-site `'rename-method'` kind, including
%% `candidate_sites` (which round-trips but is never folded into `sites`).
rename_method_json_round_trip(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(rename_method_input()),
    [Entry] = beamtalk_workspace_changelog:entries(),
    Json = beamtalk_workspace_changelog_codec:entry_to_json(Entry),
    Decoded = beamtalk_workspace_changelog_codec:entry_from_json(Json),
    Reencoded = beamtalk_workspace_changelog_codec:entry_to_json(Decoded),
    [
        ?_assertEqual(Json, Reencoded),
        ?_assertEqual('rename-method', beamtalk_workspace_changelog:entry_kind(Decoded)),
        ?_assertEqual(<<"increment">>, beamtalk_workspace_changelog:entry_old_selector(Decoded)),
        ?_assertEqual(instance, beamtalk_workspace_changelog:entry_side(Decoded)),
        ?_assertEqual(2, length(beamtalk_workspace_changelog:entry_sites(Decoded))),
        ?_assertEqual(1, length(beamtalk_workspace_changelog:entry_candidate_sites(Decoded)))
    ].

%% An edit that added a method to a class without a file says so, also in the log on disk,
%% and one that doesn't know has no such field.
added_without_a_file_json_round_trip(_Ctx) ->
    Added = #{
        class => <<"Typed">>,
        selector => <<"f">>,
        kind => instance,
        source => <<"f => 1">>,
        prev_absent => true,
        intent => durable,
        flushable => false,
        not_flushable_reason => <<"dynamic">>,
        author => <<"sess">>,
        author_kind => human
    },
    {ok, _} = beamtalk_workspace_changelog:append(Added),
    {ok, _} = beamtalk_workspace_changelog:append(maps:remove(prev_absent, Added)),
    [
        begin
            Json = beamtalk_workspace_changelog_codec:entry_to_json(Entry),
            Decoded = beamtalk_workspace_changelog_codec:entry_from_json(Json),
            [
                ?_assertEqual(Expected, maps:get(<<"prev_absent">>, json:decode(Json), none)),
                ?_assertEqual(Entry, Decoded)
            ]
        end
     || {Entry, Expected} <- lists:zip(beamtalk_workspace_changelog:entries(), [true, none])
    ].

%% BT-6910: a flush wrote one file of the rename and failed on the other. The entry
%% stays pending with only the other site left, also in the log on disk.
written_sites_survive_a_restart(_Ctx) ->
    {ok, Seq} = beamtalk_workspace_changelog:append(rename_method_input()),
    [Entry] = beamtalk_workspace_changelog:entries(),
    [#{source_file := File}, Other] = beamtalk_workspace_changelog:entry_open_sites(Entry),
    ok = beamtalk_workspace_changelog:mark_flushed([], #{Seq => [File]}),
    [Pending] = beamtalk_workspace_changelog:active_entries(),
    Decoded = beamtalk_workspace_changelog_codec:entry_from_json(
        beamtalk_workspace_changelog_codec:entry_to_json(Pending)
    ),
    [
        ?_assertEqual([Other], beamtalk_workspace_changelog:entry_open_sites(Pending)),
        ?_assertEqual([Other], beamtalk_workspace_changelog:entry_open_sites(Decoded)),
        ?_assertEqual(2, length(beamtalk_workspace_changelog:entry_sites(Decoded)))
    ].

%% Three distinct malformed `candidate_sites` shapes (missing `span`,
%% present-but-`null` `span`, and a `span` object missing `end`) must not
%% cost the whole ChangeLog line: `entry_from_json/1` should drop each
%% malformed element (logged, per review feedback on PR #3521) and decode
%% everything else — including `sites`/rename data and the one well-formed
%% candidate site — intact.
rename_method_decode_drops_malformed_candidate_site(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(rename_method_input()),
    [Entry] = beamtalk_workspace_changelog:entries(),
    Json = beamtalk_workspace_changelog_codec:entry_to_json(Entry),
    Map = json:decode(Json),
    Corrupted = Map#{
        <<"candidate_sites">> => [
            #{<<"sourceFile">> => <<"/proj/src/timer.bt">>},
            #{<<"sourceFile">> => <<"/proj/src/timer2.bt">>, <<"span">> => null},
            #{<<"sourceFile">> => <<"/proj/src/timer3.bt">>, <<"span">> => #{<<"start">> => 1}},
            #{
                <<"sourceFile">> => <<"/proj/src/other.bt">>,
                <<"span">> => #{
                    <<"start">> => 1, <<"end">> => 2
                }
            }
        ]
    },
    CorruptedJson = json:encode(Corrupted),
    Decoded = beamtalk_workspace_changelog_codec:entry_from_json(iolist_to_binary(CorruptedJson)),
    [
        ?_assertEqual('rename-method', beamtalk_workspace_changelog:entry_kind(Decoded)),
        ?_assertEqual(<<"increment">>, beamtalk_workspace_changelog:entry_old_selector(Decoded)),
        ?_assertEqual(2, length(beamtalk_workspace_changelog:entry_sites(Decoded))),
        ?_assertEqual(1, length(beamtalk_workspace_changelog:entry_candidate_sites(Decoded)))
    ].

%% All six new accessors expose the fields recorded on append (not just what
%% survives a JSON round-trip).
rename_class_entry_accessors_expose_fields(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(rename_class_input()),
    [Entry] = beamtalk_workspace_changelog:entries(),
    [
        ?_assertEqual(<<"Counter">>, beamtalk_workspace_changelog:entry_old_class(Entry)),
        ?_assertEqual(
            <<"/proj/src/counter.bt">>, beamtalk_workspace_changelog:entry_old_path(Entry)
        ),
        ?_assertEqual(
            <<"/proj/src/accumulator.bt">>, beamtalk_workspace_changelog:entry_new_path(Entry)
        ),
        ?_assertEqual(undefined, beamtalk_workspace_changelog:entry_old_selector(Entry)),
        ?_assertEqual(undefined, beamtalk_workspace_changelog:entry_candidate_sites(Entry)),
        ?_assertEqual(undefined, beamtalk_workspace_changelog:entry_side(Entry)),
        ?_assertEqual(undefined, beamtalk_workspace_changelog:entry_selector(Entry))
    ].

rename_method_entry_accessors_expose_fields(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(rename_method_input()),
    [Entry] = beamtalk_workspace_changelog:entries(),
    [
        ?_assertEqual(<<"increment">>, beamtalk_workspace_changelog:entry_old_selector(Entry)),
        ?_assertEqual(<<"incrementBy">>, beamtalk_workspace_changelog:entry_selector(Entry)),
        ?_assertEqual(instance, beamtalk_workspace_changelog:entry_side(Entry)),
        ?_assertEqual(undefined, beamtalk_workspace_changelog:entry_old_class(Entry)),
        ?_assertEqual(undefined, beamtalk_workspace_changelog:entry_old_path(Entry)),
        ?_assertEqual(1, length(beamtalk_workspace_changelog:entry_candidate_sites(Entry)))
    ].

%% Regression, mirroring `class_def_entry_does_not_shadow_pending_new_class_entry/1`:
%% a `'rename-class'` entry (selector = undefined) must not collide on the
%% shadow key with a `'new-class'` entry for an unrelated pending class —
%% `shadow_key/1`'s existing kind-tiebreaker for selector-less entries already
%% covers this without modification, verified here as a regression guard.
rename_class_does_not_shadow_pending_new_class_entry(_Ctx) ->
    NewClassInput = #{
        class => <<"Widget">>,
        kind => 'new-class',
        source => <<"Object subclass: Widget\nend\n">>,
        intent => durable,
        flushable => true,
        author => <<"sess-1">>,
        author_kind => human,
        source_file => <<"/proj/src/widget.bt">>
    },
    {ok, _} = beamtalk_workspace_changelog:append(NewClassInput),
    {ok, _} = beamtalk_workspace_changelog:append(rename_class_input()),
    [NewClassEntry, RenameClassEntry] = beamtalk_workspace_changelog_views:change_entries(),
    [
        ?_assertEqual('new-class', maps:get(kind, NewClassEntry)),
        ?_assertEqual(false, maps:get(shadowed, NewClassEntry)),
        ?_assertEqual('rename-class', maps:get(kind, RenameClassEntry)),
        ?_assertEqual(false, maps:get(shadowed, RenameClassEntry))
    ].

%% dirtyMethods/0 uses a `#'rename-class'` placeholder (not `#'new-class'`) for
%% a selector-less `'rename-class'` entry, mirroring `'class-def'`'s own
%% placeholder.
dirty_methods_uses_rename_class_placeholder(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(rename_class_input()),
    Dirty = beamtalk_workspace_changelog_views:dirtyMethods(),
    Set = maps:get('Accumulator', Dirty),
    [
        ?_assertEqual(['rename-class'], maps:get(elements, Set))
    ].

%% BT-5166: a class of a dependency has no file of the project to be compared with. An
%% edit that is undone puts back what the entry itself says was there.
change_entries_of_a_class_without_a_file(_Ctx) ->
    Edit = fun(Selector, Before, Source) ->
        {ok, _} = beamtalk_workspace_changelog:append(Before#{
            class => <<"Shelf">>,
            selector => Selector,
            kind => instance,
            source => Source,
            intent => durable,
            flushable => false,
            not_flushable_reason => <<"dependency:/deps/shelf.bt">>,
            author => <<"sess-1">>,
            author_kind => human
        })
    end,
    Edit(<<"free">>, #{prev_source => <<"free => 1">>}, <<"free => 2">>),
    Edit(<<"used">>, #{prev_source => <<"  used => 1\n">>}, <<"used => 1">>),
    Edit(<<"more">>, #{prev_absent => true}, <<"more => 1">>),
    Edit(<<"unknown">>, #{}, <<"unknown => 1">>),
    %% The same whole definition twice: the class still differs from what it was before both.
    Definition = <<"Object subclass: Shelf\n">>,
    {ok, _} = beamtalk_workspace_changelog:append(#{
        class => <<"Shelf">>,
        kind => 'class-def',
        source => Definition,
        prev_source => Definition,
        intent => durable,
        flushable => false,
        not_flushable_reason => <<"dynamic">>,
        author => <<"sess-1">>,
        author_kind => human
    }),
    [Free, Used, More, Unknown, Def] = beamtalk_workspace_changelog_views:change_entries(),
    [
        ?_assertEqual(false, maps:get(clean, Def)),
        ?_assertEqual(
            [false, true, false, false], [maps:get(clean, E) || E <- [Free, Used, More, Unknown]]
        ),
        ?_assertNotEqual(nomatch, binary:match(maps:get(diff, Free), <<"- free => 1">>)),
        ?_assertNotEqual(nomatch, binary:match(maps:get(diff, More), <<"+ more => 1">>)),
        ?_assertEqual(nil, maps:get(diff, Unknown))
    ].

%% `change_entries/0` (the `Workspace changes` FFI path) must not crash on a
%% multi-site entry — `method_delta/1`'s catch-all degrades to "no diff".
change_entries_handles_rename_class_without_crashing(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(rename_class_input()),
    [Entry] = beamtalk_workspace_changelog_views:change_entries(),
    [
        ?_assertEqual('rename-class', maps:get(kind, Entry)),
        ?_assertEqual(nil, maps:get(selector, Entry)),
        ?_assertEqual(false, maps:get(clean, Entry)),
        ?_assertEqual(nil, maps:get(diff, Entry)),
        %% `oldClass` surfaces the pre-rename name as a Symbol so
        %% `ChangeEntry>>printString` can render "Counter -> Accumulator
        %% (rename-class)"; `oldSelector` stays nil (this is not a rename-method).
        ?_assertEqual('Counter', maps:get(oldClass, Entry)),
        ?_assertEqual(nil, maps:get(oldSelector, Entry)),
        %% Also the file of a class that only refers to the renamed one.
        ?_assert(lists:member(<<"/proj/src/counter.bt">>, maps:get(files, Entry))),
        ?_assert(lists:member(<<"/proj/src/widget.bt">>, maps:get(files, Entry)))
    ].

%% The `'rename-method'` mirror of the above — `oldSelector`
%% surfaces the pre-rename selector as a Symbol; `oldClass` stays nil (this
%% is not a rename-class).
change_entries_handles_rename_method_without_crashing(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(rename_method_input()),
    [Entry] = beamtalk_workspace_changelog_views:change_entries(),
    [
        ?_assertEqual('rename-method', maps:get(kind, Entry)),
        ?_assertEqual(incrementBy, maps:get(selector, Entry)),
        ?_assertEqual(increment, maps:get(oldSelector, Entry)),
        ?_assertEqual(nil, maps:get(oldClass, Entry))
    ].

%% target_key/1: every pre-0114 kind still returns a single-element list
%% wrapping the existing per-entry shadow key.
target_key_single_element_for_ordinary_kind(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"inc">>)),
    [Entry] = beamtalk_workspace_changelog:entries(),
    Keys = beamtalk_workspace_changelog:target_key(Entry),
    [?_assertEqual(1, length(Keys))].

%% target_key/1: a `'rename-class'` entry yields one distinct key per site.
target_key_distinct_per_site_for_rename_class(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(rename_class_input()),
    [Entry] = beamtalk_workspace_changelog:entries(),
    Keys = beamtalk_workspace_changelog:target_key(Entry),
    [
        ?_assertEqual(2, length(Keys)),
        ?_assertEqual(2, length(lists:usort(Keys)))
    ].

%% target_key/1: a `'rename-method'` entry yields one distinct key per `sites`
%% entry — `candidate_sites` are never keyed (they have no shadow-detection
%% role, since flush never rewrites them).
target_key_distinct_per_site_for_rename_method(_Ctx) ->
    {ok, _} = beamtalk_workspace_changelog:append(rename_method_input()),
    [Entry] = beamtalk_workspace_changelog:entries(),
    Keys = beamtalk_workspace_changelog:target_key(Entry),
    [
        ?_assertEqual(2, length(Keys)),
        ?_assertEqual(2, length(lists:usort(Keys)))
    ].

%% target_key/1: a `null` site (ADR 0114's dynamic-class "no declaration site"
%% case) contributes no key — only the real site is keyed.
target_key_skips_null_site_for_dynamic_class_rename(_Ctx) ->
    DynamicInput = (rename_class_input())#{
        old_path => undefined,
        new_path => undefined,
        sites => [
            undefined,
            site_map(<<"/proj/src/widget.bt">>, #{start => 40, 'end' => 55})
        ]
    },
    {ok, _} = beamtalk_workspace_changelog:append(DynamicInput),
    [Entry] = beamtalk_workspace_changelog:entries(),
    Keys = beamtalk_workspace_changelog:target_key(Entry),
    [?_assertEqual(1, length(Keys))].

%% The scenario ADR 0114 explicitly calls out: two independent renames whose
%% site lists happen to share a reference file must not collide on the same
%% per-site key (each key also carries the entry's own rename identity, not
%% just the site's file/span).
target_key_distinguishes_independent_renames_sharing_a_file(_Ctx) ->
    RenameCounter = (rename_class_input())#{
        class => <<"Accumulator">>,
        old_class => <<"Counter">>,
        sites => [
            site_map(<<"/proj/src/accumulator.bt">>, #{start => 0, 'end' => 20}),
            site_map(<<"/proj/src/widget.bt">>, #{start => 40, 'end' => 55})
        ]
    },
    RenameWidget = (rename_class_input())#{
        class => <<"Gadget">>,
        old_class => <<"Widget">>,
        old_path => <<"/proj/src/widget.bt">>,
        new_path => <<"/proj/src/gadget.bt">>,
        sites => [
            site_map(<<"/proj/src/gadget.bt">>, #{start => 0, 'end' => 18}),
            %% Same file as RenameCounter's second site, different span.
            site_map(<<"/proj/src/widget.bt">>, #{start => 60, 'end' => 75})
        ]
    },
    {ok, _} = beamtalk_workspace_changelog:append(RenameCounter),
    {ok, _} = beamtalk_workspace_changelog:append(RenameWidget),
    [E1, E2] = beamtalk_workspace_changelog:entries(),
    Keys1 = beamtalk_workspace_changelog:target_key(E1),
    Keys2 = beamtalk_workspace_changelog:target_key(E2),
    [?_assertEqual([], [K || K <- Keys1, lists:member(K, Keys2)])].

%%====================================================================
%% Restart semantics (separate fixture: stop + restart same workspace)
%%====================================================================

restart_test_() ->
    {setup, fun() -> ok end, fun(_) -> ok end, [
        fun restart_bumps_epoch_and_tags_prior/0,
        fun restart_tags_orphan_when_disk_advanced/0,
        fun restart_keeps_prior_when_disk_matches/0,
        fun torn_tail_is_truncated_and_next_append_intact/0,
        fun unterminated_but_complete_last_entry_is_kept/0,
        fun clean_log_is_not_rewritten_at_load/0
    ]}.

restart_bumps_epoch_and_tags_prior() ->
    {WsId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    try
        {ok, P1} = beamtalk_workspace_changelog:start_link(#{workspace_id => WsId}),
        ?assertEqual(1, beamtalk_workspace_changelog:epoch()),
        {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"inc">>)),
        beamtalk_test_proc:shutdown(P1),

        %% Restart: epoch must advance, the pre-existing entry must be prior-epoch
        %% and therefore excluded from the active view, but still present overall.
        {ok, P2} = beamtalk_workspace_changelog:start_link(#{workspace_id => WsId}),
        ?assertEqual(2, beamtalk_workspace_changelog:epoch()),
        ?assertEqual(1, beamtalk_workspace_changelog:size()),
        ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
        %% A new append in the fresh epoch is active.
        {ok, Seq} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"dec">>)),
        ?assertEqual(1, Seq),
        ?assertEqual(1, length(beamtalk_workspace_changelog:active_entries())),
        beamtalk_test_proc:shutdown(P2)
    after
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

%% BT-5017: a crash or full disk can leave changes.jsonl ending in a partial
%% entry with no newline. The reader drops the partial last line and truncates
%% the file back to the last complete line, so the next append starts on a line
%% of its own instead of being glued onto the fragment (which would lose it too).
torn_tail_is_truncated_and_next_append_intact() ->
    {WsId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    try
        LogPath = seed_log(WsId, [
            terminated(line_json(0)), terminated(line_json(1)), <<"{\"seq\":2,\"ts\":2,\"cla">>
        ]),
        {ok, P1} = beamtalk_workspace_changelog:start_link(#{workspace_id => WsId}),
        ?assertEqual(2, beamtalk_workspace_changelog:size()),
        {ok, Seq} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"dec">>)),
        ?assertEqual(2, Seq),
        beamtalk_test_proc:shutdown(P1),
        {ok, Bin} = file:read_file(LogPath),
        ?assertEqual($\n, binary:last(Bin)),
        Lines = binary:split(Bin, <<"\n">>, [global, trim_all]),
        ?assertEqual(3, length(Lines)),
        %% Every line decodes; nothing was glued together.
        ?assertEqual(
            [0, 1, 2],
            [
                beamtalk_workspace_changelog:entry_seq(
                    beamtalk_workspace_changelog_codec:entry_from_json(L)
                )
             || L <- Lines
            ]
        ),
        %% And a restart sees all three.
        {ok, P2} = beamtalk_workspace_changelog:start_link(#{workspace_id => WsId}),
        ?assertEqual(3, beamtalk_workspace_changelog:size()),
        beamtalk_test_proc:shutdown(P2)
    after
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

%% The crash can also land after the JSON but before the newline. That entry is
%% whole, so it is kept and the newline is restored.
unterminated_but_complete_last_entry_is_kept() ->
    {WsId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    try
        LogPath = seed_log(WsId, [terminated(line_json(N)) || N <- [0, 1, 2]]),
        {ok, Bin0} = file:read_file(LogPath),
        ?assertEqual($\n, binary:last(Bin0)),
        ok = file:write_file(LogPath, binary:part(Bin0, 0, byte_size(Bin0) - 1)),
        {ok, P1} = beamtalk_workspace_changelog:start_link(#{workspace_id => WsId}),
        ?assertEqual(3, beamtalk_workspace_changelog:size()),
        {ok, Seq} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"dec">>)),
        ?assertEqual(3, Seq),
        beamtalk_test_proc:shutdown(P1),
        {ok, Bin} = file:read_file(LogPath),
        ?assertEqual(4, length(binary:split(Bin, <<"\n">>, [global, trim_all])))
    after
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

%% A log that already ends on a newline is left byte-for-byte as it was.
clean_log_is_not_rewritten_at_load() ->
    {WsId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    try
        LogPath = seed_log(WsId, [terminated(line_json(N)) || N <- [0, 1]]),
        {ok, Before} = file:read_file(LogPath),
        {ok, P1} = beamtalk_workspace_changelog:start_link(#{workspace_id => WsId}),
        beamtalk_test_proc:shutdown(P1),
        ?assertEqual({ok, Before}, file:read_file(LogPath))
    after
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

terminated(Line) -> [Line, $\n].

%% Write `Content` as the workspace's changes.jsonl and return its path.
seed_log(WsId, Content) ->
    Dir = beamtalk_workspace_changelog_log:changes_dir(WsId),
    ok = filelib:ensure_path(Dir),
    LogPath = filename:join(Dir, "changes.jsonl"),
    ok = file:write_file(LogPath, Content),
    LogPath.

restart_tags_orphan_when_disk_advanced() ->
    {WsId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    try
        %% A real on-disk source file whose method body the entry recorded.
        SrcFile = filename:join(TmpHome, "counter.bt"),
        ok = file:write_file(SrcFile, <<"class Counter\n  inc => ^ self value\nend\n">>),
        %% span covers "^ self value" within the file
        Span = span_of(<<"class Counter\n  inc => ^ self value\nend\n">>, <<"^ self value">>),
        {ok, P1} = beamtalk_workspace_changelog:start_link(#{workspace_id => WsId}),
        Input = (durable_input(<<"Counter">>, <<"inc">>))#{
            source_file => list_to_binary(SrcFile),
            span => Span,
            prev_source => <<"^ self value">>
        },
        {ok, _} = beamtalk_workspace_changelog:append(Input),
        beamtalk_test_proc:shutdown(P1),

        %% Disk advances under us (someone edited the file).
        ok = file:write_file(SrcFile, <<"class Counter\n  inc => ^ 999\nend\n">>),

        {ok, P2} = beamtalk_workspace_changelog:start_link(#{workspace_id => WsId}),
        [Entry] = beamtalk_workspace_changelog:entries(),
        ?assert(is_orphan_flag(Entry)),
        ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
        beamtalk_test_proc:shutdown(P2)
    after
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

restart_keeps_prior_when_disk_matches() ->
    {WsId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    try
        Content = <<"class Counter\n  inc => ^ self value\nend\n">>,
        SrcFile = filename:join(TmpHome, "counter.bt"),
        ok = file:write_file(SrcFile, Content),
        Span = span_of(Content, <<"^ self value">>),
        {ok, P1} = beamtalk_workspace_changelog:start_link(#{workspace_id => WsId}),
        Input = (durable_input(<<"Counter">>, <<"inc">>))#{
            source_file => list_to_binary(SrcFile),
            span => Span,
            prev_source => <<"^ self value">>
        },
        {ok, _} = beamtalk_workspace_changelog:append(Input),
        beamtalk_test_proc:shutdown(P1),

        %% Disk unchanged → entry is prior-epoch but NOT orphan.
        {ok, P2} = beamtalk_workspace_changelog:start_link(#{workspace_id => WsId}),
        [Entry] = beamtalk_workspace_changelog:entries(),
        ?assertNot(is_orphan_flag(Entry)),
        beamtalk_test_proc:shutdown(P2)
    after
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

%%====================================================================
%% Bounded ring rotation
%%====================================================================

rotation_test_() ->
    %% These tests drive 1000+ synchronous appends, each triggering source-body
    %% file writes and (past the ring bound) transactional tar/gzip rotations.
    %% That comfortably fits eunit's default 5s per-test timeout on Linux/macOS,
    %% but slow Windows CI disk I/O can exceed it, so allow 60s per test.
    {setup, fun() -> ok end, fun(_) -> ok end, [
        {timeout, 60, fun rotation_archives_overflow/0},
        {timeout, 60, fun rotation_keeps_state_when_archive_fails/0},
        {timeout, 60, fun archive_filenames_unique_within_same_second/0},
        {timeout, 60, fun load_enforces_ring_bound_when_disk_exceeds_max/0},
        {timeout, 60, fun rotation_never_archives_unflushed_entries/0},
        {timeout, 60, fun rotation_edit_rotate_flush_sequence/0}
    ]}.

rotation_archives_overflow() ->
    {WsId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    try
        {ok, Pid} = beamtalk_workspace_changelog:start_link(#{workspace_id => WsId}),
        %% Fill the ring (10 oldest flushed), then overflow by 3: the 3 oldest
        %% flushed entries are archived.
        Total = 3,
        fill_ring_with_flushed_head(10),
        lists:foreach(
            fun(N) ->
                Sel = list_to_binary("m" ++ integer_to_list(N)),
                {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, Sel))
            end,
            lists:seq(1, Total)
        ),
        Dir = beamtalk_workspace_changelog_log:changes_dir(WsId),
        ArchiveDir = filename:join(Dir, "archive"),
        {ok, ArchiveFiles} = file:list_dir(ArchiveDir),
        MetaArchives = [F || F <- ArchiveFiles, lists:suffix(".jsonl.gz", F)],
        SrcArchives = [F || F <- ArchiveFiles, lists:suffix(".tar.gz", F)],
        ?assertEqual(1000, beamtalk_workspace_changelog:size()),
        ?assert(length(MetaArchives) >= 1),
        ?assert(length(SrcArchives) >= 1),
        %% The live log on disk holds exactly the retained 1000 entries.
        {ok, LogBin} = file:read_file(filename:join(Dir, "changes.jsonl")),
        Lines = binary:split(LogBin, <<"\n">>, [global, trim_all]),
        ?assertEqual(1000, length(Lines)),
        beamtalk_test_proc:shutdown(Pid)
    after
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

rotation_keeps_state_when_archive_fails() ->
    %% Transactional rotation: if archiving the overflow segment fails, the live
    %% ETS and on-disk log must be left untouched (no history loss).
    {WsId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    try
        {ok, Pid} = beamtalk_workspace_changelog:start_link(#{workspace_id => WsId}),
        Total = 3,
        fill_ring_with_flushed_head(10),
        lists:foreach(
            fun(N) ->
                Sel = list_to_binary("m" ++ integer_to_list(N)),
                {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, Sel))
            end,
            lists:seq(1, Total)
        ),
        Dir = beamtalk_workspace_changelog_log:changes_dir(WsId),
        %% After a healthy rotation the ring is bounded and an archive exists.
        ?assertEqual(1000, beamtalk_workspace_changelog:size()),
        %% Now sabotage the archive dir: make it a regular file so the next
        %% rotation's archive write fails. Append enough to trigger a rotation.
        ArchiveDir = filename:join(Dir, "archive"),
        ok = file:del_dir_r(ArchiveDir),
        ok = file:write_file(ArchiveDir, <<"not a dir">>),
        SizeBefore = beamtalk_workspace_changelog:size(),
        {ok, LogBefore} = file:read_file(filename:join(Dir, "changes.jsonl")),
        %% This append overflows the ring and attempts a rotation that must fail.
        {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"boom">>)),
        SizeAfter = beamtalk_workspace_changelog:size(),
        {ok, LogAfter} = file:read_file(filename:join(Dir, "changes.jsonl")),
        %% The new entry was appended (persist_append succeeded); rotation was
        %% attempted, failed, and left the ring intact rather than dropping
        %% the oldest 1 entry. So size grew by exactly the one append.
        ?assertEqual(SizeBefore + 1, SizeAfter),
        %% The on-disk log was NOT rewritten/truncated by the failed rotation —
        %% it still contains everything it had before (plus the new line).
        ?assert(byte_size(LogAfter) >= byte_size(LogBefore)),
        ?assert(is_process_alive(Pid)),
        beamtalk_test_proc:shutdown(Pid)
    after
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

archive_filenames_unique_within_same_second() ->
    %% Two rotations in the same wall-clock second must not collide.
    {WsId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    try
        {ok, Pid} = beamtalk_workspace_changelog:start_link(#{workspace_id => WsId}),
        %% Drive enough appends to force at least two separate rotations quickly.
        fill_ring_with_flushed_head(10),
        lists:foreach(
            fun(N) ->
                Sel = list_to_binary("m" ++ integer_to_list(N)),
                {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, Sel))
            end,
            lists:seq(1, 2)
        ),
        %% First rotations done. Append more to trigger another in the
        %% (very likely) same second.
        lists:foreach(
            fun(N) ->
                Sel = list_to_binary("n" ++ integer_to_list(N)),
                {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, Sel))
            end,
            lists:seq(1, 5)
        ),
        Dir = beamtalk_workspace_changelog_log:changes_dir(WsId),
        ArchiveDir = filename:join(Dir, "archive"),
        {ok, ArchiveFiles} = file:list_dir(ArchiveDir),
        MetaArchives = [F || F <- ArchiveFiles, lists:suffix(".jsonl.gz", F)],
        %% Both rotations produced distinct archive files (no overwrite).
        ?assert(length(MetaArchives) >= 2),
        ?assertEqual(length(MetaArchives), length(lists:usort(MetaArchives))),
        beamtalk_test_proc:shutdown(Pid)
    after
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

load_enforces_ring_bound_when_disk_exceeds_max() ->
    %% A changes.jsonl persisted with > MAX_ENTRIES must be trimmed to the ring
    %% bound on startup, not left unbounded until the next append.
    {WsId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    try
        Dir = beamtalk_workspace_changelog_log:changes_dir(WsId),
        ok = filelib:ensure_path(Dir),
        %% Hand-write 1005 metadata lines straight to disk (no source bodies
        %% needed for this test — entries with source_file=null are non-orphan).
        Lines = [
            begin
                Entry = beamtalk_workspace_changelog_codec:entry_from_json(
                    line_json(N)
                ),
                [beamtalk_workspace_changelog_codec:entry_to_json(Entry), $\n]
            end
         || N <- lists:seq(0, 1004)
        ],
        ok = file:write_file(
            filename:join(Dir, "changes.jsonl"), iolist_to_binary(Lines)
        ),
        {ok, Pid} = beamtalk_workspace_changelog:start_link(#{workspace_id => WsId}),
        Size = beamtalk_workspace_changelog:size(),
        {ok, LogBin} = file:read_file(filename:join(Dir, "changes.jsonl")),
        LogLines = binary:split(LogBin, <<"\n">>, [global, trim_all]),
        ?assertEqual(1000, Size),
        ?assertEqual(1000, length(LogLines)),
        beamtalk_test_proc:shutdown(Pid)
    after
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

%% Append MAX_ENTRIES entries, then mark the oldest `K` flushed so a later
%% overflow has K archivable entries.
fill_ring_with_flushed_head(K) ->
    Seqs = [
        begin
            Sel = list_to_binary("f" ++ integer_to_list(N)),
            {ok, Seq} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, Sel)),
            Seq
        end
     || N <- lists:seq(1, 1000)
    ],
    ok = beamtalk_workspace_changelog:mark_flushed(lists:sublist(Seqs, K)),
    Seqs.

rotation_never_archives_unflushed_entries() ->
    %% BT-5016: more than MAX_ENTRIES unflushed (active) entries must all stay
    %% visible to flush/changes; nothing is archived or dropped.
    {WsId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    try
        {ok, Pid} = beamtalk_workspace_changelog:start_link(#{workspace_id => WsId}),
        Seqs = [
            begin
                Sel = list_to_binary("m" ++ integer_to_list(N)),
                {ok, Seq} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, Sel)),
                Seq
            end
         || N <- lists:seq(1, 1003)
        ],
        Oldest = hd(Seqs),
        Pending = [
            beamtalk_workspace_changelog:entry_seq(E)
         || E <- beamtalk_workspace_changelog:flushable_pending()
        ],
        ?assertEqual(1003, length(Pending)),
        ?assert(lists:member(Oldest, Pending)),
        Dir = beamtalk_workspace_changelog_log:changes_dir(WsId),
        ?assertNot(filelib:is_dir(filename:join(Dir, "archive"))),
        {ok, LogBin} = file:read_file(filename:join(Dir, "changes.jsonl")),
        ?assertEqual(1003, length(binary:split(LogBin, <<"\n">>, [global, trim_all]))),
        beamtalk_test_proc:shutdown(Pid)
    after
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

rotation_edit_rotate_flush_sequence() ->
    %% BT-5016: edit (unflushed), overflow the ring with flushed entries so a
    %% rotation runs, then flush: the early edit is still pending and flushable,
    %% only flushed entries were archived.
    {WsId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    try
        {ok, Pid} = beamtalk_workspace_changelog:start_link(#{workspace_id => WsId}),
        {ok, Edit} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"edit">>)),
        Rest = [
            begin
                Sel = list_to_binary("g" ++ integer_to_list(N)),
                {ok, Seq} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, Sel)),
                Seq
            end
         || N <- lists:seq(1, 999)
        ],
        ok = beamtalk_workspace_changelog:mark_flushed(lists:sublist(Rest, 5)),
        %% Overflow by 5: rotation runs and archives exactly the flushed five.
        [
            {ok, _} = beamtalk_workspace_changelog:append(
                durable_input(<<"Counter">>, <<"h", (integer_to_binary(N))/binary>>)
            )
         || N <- lists:seq(1, 5)
        ],
        Dir = beamtalk_workspace_changelog_log:changes_dir(WsId),
        ?assert(filelib:is_dir(filename:join(Dir, "archive"))),
        ?assertEqual(1000, beamtalk_workspace_changelog:size()),
        PendingSeqs = [
            beamtalk_workspace_changelog:entry_seq(E)
         || E <- beamtalk_workspace_changelog:flushable_pending()
        ],
        ?assert(lists:member(Edit, PendingSeqs)),
        ?assertEqual(1000, length(PendingSeqs)),
        ok = beamtalk_workspace_changelog:mark_flushed([Edit]),
        ?assertNot(
            lists:member(Edit, [
                beamtalk_workspace_changelog:entry_seq(E)
             || E <- beamtalk_workspace_changelog:flushable_pending()
            ])
        ),
        beamtalk_test_proc:shutdown(Pid)
    after
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

%% A `tryCompile:source:` never reaches a file, so it does not hide the durable edit
%% that no flush can write, nor bring back the older one behind it.
an_ephemeral_try_does_not_uncover_an_older_edit_test() ->
    {WsId, TmpHome, OldHome} = beamtalk_test_fs:changelog_workspace(),
    try
        {ok, Pid} = beamtalk_workspace_changelog:start_link(#{workspace_id => WsId}),
        Edit = durable_input(<<"Counter">>, <<"one">>),
        {ok, _} = beamtalk_workspace_changelog:append(Edit),
        {ok, Newer} = beamtalk_workspace_changelog:append(Edit#{
            flushable => false, not_flushable_reason => <<"disk_read_failed">>
        }),
        {ok, _} = beamtalk_workspace_changelog:append(Edit#{intent => ephemeral}),
        ?assertEqual([], beamtalk_workspace_changelog:flushable_pending()),
        ?assertEqual([Newer], [
            beamtalk_workspace_changelog:entry_seq(E)
         || E <- beamtalk_workspace_changelog:unflushable_pending()
        ]),
        beamtalk_test_proc:shutdown(Pid)
    after
        beamtalk_test_fs:restore_home(OldHome),
        beamtalk_test_fs:rm_rf(TmpHome)
    end.

%%====================================================================
%% Forward-compatibility: unknown enum values must not drop the line
%%====================================================================

forward_compat_test_() ->
    [
        fun unknown_kind_preserved_not_dropped/0,
        fun known_kinds_decode_to_atoms/0,
        fun unknown_intent_preserved_as_unknown/0,
        fun unknown_author_kind_preserved_as_unknown/0,
        fun known_intents_decode_to_atoms/0,
        fun known_author_kinds_decode_to_atoms/0,
        fun known_entry_kinds_matches_shared_wire_corpus/0
    ].

%% Conformance: `known_entry_kinds/0` — the runtime-introspectable
%% image of the `kind()` type's literal union — must have exactly the same
%% atom set as the shared wire-string corpus's `"wire"` column pins (each
%% converted to an atom the same way `beamtalk_ws_handler:
%% normalise_file_kind_entry/1` converts it going the other way,
%% `atom_to_binary/2`). The Rust LSP consumer's `FlushFileKind::from_wire`
%% pins the same corpus's `"rust_variant"` column in
%% `FlushFileKind::from_wire`'s own test module
%% (`crates/beamtalk-lsp/src/runtime.rs`) — this is the single source of
%% truth both language-side implementations are pinned to, per
%% `docs/development/architecture-principles.md` §6: a rule crossing the
%% Rust/Erlang boundary needs a shared conformance fixture, not a comment.
known_entry_kinds_matches_shared_wire_corpus() ->
    Cases = load_flush_file_kind_wire_corpus(),
    ?assert(length(Cases) > 0),
    CorpusKinds = lists:sort([
        binary_to_atom(maps:get(<<"wire">>, Case), utf8)
     || Case <- Cases
    ]),
    KnownKinds = lists:sort(beamtalk_workspace_changelog:known_entry_kinds()),
    ?assertEqual(KnownKinds, CorpusKinds).

%% Load the shared flush-file-kind wire-string conformance corpus from the
%% repo tree. `beamtalk_test_corpus` walks up from the test CWD to
%% the project root (the dir holding `Cargo.toml`), then reads the fixture
%% both surfaces share.
load_flush_file_kind_wire_corpus() ->
    beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_workspace",
        "test",
        "fixtures",
        "flush_file_kind_wire_corpus.json"
    ]).

known_intents_decode_to_atoms() ->
    Durable = beamtalk_workspace_changelog_codec:entry_from_json(
        line_json_with(#{<<"intent">> => <<"durable">>})
    ),
    Ephemeral = beamtalk_workspace_changelog_codec:entry_from_json(
        line_json_with(#{<<"intent">> => <<"ephemeral">>})
    ),
    ?assertEqual(durable, beamtalk_workspace_changelog:entry_intent(Durable)),
    ?assertEqual(ephemeral, beamtalk_workspace_changelog:entry_intent(Ephemeral)).

known_author_kinds_decode_to_atoms() ->
    Human = beamtalk_workspace_changelog_codec:entry_from_json(
        line_json_with(#{<<"author_kind">> => <<"human">>})
    ),
    Agent = beamtalk_workspace_changelog_codec:entry_from_json(
        line_json_with(#{<<"author_kind">> => <<"agent">>})
    ),
    ?assertEqual(human, beamtalk_workspace_changelog:entry_author_kind(Human)),
    ?assertEqual(agent, beamtalk_workspace_changelog:entry_author_kind(Agent)).

unknown_intent_preserved_as_unknown() ->
    Json = line_json_with(#{<<"intent">> => <<"future-intent">>}),
    Entry = beamtalk_workspace_changelog_codec:entry_from_json(Json),
    ?assertEqual(unknown, beamtalk_workspace_changelog:entry_intent(Entry)).

unknown_author_kind_preserved_as_unknown() ->
    Json = line_json_with(#{<<"author_kind">> => <<"future-author">>}),
    Entry = beamtalk_workspace_changelog_codec:entry_from_json(Json),
    ?assertEqual(unknown, beamtalk_workspace_changelog:entry_author_kind(Entry)).

unknown_kind_preserved_not_dropped() ->
    %% A newer writer may emit a kind this beam doesn't know. Decoding must keep
    %% the line (map unknown to 'unknown') rather than throw and drop history.
    Json = line_json_with(#{<<"kind">> => <<"future-kind">>}),
    Entry = beamtalk_workspace_changelog_codec:entry_from_json(Json),
    ?assertEqual(unknown, beamtalk_workspace_changelog:entry_kind(Entry)).

known_kinds_decode_to_atoms() ->
    Instance = beamtalk_workspace_changelog_codec:entry_from_json(
        line_json_with(#{<<"kind">> => <<"instance">>})
    ),
    Class = beamtalk_workspace_changelog_codec:entry_from_json(
        line_json_with(#{<<"kind">> => <<"class">>})
    ),
    NewClass = beamtalk_workspace_changelog_codec:entry_from_json(
        line_json_with(#{<<"kind">> => <<"new-class">>})
    ),
    %% Redefining an *existing* class's whole definition.
    ClassDef = beamtalk_workspace_changelog_codec:entry_from_json(
        line_json_with(#{<<"kind">> => <<"class-def">>})
    ),
    %% ADR 0114.
    RenameClass = beamtalk_workspace_changelog_codec:entry_from_json(
        line_json_with(#{<<"kind">> => <<"rename-class">>})
    ),
    RenameMethod = beamtalk_workspace_changelog_codec:entry_from_json(
        line_json_with(#{<<"kind">> => <<"rename-method">>})
    ),
    ?assertEqual(instance, beamtalk_workspace_changelog:entry_kind(Instance)),
    ?assertEqual(class, beamtalk_workspace_changelog:entry_kind(Class)),
    ?assertEqual('new-class', beamtalk_workspace_changelog:entry_kind(NewClass)),
    ?assertEqual('class-def', beamtalk_workspace_changelog:entry_kind(ClassDef)),
    ?assertEqual('rename-class', beamtalk_workspace_changelog:entry_kind(RenameClass)),
    ?assertEqual('rename-method', beamtalk_workspace_changelog:entry_kind(RenameMethod)).

%%====================================================================
%% sites_flushable/1 (ADR 0114): pure fold, no gen_server needed
%%====================================================================

sites_flushable_test_() ->
    [
        fun sites_flushable_all_flushable_is_true/0,
        fun sites_flushable_empty_list_is_true/0,
        fun sites_flushable_mixed_stdlib_and_project_returns_false_with_reason/0,
        fun sites_flushable_first_reason_wins_when_multiple_non_flushable/0
    ].

sites_flushable_all_flushable_is_true() ->
    ?assertEqual(
        {true, undefined},
        beamtalk_workspace_changelog:sites_flushable([flushable, flushable, flushable])
    ).

sites_flushable_empty_list_is_true() ->
    ?assertEqual({true, undefined}, beamtalk_workspace_changelog:sites_flushable([])).

%% AC: "flushable computed correctly for a mixed stdlib+project sites list".
sites_flushable_mixed_stdlib_and_project_returns_false_with_reason() ->
    ?assertEqual(
        {false, <<"stdlib">>},
        beamtalk_workspace_changelog:sites_flushable([
            flushable,
            {not_flushable, <<"stdlib">>},
            flushable
        ])
    ).

%% Deterministic ordering: the first non-flushable classification wins,
%% matching sites[0]-first append order.
sites_flushable_first_reason_wins_when_multiple_non_flushable() ->
    ?assertEqual(
        {false, <<"dynamic">>},
        beamtalk_workspace_changelog:sites_flushable([
            {not_flushable, <<"dynamic">>},
            {not_flushable, <<"dependency:/dep/foo.bt">>}
        ])
    ).

%%====================================================================
%% Table-absent guards (no gen_server started)
%%====================================================================

entries_returns_empty_when_table_absent() ->
    ok = ensure_no_changelog_table(),
    ?assertEqual([], beamtalk_workspace_changelog:entries()).

size_returns_zero_when_table_absent() ->
    ok = ensure_no_changelog_table(),
    ?assertEqual(0, beamtalk_workspace_changelog:size()).

%%====================================================================
%% Run mode (no workspace_id): memory-only
%%====================================================================

run_mode_test_() ->
    {setup, fun() -> ok end, fun(_) -> ok end, [
        fun run_mode_is_memory_only/0,
        fun run_mode_does_not_warn/0,
        fun no_home_warns_once_and_stays_memory_only/0,
        fun run_mode_read_source_body_no_workspace/0
    ]}.

%% In run mode (no workspace_id) there is no changes/ dir, so reading a recorded
%% body returns {error, no_workspace} (the get_sources_dir undefined branch).
run_mode_read_source_body_no_workspace() ->
    {ok, Pid} = beamtalk_workspace_changelog:start_link(#{workspace_id => undefined}),
    try
        {ok, _} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"inc">>)),
        [Entry] = beamtalk_workspace_changelog:entries(),
        ?assertEqual(
            {error, no_workspace}, beamtalk_workspace_changelog:read_source_body(Entry)
        )
    after
        beamtalk_test_proc:shutdown(Pid)
    end.

run_mode_is_memory_only() ->
    {ok, Pid} = beamtalk_workspace_changelog:start_link(#{workspace_id => undefined}),
    try
        {ok, Seq} = beamtalk_workspace_changelog:append(durable_input(<<"Counter">>, <<"inc">>)),
        ?assertEqual(0, Seq),
        ?assertEqual(1, beamtalk_workspace_changelog:size()),
        ?assertEqual(undefined, beamtalk_workspace_changelog_log:changes_dir(undefined))
    after
        beamtalk_test_proc:shutdown(Pid)
    end.

%% BT-3685: a durable workspace id with no resolvable home dir silently turned
%% persistence off. It now logs exactly one warning at start-up.
no_home_warns_once_and_stays_memory_only() ->
    WsId = <<"test-ws-nohome-", (list_to_binary(beamtalk_test_unique:id()))/binary>>,
    Saved = [{V, os:getenv(V)} || V <- ["BEAMTALK_HOME", "HOME", "USERPROFILE"]],
    [os:unsetenv(V) || {V, _} <- Saved],
    try
        Events = capture_warnings(fun() ->
            {ok, Pid} = beamtalk_workspace_changelog:start_link(#{workspace_id => WsId}),
            try
                {ok, _} = beamtalk_workspace_changelog:append(
                    durable_input(<<"Counter">>, <<"inc">>)
                ),
                ?assertEqual(undefined, beamtalk_workspace_changelog_log:changes_dir(WsId)),
                ?assertEqual(1, beamtalk_workspace_changelog:size())
            after
                beamtalk_test_proc:shutdown(Pid)
            end
        end),
        ?assertMatch([_], Events),
        [#{msg := Msg, meta := Meta}] = Events,
        ?assertEqual([beamtalk, runtime], maps:get(domain, Meta)),
        Text = unicode:characters_to_binary(format_msg(Msg)),
        ?assertNotEqual(nomatch, binary:match(Text, <<"No home directory">>)),
        ?assertNotEqual(nomatch, binary:match(Text, WsId))
    after
        lists:foreach(
            fun
                ({V, false}) -> os:unsetenv(V);
                ({V, Val}) -> os:putenv(V, Val)
            end,
            Saved
        )
    end.

run_mode_does_not_warn() ->
    Events = capture_warnings(fun() ->
        {ok, Pid} = beamtalk_workspace_changelog:start_link(#{workspace_id => undefined}),
        beamtalk_test_proc:shutdown(Pid)
    end),
    ?assertEqual([], Events).

%% Capture warning-level events logged while Fun runs. The test sys.config
%% sets the primary level to error; with_capture/2 lowers it for the run.
capture_warnings(Fun) ->
    beamtalk_test_log:with_capture(warning, fun() ->
        Fun(),
        beamtalk_test_log:collect(200)
    end).

format_msg({string, S}) -> S;
format_msg({report, R}) -> io_lib:format("~p", [R]);
format_msg({Fmt, Args}) -> io_lib:format(Fmt, Args).

%%====================================================================
%% Helpers
%%====================================================================

durable_input(Class, Selector) ->
    #{
        class => Class,
        selector => Selector,
        kind => instance,
        source => <<"^ self value + 1">>,
        prev_source => <<"^ self value">>,
        intent => durable,
        flushable => true,
        author => <<"sess-1">>,
        author_kind => human,
        source_file => <<"/proj/src/counter.bt">>,
        span => #{start => 0, 'end' => 10}
    }.

%%====================================================================
%% ADR 0114 helpers: rename-class / rename-method fixtures
%%====================================================================

%% A `site()` map with no recorded source_ref/prev_source_ref — schema-only,
%% no site-discovery/rewrite mechanism exists yet.
site_map(SourceFile, Span) ->
    #{
        class => <<"Counter">>,
        source_file => SourceFile,
        span => Span,
        source_ref => undefined,
        prev_source_ref => undefined
    }.

%% A minimal, valid `'rename-class'` append_input: two sites — the class's own
%% (post-rename) declaration and one foreign reference in another file.
rename_class_input() ->
    #{
        class => <<"Accumulator">>,
        kind => 'rename-class',
        old_class => <<"Counter">>,
        old_path => <<"/proj/src/counter.bt">>,
        new_path => <<"/proj/src/accumulator.bt">>,
        sites => [
            site_map(<<"/proj/src/accumulator.bt">>, #{start => 0, 'end' => 20}),
            site_map(<<"/proj/src/widget.bt">>, #{start => 40, 'end' => 55})
        ],
        intent => durable,
        flushable => true,
        author => <<"sess-1">>,
        author_kind => human
    }.

%% A minimal, valid `'rename-method'` append_input: definition site + one
%% confirmed self/super sender site, plus one reported (never rewritten)
%% candidate sender.
rename_method_input() ->
    #{
        class => <<"Counter">>,
        selector => <<"incrementBy">>,
        old_selector => <<"increment">>,
        kind => 'rename-method',
        side => instance,
        sites => [
            site_map(<<"/proj/src/counter.bt">>, #{start => 10, 'end' => 30}),
            site_map(<<"/proj/src/sub_counter.bt">>, #{start => 5, 'end' => 25})
        ],
        candidate_sites => [
            #{source_file => <<"/proj/src/timer.bt">>, span => #{start => 2, 'end' => 12}}
        ],
        intent => durable,
        flushable => true,
        author => <<"sess-1">>,
        author_kind => agent
    }.

seq_file(Seq, Suffix) ->
    lists:flatten(io_lib:format("~6..0b~s", [Seq, Suffix])).

%% Find the byte span of Needle within Haystack (0-based start, exclusive end).
span_of(Haystack, Needle) ->
    {Start, Len} = binary:match(Haystack, Needle),
    #{start => Start, 'end' => Start + Len}.

is_orphan_flag(Entry) ->
    beamtalk_workspace_changelog:entry_is_orphan(Entry).

%% A minimal, valid changes.jsonl line (non-orphan: sourceFile=null) for tests
%% that hand-write the log. Seq/ts derived from N so lines are distinct.
line_json(N) ->
    line_json_with(#{<<"seq">> => N, <<"ts">> => N}).

%% Build a changes.jsonl line from a base map merged with Overrides.
line_json_with(Overrides) ->
    Base = #{
        <<"ts">> => 0,
        <<"seq">> => 0,
        <<"epoch">> => 1,
        <<"class">> => <<"Counter">>,
        <<"selector">> => <<"inc">>,
        <<"kind">> => <<"instance">>,
        <<"source_ref">> => <<"000000-source.bt">>,
        <<"prev_source_ref">> => null,
        <<"sourceFile">> => null,
        <<"span">> => null,
        <<"intent">> => <<"durable">>,
        <<"flushable">> => true,
        <<"not_flushable_reason">> => null,
        <<"author">> => <<"sess-1">>,
        <<"author_kind">> => <<"human">>
    },
    iolist_to_binary(json:encode(maps:merge(Base, Overrides))).

%% Ensure the changelog ETS table does not exist (table-absent guard tests).
ensure_no_changelog_table() ->
    case ets:whereis(beamtalk_changelog_entries) of
        undefined ->
            ok;
        Tid ->
            ets:delete(Tid),
            ok
    end.
