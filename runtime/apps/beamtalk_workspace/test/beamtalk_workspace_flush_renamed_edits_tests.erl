%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_flush_renamed_edits_tests).

-moduledoc """
What `Workspace flush` writes when method edits and method renames are pending for
the same methods (BT-6910, ADR 0082, ADR 0114).

`beamtalk_workspace_flush_edit_rename_orders_tests` makes every short sequence of those
edits; here are the single cases. The edits are made on a class loaded from a real `.bt`
file and flushed, and must keep these rules:

  - no entry is marked flushed without being written: after each flush, an entry is
    marked, or the flush names it as skipped or in conflict;
  - no flush changes what the running class does (BT-6963);
  - once nothing is pending, reloading the file gives the live class;
  - flushing in one go and flushing in two steps write the same bytes.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-import(beamtalk_workspace_flush_test_helpers, [
    accounted/1,
    caller/2,
    eval/1,
    fixture/1,
    in_steps/0,
    load/2,
    methods/2,
    pending_seqs/0,
    rename_class/2,
    revert/3,
    save/4,
    sequence_name/1,
    start_text/2,
    step/4,
    text/3,
    undo/3
]).

%%====================================================================
%% Fixtures
%%====================================================================

renamed_edits_test_() ->
    fixture([
        fun patch_waits_for_the_rename/1,
        fun new_method_under_the_old_name/1,
        fun patched_sender_waits/1,
        fun other_method_does_not_wait/1,
        fun rename_after_the_file_shifted/1,
        fun undo_goes_back_through_the_rename/1,
        fun undo_of_the_rename_is_refused/1,
        fun older_version_is_not_written/1,
        fun older_edit_is_not_written_for_one_that_cannot_be/1,
        fun edit_after_a_definition_and_a_rename/1,
        fun retry_of_a_written_rename/1,
        fun flush_after_one_file_failed/1,
        fun flush_after_marking_failed/1,
        fun rename_onto_a_removed_method/1,
        fun save_again_after_the_rename_alone/1,
        fun edits_after_a_class_rename/1,
        fun filtered_class_rename_keeps_live_edits/1,
        fun filtered_class_rename_leaves_a_method_rename/1,
        fun an_edit_held_back_moves_with_its_file/1,
        fun undo_after_the_file_has_moved/1,
        fun unwritten_edit_stays_live/1,
        fun flush_waits_for_a_save/1,
        fun edit_during_a_flush/1,
        fun removal_during_a_flush/1,
        fun undo_during_a_flush/1,
        fun outside_edit_after_an_edit_during_a_flush/1,
        fun flush_inside_an_edit/1,
        fun flush_that_stops_before_it_writes/1,
        fun flush_whose_caller_dies/1,
        fun edit_from_before_the_rename_is_named/1,
        fun older_edit_is_not_written_after_a_class_rename/1,
        fun older_header_is_not_written_after_a_class_rename/1,
        fun edits_in_other_files/1,
        fun undo_of_a_class_rename/1,
        fun new_header_after_a_class_rename/1,
        fun undo_of_a_header_after_a_class_rename/1,
        fun new_class_text_after_a_class_rename/1,
        fun new_header_of_a_subclass/1,
        fun class_rename_in_declarations/1,
        fun undo_of_a_class_rename_in_declarations/1,
        fun definition_after_a_class_rename/1,
        fun class_that_says_the_old_name/1,
        fun new_class_of_the_old_name_below_the_renamed_one/1,
        fun old_name_after_another_class_had_it/1,
        fun removal_undone_after_a_rename_is_written/1,
        fun method_added_after_a_rename_and_in_the_file/1,
        fun old_name_of_a_written_class_stays_its_own/1,
        fun compiler_started_again_before_the_rename_is_written/1,
        fun class_without_a_file_that_says_the_old_name/1,
        fun new_class_of_the_old_name_that_uses_itself/1,
        fun use_of_the_old_name_added_while_the_rename_is_pending/1,
        fun class_rename_with_uses_outside_classes/1,
        fun undo_of_a_class_rename_with_uses_outside_classes/1,
        fun undo_of_a_class_rename_with_later_users/1,
        fun undo_of_a_class_rename_with_a_user_renamed_since/1,
        fun class_rename_with_field_after_a_method/1,
        fun method_rename_in_declarations/1,
        fun edits_after_a_move/1,
        fun class_rename_after_one_file_failed/1,
        fun removal_after_a_class_rename/1,
        fun edits_when_a_new_class_took_the_old_name/1,
        fun two_removals_under_one_name/1,
        fun unwritten_edit_when_a_new_class_took_the_old_name/1,
        fun edit_before_a_rename_and_back/1,
        fun flush_of_one_class_after_a_rename/1,
        fun removal_of_a_class_that_took_the_old_name/1,
        fun removal_of_a_new_class_after_its_rename/1,
        fun new_class_taken_back_after_a_rename_in_it/1,
        fun edits_on_a_shared_line_after_a_class_rename/1,
        fun new_method_removed_after_half_a_rename/1,
        fun undo_of_half_a_rename_is_refused/1
    ]).

%%====================================================================
%% Single cases, with their exact bytes
%%====================================================================

patch_waits_for_the_rename(Ctx) ->
    [
        {atom_to_list(Side), fun() ->
            {Class, Path} = start(Ctx, Side),
            step(Class, Side, {rename, aa, bbb}, 0),
            step(Class, Side, {save, bbb}, 5),
            #{skipped := Skipped, flushed := 0} = accounted(fun beamtalk_workspace_flush:flush/0),
            ?assertEqual({ok, start_text(Class, Side)}, file:read_file(Path)),
            ?assertMatch(
                [
                    #{reason := <<"destructive">>},
                    #{reason := <<"made after the rename of aa to bbb", _/binary>>}
                ],
                Skipped
            ),
            #{flushed := 2} = accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            ?assertEqual(
                {ok, text(Class, Side, [{"bbb", "5"}, {"sum", caller(Side, "bbb")}])},
                file:read_file(Path)
            )
        end}
     || Side <- [instance, class]
    ].

new_method_under_the_old_name(Ctx) ->
    [
        {atom_to_list(Side), fun() ->
            {Class, Path} = start(Ctx, Side),
            step(Class, Side, {rename, aa, bbb}, 0),
            step(Class, Side, {save, aa}, 5),
            #{flushed := 0} = accounted(fun beamtalk_workspace_flush:flush/0),
            ?assertEqual({ok, start_text(Class, Side)}, file:read_file(Path)),
            #{flushed := 2} = accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            ?assertEqual(
                {ok, text(Class, Side, [{"bbb", "1"}, {"sum", caller(Side, "bbb")}, {"aa", "5"}])},
                file:read_file(Path)
            )
        end}
     || Side <- [instance, class]
    ].

%% The rename rewrote the send in `sum`, so a patch of `sum` waits as well.
patched_sender_waits(Ctx) ->
    {"sender", fun() ->
        {Class, Path} = start(Ctx, instance),
        step(Class, instance, {rename, aa, bbb}, 0),
        save(Class, instance, "sum", "self bbb + 7"),
        #{flushed := 0} = accounted(fun beamtalk_workspace_flush:flush/0),
        #{flushed := 2} = accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
        ?assertEqual(
            {ok, text(Class, instance, [{"bbb", "1"}, {"sum", "self bbb + 7"}])},
            file:read_file(Path)
        )
    end}.

other_method_does_not_wait(Ctx) ->
    {"other method", fun() ->
        {Class, Path} = start(Ctx, instance),
        step(Class, instance, {rename, aa, bbb}, 0),
        save(Class, instance, "other", "9"),
        #{flushed := 1} = accounted(fun beamtalk_workspace_flush:flush/0),
        ?assertEqual(
            {ok, text(Class, instance, [{"aa", "1"}, {"sum", "self aa + 1"}, {"other", "9"}])},
            file:read_file(Path)
        )
    end}.

%% Writing another method first moves the sites of the pending rename.
rename_after_the_file_shifted(Ctx) ->
    {"shifted", fun() ->
        #{project := Project, unique := U} = Ctx,
        Class = "Shifted" ++ U,
        Path = filename:join(Project, Class ++ ".bt"),
        load(Path, text(Class, instance, [{"first", "0"}, {"aa", "1"}, {"sum", "self aa + 1"}])),
        step(Class, instance, {rename, aa, bbb}, 0),
        save(Class, instance, "first", "1000"),
        #{flushed := 1} = accounted(fun beamtalk_workspace_flush:flush/0),
        #{flushed := 1, conflicts := []} =
            accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
        ?assertEqual(
            {ok, text(Class, instance, [{"first", "1000"}, {"bbb", "1"}, {"sum", "self bbb + 1"}])},
            file:read_file(Path)
        )
    end}.

%%====================================================================
%% Undo
%%====================================================================

undo_goes_back_through_the_rename(Ctx) ->
    [
        {atom_to_list(Side), fun() ->
            {Class, Path} = start(Ctx, Side),
            Before = methods(Class, Side),
            step(Class, Side, {rename, aa, bbb}, 0),
            Renamed = methods(Class, Side),
            step(Class, Side, {save, bbb}, 5),
            undo(Class, bbb, Side),
            ?assertEqual(Renamed, methods(Class, Side)),
            undo(Class, bbb, Side),
            ?assertEqual(Before, methods(Class, Side)),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
            _ = accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            ?assertEqual({ok, start_text(Class, Side)}, file:read_file(Path))
        end}
     || Side <- [instance, class]
    ].

%% The new `aa` has its place only next to the renamed method.
undo_of_the_rename_is_refused(Ctx) ->
    {"refused", fun() ->
        {Class, _Path} = start(Ctx, instance),
        step(Class, instance, {rename, aa, bbb}, 0),
        step(Class, instance, {save, aa}, 5),
        Live = methods(Class, instance),
        Pending = pending_seqs(),
        ?assertMatch({error, #beamtalk_error{}}, revert(Class, bbb, instance)),
        ?assertEqual(Live, methods(Class, instance)),
        ?assertEqual(Pending, pending_seqs()),
        undo(Class, aa, instance),
        undo(Class, bbb, instance),
        ?assertEqual([], beamtalk_workspace_changelog:active_entries())
    end}.

%%====================================================================
%% Older versions, and flushes that stopped halfway
%%====================================================================

%% `flushKinds:` asks for patches; the patch of `aa` was replaced by its removal.
older_version_is_not_written(Ctx) ->
    {"older version", fun() ->
        {Class, Path} = start(Ctx, instance),
        step(Class, instance, {save, aa}, 5),
        step(Class, instance, {remove, aa}, 0),
        {ok, #{flushed := 0}} = beamtalk_workspace_flush:flush_kinds([instance]),
        ?assertEqual({ok, start_text(Class, instance)}, file:read_file(Path)),
        #{flushed := 1} = accounted(fun beamtalk_workspace_flush:flush/0),
        Without = binary:replace(start_text(Class, instance), <<"  aa => 1\n">>, <<>>),
        ?assertEqual({ok, Without}, file:read_file(Path))
    end}.

%% The newest edit after a rename could not be recorded for the file: it stays live and
%% pending, and the flush writes the rename without the older edit. A later edit settles
%% all of them.
older_edit_is_not_written_for_one_that_cannot_be(Ctx) ->
    [
        {sequence_name([Side, Fault, Step]), fun() ->
            {Class, Path} = start(Ctx, Side),
            step(Class, Side, {rename, aa, bbb}, 0),
            {_, Selector} = Step,
            step(Class, Side, {save, Selector}, 5),
            with_fault(Fault, Path, fun() -> step(Class, Side, Step, 6) end),
            Live = methods(Class, Side),
            ?assertMatch({error, #beamtalk_error{}}, revert(Class, Selector, Side)),
            ?assertEqual(Live, methods(Class, Side)),
            #{conflicts := [], skipped := [_]} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            Renamed = [{"bbb", "1"}, {"sum", caller(Side, "bbb")}],
            ?assertEqual({ok, text(Class, Side, Renamed)}, file:read_file(Path)),
            ?assertEqual(Live, methods(Class, Side)),
            step(Class, Side, {save, Selector}, 7),
            #{conflicts := [], skipped := []} = accounted(fun beamtalk_workspace_flush:flush/0),
            ?assertEqual(
                {ok,
                    text(
                        Class,
                        Side,
                        case Selector of
                            bbb -> lists:keyreplace("bbb", 1, Renamed, {"bbb", "7"});
                            aa -> Renamed ++ [{"aa", "7"}]
                        end
                    )},
                file:read_file(Path)
            ),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries())
        end}
     || Side <- [instance, class],
        Step <- [{save, bbb}, {save, aa}, {remove, bbb}],
        Fault <- [gone, {edited, "aa"}, no_layout, no_span],
        %% A removal has no text to lay out, and is refused when the method is not found.
        Step =/= {remove, bbb} orelse lists:member(Fault, [gone, {edited, "aa"}])
    ].

%% Run `Fun` while the file is away or edited by something else, or while the compiler
%% cannot lay out the new text or find the method.
with_fault(gone, Path, Fun) ->
    {ok, Text} = file:read_file(Path),
    ok = file:delete(Path),
    Fun(),
    ok = file:write_file(Path, Text);
with_fault({edited, Found}, Path, Fun) ->
    {ok, Text} = file:read_file(Path),
    ok = file:write_file(Path, string:replace(Text, Found, "zz", all)),
    Fun(),
    ok = file:write_file(Path, Text);
with_fault(no_layout, _Path, Fun) ->
    with_compiler_fault([reindent_method_source, reshape_method_source], 3, Fun);
with_fault(no_span, _Path, Fun) ->
    with_compiler_fault([resolve_method_span], 4, Fun).

with_compiler_fault(Functions, Arity, Fun) ->
    ok = meck:new(beamtalk_compiler, [passthrough]),
    try
        [
            ok = meck:expect(
                beamtalk_compiler, F, lists:duplicate(Arity, '_'), {error, port_error, <<"down">>}
            )
         || F <- Functions
        ],
        Fun()
    after
        meck:unload(beamtalk_compiler)
    end.

%% A new definition of the class, its `///` comment included, then a rename and an edit of
%% the renamed method (BT-6973): each is written in its turn.
edit_after_a_definition_and_a_rename(Ctx) ->
    [
        {sequence_name([Side]), fun() ->
            {Class, Path} = start(Ctx, Side),
            load(Path, ["/// Old words\n", start_text(Class, Side)]),
            eval(["/// New words\nValue subclass: ", Class, "\n  field: size = 7"]),
            step(Class, Side, {rename, aa, bbb}, 0),
            step(Class, Side, {save, bbb}, 5),
            Live = methods(Class, Side),
            #{flushed := 1, conflicts := []} = accounted(fun beamtalk_workspace_flush:flush/0),
            #{flushed := 2, conflicts := [], skipped := []} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
            ?assertEqual(Live, methods(Class, Side)),
            Header = iolist_to_binary(["Value subclass: ", Class, "\n"]),
            ?assertEqual(
                {ok,
                    binary:replace(
                        text(Class, Side, [{"bbb", "5"}, {"sum", caller(Side, "bbb")}]),
                        Header,
                        <<"/// New words\n", Header/binary, "  field: size = 7\n">>
                    )},
                file:read_file(Path)
            )
        end}
     || Side <- [instance, class]
    ].

%% The file already holds the rename, as after a flush that failed on another file.
%% The new name starts with the old one: it must not be written twice.
retry_of_a_written_rename(Ctx) ->
    {"retry", fun() ->
        {Class, Path} = start(Ctx, instance),
        step(Class, instance, {rename, aa, aaa}, 0),
        Renamed = text(Class, instance, [{"aaa", "1"}, {"sum", "self aaa + 1"}]),
        ok = file:write_file(Path, Renamed),
        #{flushed := 1, conflicts := []} =
            accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
        ?assertEqual({ok, Renamed}, file:read_file(Path))
    end}.

%% One file of the rename was written and the other was not. The next flush writes
%% only the other one: in the first, `aa` is a new method by now.
flush_after_one_file_failed(#{project := Project} = Ctx) ->
    [
        {lists:flatten(io_lib:format("~p ~p", [Side, Case])), fun() ->
            {Class, Path} = start(Ctx, Side),
            Sub = "Sub" ++ Class,
            SubPath = filename:join(Project, Sub ++ ".bt"),
            SubText = fun(Methods) ->
                binary:replace(text(Sub, Side, Methods), <<"Value">>, list_to_binary(Class))
            end,
            load(SubPath, SubText([{"aa", "2"}])),
            step(Class, Side, {rename, aa, bbb}, 0),
            {Methods, SubMethods} =
                case Case of
                    edits ->
                        step(Class, Side, {save, aa}, 5),
                        step(Sub, Side, {save, bbb}, 6),
                        {[{"bbb", "1"}, {"sum", caller(Side, "bbb")}, {"aa", "5"}], [{"bbb", "6"}]};
                    second_rename ->
                        step(Class, Side, {rename, bbb, cc}, 0),
                        {[{"cc", "1"}, {"sum", caller(Side, "cc")}], [{"cc", "2"}]}
                end,
            {ok, #{files := [_], conflicts := [#{reason := <<"rename_failed">>}]}} =
                with_failing(beamtalk_workspace_staging, commit, SubPath, fun() ->
                    beamtalk_workspace_flush:flush_including_destructive()
                end),
            ?assertEqual({ok, text(Class, Side, Methods)}, file:read_file(Path)),
            ?assertEqual({ok, SubText([{"aa", "2"}])}, file:read_file(SubPath)),
            #{conflicts := [], skipped := []} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            ?assertEqual({ok, text(Class, Side, Methods)}, file:read_file(Path)),
            ?assertEqual({ok, SubText(SubMethods)}, file:read_file(SubPath)),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries())
        end}
     || Side <- [instance, class], Case <- [edits, second_rename]
    ].

%% The file was written, but the ChangeLog could not record it. The next flush must
%% not rename the new `aa` as well.
flush_after_marking_failed(Ctx) ->
    {"marking failed", fun() ->
        {Class, Path} = start(Ctx, instance),
        step(Class, instance, {rename, aa, bbb}, 0),
        step(Class, instance, {save, aa}, 5),
        {ok, #{conflicts := [#{reason := <<"flush_marker_failed">>}]}} =
            with_failing(beamtalk_workspace_changelog_log, rewrite_log, any, fun() ->
                beamtalk_workspace_flush:flush_including_destructive()
            end),
        Written = text(Class, instance, [{"bbb", "1"}, {"sum", "self bbb + 1"}, {"aa", "5"}]),
        ?assertEqual({ok, Written}, file:read_file(Path)),
        #{conflicts := [#{reason := <<"renamed_method_exists">>}]} =
            accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
        ?assertEqual({ok, Written}, file:read_file(Path))
    end}.

%% `bbb` is removed and `aa` takes its name. Writing only the rename would give the
%% file two methods `bbb`.
rename_onto_a_removed_method(Ctx) ->
    [
        {atom_to_list(Side), fun() ->
            #{project := Project, unique := U} = Ctx,
            Class = "Onto" ++ U ++ atom_to_list(Side),
            Path = filename:join(Project, Class ++ ".bt"),
            Before = text(Class, Side, [{"aa", "1"}, {"bbb", "2"}]),
            load(Path, Before),
            step(Class, Side, {remove, bbb}, 0),
            step(Class, Side, {rename, aa, bbb}, 0),
            {ok, #{
                flushed := 0,
                conflicts := [#{reason := <<"mixed_rename_method_and_pending_edit">>}]
            }} = beamtalk_workspace_flush:flush('rename-method', true),
            ?assertEqual({ok, Before}, file:read_file(Path)),
            _ = in_steps(),
            %% Removing the last method leaves the blank line above it.
            Renamed = text(Class, Side, [{"bbb", "1"}]),
            ?assertEqual({ok, <<Renamed/binary, "\n">>}, file:read_file(Path))
        end}
     || Side <- [instance, class]
    ].

%% A filter wrote the rename without the edits made after it. Saving the method once
%% more then replaces the older edit, like any later save of a method.
save_again_after_the_rename_alone(Ctx) ->
    [
        {atom_to_list(Side), fun() ->
            {Class, Path} = start(Ctx, Side),
            step(Class, Side, {rename, aa, bbb}, 0),
            step(Class, Side, {save, bbb}, 5),
            {ok, #{flushed := 1}} = beamtalk_workspace_flush:flush('rename-method', true),
            step(Class, Side, {save, bbb}, 6),
            #{flushed := 1, conflicts := []} = accounted(fun beamtalk_workspace_flush:flush/0),
            ?assertEqual(
                {ok, text(Class, Side, [{"bbb", "6"}, {"sum", caller(Side, "bbb")}])},
                file:read_file(Path)
            ),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries())
        end}
     || Side <- [instance, class]
    ].

%% The rename is written in the class's own file and not in the subclass's, so it stays
%% pending. A new method under the old name, made after it, is then removed: no flush
%% may bring it back.
new_method_removed_after_half_a_rename(#{project := Project} = Ctx) ->
    [
        {atom_to_list(Side), fun() ->
            {Class, Path} = start(Ctx, Side),
            Sub = "Sub" ++ Class,
            SubPath = filename:join(Project, Sub ++ ".bt"),
            load(
                SubPath,
                binary:replace(
                    text(Sub, Side, [{"aa", "2"}]), <<"Value">>, list_to_binary(Class)
                )
            ),
            step(Class, Side, {rename, aa, bbb}, 0),
            step(Class, Side, {save, aa}, 5),
            {ok, #{files := [_], conflicts := [#{reason := <<"rename_failed">>}]}} =
                with_failing(beamtalk_workspace_staging, commit, SubPath, fun() ->
                    beamtalk_workspace_flush:flush('rename-method', true)
                end),
            step(Class, Side, {remove, aa}, 0),
            _ = in_steps(),
            ?assertEqual(
                {ok, text(Class, Side, [{"bbb", "1"}, {"sum", caller(Side, "bbb")}])},
                file:read_file(Path)
            ),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries())
        end}
     || Side <- [instance, class]
    ].

%% An undo changes no file, so the written one would keep the new name. The way out the
%% error names works: write the rest, then rename back.
undo_of_half_a_rename_is_refused(#{project := Project} = Ctx) ->
    [
        {atom_to_list(Side), fun() ->
            {Class, Path} = start(Ctx, Side),
            Sub = "Sub" ++ Class,
            SubPath = filename:join(Project, Sub ++ ".bt"),
            SubText = binary:replace(
                text(Sub, Side, [{"aa", "2"}]), <<"Value">>, list_to_binary(Class)
            ),
            load(SubPath, SubText),
            step(Class, Side, {rename, aa, bbb}, 0),
            Live = {methods(Class, Side), methods(Sub, Side)},
            {ok, #{files := [_], conflicts := [#{reason := <<"rename_failed">>}]}} =
                with_failing(beamtalk_workspace_staging, commit, SubPath, fun() ->
                    beamtalk_workspace_flush:flush('rename-method', true)
                end),
            {error, #beamtalk_error{message = {beamtalk_string, Message}}} =
                revert(Class, bbb, Side),
            ?assertMatch({_, _}, binary:match(Message, <<"flushIncludingDestructive">>)),
            ?assertMatch({_, _}, binary:match(Message, list_to_binary(Path))),
            ?assertEqual(Live, {methods(Class, Side), methods(Sub, Side)}),
            ?assertMatch([_], beamtalk_workspace_changelog:active_entries()),
            #{conflicts := [], skipped := []} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            step(Class, Side, {rename, bbb, aa}, 0),
            #{conflicts := [], skipped := []} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            ?assertEqual({ok, start_text(Class, Side)}, file:read_file(Path)),
            ?assertEqual({ok, SubText}, file:read_file(SubPath)),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries())
        end}
     || Side <- [instance, class]
    ].

%% Run `Fun` while `Module:Function` fails, for the path given as its last
%% argument or for `any`.
with_failing(Module, Function, Target, Fun) ->
    ok = meck:new(Module, [passthrough]),
    try
        Answer = fun(Args, Path) ->
            case Target =:= any orelse iolist_to_binary(Path) =:= iolist_to_binary(Target) of
                true -> {error, enospc};
                false -> meck:passthrough(Args)
            end
        end,
        ok =
            case Function of
                %% The flush commits with a helper as the first argument.
                commit -> meck:expect(Module, commit, fun(H, A, B) -> Answer([H, A, B], B) end);
                _ -> meck:expect(Module, Function, fun(A, B) -> Answer([A, B], B) end)
            end,
        Fun()
    after
        meck:unload(Module)
    end.

%%====================================================================
%% Class renames
%%====================================================================

%% BT-6963: edits made after a class rename are written with it, and the running
%% class keeps them.
edits_after_a_class_rename(Ctx) ->
    [
        {lists:flatten(io_lib:format("~p ~0p", [Side, Edit])), fun() ->
            {New, NewPath} = with_class_rename(Ctx, rename_first, Side, Edit),
            Live = methods(New, Side),
            #{flushed := 0} = accounted(fun beamtalk_workspace_flush:flush/0),
            ?assertEqual(Live, methods(New, Side)),
            Summary = accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            ?assertMatch(#{flushed := 2, skipped := [], conflicts := []}, Summary),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
            ?assertEqual(Live, methods(New, Side)),
            {ok, Text} = file:read_file(NewPath),
            load(NewPath, Text),
            ?assertEqual(Live, methods(New, Side))
        end}
     || Side <- [instance, class],
        Edit <- [{save, aa}, {save, bbb}, {remove, aa}, {rename, aa, bbb}]
    ].

%% A flush of only the class rename must not undo the edits it leaves out, whichever
%% was made first. It writes nothing and says how to write both, and that works.
filtered_class_rename_keeps_live_edits(Ctx) ->
    [
        {lists:flatten(io_lib:format("~p ~p ~0p", [Order, Side, Edit])), fun() ->
            {New, NewPath} = with_class_rename(Ctx, Order, Side, Edit),
            Live = methods(New, Side),
            Pending = pending_seqs(),
            {ok, #{files := [], conflicts := [#{reason := Reason, detail := Detail}]}} =
                beamtalk_workspace_flush:flush('rename-class', true),
            ?assertEqual(Live, methods(New, Side)),
            ?assertEqual(Pending, pending_seqs()),
            {ExpectedReason, WayOut} =
                case {Order, Edit} of
                    {rename_first, _} ->
                        {<<"rename_without_later_edits">>, <<"flushIncludingDestructive">>};
                    {edit_first, {rename, _, _}} ->
                        {<<"mixed_rename_method_and_pending_edit">>, <<"#'rename-method'">>};
                    {edit_first, _} ->
                        {<<"mixed_rename_and_ordinary_edit">>, <<"`Workspace flush`">>}
                end,
            ?assertEqual(ExpectedReason, Reason),
            ?assertMatch({_, _}, binary:match(Detail, WayOut)),
            case {Order, Edit} of
                {rename_first, _} ->
                    ok;
                {edit_first, {rename, _, _}} ->
                    {ok, #{flushed := 1}} = beamtalk_workspace_flush:flush('rename-method', true);
                {edit_first, _} ->
                    #{flushed := 1} = accounted(fun beamtalk_workspace_flush:flush/0)
            end,
            #{conflicts := []} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
            {ok, Text} = file:read_file(NewPath),
            load(NewPath, Text),
            ?assertEqual(Live, methods(New, Side))
        end}
     || Order <- [edit_first, rename_first],
        Side <- [instance, class],
        Edit <- [{save, aa}, {save, bbb}, {remove, aa}, {rename, aa, bbb}],
        {Order, Edit} =/= {rename_first, {rename, aa, bbb}}
    ].

%% A later method rename may stay behind: it is written to the moved file afterwards.
filtered_class_rename_leaves_a_method_rename(Ctx) ->
    [
        {atom_to_list(Side), fun() ->
            {New, NewPath} = with_class_rename(Ctx, rename_first, Side, {rename, aa, bbb}),
            Live = methods(New, Side),
            {ok, #{files := [_], conflicts := []}} =
                beamtalk_workspace_flush:flush('rename-class', true),
            ?assertEqual(Live, methods(New, Side)),
            ?assertMatch([_], pending_seqs()),
            {ok, #{files := [_], conflicts := []}} =
                beamtalk_workspace_flush:flush('rename-method', true),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
            {ok, Text} = file:read_file(NewPath),
            load(NewPath, Text),
            ?assertEqual(Live, methods(New, Side))
        end}
     || Side <- [instance, class]
    ].

%% The filter takes the edit, but not the method rename that it waits for.
an_edit_held_back_moves_with_its_file(Ctx) ->
    [
        {lists:flatten(io_lib:format("~p ~p", [Side, Edit])), fun() ->
            {New, NewPath} = with_class_rename(Ctx, rename_first, Side, {rename, aa, bbb}),
            step(New, Side, {Edit, bbb}, 7),
            Live = methods(New, Side),
            {ok, #{files := [_], conflicts := [], skipped := [_]}} =
                beamtalk_workspace_flush:flush_kinds(
                    ['rename-class', 'remove-method', Side], true
                ),
            ?assertEqual(Live, methods(New, Side)),
            ?assertMatch([_, _], pending_seqs()),
            #{conflicts := [], skipped := []} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
            {ok, Text} = file:read_file(NewPath),
            load(NewPath, Text),
            ?assertEqual(Live, methods(New, Side))
        end}
     || Side <- [instance, class], Edit <- [save, remove]
    ].

%% A flush can move the file of a class that has a new definition without one. Undoing that
%% definition once that file is loaded, as the refusal says, needs the path it has now.
undo_after_the_file_has_moved(Ctx) ->
    {"undo after the file moved", fun() ->
        {New, NewPath} = with_class_rename(Ctx, edit_first, instance, {rename, aa, bbb}),
        {ok, #{conflicts := []}} = beamtalk_workspace_flush:flush_kinds(['rename-method'], true),
        Live = methods(New, instance),
        _ = define(New, "  other => 9"),
        {ok, #{conflicts := []}} = beamtalk_workspace_flush:flush_kinds(['rename-class'], true),
        ?assert(filelib:is_regular(NewPath)),
        Class = list_to_binary(New),
        File = fun() -> beamtalk_repl_loader_changelog_entries:class_source_file(Class) end,
        {error, #beamtalk_error{kind = revert_not_possible}} = revert(New, 'class-def', undefined),
        {ok, Text} = file:read_file(NewPath),
        load(NewPath, Text),
        undo(New, 'class-def', undefined),
        ?assertEqual(list_to_binary(NewPath), File()),
        ?assertEqual(Live, methods(New, instance)),
        ?assertEqual([], beamtalk_workspace_changelog:active_entries())
    end}.

%% An edit that no flush can write (its method was changed in the file by hand) stays
%% live after the file has moved, and the flush names it.
unwritten_edit_stays_live(Ctx) ->
    {"unwritten edit", fun() ->
        #{project := Project} = Ctx,
        {New, NewPath} = with_class_rename(Ctx, rename_first, instance, {save, bbb}),
        "New" ++ Old = New,
        OldPath = filename:join(Project, Old ++ ".bt"),
        {ok, Text} = file:read_file(OldPath),
        Shape = <<"  aa => 1\n">>,
        %% `aa` twice: the compiler cannot tell which of them the next save means.
        ok = file:write_file(OldPath, binary:replace(Text, Shape, <<Shape/binary, Shape/binary>>)),
        step(New, instance, {save, aa}, 7),
        ok = file:write_file(OldPath, Text),
        Live = methods(New, instance),
        #{flushed := 2, conflicts := [], skipped := [#{reason := <<"not flushable", _/binary>>}]} =
            accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
        ?assertEqual(Live, methods(New, instance)),
        ?assertMatch([_], beamtalk_workspace_changelog:active_entries()),
        {ok, Written} = file:read_file(NewPath),
        ?assertMatch({_, _}, binary:match(Written, <<"bbb => 5">>)),
        %% The next save applies to the moved file.
        step(New, instance, {save, aa}, 8),
        #{flushed := 1, skipped := [], conflicts := []} =
            accounted(fun beamtalk_workspace_flush:flush/0),
        ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
        {ok, Now} = file:read_file(NewPath),
        load(NewPath, Now),
        ?assertMatch([{aa, 8}, {bbb, 5}, {sum, 9}], methods(New, instance))
    end}.

%% A flush sent while a save is running waits for it, and writes it too.
flush_waits_for_a_save(Ctx) ->
    {setup, fun() -> beamtalk_test_boot:ensure_server(beamtalk_workspace_edit_executor) end,
        fun
            ({started, Pid}) -> beamtalk_test_proc:shutdown(Pid);
            ({running, _}) -> ok
        end, {"flush waits for a save", fun() -> flush_after_a_running_save(Ctx) end}}.

flush_after_a_running_save(Ctx) ->
    {New, NewPath} = with_class_rename(Ctx, rename_first, instance, {save, aa}),
    Test = self(),
    Save = fun() ->
        Test ! {saving, self()},
        receive
            go -> ok
        end,
        {ok, _} = beamtalk_repl_eval:compile_method(
            list_to_binary(New), <<"aa">>, <<"aa => 6">>, durable, <<"t">>, human, instance
        )
    end,
    {_, Saver} = spawn_monitor(fun() ->
        {ok, _} = beamtalk_workspace_edit_executor:run(#{keys => [New]}, Save)
    end),
    Job =
        receive
            {saving, Pid} -> Pid
        end,
    {Flusher, Flush} = spawn_monitor(fun() ->
        exit({flushed, beamtalk_workspace_flush:flush_including_destructive()})
    end),
    ok = beamtalk_test_wait:until(fun() ->
        beamtalk_workspace_edit_executor:queued() =:= [Flusher]
    end),
    Job ! go,
    receive
        {'DOWN', Saver, process, _, SaveExit} -> ?assertEqual(normal, SaveExit)
    end,
    receive
        {'DOWN', Flush, process, _, FlushExit} ->
            ?assertMatch({flushed, {ok, #{flushed := 2, conflicts := []}}}, FlushExit)
    end,
    ?assertEqual([{aa, 6}, {sum, 7}], methods(New, instance)),
    ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
    ?assertEqual(
        text(New, instance, [{"aa", "6"}, {"sum", caller(instance, "aa")}]), read(NewPath)
    ),
    %% The next save applies to the moved file.
    step(New, instance, {save, aa}, 7),
    #{flushed := 1, conflicts := []} = accounted(fun beamtalk_workspace_flush:flush/0),
    ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
    ?assertEqual(
        {ok, text(New, instance, [{"aa", "7"}, {"sum", caller(instance, "aa")}])},
        file:read_file(NewPath)
    ).

%% BT-6996, BT-7007: an edit sent when a flush has prepared everything and written nothing
%% yet waits for it, so it is recorded against the files as the flush leaves them.
edit_during_a_flush(Ctx) ->
    [
        {sequence_name([Flush, Side, Edit]), fun() ->
            ok = beamtalk_workspace_changelog:clear(),
            {Class, _} = prepare_flush(Flush, Ctx#{unique := beamtalk_test_unique:id()}, Side),
            {{ok, #{flushed := Flushed, conflicts := []}}, {edited, _}} = with_writer(fun() ->
                during_flush(fun() -> edit_in_the_gap(Edit, Ctx, Class, Side) end)
            end),
            ?assert(Flushed > 0),
            ?assertMatch([_], beamtalk_workspace_changelog:active_entries()),
            Now =
                case Edit of
                    rename_class -> "Next" ++ Class;
                    _ -> Class
                end,
            Live = methods(Now, Side),
            #{flushed := 1, files := [Path], conflicts := [], skipped := []} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
            ?assertEqual(Live, methods(Now, Side)),
            load(binary_to_list(Path), read(Path)),
            ?assertEqual(Live, methods(Now, Side))
        end}
     || Flush <- [save, new_method, new_class, class_rename],
        Side <- [instance, class],
        Edit <- [
            {save, aa},
            {save, bbb},
            {remove, aa},
            {remove, bbb},
            {rename, aa, ddd},
            {rename, bbb, ddd},
            move,
            definition,
            rename_class
        ],
        not (Flush =/= new_method andalso lists:member(Edit, [{remove, bbb}, {rename, bbb, ddd}])),
        %% These change the whole class. Leaving out the class side saves time; it is not that
        %% the two sides can't differ.
        Side =:= instance orelse not lists:member(Edit, [move, definition, rename_class])
    ].

%% Something for a flush to write: a changed method, a new method, a new class, or a
%% renamed class.
prepare_flush(class_rename, Ctx, Side) ->
    with_class_rename(Ctx, rename_first, Side, {save, ccc});
prepare_flush(new_class, #{project := Project, unique := U}, Side) ->
    Class = "Fresh" ++ U ++ atom_to_list(Side),
    Path = filename:join(Project, Class ++ ".bt"),
    _ = beamtalk_workspace_interface_primitives:newClass(
        start_text(Class, Side), list_to_binary(Path)
    ),
    step(Class, Side, {save, aa}, 5),
    {Class, Path};
prepare_flush(Flush, Ctx, Side) ->
    {Class, _} = Started = start(Ctx, Side),
    step(Class, Side, {save, aa}, 5),
    _ = Flush =:= new_method andalso step(Class, Side, {save, bbb}, 6),
    Started.

edit_in_the_gap(rename_class, _Ctx, Class, _Side) ->
    rename_class(Class, "Next" ++ Class);
edit_in_the_gap(move, #{project := Project}, Class, _Side) ->
    To = filename:join(Project, string:lowercase(Class) ++ "_moved.bt"),
    ok = beamtalk_repl_loader_rewrite:move_class(list_to_atom(Class), list_to_binary(To));
edit_in_the_gap(definition, _Ctx, Class, _Side) ->
    define(Class, "  field: gap = 1\n");
edit_in_the_gap(Step, _Ctx, Class, Side) ->
    step(Class, Side, Step, 7).

%% A class removed while the flush writes its first file or an edit of it: the next flush
%% deletes that file.
removal_during_a_flush(Ctx) ->
    [
        {atom_to_list(Flush), fun() ->
            ok = beamtalk_workspace_changelog:clear(),
            {Class, Path} = prepare_flush(
                Flush, Ctx#{unique := beamtalk_test_unique:id()}, instance
            ),
            {{ok, #{conflicts := []}}, {edited, _}} = with_writer(fun() ->
                during_flush(fun() -> eval([Class, " removeFromSystem"]) end)
            end),
            ?assert(filelib:is_file(Path)),
            ?assertMatch([_], beamtalk_workspace_changelog:active_entries()),
            #{removedClasses := 1, conflicts := [], skipped := []} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            ?assertNot(filelib:is_file(Path)),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries())
        end}
     || Flush <- [save, new_class]
    ].

%% An undo sent during a flush finds the change written, so it changes nothing: the file
%% and the class agree, and nothing is pending.
undo_during_a_flush(Ctx) ->
    [
        {sequence_name([Flush, Side]), fun() ->
            ok = beamtalk_workspace_changelog:clear(),
            {Class, Path} = prepare_flush(
                Flush, Ctx#{unique := beamtalk_test_unique:id()}, Side
            ),
            Live = methods(Class, Side),
            {{ok, #{conflicts := []}}, {edited, {error, _}}} = with_writer(fun() ->
                during_flush(fun() -> revert(Class, Selector, Side) end)
            end),
            ?assertEqual(Live, methods(Class, Side)),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
            load(Path, read(Path)),
            ?assertEqual(Live, methods(Class, Side))
        end}
     || {Flush, Selector} <- [{save, aa}, {new_method, bbb}], Side <- [instance, class]
    ].

%% The file, changed from outside after the flush, is still a conflict for that edit.
outside_edit_after_an_edit_during_a_flush(Ctx) ->
    {"outside edit", fun() ->
        {Class, Path} = prepare_flush(save, Ctx, instance),
        {{ok, #{flushed := 1}}, _} = with_writer(fun() ->
            during_flush(fun() -> step(Class, instance, {save, aa}, 7) end)
        end),
        Outside = text(Class, instance, [{"aa", "77"}, {"sum", caller(instance, "aa")}]),
        ok = file:write_file(Path, Outside),
        #{flushed := 0, conflicts := [#{reason := <<"external_edit">>}]} =
            accounted(fun beamtalk_workspace_flush:flush/0),
        ?assertEqual({ok, Outside}, file:read_file(Path))
    end}.

%% A flush inside an edit, as autoflush is, is part of it, also when it compiles a moved
%% class again.
flush_inside_an_edit(Ctx) ->
    {"flush inside an edit", fun() ->
        {_New, NewPath} = prepare_flush(class_rename, Ctx, instance),
        {ok, {ok, #{flushed := 2, conflicts := []}}} = with_writer(fun() ->
            beamtalk_workspace_edit_executor:run(
                #{keys => []}, fun beamtalk_workspace_flush:flush_including_destructive/0
            )
        end),
        ?assert(filelib:is_file(NewPath)),
        ?assertEqual([], beamtalk_workspace_changelog:active_entries())
    end}.

%% A flush that fails, or is interrupted, before it writes leaves the files and the pending
%% edits as they were, and the next edit runs.
flush_that_stops_before_it_writes(Ctx) ->
    [
        {atom_to_list(Stop), fun() ->
            {Class, Path} = prepare_flush(save, Ctx, instance),
            Before = read(Path),
            Pending = beamtalk_workspace_changelog:active_entries(),
            with_writer(fun() ->
                Caller = self(),
                ?assertError(_, at_staging(fun() -> stop_flush(Stop, Caller) end)),
                ?assertEqual(Before, read(Path)),
                ?assertEqual(Pending, beamtalk_workspace_changelog:active_entries()),
                step(Class, instance, {save, bbb}, 7),
                {ok, #{flushed := 2, conflicts := []}} = beamtalk_workspace_flush:flush()
            end),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries())
        end}
     || Stop <- [crash, interrupt]
    ].

stop_flush(crash, _Caller) ->
    error(stopped_by_the_test);
stop_flush(interrupt, Caller) ->
    ?assertEqual(cancelled, beamtalk_workspace_install_job:interrupt(Caller)).

%% A flush that has started writes everything also when its caller is gone.
flush_whose_caller_dies(Ctx) ->
    {"caller dies", fun() ->
        {Class, Path} = prepare_flush(save, Ctx, instance),
        with_writer(fun() ->
            {Caller, Mon} = spawn_monitor(fun() ->
                Self = self(),
                at_staging(fun() ->
                    Watch = monitor(process, Self),
                    exit(Self, kill),
                    receive
                        {'DOWN', Watch, process, Self, _} -> ok
                    end
                end)
            end),
            receive
                {'DOWN', Mon, process, Caller, Reason} -> ?assertEqual(killed, Reason)
            end,
            %% This edit runs after the flush.
            step(Class, instance, {save, bbb}, 7)
        end),
        meck:unload(beamtalk_workspace_staging),
        ?assertEqual(
            text(Class, instance, [{"aa", "5"}, {"sum", caller(instance, "aa")}]), read(Path)
        ),
        ?assertMatch([_], beamtalk_workspace_changelog:active_entries())
    end}.

%% `Fun()` with the single writer running, as in a workspace.
with_writer(Fun) ->
    Servers = [beamtalk_workspace_install_job_sup, beamtalk_workspace_edit_executor],
    [ok = beamtalk_test_proc:stop_registered(S) || S <- lists:reverse(Servers)],
    [{ok, _} = S:start_link() || S <- Servers],
    try
        Fun()
    after
        [ok = beamtalk_test_proc:stop_registered(S) || S <- lists:reverse(Servers)]
    end.

%% A full flush, and an edit that another process sends when everything is prepared: what
%% the flush answered and what the edit did. The flush goes on once the edit waits for it,
%% or, if nothing makes it wait, is done.
during_flush(Edit) ->
    Test = self(),
    Flushed = with_hook(begin_commit, fun() ->
        Editor = spawn(fun() ->
            Test !
                {edit_result,
                    try
                        {edited, Edit()}
                    catch
                        Class:Reason -> {Class, Reason}
                    end}
        end),
        beamtalk_test_wait:until(fun() ->
            lists:member(Editor, beamtalk_workspace_edit_executor:queued()) orelse
                not is_process_alive(Editor)
        end)
    end),
    receive
        {edit_result, Result} -> {Flushed, Result}
    end.

at_staging(Fun) ->
    with_hook(stage, Fun).

%% A full flush that runs `Fun` at its first call of `Function` in the staging module.
with_hook(Function, Fun) ->
    Once = atomics:new(1, []),
    First = fun() -> atomics:add_get(Once, 1, 1) =:= 1 andalso Fun() end,
    ok = meck:new(beamtalk_workspace_staging, [passthrough, no_link]),
    ok =
        case Function of
            begin_commit ->
                meck:expect(beamtalk_workspace_staging, begin_commit, fun(Staged) ->
                    _ = First(),
                    meck:passthrough([Staged])
                end);
            stage ->
                meck:expect(beamtalk_workspace_staging, stage, fun(Path, Data) ->
                    _ = First(),
                    meck:passthrough([Path, Data])
                end)
        end,
    try
        Result = beamtalk_workspace_flush:flush_including_destructive(),
        ?assert(atomics:get(Once, 1) > 0),
        Result
    after
        meck:unload(beamtalk_workspace_staging)
    end.

%% A flush of only the class rename names an edit that no flush can write, also one made
%% under the old name.
edit_from_before_the_rename_is_named(Ctx) ->
    {"unwritable edit from before the rename", fun() ->
        {Old, Path} = start(Ctx, instance),
        New = "New" ++ Old,
        with_fault(gone, Path, fun() -> step(Old, instance, {save, aa}, 5) end),
        rename_class(Old, New),
        {ok, #{flushed := 1, skipped := Skipped}} =
            beamtalk_workspace_flush:flush('rename-class', true),
        ?assertMatch([#{reason := <<"not flushable (disk_read_failed)">>}], Skipped),
        ?assertEqual([{aa, 5}, {sum, 6}], methods(New, instance))
    end}.

%% As `older_edit_is_not_written_for_one_that_cannot_be/1`, after a class rename, which
%% also moves the file.
older_edit_is_not_written_after_a_class_rename(Ctx) ->
    [
        {sequence_name([Side, Fault, Step]), fun() ->
            {_, Selector} = Step,
            {New, NewPath} = with_class_rename(Ctx, rename_first, Side, {save, Selector}),
            with_fault(Fault, old_path(Ctx, New), fun() -> step(New, Side, Step, 6) end),
            Live = methods(New, Side),
            ?assertMatch({error, #beamtalk_error{}}, revert(New, Selector, Side)),
            #{conflicts := [], skipped := [_]} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            ?assertEqual({ok, start_text(New, Side)}, file:read_file(NewPath)),
            ?assertEqual(Live, methods(New, Side)),
            step(New, Side, {save, Selector}, 7),
            Settled = methods(New, Side),
            #{conflicts := [], skipped := []} = accounted(fun beamtalk_workspace_flush:flush/0),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
            {ok, Text} = file:read_file(NewPath),
            load(NewPath, Text),
            ?assertEqual(Settled, methods(New, Side)),
            ?assertEqual(7, proplists:get_value(Selector, Settled))
        end}
     || Side <- [instance, class],
        Step <- [{save, aa}, {save, bbb}, {remove, aa}],
        Fault <- [gone, {edited, "Old"}, no_layout, no_span],
        Step =/= {remove, aa} orelse lists:member(Fault, [gone, {edited, "Old"}])
    ].

older_header_is_not_written_after_a_class_rename(Ctx) ->
    [
        {sequence_name([Fault]), fun() ->
            {New, NewPath} = with_class_rename(Ctx, rename_first, instance, {save, aa}),
            OldPath = old_path(Ctx, New),
            redefine(New, "  field: size = 7"),
            with_fault(Fault, OldPath, fun() -> redefine(New, "  field: size = 8") end),
            #{conflicts := [], skipped := [_]} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            ?assertEqual(
                {ok, text(New, instance, [{"aa", "5"}, {"sum", caller(instance, "aa")}])},
                file:read_file(NewPath)
            ),
            ?assertEqual(8, eval([New, " new size"]))
        end}
     || Fault <- [gone, {edited, "Old"}]
    ].

old_path(#{project := Project}, "New" ++ Old) ->
    filename:join(Project, Old ++ ".bt").

%% A subclass in a file of its own and a method there that names the renamed class. Only
%% edits of what the rename rewrote wait for it.
edits_in_other_files(#{project := Project}) ->
    [
        {lists:flatten(io_lib:format("~p", [Selector])), fun() ->
            Class = "Super" ++ beamtalk_test_unique:id(),
            load(filename:join(Project, Class ++ ".bt"), start_text(Class, instance)),
            Sub = "Sub" ++ Class,
            New = "New" ++ Class,
            SubPath = filename:join(Project, Sub ++ ".bt"),
            SubText = fun(Super, Methods) ->
                binary:replace(
                    text(Sub, instance, Methods), <<"Value">>, list_to_binary(Super)
                )
            end,
            load(SubPath, SubText(Class, [{"own", "1"}, {"names", Class}])),
            rename_class(Class, New),
            save(Sub, instance, Selector, Body(New)),
            #{flushed := Flushed} = accounted(fun beamtalk_workspace_flush:flush/0),
            ?assertEqual(Now, Flushed),
            #{conflicts := [], skipped := []} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            Methods = lists:ukeymerge(
                1, [{Selector, Body(New)}], [{"names", New}, {"own", "1"}]
            ),
            ?assertEqual(
                {ok, SubText(New, [lists:keyfind(S, 1, Methods) || S <- ["own", "names"]])},
                file:read_file(SubPath)
            ),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries())
        end}
     || {Selector, Body, Now} <- [
            {"own", fun(_) -> "100000" end, 1},
            {"names", fun(New) -> New ++ " new" end, 0}
        ]
    ].

%% The class rename is not undone under a later edit; undone in turn, nothing is left.
undo_of_a_class_rename(Ctx) ->
    [
        {lists:flatten(io_lib:format("~0p", [Edit])), fun() ->
            {New, _} = with_class_rename(Ctx, rename_first, instance, Edit),
            Live = methods(New, instance),
            Pending = pending_seqs(),
            ?assertMatch({error, #beamtalk_error{}}, revert(New, 'rename-class', undefined)),
            ?assertEqual(Live, methods(New, instance)),
            ?assertEqual(Pending, pending_seqs()),
            undo(New, bbb, instance),
            undo(New, 'rename-class', undefined),
            "New" ++ Old = New,
            ?assertEqual([{aa, 1}, {sum, 2}], methods(Old, instance)),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries())
        end}
     || Edit <- [{save, bbb}, {rename, aa, bbb}]
    ].

%% Removing a class whose rename is still pending is a conflict; its way out works.
removal_after_a_class_rename(Ctx) ->
    {"removal after a class rename", fun() ->
        {New, NewPath} = with_class_rename(Ctx, rename_first, instance, {save, aa}),
        eval([New, " removeFromSystem"]),
        #{conflicts := [#{detail := Detail} | _], files := []} =
            accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
        ?assertMatch({_, _}, binary:match(Detail, <<"Undo the removal of the class">>)),
        {ok, _} = revert(New, 'remove-class', undefined),
        ?assertEqual([{aa, 5}, {sum, 6}], methods(New, instance)),
        #{conflicts := []} =
            accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
        ?assertEqual(
            {ok, text(New, instance, [{"aa", "5"}, {"sum", "self aa + 1"}])},
            file:read_file(NewPath)
        ),
        eval([New, " removeFromSystem"]),
        #{flushed := 1, conflicts := []} =
            accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
        ?assertNot(filelib:is_file(NewPath)),
        ?assertEqual([], beamtalk_workspace_changelog:active_entries())
    end}.

%% A pending edit belongs to its class, not to the name (BT-7156): the same method of a class
%% that took the old name is another one, and so is the creation of that class.
edits_when_a_new_class_took_the_old_name(#{project := Project, unique := U}) ->
    [
        {sequence_name([First, Side]), fun() ->
            Tag = lists:concat([First, Side, U]),
            Old = "TakenOld" ++ Tag,
            New = "TakenNew" ++ Tag,
            create(First, Project, Old, Side),
            save(Old, Side, "aa", "5"),
            rename_class(Old, New),
            create(new, filename:join(Project, "two"), Old, Side),
            save(Old, Side, "aa", "7"),
            Live = {methods(New, Side), methods(Old, Side)},
            #{conflicts := []} = accounted(fun beamtalk_workspace_flush:flush/0),
            #{conflicts := []} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            Files = [
                {New, filename:join(Project, file_name(New)), "5"},
                {Old, filename:join([Project, "two", file_name(Old)]), "7"}
            ],
            [
                begin
                    Text = text(Class, Side, [{"aa", Value}, {"sum", "self aa + 1"}]),
                    ?assertEqual({ok, Text}, file:read_file(Path)),
                    load(Path, Text)
                end
             || {Class, Path, Value} <- Files
            ],
            ?assertEqual(Live, {methods(New, Side), methods(Old, Side)}),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries())
        end}
     || First <- [saved, new], Side <- [instance, class]
    ].

%% An edit that no flush can write stays pending after the rename is written. An edit, a flush
%% and a load of the class that has the old name now leave it alone.
unwritten_edit_when_a_new_class_took_the_old_name(#{project := Project, unique := U}) ->
    [
        {sequence_name([Side, Lost]), fun() ->
            beamtalk_workspace_changelog:clear(),
            Tag = lists:concat([Side, Lost, U]),
            Old = "UnwrittenOld" ++ Tag,
            New = "UnwrittenNew" ++ Tag,
            Dir = filename:join(Project, "two"),
            create(saved, Project, Old, Side),
            with_fault(gone, filename:join(Project, file_name(Old)), fun() ->
                save(Old, Side, "aa", "5")
            end),
            [Edit] = pending_seqs(),
            case Lost of
                rename ->
                    rename_class(Old, New);
                rename_and_removal ->
                    rename_class(Old, New),
                    create(new, Dir, Old, Side),
                    eval([Old, " removeFromSystem"])
            end,
            {ok, #{conflicts := []}} = beamtalk_workspace_flush:flush('rename-class', true),
            ?assertEqual([Edit], pending_seqs()),
            create(new, Dir, Old, Side),
            save(Old, Side, "aa", "7"),
            {ok, #{conflicts := [], skipped := Skipped}} = beamtalk_workspace_flush:flush(),
            ?assertMatch([#{seq := Edit, reason := <<"not flushable", _/binary>>}], Skipped),
            Path = filename:join(Dir, file_name(Old)),
            Text = text(Old, Side, [{"aa", "7"}, {"sum", "self aa + 1"}]),
            ?assertEqual({ok, Text}, file:read_file(Path)),
            load(Path, Text),
            ?assertEqual([Edit], pending_seqs()),
            ?assertEqual([{aa, 5}, {sum, 6}], methods(New, Side))
        end}
     || Side <- [instance, class], Lost <- [rename, rename_and_removal]
    ].

%% A class that gets its name back is the class that the edit was made in.
edit_before_a_rename_and_back(#{project := Project, unique := U}) ->
    [
        {sequence_name([Between]), fun() ->
            beamtalk_workspace_changelog:clear(),
            Tag = lists:concat([Between, U]),
            Class = "BackOld" ++ Tag,
            Other = "BackNew" ++ Tag,
            create(saved, Project, Class, instance),
            save(Class, instance, "aa", "5"),
            [Edit] = beamtalk_workspace_changelog:active_entries(),
            rename_class(Class, Other),
            Between =:= name_taken andalso
                begin
                    create(new, filename:join(Project, "two"), Class, instance),
                    save(Class, instance, "aa", "7"),
                    take_back(remove, Class)
                end,
            ?assertNot(beamtalk_workspace_changelog:is_of_class(Edit, list_to_binary(Class))),
            rename_class(Other, Class),
            ?assert(beamtalk_workspace_changelog:is_of_class(Edit, list_to_binary(Class))),
            %% Its removal under that name ends it, for an edit from any time before.
            save(Class, instance, "aa", "9"),
            Later = lists:last(beamtalk_workspace_changelog:active_entries()),
            take_back(remove, Class),
            ?assert(beamtalk_workspace_changelog:is_of_class(Edit, list_to_binary(Class))),
            [{EditOf, _}, {LaterOf, _}] = beamtalk_workspace_changelog:with_shadow_keys([
                Edit, Later
            ]),
            ?assertEqual(element(1, LaterOf), element(1, EditOf))
        end}
     || Between <- [nothing, name_taken]
    ].

%% A class is removed, and so is the next one of its name, which has another file. Both go.
two_removals_under_one_name(#{project := Project, unique := U}) ->
    {"two removals under one name", fun() ->
        beamtalk_workspace_changelog:clear(),
        Name = "Twice" ++ U,
        Dir = fun(D) -> filename:join([Project, D, file_name(Name)]) end,
        create(saved, filename:join(Project, "one"), Name, instance),
        eval([Name, " removeFromSystem"]),
        create(new, filename:join(Project, "two"), Name, instance),
        save(Name, instance, "aa", "5"),
        #{conflicts := []} = accounted(fun beamtalk_workspace_flush:flush/0),
        eval([Name, " removeFromSystem"]),
        #{conflicts := []} =
            accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
        ?assertEqual([false, false], [filelib:is_file(Dir(D)) || D <- ["one", "two"]]),
        ?assertEqual([], beamtalk_workspace_changelog:active_entries())
    end}.

%% A flush of one class takes the edits from before its rename, and none of another class
%% that had the name or has it now. A name without a class stands for the edits under it.
flush_of_one_class_after_a_rename(#{project := Project, unique := U}) ->
    [
        {sequence_name([Taken, Asked]), fun() ->
            beamtalk_workspace_changelog:clear(),
            Tag = lists:concat([Taken, Asked, U]),
            Old = "OneOld" ++ Tag,
            New = "OneNew" ++ Tag,
            create(saved, Project, Old, instance),
            save(Old, instance, "aa", "5"),
            rename_class(Old, New),
            Taken =:= taken andalso
                create(new, filename:join(Project, "two"), Old, instance),
            Name =
                case Asked of
                    new_name -> New;
                    old_name -> Old
                end,
            {ok, #{conflicts := [], files := [File]}} =
                beamtalk_workspace_flush:flush(list_to_binary(Name)),
            ?assertEqual(Expected, filename:basename(filename:dirname(binary_to_list(File))))
        end}
     || {Taken, Asked, Expected} <- [
            {free, new_name, filename:basename(Project)},
            {free, old_name, filename:basename(Project)},
            {taken, new_name, filename:basename(Project)},
            {taken, old_name, "two"}
        ]
    ].

%% The new class goes with its edits, and the renamed one keeps its own.
removal_of_a_class_that_took_the_old_name(#{project := Project, unique := U}) ->
    [
        {sequence_name([First, Way]), fun() ->
            Tag = lists:concat([First, Way, U]),
            Old = "GoneOld" ++ Tag,
            New = "GoneNew" ++ Tag,
            create(First, Project, Old, instance),
            save(Old, instance, "aa", "5"),
            rename_class(Old, New),
            Before = pending_seqs(),
            create(new, filename:join(Project, "two"), Old, instance),
            save(Old, instance, "aa", "7"),
            take_back(Way, Old),
            ?assertEqual(Before, pending_seqs()),
            #{conflicts := []} = accounted(fun beamtalk_workspace_flush:flush/0),
            #{conflicts := []} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            ?assertEqual(
                {ok, text(New, instance, [{"aa", "5"}, {"sum", "self aa + 1"}])},
                file:read_file(filename:join(Project, file_name(New)))
            ),
            ?assertNot(filelib:is_file(filename:join([Project, "two", file_name(Old)])))
        end}
     || First <- [saved, new], Way <- [remove, revert]
    ].

%% Nothing of a class that no file ever had stays pending, but for what its rename changed
%% in other files.
removal_of_a_new_class_after_its_rename(#{project := Project, unique := U}) ->
    [
        {atom_to_list(Users), fun() ->
            Tag = lists:concat([Users, U]),
            Old = "NeverOld" ++ Tag,
            New = "NeverNew" ++ Tag,
            User = "NeverUser" ++ Tag,
            UserPath = filename:join(Project, file_name(User)),
            create(new, Project, Old, instance),
            UserText = fun(Name) -> text(User, instance, [{"make", Name ++ " new"}]) end,
            Users =:= used andalso load(UserPath, UserText(Old)),
            save(Old, instance, "aa", "5"),
            rename_class(Old, New),
            save(New, instance, "bb", "6"),
            take_back(remove, New),
            Users =:= unused andalso
                ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
            #{conflicts := []} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            Users =:= used andalso
                ?assertEqual({ok, UserText(New)}, file:read_file(UserPath)),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
            [
                ?assertNot(filelib:is_file(filename:join(Project, file_name(Class))))
             || Class <- [Old, New]
            ]
        end}
     || Users <- [unused, used]
    ].

%% The rename has nothing to write in the file that the new class never got.
new_class_taken_back_after_a_rename_in_it(#{project := Project, unique := U}) ->
    [
        {atom_to_list(Way), fun() ->
            Tag = lists:concat([Way, U]),
            Old = "SuperOld" ++ Tag,
            New = "SuperNew" ++ Tag,
            Sub = "SuperSub" ++ Tag,
            create(saved, Project, Old, instance),
            {ok, _} = beamtalk_repl_loader_newclass:new_class(
                list_to_binary([Old, " subclass: ", Sub, "\n"]),
                list_to_binary(filename:join(Project, file_name(Sub)))
            ),
            rename_class(Old, New),
            take_back(Way, Sub),
            #{conflicts := [], flushed := 1} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            ?assertEqual(
                {ok, start_text(New, instance)},
                file:read_file(filename:join(Project, file_name(New)))
            ),
            ?assertNot(filelib:is_file(filename:join(Project, file_name(Sub))))
        end}
     || Way <- [remove, revert]
    ].

%% An edit can give the next method of its line a line of its own.
edits_on_a_shared_line_after_a_class_rename(#{project := Project, unique := U}) ->
    [
        {integer_to_list(N), fun() ->
            Old = lists:concat(["LineOld", N, "x", U]),
            New = lists:concat(["LineNew", N, "x", U]),
            Text = fun(Class, Members) ->
                iolist_to_binary(["Value subclass: ", Class, Members])
            end,
            load(
                filename:join(Project, file_name(Old)),
                Text(Old, "\n  one => 1. two => 2. three => 3\n")
            ),
            rename_class(Old, New),
            [
                case Edit of
                    {remove, _} -> step(New, instance, Edit, 0);
                    {save, Selector} -> step(New, instance, Edit, value(Selector))
                end
             || Edit <- Edits
            ],
            Live = methods(New, instance),
            #{conflicts := []} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            Path = filename:join(Project, file_name(New)),
            {ok, Written} = file:read_file(Path),
            ?assertEqual(Expected, code_lines(Written)),
            load(Path, Written),
            ?assertEqual(Live, methods(New, instance))
        end}
     || {N, {Edits, Expected}} <- lists:enumerate([
            {[{save, two}, {remove, three}], ["one => 1.", "two => 20"]},
            {[{save, two}, {save, three}], ["one => 1.", "two => 20", "three => 30"]},
            {[{save, two}, {save, three}, {save, one}], ["one => 10", "two => 20", "three => 30"]},
            {[{save, three}, {save, two}, {remove, one}], ["two => 20", "three => 30"]},
            {[{save, one}, {remove, two}, {save, three}], ["one => 10", "three => 30"]}
        ])
    ].

value(one) -> 10;
value(two) -> 20;
value(three) -> 30.

%% The lines after the header, without blank ones and the space around them.
code_lines(Text) ->
    [_Header | Lines] = string:split(binary_to_list(Text), "\n", all),
    [string:trim(Line) || Line <- Lines, string:trim(Line) =/= ""].

file_name(Class) ->
    Class ++ ".bt".

%% A class with `aa` and `sum` in a file, or created without one yet.
create(Way, Dir, Class, Side) ->
    Path = filename:join(Dir, file_name(Class)),
    ok = filelib:ensure_dir(Path),
    case Way of
        saved ->
            load(Path, start_text(Class, Side));
        new ->
            {ok, _} = beamtalk_repl_loader_newclass:new_class(
                start_text(Class, Side), list_to_binary(Path)
            ),
            ok
    end.

take_back(remove, Class) ->
    eval([Class, " removeFromSystem"]);
take_back(revert, Class) ->
    {ok, _} = revert(Class, 'new-class', undefined).

%% A new definition of the renamed class keeps the methods of its file.
new_header_after_a_class_rename(Ctx) ->
    {"new header", fun() ->
        {New, NewPath} = with_class_rename(Ctx, rename_first, instance, {save, aa}),
        redefine(New, "  field: size = 7"),
        #{flushed := 0} = accounted(fun beamtalk_workspace_flush:flush/0),
        #{flushed := 3, conflicts := [], skipped := []} =
            accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
        {ok, Written} = file:read_file(NewPath),
        Methods = binary:replace(
            text(New, instance, [{"aa", "5"}, {"sum", "self aa + 1"}]),
            iolist_to_binary(["Value subclass: ", New, "\n"]),
            <<>>
        ),
        ?assertEqual(
            iolist_to_binary(["Value subclass: ", New, "\n  field: size = 7\n", Methods]), Written
        ),
        ?assertEqual(7, eval([New, " new size"]))
    end}.

%% A definition without methods, as the IDE sends it.
redefine(Class, Fields) ->
    Expected = iolist_to_binary([Class, " redefined, 2 methods kept"]),
    ?assertEqual(Expected, binary:part(define(Class, Fields), 0, byte_size(Expected))).

define(Class, Fields) ->
    eval(["Value subclass: ", Class, "\n", Fields]).

%% Undoing a definition made after a class rename keeps the one made before it pending:
%% the text it goes back to has that one.
undo_of_a_header_after_a_class_rename(Ctx) ->
    {"undo of a header", fun() ->
        {Old, _} = start(Ctx, instance),
        New = "New" ++ Old,
        redefine(Old, "  field: size = 6"),
        rename_class(Old, New),
        Before = pending_seqs(),
        redefine(New, "  field: size = 7"),
        redefine(New, "  field: size = 8"),
        undo(New, 'class-def', undefined),
        ?assertEqual(6, eval([New, " new size"])),
        ?assertEqual(Before, pending_seqs()),
        #{flushed := 1} = accounted(fun beamtalk_workspace_flush:flush/0),
        #{flushed := 1, conflicts := [], skipped := []} =
            accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
        ?assertEqual(6, eval([New, " new size"]))
    end}.

%% A text with methods replaces the renamed class, which has no file from then on. No
%% flush writes that text, and none may put the class of the file in its place.
new_class_text_after_a_class_rename(Ctx) ->
    {"whole new text", fun() ->
        {New, _} = with_class_rename(Ctx, rename_first, instance, {save, aa}),
        New = binary_to_list(define(New, "  other => 9")),
        _ = accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
        ?assertEqual([{other, 9}], methods(New, instance)),
        ?assertMatch([_ | _], beamtalk_workspace_changelog:active_entries())
    end}.

%% A class rename also rewrites the first line of a subclass. Here the subclass gets a new
%% definition on each side of the rename.
new_header_of_a_subclass(#{project := Project, unique := U}) ->
    {"header of a subclass", fun() ->
        Super = "Super" ++ U,
        Sub = "Sub" ++ U,
        load(
            filename:join(Project, Super ++ ".bt"),
            ["Value subclass: ", Super, "\n\n  one => 1\n"]
        ),
        Path = filename:join(Project, Sub ++ ".bt"),
        Definition = fun(Name, Y) -> [Name, " subclass: ", Sub, "\n  field: y = ", Y] end,
        Text = fun(Name, Y) ->
            iolist_to_binary([Definition(Name, Y), "\n\n  answer => self one\n"])
        end,
        load(Path, Text(Super, "2")),
        eval(Definition(Super, "3")),
        rename_class(Super, "New" ++ Super),
        Before = pending_seqs(),
        eval(Definition("New" ++ Super, "4")),
        %% Undoing the later definition keeps the earlier one pending.
        undo(Sub, 'class-def', undefined),
        ?assertEqual(Before, pending_seqs()),
        ?assertEqual(3, eval([Sub, " new y"])),
        eval(Definition("New" ++ Super, "5")),
        #{flushed := 1, conflicts := []} = accounted(fun beamtalk_workspace_flush:flush/0),
        ?assertEqual({ok, Text(Super, "3")}, file:read_file(Path)),
        #{flushed := 2, conflicts := [], skipped := []} =
            accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
        ?assertEqual({ok, Text("New" ++ Super, "5")}, file:read_file(Path)),
        ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
        ?assertEqual(5, eval([Sub, " new y"])),
        ?assertEqual(1, eval([Sub, " new answer"]))
    end}.

%% A class is also used in declarations: as the superclass, in the type of a field and in
%% its default value (BT-6990). In another class, a subclass and the renamed class itself.
class_rename_in_declarations(Ctx) ->
    {"uses in declarations", fun() ->
        #{maker := Maker, new := New} = Names = load_makers(Ctx),
        rename_class(Maker, New),
        makers_answer(Names, New),
        #{flushed := 0} = accounted(fun beamtalk_workspace_flush:flush/0),
        #{flushed := 1, conflicts := [], skipped := []} =
            accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
        ?assertEqual(maker_texts(Names, New), read_makers(Names, New)),
        [load(Path, Text) || {Path, Text} <- maker_texts(Names, New)],
        makers_answer(Names, New)
    end}.

undo_of_a_class_rename_in_declarations(Ctx) ->
    {"undo, uses in declarations", fun() ->
        #{maker := Maker, new := New} = Names = load_makers(Ctx),
        rename_class(Maker, New),
        undo(New, 'rename-class', undefined),
        makers_answer(Names, Maker),
        ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
        ?assertEqual(maker_texts(Names, Maker), read_makers(Names, Maker))
    end}.

%% A definition typed after the rename replaces what the rename rewrote, so it is written
%% with the rename or after it.
definition_after_a_class_rename(Ctx) ->
    {"definition after uses in declarations", fun() ->
        #{maker := Maker, new := New, user := User} = Names = load_makers(Ctx),
        rename_class(Maker, New),
        eval(["Value subclass: ", User, "\n  field: made :: Object = ", New, " one + 1"]),
        ?assertEqual(2, eval([User, " new made"])),
        #{flushed := 0} = accounted(fun beamtalk_workspace_flush:flush/0),
        #{flushed := 2, conflicts := []} =
            accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
        ?assertEqual(2, eval([User, " new made"])),
        [_, {UserPath, _}, Sub] = read_makers(Names, New),
        ?assertEqual(
            {ok,
                iolist_to_binary([
                    "Value subclass: ",
                    User,
                    "\n  field: made :: Object = ",
                    New,
                    " one + 1\n\n  text => \"",
                    Maker,
                    "\"\n"
                ])},
            file:read_file(UserPath)
        ),
        ?assertEqual(lists:last(maker_texts(Names, New)), Sub)
    end}.

%% A file keeps the old name of a renamed class until a flush. A class loaded from it is a
%% subclass of the renamed class, and stays one when a new class takes the old name and a
%% method is edited (BT-7146).
class_that_says_the_old_name(#{project := Project, unique := U}) ->
    [
        {lists:flatten(io_lib:format("~p, rename ~p, edit ~p", [Loaded, Rename, Edit])), fun() ->
            Tag = lists:concat([Loaded, Rename, element(1, Edit), U]),
            Old = "OldSuper" ++ Tag,
            New = "NewSuper" ++ Tag,
            Sub = "OldSub" ++ Tag,
            File = fun(Class) -> filename:join(Project, Class ++ ".bt") end,
            Super = fun(Name, One) ->
                iolist_to_binary(["Value subclass: ", Name, "\n\n  one => ", One, "\n"])
            end,
            Text = fun(Name, Methods) ->
                iolist_to_binary([
                    ["/// Below ", Old, ".\n", Name, " subclass: ", Sub, "\n"],
                    [["  field: made :: ", Name, " = ", Name, " new\n"], Methods]
                ])
            end,
            Methods = "\n  aa => 1\n\n  bb => self one\n",
            load(File(Old), Super(Old, "1")),
            Loaded =:= again andalso load(File(Sub), Text(Old, Methods)),
            rename_class(Old, New),
            Rename =:= written andalso
                begin
                    #{conflicts := []} = accounted(
                        fun beamtalk_workspace_flush:flush_including_destructive/0
                    )
                end,
            load(File(Sub), Text(Old, Methods)),
            %% The same file again: one entry is enough.
            Pending = pending_seqs(),
            load(File(Sub), Text(Old, Methods)),
            ?assertEqual(Pending, pending_seqs()),
            load(File(Old), Super(Old, "2")),
            step(Sub, instance, Edit, 5),
            ?assertEqual(true, eval([Sub, " superclass == ", New])),
            ?assertEqual(1, eval([Sub, " new bb"])),
            in_steps(),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
            Left =
                case Edit of
                    {remove, aa} -> "\n\n  bb => self one\n";
                    {save, aa} -> "\n  aa => 5\n\n  bb => self one\n"
                end,
            ?assertEqual({ok, Text(New, Left)}, file:read_file(File(Sub))),
            load(File(Sub), Text(New, Left)),
            ?assertEqual(1, eval([Sub, " new bb"]))
        end}
     || Loaded <- [first, again], Rename <- [pending, written], Edit <- [{remove, aa}, {save, aa}]
    ].

%% A new class takes the old name of a renamed class, below a class whose file still says that
%% name. It is the kind of class that the renamed one is (BT-7156).
new_class_of_the_old_name_below_the_renamed_one(#{project := Project, unique := U}) ->
    [
        {lists:concat([Loaded, " ", Kind, " ", Slot]), fun() ->
            Tag = lists:concat([Loaded, Kind, Slot, U]),
            Old = "KindOld" ++ Tag,
            New = "KindNew" ++ Tag,
            Sub = "KindSub" ++ Tag,
            File = fun(Class) -> filename:join(Project, Class ++ ".bt") end,
            Text = [Old, " subclass: ", Sub, "\n\n  bb => self one\n"],
            load(File(Old), [Kind, " subclass: ", Old, "\n\n  one => 1\n"]),
            Loaded =:= again andalso load(File(Sub), Text),
            rename_class(Old, New),
            load(File(Sub), Text),
            Header =
                case Slot of
                    slot when Kind =:= "Actor" -> "  state: n = 2\n";
                    slot -> "  field: n = 2\n";
                    none -> ""
                end,
            Two =
                case Slot of
                    slot -> "self.n";
                    none -> "2"
                end,
            {ok, _} = beamtalk_repl_loader_newclass:new_class(
                iolist_to_binary([Sub, " subclass: ", Old, "\n", Header, "\n  two => ", Two, "\n"]),
                list_to_binary(filename:join([Project, "two", Old ++ ".bt"]))
            ),
            Make =
                case Kind of
                    "Actor" -> " spawn";
                    "Value" -> " new"
                end,
            ?assertEqual(3, eval(["m := ", Old, Make, ". (m bb) + (m two)"])),
            ?assertEqual(
                true,
                eval([
                    "(", Old, " superclass == ", Sub, ") and: [", Sub, " superclass == ", New, "]"
                ])
            )
        end}
     || Loaded <- [first, again], Kind <- ["Value", "Actor"], Slot <- [slot, none]
    ].

%% BT-7189: another class had the old name for a while, or the renamed class was gone for a
%% while. A file that still says the old name means the renamed class again.
old_name_after_another_class_had_it(#{project := Project, unique := U}) ->
    [
        {lists:concat([Kind, " ", Between, " ", Way]), fun() ->
            Tag = lists:concat([Kind, Between, Way, U]),
            Old = "BackOld" ++ Tag,
            New = "BackNew" ++ Tag,
            Sub = "BackSub" ++ Tag,
            File = fun(Class) -> filename:join(Project, Class ++ ".bt") end,
            Text = [Old, " subclass: ", Sub, "\n\n  bb => self one\n"],
            load(File(Old), [Kind, " subclass: ", Old, "\n\n  one => 1\n"]),
            Way =:= load orelse load(File(Sub), Text),
            Way =:= load orelse remove(Sub),
            rename_class(Old, New),
            Between =:= renamed_twice andalso rename_class(New, New ++ "B"),
            Last =
                case Between of
                    renamed_twice -> New ++ "B";
                    _ -> New
                end,
            NewClass = fun(Name) ->
                {ok, _} = beamtalk_repl_loader_newclass:new_class(
                    iolist_to_binary(["Value subclass: ", Name, "\n\n  one => 2\n"]),
                    list_to_binary(filename:join([Project, "two", Name ++ ".bt"]))
                )
            end,
            case Between of
                gone ->
                    remove(New),
                    undo(New, 'remove-class', undefined);
                undone ->
                    NewClass(Old),
                    undo(Old, 'new-class', undefined);
                rename_undone ->
                    Other = "BackOther" ++ Tag,
                    load(File(Other), ["Value subclass: ", Other, "\n\n  one => 3\n"]),
                    rename_class(Other, Old),
                    undo(Old, 'rename-class', undefined);
                _ when Between =:= rename_back; Between =:= renamed_and_removed ->
                    Other = "BackOther" ++ Tag,
                    load(File(Other), ["Value subclass: ", Other, "\n\n  one => 3\n"]),
                    rename_class(Other, Old),
                    case Between of
                        rename_back -> rename_class(Old, Other);
                        renamed_and_removed -> remove(Old)
                    end;
                _ when Between =:= typed_removed; Between =:= typed_renamed ->
                    eval(["Value subclass: ", Old, "\n  one => 4"]),
                    case Between of
                        typed_removed -> remove(Old);
                        typed_renamed -> rename_class(Old, "BackThird" ++ Tag)
                    end;
                new_renamed ->
                    NewClass(Old),
                    rename_class(Old, "BackThird" ++ Tag);
                _ ->
                    NewClass(Old),
                    remove(Old)
            end,
            case Way of
                load -> load(File(Sub), Text);
                undo_removal -> undo(Sub, 'remove-class', undefined)
            end,
            Make =
                case Kind of
                    "Actor" -> " spawn";
                    "Value" -> " new"
                end,
            ?assertEqual(true, eval([Sub, " superclass == ", Last])),
            ?assertEqual(1, eval(["(", Sub, Make, ") bb"]))
        end}
     || Kind <- ["Value", "Actor"],
        Between <- [
            undone,
            rename_undone,
            rename_back,
            renamed_and_removed,
            new_renamed,
            typed_removed,
            typed_renamed,
            removed,
            renamed_twice,
            gone
        ],
        Way <- [load, undo_removal]
    ].

%% BT-7189: a class is removed, its superclass gets another name, and the removal is undone.
%% The rename did not change the class, so its file is written by an edit of its own. Undoing the
%% rename together with the removal leaves nothing to write.
removal_undone_after_a_rename_is_written(#{project := Project, unique := U}) ->
    [
        {lists:concat([Edit, " ", Rename, " ", Undo]), fun() ->
            ok = beamtalk_workspace_changelog:clear(),
            Tag = lists:concat([Edit, Rename, Undo, U]),
            [Old, New, Sub] = [Name ++ Tag || Name <- ["GoneOld", "GoneNew", "GoneSub"]],
            File = fun(Class) -> filename:join(Project, Class ++ ".bt") end,
            Text = fun(Super, Field) ->
                iolist_to_binary([Super, " subclass: ", Sub, "\n", Field, "\n  bb => self one\n"])
            end,
            load(File(Old), ["Value subclass: ", Old, "\n\n  one => 1\n"]),
            load(File(Sub), Text(Old, "")),
            Field =
                case Edit of
                    none ->
                        "";
                    definition ->
                        {ok, _} = beamtalk_repl_loader_redefine:redefine(
                            list_to_binary(Sub),
                            iolist_to_binary([Old, " subclass: ", Sub, "\n  field: n = 3"])
                        ),
                        "  field: n = 3\n"
                end,
            remove(Sub),
            rename_class(Old, New),
            Rename =:= written andalso
                beamtalk_workspace_flush:flush('rename-class', true),
            Seqs = fun(Kinds) ->
                [
                    beamtalk_workspace_changelog:entry_seq(E)
                 || E <- beamtalk_workspace_changelog:active_entries(),
                    lists:member(beamtalk_workspace_changelog:entry_kind(E), Kinds)
                ]
            end,
            RevertAll = fun(Kinds) ->
                ?assertMatch(
                    {ok, #{left := []}},
                    beamtalk_workspace_revert_set:revert_entries(Seqs(Kinds))
                )
            end,
            Super =
                case Undo of
                    one ->
                        undo(Sub, 'remove-class', undefined),
                        New;
                    all ->
                        RevertAll(['remove-class']),
                        New;
                    with_rename ->
                        RevertAll(['remove-class', 'rename-class']),
                        Old
                end,
            ?assertEqual(true, eval([Sub, " superclass == ", Super])),
            in_steps(),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
            ?assertEqual({ok, Text(Super, Field)}, file:read_file(File(Sub))),
            load(File(Sub), read(File(Sub))),
            ?assertEqual(1, eval([Sub, " new bb"]))
        end}
     || Edit <- [none, definition],
        {Rename, Undo} <- [
            {pending, one},
            {pending, all},
            {pending, with_rename},
            {written, one},
            {written, all}
        ]
    ].

%% BT-7192: the method was added after a rename that is not written yet, and someone added one
%% of that name in the file, which still says the old class name.
method_added_after_a_rename_and_in_the_file(#{project := Project, unique := U}) ->
    [
        {lists:concat([Side, " ", InFile]), fun() ->
            ok = beamtalk_workspace_changelog:clear(),
            Tag = lists:concat([Side, InFile, U]),
            [Old, New] = [Name ++ Tag || Name <- ["AddedOld", "AddedNew"]],
            Path = filename:join(Project, Old ++ ".bt"),
            load(Path, text(Old, Side, [{"aa", "1"}])),
            rename_class(Old, New),
            step(New, Side, {save, bbb}, 5),
            Text = fun(Class) -> text(Class, Side, [{"aa", "1"}, {"bbb", InFile}]) end,
            ok = file:write_file(Path, Text(Old)),
            {ok, #{conflicts := Conflicts}} =
                beamtalk_workspace_flush:flush_including_destructive(),
            case InFile of
                "5" ->
                    ?assertEqual([], Conflicts),
                    ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
                    ?assertEqual(Text(New), read(filename:join(Project, New ++ ".bt")));
                "6" ->
                    ?assertMatch([#{reason := <<"external_edit">>}], Conflicts),
                    ?assertEqual(Text(Old), read(Path))
            end
        end}
     || Side <- [instance, class], InFile <- ["5", "6"]
    ].

remove(Class) ->
    beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(list_to_atom(Class)).

%% A compiler server that starts again reads the classes from their modules, which have the
%% superclass that the file says.
compiler_started_again_before_the_rename_is_written(#{project := Project, unique := U}) ->
    {"compiler", fun() ->
        [Old, New, Sub] = ["Again" ++ Tag ++ U || Tag <- ["Old", "New", "Sub"]],
        File = fun(Class) -> filename:join(Project, Class ++ ".bt") end,
        load(File(Old), ["Actor subclass: ", Old, "\n\n  one => 1\n"]),
        rename_class(Old, New),
        load(File(Sub), [Old, " subclass: ", Sub, "\n\n  bb => self one\n"]),
        Superclass = fun() ->
            #{superclass := Name} = maps:get(
                list_to_atom(Sub), beamtalk_compiler_server:get_classes()
            ),
            Name
        end,
        Before = Superclass(),
        ok = application:stop(beamtalk_compiler),
        ok = application:start(beamtalk_compiler),
        ?assertEqual({list_to_atom(New), list_to_atom(New)}, {Before, Superclass()})
    end}.

%% BT-7189: the class that had the old name was written to a file, so a file can mean it.
old_name_of_a_written_class_stays_its_own(#{project := Project, unique := U}) ->
    {"written", fun() ->
        Old = "WrittenOld" ++ U,
        New = "WrittenNew" ++ U,
        load(filename:join(Project, Old ++ ".bt"), ["Value subclass: ", Old, "\n\n  one => 1\n"]),
        rename_class(Old, New),
        load(filename:join(Project, "Another" ++ Old ++ ".bt"), [
            "Value subclass: ", Old, "\n\n  one => 2\n"
        ]),
        remove(Old),
        %% Taking back a new class looks at all the renames again.
        {ok, _} = beamtalk_repl_loader_newclass:new_class(
            iolist_to_binary(["Value subclass: Other", Old, "\n\n  one => 3\n"]),
            list_to_binary(filename:join([Project, "two", "Other" ++ Old ++ ".bt"]))
        ),
        remove("Other" ++ Old),
        ?assertNot(
            lists:keymember(list_to_atom(Old), 1, beamtalk_runtime_api:renamed_class_names())
        )
    end}.

%% The same for a definition that is typed, alone or for a class with a file, and for a new
%% class that is not saved yet.
class_without_a_file_that_says_the_old_name(#{project := Project, unique := U}) ->
    [
        {atom_to_list(Way), fun() ->
            Tag = lists:concat([Way, U]),
            Old = "TypedOld" ++ Tag,
            New = "TypedNew" ++ Tag,
            Sub = "TypedSub" ++ Tag,
            Path = filename:join(Project, Sub ++ ".bt"),
            eval(["Value subclass: ", Old, "\n  one => 1"]),
            Way =:= header andalso load(Path, ["Value subclass: ", Sub, "\n\n  aa => 1\n"]),
            rename_class(Old, New),
            Definition = [Old, " subclass: ", Sub, "\n"],
            case Way of
                typed ->
                    eval([Definition, "  aa => 1"]);
                header ->
                    eval(Definition);
                new_class ->
                    {ok, _} = beamtalk_repl_loader_newclass:new_class(
                        iolist_to_binary([Definition, "\n  aa => 1\n"]), list_to_binary(Path)
                    );
                source ->
                    {ok, _, _} = beamtalk_repl_loader:handle_load_source(
                        iolist_to_binary([Definition, "\n  aa => 1\n"]),
                        "typed",
                        beamtalk_repl_state:new()
                    )
            end,
            eval(["Value subclass: ", Old, "\n  one => 2"]),
            save(Sub, instance, "aa", "5"),
            ?assertEqual(true, eval([Sub, " superclass == ", New])),
            ?assertEqual(6, eval([Sub, " new one + ", Sub, " new aa"])),
            lists:member(Way, [header, new_class]) andalso
                begin
                    #{conflicts := []} = accounted(fun beamtalk_workspace_flush:flush/0),
                    ?assertEqual(
                        {ok, iolist_to_binary([New, " subclass: ", Sub, "\n\n  aa => 5\n"])},
                        file:read_file(Path)
                    )
                end
        end}
     || Way <- [typed, header, new_class, source]
    ].

%% The old name of a renamed class in the text of a new class of that name means the new class.
new_class_of_the_old_name_that_uses_itself(#{project := Project, unique := U}) ->
    [
        {atom_to_list(Way), fun() ->
            Tag = lists:concat([Way, U]),
            Old = "SelfOld" ++ Tag,
            Path = filename:join(Project, Old ++ ".bt"),
            eval(["Value subclass: ", Old, "\n  one => 1"]),
            rename_class(Old, "SelfNew" ++ Tag),
            Text = fun(One) ->
                iolist_to_binary([
                    ["Value subclass: ", Old, "\n  field: next :: ", Old, " | Nil = nil\n\n"],
                    ["  one => ", One, "\n"]
                ])
            end,
            case Way of
                typed ->
                    eval([Text("2")]);
                source ->
                    {ok, _, _} = beamtalk_repl_loader:handle_load_source(
                        Text("2"), "typed", beamtalk_repl_state:new()
                    );
                new_class ->
                    {ok, _} = beamtalk_repl_loader_newclass:new_class(
                        Text("2"), list_to_binary(Path)
                    )
            end,
            Kept = beamtalk_repl_loader_support:encode_source(
                beamtalk_workspace_meta:get_class_source(list_to_binary(Old))
            ),
            ?assertEqual(nomatch, binary:match(Kept, list_to_binary("SelfNew" ++ Tag))),
            Way =:= new_class andalso
                begin
                    save(Old, instance, "one", "3"),
                    #{conflicts := []} = accounted(fun beamtalk_workspace_flush:flush/0),
                    ?assertEqual({ok, Text("3")}, file:read_file(Path))
                end
        end}
     || Way <- [typed, source, new_class]
    ].

%% The rename has a site for the superclass only, so the rest is an edit of its own.
use_of_the_old_name_added_while_the_rename_is_pending(#{project := Project, unique := U}) ->
    {"use added while the rename is pending", fun() ->
        Old = "AddedOld" ++ U,
        New = "AddedNew" ++ U,
        Sub = "AddedSub" ++ U,
        Path = filename:join(Project, Sub ++ ".bt"),
        Text = fun(Name, Fields) ->
            iolist_to_binary([Name, " subclass: ", Sub, "\n", Fields, "\n  aa => 1\n"])
        end,
        Field = fun(Name) -> ["  field: b :: ", Name, " | Nil = nil\n"] end,
        load(
            filename:join(Project, Old ++ ".bt"), ["Value subclass: ", Old, "\n\n  one => 1\n"]
        ),
        load(Path, Text(Old, "")),
        rename_class(Old, New),
        load(Path, Text(Old, Field(Old))),
        in_steps(),
        ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
        ?assertEqual({ok, Text(New, Field(New))}, file:read_file(Path))
    end}.

%% The rewrite changes classes only, so the rename says what it cannot change.
class_rename_with_uses_outside_classes(Ctx) ->
    [
        {lists:flatten(["rename: ", Text]), fun() ->
            {Class, Path} = start(Ctx, instance),
            {Named, Remove} = use_outside_classes(Ctx, Kind, Word, Text, Class, Path),
            {error, {eval_error, error, #{error := Error}}, _, _, _} = beamtalk_repl_eval:do_eval(
                Class ++ " renameTo: #New" ++ Class, beamtalk_repl_state:new()
            ),
            ?assertMatch({_, _}, binary:match(message(Error), Named)),
            ?assertEqual([{aa, 1}, {sum, 2}], methods(Class, instance)),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
            Remove()
        end}
     || {Kind, Word, Text} <- uses_outside_classes()
    ].

%% Undoing a class rename takes a name away as well (BT-7028).
undo_of_a_class_rename_with_uses_outside_classes(Ctx) ->
    [
        {lists:flatten(["undo: ", Text]), fun() ->
            {Class, Path} = start(Ctx, instance),
            New = "New" ++ Class,
            rename_class(Class, New),
            Pending = pending_seqs(),
            {Named, Remove} = use_outside_classes(Ctx, Kind, Word, Text, New, Path),
            {error, Error} = revert(New, 'rename-class', undefined),
            ?assertMatch({_, _}, binary:match(message(Error), <<"Cannot undo the rename">>)),
            ?assertMatch({_, _}, binary:match(message(Error), Named)),
            ?assertEqual([{aa, 1}, {sum, 2}], methods(New, instance)),
            ?assertEqual(Pending, pending_seqs()),
            Remove(),
            undo(New, 'rename-class', undefined),
            ?assertEqual([{aa, 1}, {sum, 2}], methods(Class, instance)),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries())
        end}
     || {Kind, Word, Text} <- uses_outside_classes(), Kind =/= same_file
    ].

%% A class that began to use the new name after the rename is not among what the undo
%% changes, so its use would name no class (BT-7028).
undo_of_a_class_rename_with_later_users(#{project := Project} = Ctx) ->
    [
        {lists:flatten(io_lib:format("undo, ~s, then ~p", [Tag, Then])), fun() ->
            {Class, _Path} = start(Ctx#{unique := beamtalk_test_unique:id()}, instance),
            New = "New" ++ Class,
            User = "User" ++ Class,
            rename_class(Class, New),
            Named = list_to_binary(fill(Name, New, User)),
            Make = fun(Text) ->
                case How of
                    file -> load(filename:join(Project, User ++ ".bt"), fill(Text, New, User));
                    prompt -> eval(fill(Text, New, User))
                end
            end,
            _ = Make("Value subclass: USER\n  other => 1\n  class other => 1\n"),
            _ = Make(Text0),
            Answer = eval(fill(Use, New, User)),
            Pending = pending_seqs(),
            {error, Error} = revert(New, 'rename-class', undefined),
            [
                ?assertMatch({{_, _}, _}, {binary:match(message(Error), Part), message(Error)})
             || Part <- [<<"Cannot undo the rename">>, Named]
            ],
            ?assertEqual(Answer, eval(fill(Use, New, User))),
            ?assertEqual([{aa, 1}, {sum, 2}], methods(New, instance)),
            ?assertEqual(Pending, pending_seqs()),
            case Then of
                rename_back ->
                    _ = rename_class(New, Class),
                    ?assertEqual(Answer, eval(fill(Use, Class, User)));
                take_it_out ->
                    _ = Make("Value subclass: USER\n  other => 1\n  class other => 1\n"),
                    undo(New, 'rename-class', undefined)
            end,
            ?assertEqual([{aa, 1}, {sum, 2}], methods(Class, instance))
        end}
     || {Tag, How, Text0, Use, Name} <- [
            {"a file", file, "Value subclass: USER\n  made => CLASS new aa\n", "USER new made",
                "USER>>made"},
            {"a file, class side", file, "Value subclass: USER\n  class made => CLASS new aa\n",
                "USER made", "USER class>>made"},
            {"a subclass", file, "CLASS subclass: USER\n", "USER new aa",
                "the declaration of USER"},
            {"a field", file, "Value subclass: USER\n  field: made :: Integer = CLASS new aa\n",
                "USER new made", "the declaration of USER"},
            {"a class at the prompt", prompt, "Value subclass: USER\n  made => CLASS new aa\n",
                "USER new made", "USER>>made"},
            {"an edit", prompt, "USER >> other => CLASS new aa", "USER new other", "USER>>other"},
            {"an edit, class side", prompt, "USER class >> other => CLASS new aa", "USER other",
                "USER class>>other"}
        ],
        Then <- [rename_back, take_it_out]
    ].

%% What the rename changed has another name by now, and is no later use.
%% The new names are as long as the old ones: the undo looks for each use where the rename
%% left it.
undo_of_a_class_rename_with_a_user_renamed_since(#{project := Project} = Ctx) ->
    [
        {"undo, then " ++ Then, fun() ->
            {Class, _Path} = start(Ctx#{unique := beamtalk_test_unique:id()}, instance),
            New = "New" ++ Class,
            User = "User" ++ Class,
            Fill = fun(Of, Name) ->
                string:replace(fill(Of, Name, User), "ELSE", "Else" ++ Class)
            end,
            Text =
                "CLASS subclass: USER\n  made => CLASS new aa\n\n  class made => CLASS new aa\n",
            load(filename:join(Project, User ++ ".bt"), fill(Text, Class, User)),
            rename_class(Class, New),
            eval(Fill(Then, New)),
            undo(New, 'rename-class', undefined),
            ?assertEqual([{aa, 1}, {sum, 2}], methods(Class, instance)),
            [?assertEqual(1, eval(Fill(Use, Class))) || Use <- Uses]
        end}
     || {Then, Uses} <- [
            {"USER renameTo: #ELSE", ["ELSE new made", "ELSE made"]},
            {"USER renameSelector: #made to: #make", ["USER new make", "USER made"]},
            {"USER class renameSelector: #made to: #make", ["USER new made", "USER make"]}
        ]
    ].

fill(Text, Class, User) ->
    lists:flatten(string:replace(string:replace(Text, "CLASS", Class, all), "USER", User, all)).

uses_outside_classes() ->
    [
        {protocol, "protocol", "Protocol define: OTHER\n  fresh -> Object => CLASS new\n"},
        {protocol, "protocol", "Protocol define: OTHER\n  make -> CLASS\n"},
        {alias, "type", "type OTHER = CLASS | Nil\n"},
        {prompt, "type", "type OTHER = CLASS | Nil"},
        {same_file, "type", "type OTHER = CLASS | Nil\n\n"}
    ].

%% Declares it. Answers how an error names it, and what takes the use away.
use_outside_classes(#{project := Project}, Kind, Word, Text, Class, Path) ->
    Other = "Outside" ++ beamtalk_test_unique:id(),
    OtherPath = filename:join(Project, Other ++ ".bt"),
    Using = fun(Name) ->
        iolist_to_binary(string:replace(string:replace(Text, "OTHER", Other), "CLASS", Name, all))
    end,
    Remove =
        case Kind of
            protocol ->
                load(OtherPath, Using(Class)),
                fun() ->
                    load(OtherPath, Using("List")),
                    ok = file:delete(OtherPath)
                end;
            alias ->
                ok = file:write_file(OtherPath, Using(Class)),
                fun() -> ok = file:delete(OtherPath) end;
            prompt ->
                eval(binary_to_list(Using(Class))),
                fun() -> eval(binary_to_list(Using("Integer"))) end;
            same_file ->
                load(Path, [Using(Class), start_text(Class, instance)]),
                fun() -> ok end
        end,
    {list_to_binary([Word, " ", Other]), Remove}.

message(#beamtalk_error{message = {beamtalk_string, Message}}) -> Message.

%% A field can be declared after a method, whose edit moves it (BT-7028).
class_rename_with_field_after_a_method(#{project := Project}) ->
    [
        {lists:flatten(io_lib:format("field after a method: ~p", [Edit])), fun() ->
            Class = "Late" ++ beamtalk_test_unique:id(),
            New = "New" ++ Class,
            Path = filename:join(Project, Class ++ ".bt"),
            Text = fun(Name, Body) ->
                iolist_to_binary([
                    [
                        "Collection(",
                        Name,
                        ") subclass: ",
                        Name,
                        "\n  field: one :: ",
                        Name,
                        " | Nil = nil\n\n"
                    ],
                    ["  aa => ", Body, "\n\n"],
                    ["  cc => ", Name, " new\n\n"],
                    ["  // ", Class, "\n  field: two :: ", Name, " | Nil = nil\n"],
                    ["  field: all :: List(", Name, ") = #()\n\n  bb => ", Name, " new aa\n"]
                ])
            end,
            load(Path, Text(Class, "1")),
            Long = "10 + 20 + 30",
            case Edit of
                edit_first ->
                    save(Class, instance, "aa", Long),
                    #{flushed := 1} = accounted(fun beamtalk_workspace_flush:flush/0),
                    rename_class(Class, New);
                rename_first ->
                    rename_class(Class, New),
                    save(New, instance, "aa", Long)
            end,
            ?assertEqual(60, eval([New, " new bb"])),
            #{conflicts := [], skipped := []} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            [NewPath] = [
                P
             || P <- filelib:wildcard(filename:join(Project, "*" ++ Class ++ ".bt"))
            ],
            ?assertEqual({ok, Text(New, Long)}, file:read_file(NewPath)),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
            load(NewPath, Text(New, Long)),
            ?assertEqual(60, eval([New, " new bb"]))
        end}
     || Edit <- [edit_first, rename_first]
    ].

%% Whose method a send in a default value reaches cannot be told, as for a send to any
%% receiver but `self` and `super`, so such fields are reported and left alone.
method_rename_in_declarations(Ctx) ->
    {"method rename, sends in declarations", fun() ->
        #{maker := Maker} = Names = load_makers(Ctx),
        eval([Maker, " class renameSelector: #one to: #two"]),
        [Entry] = beamtalk_workspace_changelog:active_entries(),
        ?assertEqual(
            [
                {user, <<"field: made :: Object = ", (list_to_binary(Maker))/binary, " one">>},
                {sub, <<"field: more = ", (list_to_binary(Maker))/binary, " one">>}
            ],
            [
                {maker_role(Names, File), beamtalk_workspace_span:slice(read(File), Span)}
             || #{source_file := File, span := Span} <- lists:sort(
                    fun(A, B) -> maps:get(source_file, A) >= maps:get(source_file, B) end,
                    beamtalk_workspace_changelog:entry_candidate_sites(Entry)
                )
            ]
        ),
        ?assertEqual(tl(maker_texts(Names, Maker)), tl(read_makers(Names, Maker))),
        undo(Maker, two, class),
        makers_answer(Names, Maker)
    end}.

load_makers(#{project := Project, unique := U}) ->
    Unique = U ++ "x" ++ beamtalk_test_unique:id(),
    Names = #{
        project => Project,
        maker => "Maker" ++ Unique,
        new => "New" ++ Unique,
        user => "User" ++ Unique,
        sub => "Sub" ++ Unique
    },
    [load(Path, Text) || {Path, Text} <- maker_texts(Names, maps:get(maker, Names))],
    makers_answer(Names, maps:get(maker, Names)),
    Names.

%% The files with the class called `Maker`, whose own file has its name.
maker_texts(#{project := Project, maker := Old, user := User, sub := Sub}, Maker) ->
    [
        {filename:join(Project, Class ++ ".bt"), iolist_to_binary(Text)}
     || {Class, Text} <- [
            {Maker, [
                ["Value subclass: ", Maker, "\n  field: next :: ", Maker, " | Nil = nil\n\n"],
                "  class one => 1\n"
            ]},
            {User, [
                ["Value subclass: ", User, "\n  // ", Old, "\n"],
                ["  field: made :: Object = ", Maker, " one\n"],
                ["  field: all :: List(", Maker, ") = #()\n\n  text => \"", Old, "\"\n"]
            ]},
            {Sub, [Maker, " subclass: ", Sub, "\n  field: more = ", Maker, " one\n"]}
        ]
    ].

read_makers(Names, Maker) ->
    [{Path, read(Path)} || {Path, _} <- maker_texts(Names, Maker)].

read(Path) ->
    {ok, Text} = file:read_file(Path),
    Text.

maker_role(#{user := User, sub := Sub}, File) ->
    maps:get(filename:basename(binary_to_list(File), ".bt"), #{User => user, Sub => sub}).

makers_answer(#{user := User, sub := Sub}, Maker) ->
    ?assertEqual(1, eval([User, " new made"])),
    ?assertEqual(1, eval([Sub, " new more"])),
    ?assertEqual(nil, eval([Maker, " new next"])).

%% `moveClass:to:` moves the file as a class rename does.
edits_after_a_move(#{project := Project}) ->
    [
        {lists:flatten(io_lib:format("move ~p ~0p", [Side, Edit])), fun() ->
            Class = "Moved" ++ beamtalk_test_unique:id(),
            Path = filename:join(Project, Class ++ ".bt"),
            Target = filename:join([Project, "sub", Class ++ ".bt"]),
            ok = filelib:ensure_dir(Target),
            load(Path, start_text(Class, Side)),
            ok = beamtalk_repl_loader_rewrite:move_class(
                list_to_atom(Class), list_to_binary(Target)
            ),
            step(Class, Side, Edit, 5),
            Live = methods(Class, Side),
            #{flushed := 0} = accounted(fun beamtalk_workspace_flush:flush/0),
            #{flushed := 2, conflicts := []} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            ?assertEqual(Live, methods(Class, Side)),
            ?assertNot(filelib:is_file(Path)),
            {ok, Text} = file:read_file(Target),
            load(Target, Text),
            ?assertEqual(Live, methods(Class, Side)),
            step(Class, Side, {save, cc}, 6),
            #{flushed := 1} = accounted(fun beamtalk_workspace_flush:flush/0),
            ?assertNot(filelib:is_file(Path))
        end}
     || Side <- [instance, class],
        Edit <- [{save, aa}, {remove, aa}, {rename, aa, bbb}]
    ].

%% One of the two files of a class rename cannot be written. The other is, the edits
%% stay live, and the next flush writes the rest.
class_rename_after_one_file_failed(#{project := Project}) ->
    [
        {lists:flatten(io_lib:format("class rename, ~p fails", [Failing])), fun() ->
            Class = "Halfway" ++ beamtalk_test_unique:id(),
            Sub = "Sub" ++ Class,
            New = "New" ++ Class,
            [Path, SubPath, NewPath] = [
                filename:join(Project, C ++ ".bt")
             || C <- [Class, Sub, New]
            ],
            SubText = fun(Super, Methods) ->
                binary:replace(
                    text(Sub, instance, Methods), <<"Value">>, list_to_binary(Super)
                )
            end,
            load(Path, start_text(Class, instance)),
            load(SubPath, SubText(Class, [{"names", Class}])),
            rename_class(Class, New),
            step(New, instance, {save, aa}, 5),
            save(Sub, instance, "names", New ++ " new"),
            Live = methods(New, instance),
            Target = maps:get(Failing, #{moved => NewPath, other => SubPath}),
            {ok, #{files := Written, conflicts := [#{reason := <<"rename_failed">>}]}} =
                with_failing(beamtalk_workspace_staging, commit, Target, fun() ->
                    beamtalk_workspace_flush:flush_including_destructive()
                end),
            ?assertEqual(Live, methods(New, instance)),
            {error, #beamtalk_error{message = {beamtalk_string, Refused}}} =
                revert(New, 'rename-class', undefined),
            ?assertEqual(
                Written =/= [], binary:match(Refused, <<"already written in">>) =/= nomatch
            ),
            ?assertEqual(Live, methods(New, instance)),
            step(New, instance, {save, bbb}, 6),
            Later = methods(New, instance),
            #{conflicts := [], skipped := []} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            ?assertEqual(Later, methods(New, instance)),
            ?assertEqual(
                {ok, text(New, instance, [{"aa", "5"}, {"sum", "self aa + 1"}, {"bbb", "6"}])},
                file:read_file(NewPath)
            ),
            ?assertEqual({ok, SubText(New, [{"names", New ++ " new"}])}, file:read_file(SubPath)),
            ?assertNot(filelib:is_file(Path)),
            ?assertEqual([], beamtalk_workspace_changelog:active_entries())
        end}
     || Failing <- [moved, other]
    ].

with_class_rename(#{project := Project, unique := U}, Order, Side, Edit) ->
    beamtalk_workspace_changelog:clear(),
    Old = "Old" ++ U ++ "x" ++ beamtalk_test_unique:id(),
    New = "New" ++ Old,
    load(filename:join(Project, Old ++ ".bt"), start_text(Old, Side)),
    Rename = fun() -> rename_class(Old, New) end,
    case Order of
        edit_first ->
            step(Old, Side, Edit, 5),
            Rename();
        rename_first ->
            Rename(),
            step(New, Side, Edit, 5)
    end,
    {New, filename:join(Project, New ++ ".bt")}.

start(#{project := Project, unique := U}, Side) ->
    Class = "Renamed" ++ U ++ atom_to_list(Side),
    Path = filename:join(Project, Class ++ ".bt"),
    load(Path, start_text(Class, Side)),
    {Class, Path}.
