%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_flush_renamed_edits_tests).

-moduledoc """
What `Workspace flush` writes when method edits and method renames are pending for
the same methods (BT-6910, ADR 0082, ADR 0114).

`sequences/1` generates every valid sequence of adding, patching, removing and
renaming over two method names, and of renaming the class once (three steps on the
instance side, two on the class side), so each pair of edits occurs in each order, on
each side. Every sequence is made on a
class loaded from a real `.bt` file and flushed, and must keep these rules:

  - no entry is marked flushed without being written: after each flush, an entry is
    marked, or the flush names it as skipped or in conflict;
  - no flush changes what the running class does (BT-6963);
  - once nothing is pending, reloading the file gives the live class;
  - flushing in one go and flushing in two steps write the same bytes.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%====================================================================
%% Fixtures
%%====================================================================

renamed_edits_test_() ->
    {setup, fun suite_setup/0, fun suite_teardown/1,
        {foreach, fun case_setup/0, fun case_teardown/1, [
            fun three_steps/1,
            fun same_text_both_ways/1,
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
            fun class_rename_with_uses_outside_classes/1,
            fun undo_of_a_class_rename_with_uses_outside_classes/1,
            fun undo_of_a_class_rename_with_later_users/1,
            fun undo_of_a_class_rename_with_a_user_renamed_since/1,
            fun class_rename_with_field_after_a_method/1,
            fun method_rename_in_declarations/1,
            fun edits_after_a_move/1,
            fun class_rename_after_one_file_failed/1,
            fun removal_after_a_class_rename/1,
            fun one_of_two_renames_written/1,
            fun new_method_removed_after_half_a_rename/1,
            fun undo_of_half_a_rename_is_refused/1
        ]}}.

suite_setup() ->
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Value'),
    ok = beamtalk_test_wait:class('Value'),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    ok.

suite_teardown(_) ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear(),
    _ = application:stop(beamtalk_compiler),
    ok.

case_setup() ->
    {WorkspaceId, _Home, _OldHome} = Handle = beamtalk_test_fs:start_changelog_workspace(),
    Project = beamtalk_test_fs:tmp_dir("flush_renamed"),
    ok = beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WorkspaceId,
        project_path => list_to_binary(Project),
        created_at => erlang:system_time(second)
    }),
    #{
        handle => Handle,
        project => Project,
        unique => beamtalk_test_unique:id(),
        classes => beamtalk_test_class:live_names()
    }.

case_teardown(#{handle := Handle, project := Project, classes := Classes}) ->
    try
        ok = beamtalk_test_class:remove_since(Classes)
    after
        ok = beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
        ok = beamtalk_test_fs:stop_changelog_workspace(Handle),
        beamtalk_test_fs:rm_rf(Project)
    end.

%%====================================================================
%% Every sequence
%%====================================================================

%% `same_text_both_ways/1` has the shorter ones. All at once, which goes on in steps where
%% the conflicts say so. Without a rename they are `beamtalk_workspace_flush_edits_tests`'.
three_steps(Ctx) ->
    [
        {sequence_name([Sequence]), fun() ->
            written(Ctx, instance, Sequence, fun at_once/0)
        end}
     || [_, _, _] = Sequence <- sequences(3), lists:any(fun is_rename/1, Sequence)
    ].

is_rename({rename, _Old, _New}) -> true;
is_rename(rename_class) -> true;
is_rename({_Edit, _Selector}) -> false.

%% Both ways of flushing leave the same text, down to the order of the methods.
same_text_both_ways(Ctx) ->
    [
        {sequence_name([Side, Sequence]), fun() ->
            ?assertEqual(
                written(Ctx, Side, Sequence, fun in_steps/0),
                written(Ctx, Side, Sequence, fun at_once/0)
            )
        end}
     || Side <- [instance, class], Sequence <- sequences(2)
    ].

sequence_name(Parts) ->
    lists:flatten(lists:join(" ", [io_lib:format("~0p", [P]) || P <- Parts])).

%% Every sequence of one to `Length` steps that a class starting with only the
%% method `aa` allows.
sequences(Length) ->
    sequences(Length, {[aa], [rename_class]}).

sequences(0, _State) ->
    [];
sequences(Length, State) ->
    lists:append([
        [[Step] | [[Step | Rest] || Rest <- sequences(Length - 1, After)]]
     || {Step, After} <- steps(State)
    ]).

steps({Methods, ClassRenames}) ->
    [
        {Step, {After, ClassRenames}}
     || {Step, After} <-
            [{{save, M}, lists:usort([M | Methods])} || M <- [aa, bbb]] ++
                [{{remove, M}, Methods -- [M]} || M <- Methods] ++
                [
                    {{rename, M, New}, [New]}
                 || [M] <- [Methods], New <- [aa, bbb] -- [M]
                ]
    ] ++ [{Step, {Methods, []}} || Step <- ClassRenames].

%% Make the edits, flush, and answer the file's text with the class name taken out.
written(#{project := Project, unique := U}, Side, Sequence, Flush) ->
    beamtalk_workspace_changelog:clear(),
    First = "Renamed" ++ U ++ "x" ++ beamtalk_test_unique:id(),
    load(filename:join(Project, First ++ ".bt"), start_text(First, Side)),
    Class = lists:foldl(
        fun
            ({_, rename_class}, Name) ->
                New = "New" ++ Name,
                eval([Name, " renameTo: #", New]),
                New;
            ({N, Step}, Name) ->
                step(Name, Side, Step, 10 + N),
                Name
        end,
        First,
        lists:enumerate(Sequence)
    ),
    Live = methods(Class, Side),
    lists:foreach(
        fun(_Summary) -> ?assertEqual(Live, methods(Class, Side)) end,
        Flush()
    ),
    ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
    ?assertEqual([Class ++ ".bt"], filelib:wildcard("*" ++ First ++ ".bt", Project)),
    Path = filename:join(Project, Class ++ ".bt"),
    {ok, Text} = file:read_file(Path),
    load(Path, Text),
    ?assertEqual(Live, methods(Class, Side)),
    string:replace(Text, Class, "CLASS", all).

%% Edits first. An edit or method rename from before another rename goes before it, as
%% the conflicts say.
in_steps() ->
    [
        accounted(fun beamtalk_workspace_flush:flush/0),
        beamtalk_workspace_flush:flush('rename-method', true),
        accounted(fun beamtalk_workspace_flush:flush/0),
        #{conflicts := []} = accounted(fun beamtalk_workspace_flush:flush_including_destructive/0)
    ].

%% An edit from before a rename in the same file has to be flushed first (ADR 0114);
%% the flush says so and writes nothing.
at_once() ->
    case accounted(fun beamtalk_workspace_flush:flush_including_destructive/0) of
        #{conflicts := []} = Summary ->
            [Summary];
        #{conflicts := [#{reason := Reason, detail := Detail} | _], files := []} = Summary ->
            ?assert(
                lists:member(Reason, [
                    <<"mixed_rename_method_and_pending_edit">>,
                    <<"mixed_rename_and_ordinary_edit">>
                ])
            ),
            ?assertMatch({_, _}, binary:match(Detail, <<"Flush that first">>)),
            [Summary | in_steps()]
    end.

%% Flush, and check that every entry pending before is marked or named.
accounted(Flush) ->
    Before = pending_seqs(),
    {ok, #{skipped := Skipped, conflicts := Conflicts} = Summary} = Flush(),
    Named =
        [Seq || #{seq := Seq} <- Skipped] ++
            lists:append([Seqs || #{seqs := Seqs} <- Conflicts]),
    StillPending = pending_seqs(),
    ?assertEqual([], (Before -- StillPending) -- (Before -- Named)),
    case Conflicts of
        [] ->
            Shadowed = [
                Seq
             || {Seq, Key} <- pending_keys(),
                lists:any(fun({S, K}) -> K =:= Key andalso S > Seq end, pending_keys())
            ],
            ?assertEqual([], (StillPending -- Named) -- Shadowed);
        _ ->
            %% A conflict stops the whole flush.
            ?assertEqual(Before, StillPending)
    end,
    Summary.

pending_seqs() ->
    [Seq || {Seq, _} <- pending_keys()].

pending_keys() ->
    [
        {beamtalk_workspace_changelog:entry_seq(E), beamtalk_workspace_changelog:shadow_key(E)}
     || E <- beamtalk_workspace_changelog:active_entries()
    ].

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

%% Two renames of unrelated methods in one file. A flush by selector writes the one of
%% `bbb` and leaves the other pending, with edits of `bbb` made before and after it.
%% The edits are every sequence that the method allows, of up to two steps before that
%% flush and one after it.
one_of_two_renames_written(Ctx) ->
    [
        {sequence_name([Side, First, Before, After]), fun() ->
            two_renames_case(Ctx, Side, First, Before, After)
        end}
     || {Side, Length} <- [{instance, 2}, {class, 1}],
        First <- [aa, xx],
        {Before, {Exists, Undo}} <- edit_sequences(Length, {true, none}),
        %% Edits made before the other rename are written by this flush too, and a
        %% written edit cannot be undone.
        {After, _} <- edit_sequences(1, {Exists, maps:get(First, #{aa => none, xx => Undo})})
    ].

two_renames_case(#{project := Project, unique := U}, Side, First, Before, After) ->
    beamtalk_workspace_changelog:clear(),
    Class = "Two" ++ U ++ "x" ++ beamtalk_test_unique:id(),
    Path = filename:join(Project, Class ++ ".bt"),
    load(Path, text(Class, Side, [{"xx", "3"}, {"aa", "1"}])),
    Renames = #{aa => {rename, aa, bbb}, xx => {rename, xx, yyy}},
    [step(Class, Side, maps:get(M, Renames), 0) || M <- [First | [aa, xx] -- [First]]],
    edits(Class, Side, Before, 10),
    {ok, #{conflicts := []}} = beamtalk_workspace_flush:flush(bbb, true),
    edits(Class, Side, After, 20),
    Live = methods(Class, Side),
    _ = in_steps(),
    ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
    {ok, Text} = file:read_file(Path),
    load(Path, Text),
    ?assertEqual(Live, methods(Class, Side)).

edits(Class, Side, Steps, Base) ->
    lists:foreach(
        fun
            ({_, undo}) -> undo(Class, bbb, Side);
            ({N, Kind}) -> step(Class, Side, {Kind, bbb}, Base + N)
        end,
        lists:enumerate(Steps)
    ).

%% Every sequence of up to `Length` edits of `bbb`, with the state after it: whether the
%% method exists, and whether it did before the edit that can be undone (`none`).
edit_sequences(0, State) ->
    [{[], State}];
edit_sequences(Length, {Exists, Undo} = State) ->
    Steps =
        [{save, {true, Exists}}] ++
            [{remove, {false, true}} || Exists] ++
            [{undo, {Undo, none}} || Undo =/= none],
    [{[], State}] ++
        [
            {[Step | Rest], Last}
         || {Step, After} <- Steps, {Rest, Last} <- edit_sequences(Length - 1, After)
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

%% Run `Fun` while `Module:Function/2` fails, for the path given as its second
%% argument or for `any`.
with_failing(Module, Function, Target, Fun) ->
    ok = meck:new(Module, [passthrough]),
    try
        ok = meck:expect(Module, Function, fun(A, B) ->
            case Target =:= any orelse iolist_to_binary(B) =:= iolist_to_binary(Target) of
                true -> {error, enospc};
                false -> meck:passthrough([A, B])
            end
        end),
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
        Edit <- [{save, aa}, {save, bbb}, {remove, aa}, {rename, aa, bbb}]
    ].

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
        not (Flush =/= new_method andalso lists:member(Edit, [{remove, bbb}, {rename, bbb, ddd}]))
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
    eval([Class, " renameTo: #Next", Class]);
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
        eval([Old, " renameTo: #", New]),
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
            eval([Class, " renameTo: #", New]),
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
        eval([Old, " renameTo: #", New]),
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
        eval([Super, " renameTo: #New", Super]),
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
        eval([Maker, " renameTo: #", New]),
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
        eval([Maker, " renameTo: #", New]),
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
        eval([Maker, " renameTo: #", New]),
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
            eval([Class, " renameTo: #", New]),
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
            eval([Class, " renameTo: #", New]),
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
                    _ = eval([New, " renameTo: #", Class]),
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
            eval([Class, " renameTo: #", New]),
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
                    eval([Class, " renameTo: #", New]);
                rename_first ->
                    eval([Class, " renameTo: #", New]),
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
            eval([Class, " renameTo: #", New]),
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
    Rename = fun() -> eval([Old, " renameTo: #", New]) end,
    case Order of
        edit_first ->
            step(Old, Side, Edit, 5),
            Rename();
        rename_first ->
            Rename(),
            step(New, Side, Edit, 5)
    end,
    {New, filename:join(Project, New ++ ".bt")}.

%%====================================================================
%% Helpers
%%====================================================================

start(#{project := Project, unique := U}, Side) ->
    Class = "Renamed" ++ U ++ atom_to_list(Side),
    Path = filename:join(Project, Class ++ ".bt"),
    load(Path, start_text(Class, Side)),
    {Class, Path}.

start_text(Class, Side) ->
    text(Class, Side, [{"aa", "1"}, {"sum", caller(Side, "aa")}]).

caller(_Side, Selector) ->
    "self " ++ Selector ++ " + 1".

text(Class, Side, Methods) ->
    iolist_to_binary([
        ["Value subclass: ", Class, "\n"],
        [["\n  ", side_prefix(Side), Selector, " => ", Body, "\n"] || {Selector, Body} <- Methods]
    ]).

side_prefix(class) -> "class ";
side_prefix(instance) -> "".

step(Class, Side, {save, Selector}, Value) ->
    save(Class, Side, atom_to_list(Selector), integer_to_list(Value));
step(Class, Side, {remove, Selector}, _Value) ->
    eval([receiver(Class, Side), " removeSelector: #", atom_to_list(Selector)]);
step(Class, Side, {rename, Old, New}, _Value) ->
    eval([
        receiver(Class, Side),
        [" renameSelector: #", atom_to_list(Old), " to: #", atom_to_list(New)]
    ]).

save(Class, Side, Selector, Body) ->
    eval([receiver(Class, Side), " >> ", Selector, " => ", Body]).

undo(Class, Selector, Side) ->
    {ok, _} = revert(Class, Selector, Side).

revert(Class, Selector, Side) ->
    beamtalk_workspace_revert:revert_method(
        list_to_binary(Class), atom_to_binary(Selector), atom_to_binary(Side)
    ).

receiver(Class, instance) -> Class;
receiver(Class, class) -> Class ++ " class".

eval(Expression) ->
    {ok, Value, _, _, _} = beamtalk_repl_eval:do_eval(
        lists:flatten(Expression), beamtalk_repl_state:new()
    ),
    Value.

load(Path, Source) ->
    ok = file:write_file(Path, Source),
    {ok, _, _} = beamtalk_repl_loader:handle_load(
        Path, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
    ),
    ok.

%% The class's own methods on `Side` with their answers. `sum` has no answer while
%% the method it calls is removed.
methods(Class, Side) ->
    ClassObject = beamtalk_class_registry:resolve_class_object(list_to_atom(Class)),
    Pid = beamtalk_runtime_api:whereis_class(list_to_atom(Class)),
    {Receiver, Selectors} =
        case Side of
            instance ->
                {
                    beamtalk_message_dispatch:send(ClassObject, new, []),
                    beamtalk_runtime_api:local_instance_methods(Pid)
                };
            class ->
                {ClassObject, beamtalk_runtime_api:local_class_methods(Pid)}
        end,
    lists:sort([{Selector, answer(Receiver, Selector)} || Selector <- Selectors]).

answer(Receiver, Selector) ->
    try
        beamtalk_message_dispatch:send(Receiver, Selector, [])
    catch
        error:_ -> no_answer
    end.
