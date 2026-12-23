%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_flush_renamed_edits_tests).

-moduledoc """
What `Workspace flush` writes when method edits and method renames are pending for
the same methods (BT-6910, ADR 0082, ADR 0114).

`sequences/1` generates every valid sequence of adding, patching, removing and
renaming over two method names (three steps on the instance side, two on the class
side), so each pair of edits occurs in each order, on each side. Every sequence is made on a
class loaded from a real `.bt` file and flushed, and must keep these rules:

  - no entry is marked flushed without being written: after each flush, an entry is
    marked, or the flush names it as skipped or in conflict;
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
            fun one_of_two_renames_written/1,
            fun new_method_removed_after_half_a_rename/1,
            fun undo_of_half_a_rename_is_refused/1,
            fun edits_and_a_class_rename/1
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
    #{handle => Handle, project => Project, unique => beamtalk_test_unique:id()}.

case_teardown(#{handle := Handle, project := Project}) ->
    ok = beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    ok = beamtalk_test_fs:stop_changelog_workspace(Handle),
    beamtalk_test_fs:rm_rf(Project).

%%====================================================================
%% Every sequence
%%====================================================================

%% `same_text_both_ways/1` has the shorter ones.
three_steps(Ctx) ->
    [
        {sequence_name([Name, Sequence]), fun() ->
            written(Ctx, instance, Sequence, Flush)
        end}
     || [_, _, _] = Sequence <- sequences(3),
        {Name, Flush} <- [{stepwise, fun in_two_steps/0}, {at_once, fun at_once/0}]
    ].

%% Both ways of flushing leave the same text, down to the order of the methods.
same_text_both_ways(Ctx) ->
    [
        {sequence_name([Side, Sequence]), fun() ->
            ?assertEqual(
                written(Ctx, Side, Sequence, fun in_two_steps/0),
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
    sequences(Length, [aa]).

sequences(0, _Methods) ->
    [];
sequences(Length, Methods) ->
    lists:append([
        [[Step] | [[Step | Rest] || Rest <- sequences(Length - 1, After)]]
     || {Step, After} <- steps(Methods)
    ]).

steps(Methods) ->
    [{{save, M}, lists:usort([M | Methods])} || M <- [aa, bbb]] ++
        [{{remove, M}, Methods -- [M]} || M <- Methods] ++
        [
            {{rename, M, New}, [New]}
         || [M] <- [Methods], New <- [aa, bbb] -- [M]
        ].

%% Make the edits, flush, and answer the file's text with the class name taken out.
written(#{project := Project, unique := U}, Side, Sequence, Flush) ->
    beamtalk_workspace_changelog:clear(),
    Class = "Renamed" ++ U ++ "x" ++ beamtalk_test_unique:id(),
    Path = filename:join(Project, Class ++ ".bt"),
    load(Path, start_text(Class, Side)),
    lists:foreach(
        fun({N, Step}) -> step(Class, Side, Step, 10 + N) end,
        lists:enumerate(Sequence)
    ),
    Live = methods(Class, Side),
    Flush(),
    ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
    {ok, Text} = file:read_file(Path),
    load(Path, Text),
    ?assertEqual(Live, methods(Class, Side)),
    string:replace(Text, Class, "CLASS", all).

in_two_steps() ->
    _ = accounted(fun beamtalk_workspace_flush:flush/0),
    #{conflicts := []} = accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
    ok.

%% An edit from before a rename in the same file has to be flushed first (ADR 0114);
%% the flush says so and writes nothing.
at_once() ->
    case accounted(fun beamtalk_workspace_flush:flush_including_destructive/0) of
        #{conflicts := []} ->
            ok;
        #{conflicts := [#{reason := Reason} | _], files := []} ->
            ?assertEqual(<<"mixed_rename_method_and_pending_edit">>, Reason),
            in_two_steps()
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
        Fault <- [gone, edited, no_layout, no_span],
        %% A removal has no text to lay out, and is refused when the method is not found.
        Step =/= {remove, bbb} orelse lists:member(Fault, [gone, edited])
    ].

%% Run `Fun` while the file is away or edited by something else, or while the compiler
%% cannot lay out the new text or find the method.
with_fault(gone, Path, Fun) ->
    {ok, Text} = file:read_file(Path),
    ok = file:delete(Path),
    Fun(),
    ok = file:write_file(Path, Text);
with_fault(edited, Path, Fun) ->
    {ok, Text} = file:read_file(Path),
    ok = file:write_file(Path, string:replace(Text, "aa", "zz", all)),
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
            {ok, #{flushed := 0, conflicts := [#{reason := <<"renamed_method_exists">>}]}} =
                beamtalk_workspace_flush:flush('rename-method', true),
            ?assertEqual({ok, Before}, file:read_file(Path)),
            ok = in_two_steps(),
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
    ok = in_two_steps(),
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
            ok = in_two_steps(),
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

%% Each kind of edit before a class rename: a plain flush writes the edit and names
%% the rename, and a destructive one then writes the rename. An edit made after the
%% rename has no place in the file yet; every flush says so and keeps it pending.
edits_and_a_class_rename(Ctx) ->
    [
        {lists:flatten(io_lib:format("~p ~p ~0p", [Order, Side, Edit])), fun() ->
            class_rename_case(Ctx, Order, Side, Edit)
        end}
     || Order <- [edit_first, rename_first],
        Side <- [instance, class],
        Edit <- [{save, aa}, {save, bbb}, {remove, aa}]
    ] ++
        [
            {lists:flatten(io_lib:format("~p ~p both renames", [Order, Side])), fun() ->
                both_renames_case(Ctx, Order, Side)
            end}
         || Order <- [edit_first, rename_first], Side <- [instance, class]
        ].

class_rename_case(Ctx, edit_first, Side, Edit) ->
    {New, NewPath} = with_class_rename(Ctx, edit_first, Side, Edit),
    Live = methods(New, Side),
    #{flushed := 1, skipped := [#{reason := <<"destructive">>}]} =
        accounted(fun beamtalk_workspace_flush:flush/0),
    #{flushed := 1, skipped := [], conflicts := []} =
        accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
    ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
    ?assertEqual(Live, methods(New, Side)),
    {ok, Text} = file:read_file(NewPath),
    load(NewPath, Text),
    ?assertEqual(Live, methods(New, Side));
class_rename_case(Ctx, rename_first, Side, Edit) ->
    {_New, _NewPath} = with_class_rename(Ctx, rename_first, Side, Edit),
    #{flushed := 0} = accounted(fun beamtalk_workspace_flush:flush/0),
    #{flushed := 1, skipped := [#{reason := <<"not flushable (", _/binary>>}]} =
        accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
    ?assertMatch([_], beamtalk_workspace_changelog:active_entries()).

%% Both renames change the same file, so they cannot be written at once (ADR 0114).
%% The conflict says so and nothing is marked; a method rename that was
%% made first can be flushed first.
both_renames_case(Ctx, Order, Side) ->
    {New, NewPath} = with_class_rename(Ctx, Order, Side, {rename, aa, bbb}),
    #{flushed := 0, conflicts := [#{reason := <<"mixed_rename_method_and_pending_edit">>}]} =
        accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
    case Order of
        rename_first ->
            ok;
        edit_first ->
            {ok, #{flushed := 1}} = beamtalk_workspace_flush:flush('rename-method', true),
            #{flushed := 1, conflicts := []} =
                accounted(fun beamtalk_workspace_flush:flush_including_destructive/0),
            ?assertEqual(
                {ok, text(New, Side, [{"bbb", "1"}, {"sum", caller(Side, "bbb")}])},
                file:read_file(NewPath)
            )
    end.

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
