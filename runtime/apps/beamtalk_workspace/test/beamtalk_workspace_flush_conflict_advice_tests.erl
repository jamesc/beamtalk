%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_flush_conflict_advice_tests).

-moduledoc """
What a conflict of `Workspace flush` says to do works (BT-6910, ADR 0114): each case makes
renames and an edit of one class, does what the conflicts say and nothing else, and all of
it is written. `beamtalk_workspace_flush_edit_rename_orders_tests` has the other sequences of
one class, and says why they are modules of their own.
""".

-include_lib("eunit/include/eunit.hrl").

-import(beamtalk_workspace_flush_test_helpers, [
    accounted/1,
    fixture/1,
    follow_advice/1,
    load/2,
    methods/2,
    rename_class/2,
    sequence_name/1,
    step/4,
    text/3
]).

conflict_advice_test_() ->
    fixture([
        fun conflicts_say_what_works/1,
        fun edit_that_waits_for_another_rename/1
    ]).

%% Two method renames, an edit of the method that one of them renames, and a class rename, in
%% every order. Doing what the conflicts say, and nothing else, writes everything.
conflicts_say_what_works(Ctx) ->
    [
        {sequence_name([Side, Order, Edit, Filter]), fun() ->
            advised_case(Ctx, Side, Order, Edit, Filter)
        end}
     || {Side, Filter} <-
            [{class, all}] ++
                [{instance, F} || F <- [all, bbb, yyyy, 'rename-method', 'rename-class']],
        A <- [aa, xx, edit, rename_class],
        B <- [aa, xx, edit, rename_class] -- [A],
        C <- [aa, xx, edit, rename_class] -- [A, B],
        [D] <- [[aa, xx, edit, rename_class] -- [A, B, C]],
        Order <- [[A, B, C, D]],
        Edit <- [save, remove],
        Filter =:= all orelse Edit =:= remove,
        %% A removed method can't be renamed.
        Edit =:= save orelse lists:member(aa, lists:takewhile(fun(S) -> S =/= edit end, Order))
    ].

%% The shortest of these where `Workspace flush` can't write what is in the way: the edit is made
%% after the first rename, and the second one has nothing to do with it.
edit_that_waits_for_another_rename(#{project := Project}) ->
    {"an edit between two renames", fun() ->
        beamtalk_workspace_changelog:clear(),
        Class = "Waits" ++ beamtalk_test_unique:id(),
        load(
            filename:join(Project, Class ++ ".bt"),
            text(Class, instance, [{"xx", "3"}, {"aa", "1"}])
        ),
        step(Class, instance, {rename, aa, bbb}, 0),
        step(Class, instance, {rename, xx, yyyy}, 0),
        step(Class, instance, {remove, bbb}, 0),
        {ok, #{conflicts := [#{detail := Detail}]}} =
            beamtalk_workspace_flush:flush('rename-method', true),
        ?assertMatch(
            {_, _},
            binary:match(
                Detail,
                <<"`Workspace changes flushKinds: #(#'remove-method', #'rename-method') confirmDestructive: true`">>
            )
        ),
        #{flushed := 0} = accounted(fun beamtalk_workspace_flush:flush/0),
        {ok, #{conflicts := [], flushed := 3}} =
            beamtalk_workspace_flush:flush_kinds(['remove-method', 'rename-method'], true)
    end}.

advised_case(#{project := Project, unique := U}, Side, Order, Edit, Filter) ->
    beamtalk_workspace_changelog:clear(),
    First = "Advice" ++ U ++ "x" ++ beamtalk_test_unique:id(),
    load(filename:join(Project, First ++ ".bt"), text(First, Side, [{"xx", "3"}, {"aa", "1"}])),
    {Class, _} = lists:foldl(
        fun
            (rename_class, {Name, Method}) ->
                rename_class(Name, "New" ++ Name),
                {"New" ++ Name, Method};
            (aa, {Name, aa}) ->
                step(Name, Side, {rename, aa, bbb}, 0),
                {Name, bbb};
            (xx, {Name, Method}) ->
                step(Name, Side, {rename, xx, yyyy}, 0),
                {Name, Method};
            (edit, {Name, Method}) ->
                step(Name, Side, {Edit, Method}, 5),
                {Name, Method}
        end,
        {First, aa},
        Order
    ),
    %% One that waits for the class rename too.
    _ = [step(Class, Side, {save, zz}, 7) || Side =:= instance],
    Live = methods(Class, Side),
    follow_advice(Filter),
    follow_advice(all),
    ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
    ?assertEqual(Live, methods(Class, Side)),
    Path = filename:join(Project, Class ++ ".bt"),
    {ok, Text} = file:read_file(Path),
    load(Path, Text),
    ?assertEqual(Live, methods(Class, Side)).
