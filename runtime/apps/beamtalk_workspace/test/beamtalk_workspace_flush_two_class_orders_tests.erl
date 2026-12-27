%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_flush_two_class_orders_tests).

-moduledoc """
Every order of an edit and the renames of two classes that use each other, pending together
for `Workspace flush` (BT-6910, ADR 0082, ADR 0114). A rename in one of them changes the file
of the other too. Doing what the conflicts say, and nothing else, must write everything.

`beamtalk_workspace_flush_edit_rename_orders_tests` has the orders of one class, and says why
the two are apart.
""".

-include_lib("eunit/include/eunit.hrl").

-import(beamtalk_workspace_flush_test_helpers, [
    eval/1,
    fixture/1,
    follow_advice/1,
    load/2,
    methods/2,
    rename_class/2,
    sequence_name/1,
    step/4,
    text/3
]).

two_class_orders_test_() ->
    fixture([fun two_classes_say_what_works/1]).

%% Every order of a class rename and a method rename in each of a class and its subclass, which use
%% each other: a
%% rename changes the file of the other class too. The edit is a new method, or `xx`, which the
%% rename of the subclass changes.
two_classes_say_what_works(Ctx) ->
    Steps = [{class, 1}, {class, 2}, {method, 1}, {method, 2}],
    [
        {sequence_name([A, B, Edit, C, D, {start, Start}]), fun() ->
            two_classes_case(Ctx, [A, B, {Edit, 1}, C, D], Start)
        end}
     || A <- Steps,
        B <- Steps -- [A],
        C <- Steps -- [A, B],
        [D] <- [Steps -- [A, B, C]],
        {Edit, Start} <- [{zz, all}, {xx, all}, {zz, last_class}]
    ].

%% The first flush is of everything, or of the class that was renamed last.
two_classes_case(#{project := Project}, Order, Start) ->
    beamtalk_workspace_changelog:clear(),
    Id = beamtalk_test_unique:id(),
    Names = {"One" ++ Id, "Two" ++ Id},
    {First, Second} = Names,
    Load = fun(Class, Super, Methods) ->
        Text = text(Class, instance, Methods),
        load(
            filename:join(Project, Class ++ ".bt"),
            iolist_to_binary(string:replace(Text, "Value subclass:", [Super, " subclass:"]))
        )
    end,
    Load(First, "Value", [{"aa", "1"}]),
    Load(Second, First, [{"yy", "self aa"}, {"cc", "2"}]),
    Load(First, "Value", [{"xx", Second ++ " new yy"}, {"aa", "1"}]),
    _ = lists:foldl(
        fun({What, N}, Now) ->
            Class = element(N, Now),
            case What of
                class ->
                    rename_class(Class, "New" ++ Class),
                    setelement(N, Now, "New" ++ Class);
                method ->
                    {Old, New} = element(N, {{aa, bbb}, {cc, ddd}}),
                    step(Class, instance, {rename, Old, New}, 0),
                    Now;
                Selector ->
                    step(Class, instance, {save, Selector}, 5),
                    Now
            end
        end,
        Names,
        Order
    ),
    News = {"New" ++ First, "New" ++ Second},
    follow_advice(
        case Start of
            all -> all;
            last_class -> element(lists:last([N || {class, N} <- Order]), News)
        end
    ),
    follow_advice(all),
    ?assertEqual([], beamtalk_workspace_changelog:active_entries()),
    {One, Two} = News,
    Answers = fun() ->
        [eval([Send]) || Send <- [One ++ " new xx", Two ++ " new yy", Two ++ " new xx"]]
    end,
    {Expected, Selectors} =
        case lists:keymember(xx, 1, Order) of
            true -> {[5, 1, 5], [bbb, xx]};
            false -> {[1, 1, 1], [bbb, xx, zz]}
        end,
    ?assertEqual(Expected, Answers()),
    [
        begin
            Path = filename:join(Project, Class ++ ".bt"),
            {ok, Text} = file:read_file(Path),
            load(Path, Text)
        end
     || Class <- [One, Two]
    ],
    ?assertEqual(Expected, Answers()),
    [
        ?assertEqual(Has, lists:sort([M || {M, _} <- methods(Class, instance)]))
     || {Class, Has} <- [{One, Selectors}, {Two, [ddd, yy]}]
    ].
