%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_flush_edit_rename_orders_tests).

-moduledoc """
Every short sequence of method edits and renames that `Workspace flush` can find pending
(BT-6910, ADR 0082, ADR 0114). `beamtalk_workspace_flush_renamed_edits_tests` has the single
cases. They are two modules so that two node groups share the work: a module's name decides
its group (`eunit-isolation.escript`), and these two are apart in three groups (macOS) and in
four (`test-runtime`), which a rename can change (BT-6978).

`sequences/1` generates every valid sequence of adding, patching, removing and
renaming over two method names, and of renaming the class once (three steps on the
instance side, two on the class side), so each pair of edits occurs in each order, on
each side. Every sequence is made on a class loaded from a real `.bt` file and flushed,
and must keep the rules `beamtalk_workspace_flush_renamed_edits_tests` lists.
""".

-include_lib("eunit/include/eunit.hrl").

-import(beamtalk_workspace_flush_test_helpers, [
    accounted/1,
    eval/1,
    fixture/1,
    in_steps/0,
    load/2,
    methods/2,
    rename_class/2,
    sequence_name/1,
    start_text/2,
    step/4,
    text/3,
    undo/3
]).

edit_rename_orders_test_() ->
    fixture([
        fun three_steps/1,
        fun same_text_both_ways/1,
        fun one_of_two_renames_written/1,
        fun conflicts_say_what_works/1,
        fun edit_that_waits_for_another_rename/1,
        fun two_classes_say_what_works/1
    ]).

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
                written(Ctx, Side, Sequence, fun beamtalk_workspace_flush_test_helpers:in_steps/0),
                written(Ctx, Side, Sequence, fun at_once/0)
            )
        end}
     || Side <- [instance, class], Sequence <- sequences(2)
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

%% Flush what `Filter` takes, and what the conflict says, in turns until there is none.
follow_advice(Filter) ->
    Command =
        case Filter of
            all ->
                "Workspace flushIncludingDestructive";
            _ ->
                lists:flatten(
                    io_lib:format("Workspace flush: #'~ts' confirmDestructive: true", [Filter])
                )
        end,
    follow_advice(Command, Command, 9, []).

follow_advice(_Command, _All, 0, Done) ->
    error({advice_does_not_help, lists:reverse(Done)});
follow_advice(Command, All, Tries, Done) ->
    #{conflicts := Conflicts} = eval(Command),
    case Conflicts of
        [] when Command =:= All ->
            ok;
        [] ->
            follow_advice(All, All, Tries - 1, [Command | Done]);
        [#{detail := {beamtalk_string, Detail}} | _] ->
            follow_advice(advice(Detail), All, Tries - 1, [{Command, Detail} | Done])
    end.

%% The command that the text of a conflict gives.
advice(Detail) ->
    {{match, [Command]}, _} =
        {re:run(Detail, "`(Workspace [^`]*)`", [{capture, all_but_first, list}]), Detail},
    Command.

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
                rename_class(Name, New),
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
