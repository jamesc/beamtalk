%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_set_storage_tests).

-moduledoc """
Tests for how `beamtalk_set` keeps its elements (BT-7010).

The property tests compare every operation with a plain model, a list without
duplicates, for random sets on both sides of the limit between the two forms.
Elements are Symbols, Strings, integers next to equal floats, tuples and lists that
hold such numbers, and other Sets. The cases are the same in every run; a failure
names the seed of its case.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

-define(CASES, 600).

%%% ============================================================================
%%% Every operation against a model
%%% ============================================================================

property_test_() ->
    [{Name, fun() -> for_all(Property) end} || {Name, Property} <- properties()].

properties() ->
    [
        {"withAll:, size, isEmpty, asList, do:", fun(As, _Bs, _E) ->
            Set = set(As),
            Model = model(As),
            same_elements(Model, Set),
            ?assertEqual(length(Model), beamtalk_set:size(Set)),
            ?assertEqual(Model =:= [], beamtalk_set:is_empty(Set)),
            ?assertEqual(beamtalk_set:as_list(Set), visited(Set))
        end},
        {"includes:", fun(As, Bs, E) ->
            Set = set(As),
            [
                ?assertEqual(lists:member(X, As), beamtalk_set:includes(Set, X))
             || X <- [E | As ++ Bs]
            ]
        end},
        {"add:", fun(As, _Bs, E) ->
            same_set(set([E | As]), beamtalk_set:add(set(As), E))
        end},
        {"add: one after the other", fun(As, _Bs, _E) ->
            Add = fun(X, Set) -> beamtalk_set:add(Set, X) end,
            same_set(set(As), lists:foldl(Add, beamtalk_set:new(), As))
        end},
        {"remove:", fun(As, _Bs, E) ->
            same_set(set([X || X <- As, X =/= E]), beamtalk_set:remove(set(As), E)),
            [
                same_set(set([X || X <- As, X =/= Y]), beamtalk_set:remove(set(As), Y))
             || Y <- lists:sublist(As, 5)
            ]
        end},
        {"union:", fun(As, Bs, _E) ->
            same_set(set(As ++ Bs), beamtalk_set:union(set(As), set(Bs)))
        end},
        {"intersection:", fun(As, Bs, _E) ->
            Expected = [X || X <- As, lists:member(X, Bs)],
            same_set(set(Expected), beamtalk_set:intersection(set(As), set(Bs)))
        end},
        {"difference:", fun(As, Bs, _E) ->
            Expected = [X || X <- As, not lists:member(X, Bs)],
            same_set(set(Expected), beamtalk_set:difference(set(As), set(Bs)))
        end},
        {"isSubsetOf:", fun(As, Bs, _E) ->
            Expected = lists:all(fun(X) -> lists:member(X, Bs) end, As),
            ?assertEqual(Expected, beamtalk_set:is_subset_of(set(As), set(Bs))),
            ?assert(beamtalk_set:is_subset_of(set(As), set(As ++ Bs)))
        end},
        {"=:= does not depend on the order of adding", fun(As, _Bs, _E) ->
            ?assert(set(As) =:= set(shuffle(As)))
        end}
    ].

%% Operations on Sets in the old form answer the same elements, and bringing them
%% up to date first gives the very same Sets as building them now.
old_form_property_test_() ->
    {"old form", fun() ->
        for_all(fun(As, Bs, E) ->
            A = old_form(As),
            B = old_form(Bs),
            ?assert(set(As) =:= beamtalk_set:upgrade(A)),
            same_elements(model(As), A),
            ?assertEqual(length(model(As)), beamtalk_set:size(A)),
            [
                begin
                    same_elements(model(Expected), Got),
                    large_is_current(Got)
                end
             || {X, Y} <- [{A, B}, {A, set(Bs)}, {set(As), B}],
                {Expected, Got} <- [
                    {As ++ Bs, beamtalk_set:union(X, Y)},
                    {[Z || Z <- As, lists:member(Z, Bs)], beamtalk_set:intersection(X, Y)},
                    {[Z || Z <- As, not lists:member(Z, Bs)], beamtalk_set:difference(X, Y)}
                ]
            ],
            ?assertEqual(
                beamtalk_set:is_subset_of(set(As), set(Bs)), beamtalk_set:is_subset_of(A, B)
            ),
            ?assertEqual(lists:member(E, As), beamtalk_set:includes(A, E)),
            same_elements(model([E | As]), beamtalk_set:add(A, E)),
            same_elements(model([X || X <- As, X =/= E]), beamtalk_set:remove(A, E))
        end)
    end}.

%%% ============================================================================
%%% The form
%%% ============================================================================

form_by_size_test() ->
    ?assertEqual(lists:seq(1, 32), stored(set(lists:seq(1, 32)))),
    ?assertEqual(list_to_tuple(lists:seq(1, 33)), stored(set(lists:seq(1, 33)))),
    Set33 = beamtalk_set:add(set(lists:seq(1, 32)), 33),
    ?assertEqual(set(lists:seq(1, 33)), Set33),
    ?assertEqual(set(lists:seq(1, 32)), beamtalk_set:remove(Set33, 33)).

equal_numbers_in_either_order_test() ->
    ?assertEqual(set([1, 1.0]), set([1.0, 1])),
    ?assertEqual(set([{1, 2.0}, {1.0, 2}]), set([{1.0, 2}, {1, 2.0}])).

new_is_the_empty_set_test() ->
    ?assertEqual(set([]), beamtalk_set:new()).

too_large_test() ->
    ?assertEqual(ok, beamtalk_set:check_size(10, 10, 'withAll:')),
    ?assertBtError(resource_error, 'Set', 'withAll:', beamtalk_set:check_size(11, 10, 'withAll:')).

%%% ============================================================================
%%% upgrade/1 and portable/1
%%% ============================================================================

upgrade_works_from_the_inside_out_test() ->
    Large = lists:seq(1, 40),
    Old = old_form([old_form(Large), old_form([1.0, 1]), 7]),
    New = set([set(Large), set([1, 1.0]), 7]),
    ?assertEqual(New, beamtalk_set:upgrade(Old)),
    String = {beamtalk_string, <<"a">>},
    ?assertEqual(
        #{New => [{a, New} | New], String => String, beamtalk_string => New},
        beamtalk_set:upgrade(
            #{Old => [{a, Old} | Old], String => String, beamtalk_string => Old}
        )
    ).

upgrade_keeps_a_current_term_test() ->
    Term = [#{a => set(lists:seq(1, 40))}, {set([1, 1.0])}, 1.5, <<"b">> | tail],
    ?assert(erts_debug:same(Term, beamtalk_set:upgrade(Term))).

upgrade_leaves_a_map_that_only_has_the_tag_test() ->
    Forged = [#{?BT_CLASS_TAG_KEY => 'Set'}, #{?BT_CLASS_TAG_KEY => 'Set', elements => x}],
    Improper = #{?BT_CLASS_TAG_KEY => 'Set', elements => [1 | 2]},
    ?assertEqual([Improper | Forged], beamtalk_set:upgrade([Improper | Forged])),
    ?assertEqual([[], []], [beamtalk_set:elements(F) || F <- Forged]).

portable_is_the_old_form_test() ->
    Inner = set(lists:seq(1, 40)),
    Term = {x, [set([Inner, 1])]},
    {x, [#{elements := Elements}]} = beamtalk_set:portable(Term),
    ?assertEqual([1, #{?BT_CLASS_TAG_KEY => 'Set', elements => lists:seq(1, 40)}], Elements),
    ?assertEqual(Term, beamtalk_set:upgrade(beamtalk_set:portable(Term))).

%% An older node stops its search at the first greater element, so the elements of
%% the outer Set must be in order after the inner ones were converted.
portable_sorts_again_test_() ->
    [
        ?_test(begin
            #{elements := Elements} = beamtalk_set:portable(set(Inner)),
            ?assertEqual(lists:sort(Elements), Elements),
            ?assertEqual([], Elements -- [beamtalk_set:portable(E) || E <- Inner])
        end)
     || Inner <- [
            %% A tuple compares by size first, a list by its first element.
            [set(lists:seq(1, 33)), set(lists:seq(0, 39))],
            %% A tuple comes before every list.
            [set(lists:seq(1, 40)), set([0])],
            [{set(lists:seq(1, 33))}, {set(lists:seq(0, 39))}]
        ]
    ].

%%% ============================================================================
%%% Another node (the wire codec)
%%% ============================================================================

wire_sends_the_form_an_older_node_reads_test() ->
    Large = lists:seq(1, 40),
    {ok, [#{elements := Sent}]} = beamtalk_wire:encode([set(Large)]),
    ?assertEqual(Large, Sent).

wire_sends_nested_sets_in_order_test() ->
    Inner = [set(lists:seq(1, 33)), set(lists:seq(0, 39))],
    {ok, #{elements := Sent} = Wire} = beamtalk_wire:encode(set(Inner)),
    ?assertEqual([old_form(lists:seq(0, 39)), old_form(lists:seq(1, 33))], Sent),
    ?assertEqual({ok, set(Inner)}, beamtalk_wire:decode(Wire)).

wire_receives_the_old_form_test() ->
    Large = lists:seq(1, 40),
    ?assertEqual({ok, [set(Large)]}, beamtalk_wire:decode([old_form(Large)])),
    ?assertEqual({ok, set([1, 1.0])}, beamtalk_wire:decode(old_form([1.0, 1]))).

%% The envelope of a Set held in a field of a `Value`, as nodes before 0.10.0 build it.
wire_envelope_test() ->
    Large = lists:seq(1, 40),
    Envelope = {beamtalk_shape, 'Set', 1, #{elements => Large}},
    ?assertEqual({ok, Envelope}, beamtalk_shape_migration:pack_wire(set(Large))),
    ?assertEqual({ok, set(Large)}, beamtalk_shape_migration:unpack_strict(Envelope)),
    ?assertEqual({ok, set(Large)}, beamtalk_wire:decode(Envelope)).

%%% ============================================================================
%%% The form is not shown
%%% ============================================================================

large_set_is_shown_as_a_small_one_test() ->
    Set = set(lists:seq(1, 40)),
    Printed = beamtalk_primitive:print_string(Set),
    ?assertMatch(<<"Set(1, 2, 3, ", _/binary>>, Printed),
    ?assertEqual(<<"40)">>, binary:part(Printed, byte_size(Printed) - 3, 3)),
    Error = beamtalk_error:new(error, 'Object'),
    Signalled = Error#beamtalk_error{details = #{signal_reason => Set}},
    ?assertMatch({_, _}, binary:match(beamtalk_error:format(Signalled), <<"Set(1, 2, 3, ">>)).

a_set_has_no_fields_test() ->
    Set = set([1, 2]),
    ?assertEqual([], beamtalk_reflection:field_names(Set)),
    ?assertNot(beamtalk_reflection:has_field(elements, Set)),
    ?assertBtError(
        immutable_value, 'Set', 'fieldAt:', beamtalk_reflection:read_field(elements, Set)
    ),
    ?assertBtError(
        immutable_value, 'Set', 'fieldAt:put:', beamtalk_reflection:write_field(elements, [], Set)
    ),
    ?assertBtError(
        immutable_value, 'Set', 'clearField:', beamtalk_reflection:clear_field(elements, Set)
    ).

redaction_reaches_the_elements_of_a_large_set_test() ->
    Hidden = #{secret => x},
    Set = set([Hidden | lists:seq(1, 40)]),
    Redacted = beamtalk_value_redaction:redact(Set, 5),
    ?assertMatch(<<"Set(", _/binary>>, beamtalk_primitive:print_string(Redacted)).

%%% ============================================================================
%%% Helpers
%%% ============================================================================

set(List) -> beamtalk_set:from_list(List).

stored(#{elements := Elements}) -> Elements.

%% As built before 0.10.0: always a list, `==` elements in the order they came in.
old_form(List) ->
    #{?BT_CLASS_TAG_KEY => 'Set', elements => lists:sort(model(List))}.

%% No duplicates, by `=:=`.
model(List) ->
    maps:keys(maps:from_keys(List, [])).

same_elements(Model, Set) ->
    Elements = beamtalk_set:as_list(Set),
    ?assertEqual(length(Model), length(Elements)),
    ?assert(maps:from_keys(Model, []) =:= maps:from_keys(Elements, [])).

%% `?assertEqual/2` compares with `=:=`.
same_set(Expected, Got) ->
    ?assertEqual(Expected, Got).

large_is_current(Set) ->
    case beamtalk_set:size(Set) > 32 of
        true -> ?assert(Set =:= set(beamtalk_set:as_list(Set)));
        false -> ok
    end.

visited(Set) ->
    Self = self(),
    Ref = make_ref(),
    nil = beamtalk_set:do(Set, fun(E) -> Self ! {Ref, E} end),
    received(Ref).

received(Ref) ->
    receive
        {Ref, E} -> [E | received(Ref)]
    after 0 -> []
    end.

shuffle(List) ->
    [X || {_, X} <- lists:sort([{rand:uniform(), X} || X <- List])].

for_all(Property) ->
    [run_case(Property, Seed) || Seed <- lists:seq(1, ?CASES)],
    ok.

run_case(Property, Seed) ->
    _ = rand:seed(exsss, {7010, 7010, Seed}),
    Max = 1 + Seed rem 120,
    As = elements(Max),
    Bs = elements(Max),
    try
        Property(As, Bs, element(2))
    catch
        Class:Reason:Stack ->
            erlang:raise(Class, {failed_with_seed, Seed, Reason}, Stack)
    end.

elements(Max) ->
    [element(2) || _ <- lists:seq(1, rand:uniform(Max + 1) - 1)].

element(Depth) ->
    N = rand:uniform(12),
    case rand:uniform(8) of
        1 -> N;
        2 -> float(N);
        3 -> {number(3), number(2)};
        4 -> [number(5)];
        5 -> lists:nth(N, [a, b, c, d, e, f, g, h, i, j, k, l]);
        6 -> {beamtalk_string, integer_to_binary(rand:uniform(60))};
        7 -> rand:uniform(200);
        8 when Depth =:= 0 -> <<N>>;
        8 -> set([element(Depth - 1) || _ <- lists:seq(1, rand:uniform(4) - 1)])
    end.

number(Max) ->
    N = rand:uniform(Max),
    case rand:uniform(2) of
        1 -> N;
        2 -> float(N)
    end.
