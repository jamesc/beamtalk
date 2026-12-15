%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_set_tests).

-moduledoc """
Tests for beamtalk_set helper module and compiled
bt@stdlib@set stdlib dispatch.

Tests cover:
- beamtalk_set: tagged map operations using ordsets
- 'bt@stdlib@set':dispatch/3: compiled stdlib dispatch
- 'bt@stdlib@set':has_method/1: method reflection
- beamtalk_primitive:send/3: runtime dispatch integration
- Error handling: type_error, does_not_understand
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% Loading 'bt@stdlib@set' starts class processes with no app to own them (BT-4962).
eunit_wrapper_(Tests) -> beamtalk_test_class_teardown:leak_free(Tests).

%%% ============================================================================
%%% Creation Tests
%%% ============================================================================

new_test() ->
    Set = beamtalk_set:new(),
    ?assertEqual(#{'$beamtalk_class' => 'Set', elements => []}, Set).

from_list_test() ->
    Set = beamtalk_set:from_list([3, 1, 2]),
    %% ordsets sorts elements
    ?assertEqual(#{'$beamtalk_class' => 'Set', elements => [1, 2, 3]}, Set).

from_list_dedup_test() ->
    Set = beamtalk_set:from_list([1, 2, 2, 3, 1]),
    ?assertEqual(#{'$beamtalk_class' => 'Set', elements => [1, 2, 3]}, Set).

from_list_empty_test() ->
    Set = beamtalk_set:from_list([]),
    ?assertEqual(#{'$beamtalk_class' => 'Set', elements => []}, Set).

%%% ============================================================================
%%% Size Tests
%%% ============================================================================

size_empty_test() ->
    Set = beamtalk_set:new(),
    ?assertEqual(0, beamtalk_set:size(Set)).

size_test() ->
    Set = beamtalk_set:from_list([1, 2, 3]),
    ?assertEqual(3, beamtalk_set:size(Set)).

%%% ============================================================================
%%% isEmpty Tests
%%% ============================================================================

is_empty_true_test() ->
    Set = beamtalk_set:new(),
    ?assertEqual(true, beamtalk_set:is_empty(Set)).

is_empty_false_test() ->
    Set = beamtalk_set:from_list([1]),
    ?assertEqual(false, beamtalk_set:is_empty(Set)).

%%% ============================================================================
%%% Membership Tests
%%% ============================================================================

includes_true_test() ->
    Set = beamtalk_set:from_list([1, 2, 3]),
    ?assertEqual(true, beamtalk_set:includes(Set, 2)).

includes_false_test() ->
    Set = beamtalk_set:from_list([1, 2, 3]),
    ?assertEqual(false, beamtalk_set:includes(Set, 5)).

includes_empty_test() ->
    Set = beamtalk_set:new(),
    ?assertEqual(false, beamtalk_set:includes(Set, 1)).

%%% ============================================================================
%%% Add Tests
%%% ============================================================================

add_new_element_test() ->
    Set = beamtalk_set:from_list([1, 2]),
    Result = beamtalk_set:add(Set, 3),
    ?assertEqual(#{'$beamtalk_class' => 'Set', elements => [1, 2, 3]}, Result).

add_existing_element_test() ->
    Set = beamtalk_set:from_list([1, 2, 3]),
    Result = beamtalk_set:add(Set, 2),
    ?assertEqual(#{'$beamtalk_class' => 'Set', elements => [1, 2, 3]}, Result).

add_to_empty_test() ->
    Set = beamtalk_set:new(),
    Result = beamtalk_set:add(Set, 42),
    ?assertEqual(#{'$beamtalk_class' => 'Set', elements => [42]}, Result).

%%% ============================================================================
%%% Remove Tests
%%% ============================================================================

remove_existing_test() ->
    Set = beamtalk_set:from_list([1, 2, 3]),
    Result = beamtalk_set:remove(Set, 2),
    ?assertEqual(#{'$beamtalk_class' => 'Set', elements => [1, 3]}, Result).

remove_nonexistent_test() ->
    Set = beamtalk_set:from_list([1, 2, 3]),
    Result = beamtalk_set:remove(Set, 5),
    ?assertEqual(#{'$beamtalk_class' => 'Set', elements => [1, 2, 3]}, Result).

%%% ============================================================================
%%% Set Operation Tests
%%% ============================================================================

union_test() ->
    A = beamtalk_set:from_list([1, 2, 3]),
    B = beamtalk_set:from_list([3, 4, 5]),
    Result = beamtalk_set:union(A, B),
    ?assertEqual(#{'$beamtalk_class' => 'Set', elements => [1, 2, 3, 4, 5]}, Result).

union_empty_test() ->
    A = beamtalk_set:from_list([1, 2]),
    B = beamtalk_set:new(),
    ?assertEqual(A, beamtalk_set:union(A, B)).

intersection_test() ->
    A = beamtalk_set:from_list([1, 2, 3]),
    B = beamtalk_set:from_list([2, 3, 4]),
    Result = beamtalk_set:intersection(A, B),
    ?assertEqual(#{'$beamtalk_class' => 'Set', elements => [2, 3]}, Result).

intersection_disjoint_test() ->
    A = beamtalk_set:from_list([1, 2]),
    B = beamtalk_set:from_list([3, 4]),
    Result = beamtalk_set:intersection(A, B),
    ?assertEqual(#{'$beamtalk_class' => 'Set', elements => []}, Result).

difference_test() ->
    A = beamtalk_set:from_list([1, 2, 3]),
    B = beamtalk_set:from_list([2, 3, 4]),
    Result = beamtalk_set:difference(A, B),
    ?assertEqual(#{'$beamtalk_class' => 'Set', elements => [1]}, Result).

difference_no_overlap_test() ->
    A = beamtalk_set:from_list([1, 2]),
    B = beamtalk_set:from_list([3, 4]),
    ?assertEqual(A, beamtalk_set:difference(A, B)).

%%% ============================================================================
%%% Predicate Tests
%%% ============================================================================

is_subset_of_true_test() ->
    A = beamtalk_set:from_list([1, 2]),
    B = beamtalk_set:from_list([1, 2, 3]),
    ?assertEqual(true, beamtalk_set:is_subset_of(A, B)).

is_subset_of_false_test() ->
    A = beamtalk_set:from_list([1, 2, 4]),
    B = beamtalk_set:from_list([1, 2, 3]),
    ?assertEqual(false, beamtalk_set:is_subset_of(A, B)).

is_subset_of_equal_test() ->
    A = beamtalk_set:from_list([1, 2, 3]),
    B = beamtalk_set:from_list([1, 2, 3]),
    ?assertEqual(true, beamtalk_set:is_subset_of(A, B)).

is_subset_of_empty_test() ->
    A = beamtalk_set:new(),
    B = beamtalk_set:from_list([1, 2]),
    ?assertEqual(true, beamtalk_set:is_subset_of(A, B)).

%%% ============================================================================
%%% Conversion Tests
%%% ============================================================================

as_list_test() ->
    Set = beamtalk_set:from_list([3, 1, 2]),
    ?assertEqual([1, 2, 3], beamtalk_set:as_list(Set)).

as_list_empty_test() ->
    Set = beamtalk_set:new(),
    ?assertEqual([], beamtalk_set:as_list(Set)).

%%% ============================================================================
%%% Iteration Tests
%%% ============================================================================

do_test() ->
    Set = beamtalk_set:from_list([1, 2, 3]),
    Ref = make_ref(),
    put(Ref, []),
    beamtalk_set:do(Set, fun(E) -> put(Ref, [E | get(Ref)]) end),
    ?assertEqual([3, 2, 1], get(Ref)).

do_returns_nil_test() ->
    Set = beamtalk_set:from_list([1]),
    ?assertEqual(nil, beamtalk_set:do(Set, fun(_) -> ok end)).

%%% ============================================================================
%%% Compiled bt@stdlib@set dispatch/3
%%% ============================================================================

set_dispatch_class_test() ->
    Set = beamtalk_set:from_list([1, 2]),
    ?assertEqual('Set', 'bt@stdlib@set':dispatch('class', [], Set)).

set_dispatch_class_empty_test() ->
    Set = beamtalk_set:new(),
    ?assertEqual('Set', 'bt@stdlib@set':dispatch('class', [], Set)).

set_dispatch_size_test() ->
    Set = beamtalk_set:from_list([1, 2, 3]),
    ?assertEqual(3, 'bt@stdlib@set':dispatch('size', [], Set)).

set_dispatch_includes_test() ->
    Set = beamtalk_set:from_list([1, 2, 3]),
    ?assertEqual(true, 'bt@stdlib@set':dispatch('includes:', [2], Set)),
    ?assertEqual(false, 'bt@stdlib@set':dispatch('includes:', [5], Set)).

set_dispatch_add_test() ->
    Set = beamtalk_set:from_list([1, 2]),
    Result = 'bt@stdlib@set':dispatch('add:', [3], Set),
    ?assertEqual(true, beamtalk_set:includes(Result, 3)).

set_dispatch_remove_test() ->
    Set = beamtalk_set:from_list([1, 2, 3]),
    Result = 'bt@stdlib@set':dispatch('remove:', [2], Set),
    ?assertEqual(false, beamtalk_set:includes(Result, 2)).

set_dispatch_union_test() ->
    A = beamtalk_set:from_list([1, 2]),
    B = beamtalk_set:from_list([2, 3]),
    Result = 'bt@stdlib@set':dispatch('union:', [B], A),
    ?assertEqual(3, beamtalk_set:size(Result)).

set_dispatch_asList_test() ->
    Set = beamtalk_set:from_list([3, 1, 2]),
    ?assertEqual([1, 2, 3], 'bt@stdlib@set':dispatch('asList', [], Set)).

%%% ============================================================================
%%% Compiled bt@stdlib@set has_method/1
%%% ============================================================================

set_responds_to_test() ->
    ?assertEqual(true, 'bt@stdlib@set':has_method('class')),
    ?assertEqual(true, 'bt@stdlib@set':has_method('size')),
    ?assertEqual(true, 'bt@stdlib@set':has_method('isEmpty')),
    ?assertEqual(true, 'bt@stdlib@set':has_method('includes:')),
    ?assertEqual(true, 'bt@stdlib@set':has_method('add:')),
    ?assertEqual(true, 'bt@stdlib@set':has_method('remove:')),
    ?assertEqual(true, 'bt@stdlib@set':has_method('union:')),
    ?assertEqual(true, 'bt@stdlib@set':has_method('intersection:')),
    ?assertEqual(true, 'bt@stdlib@set':has_method('difference:')),
    ?assertEqual(true, 'bt@stdlib@set':has_method('isSubsetOf:')),
    ?assertEqual(true, 'bt@stdlib@set':has_method('asList')),
    ?assertEqual(true, 'bt@stdlib@set':has_method('fromList:')),
    ?assertEqual(true, 'bt@stdlib@set':has_method('do:')),
    ?assertEqual(false, 'bt@stdlib@set':has_method('nonExistent')).

%%% ============================================================================
%%% Does Not Understand
%%% ============================================================================

set_does_not_understand_test() ->
    Set = beamtalk_set:from_list([1, 2]),
    ?assertBtError(does_not_understand, 'Set', 'bt@stdlib@set':dispatch('nonExistent', [], Set)).

%%% ============================================================================
%%% Runtime Dispatch Integration (beamtalk_primitive)
%%% ============================================================================

primitive_class_of_test() ->
    Set = beamtalk_set:from_list([1, 2]),
    ?assertEqual('Set', beamtalk_primitive:class_of(Set)).

primitive_send_test() ->
    Set = beamtalk_set:from_list([1, 2, 3]),
    ?assertEqual(3, beamtalk_primitive:send(Set, 'size', [])).

primitive_responds_to_test() ->
    Set = beamtalk_set:from_list([1]),
    ?assertEqual(true, beamtalk_primitive:responds_to(Set, 'size')),
    ?assertEqual(false, beamtalk_primitive:responds_to(Set, 'nonExistent')).

primitive_print_string_test() ->
    Set = beamtalk_set:from_list([1, 2, 3]),
    Result = beamtalk_primitive:print_string(Set),
    ?assertEqual(<<"Set(1, 2, 3)">>, Result).

primitive_print_string_empty_test() ->
    Set = beamtalk_set:new(),
    ?assertEqual(<<"Set()">>, beamtalk_primitive:print_string(Set)).

%%% ============================================================================
%%% Type Error Tests
%%% ============================================================================

from_list_type_error_test() ->
    ?assertBtError(type_error, 'Set', 'fromList:', beamtalk_set:from_list(42)).

union_type_error_test() ->
    Set = beamtalk_set:from_list([1, 2]),
    ?assertBtError(type_error, 'Set', 'union:', beamtalk_set:union(Set, not_a_set)).

intersection_type_error_test() ->
    Set = beamtalk_set:from_list([1, 2]),
    ?assertBtError(type_error, 'Set', 'intersection:', beamtalk_set:intersection(Set, 42)).

difference_type_error_test() ->
    Set = beamtalk_set:from_list([1, 2]),
    ?assertBtError(type_error, 'Set', 'difference:', beamtalk_set:difference(Set, 42)).

is_subset_of_type_error_test() ->
    Set = beamtalk_set:from_list([1, 2]),
    ?assertBtError(type_error, 'Set', 'isSubsetOf:', beamtalk_set:is_subset_of(Set, 42)).

%% BT-6211 (ADR 0160 decision 4): the one wording, naming the selector the user called.
set_algebra_type_error_wording_test_() ->
    Set = beamtalk_set:from_list([1, 2]),
    [
        {atom_to_list(Selector), fun() ->
            Error =
                try
                    Op(Set, 42),
                    no_error
                catch
                    error:#{error := E} -> E
                end,
            ?assertMatch(
                #beamtalk_error{
                    kind = type_error,
                    class = 'Set',
                    selector = Selector,
                    details = #{
                        argument := 1,
                        parameter := other,
                        expected := 'Set',
                        actual := 'Integer'
                    }
                },
                Error
            ),
            ?assertEqual(
                iolist_to_binary(
                    io_lib:format("Argument 1 of '~ts' on Set expects Set, got Integer", [Selector])
                ),
                element(2, Error#beamtalk_error.message)
            )
        end}
     || {Selector, Op} <- [
            {'union:', fun beamtalk_set:union/2},
            {'intersection:', fun beamtalk_set:intersection/2},
            {'difference:', fun beamtalk_set:difference/2},
            {'isSubsetOf:', fun beamtalk_set:is_subset_of/2}
        ]
    ].

do_type_error_test() ->
    Set = beamtalk_set:from_list([1]),
    ?assertBtError(type_error, 'Set', 'do:', beamtalk_set:do(Set, not_a_function)).

%%% ============================================================================
%%% Merge-based set operations, mixed `==` runs
%%% ============================================================================
%%%
%%% `intersection/2`, `difference/2` and `is_subset_of/2` walk two term-order
%%% sorted lists in step. An integer and a float of equal value share an order
%%% position, so neither list can be advanced on an order tie alone — those
%%% cases fall back to a bounded probe of the tied run. `set_test.bt` covers
%%% fully-disjoint int-vs-float sets; these pin the harder shape, where one set
%%% holds *both* members of a tied run.

s(L) -> beamtalk_set:from_list(L).
al(S) -> beamtalk_set:as_list(S).

intersection_plain_test() ->
    ?assertEqual([2, 3], al(beamtalk_set:intersection(s([1, 2, 3]), s([2, 3, 4])))),
    ?assertEqual([], al(beamtalk_set:intersection(s([1, 2]), s([3, 4])))).

intersection_int_float_disjoint_test() ->
    %% Every element ties on order, none is `=:=`, so the result is empty.
    ?assertEqual([], al(beamtalk_set:intersection(s([1, 2]), s([1.0, 2.0])))).

intersection_mixed_run_test() ->
    %% Left holds both members of the tied run; only the float is shared.
    ?assertEqual([1.0], al(beamtalk_set:intersection(s([1, 1.0]), s([1.0])))),
    ?assertEqual([1], al(beamtalk_set:intersection(s([1, 1.0]), s([1])))),
    ?assertEqual([1, 1.0], al(beamtalk_set:intersection(s([1, 1.0]), s([1, 1.0])))).

difference_plain_test() ->
    ?assertEqual([1, 3], al(beamtalk_set:difference(s([1, 2, 3]), s([2])))),
    ?assertEqual([1, 2], al(beamtalk_set:difference(s([1, 2]), s([])))),
    ?assertEqual([], al(beamtalk_set:difference(s([]), s([1])))).

difference_mixed_run_test() ->
    %% Removing the integer must leave the float, and vice versa.
    ?assertEqual([1.0], al(beamtalk_set:difference(s([1, 1.0]), s([1])))),
    ?assertEqual([1], al(beamtalk_set:difference(s([1, 1.0]), s([1.0])))),
    ?assertEqual([1, 1.0], al(beamtalk_set:difference(s([1, 1.0]), s([2])))).

is_subset_of_plain_test() ->
    ?assert(beamtalk_set:is_subset_of(s([1, 2]), s([1, 2, 3]))),
    ?assert(beamtalk_set:is_subset_of(s([]), s([1]))),
    ?assertNot(beamtalk_set:is_subset_of(s([3]), s([1, 2]))),
    ?assertNot(beamtalk_set:is_subset_of(s([1]), s([]))).

is_subset_of_mixed_run_test() ->
    %% An order tie is not membership — 1 is not in {1.0}.
    ?assertNot(beamtalk_set:is_subset_of(s([1]), s([1.0]))),
    ?assertNot(beamtalk_set:is_subset_of(s([1.0]), s([1]))),
    ?assert(beamtalk_set:is_subset_of(s([1.0]), s([1, 1.0]))),
    ?assert(beamtalk_set:is_subset_of(s([1]), s([1, 1.0]))),
    ?assertNot(beamtalk_set:is_subset_of(s([1, 1.0]), s([1]))).

set_operations_stay_sorted_and_unique_test() ->
    ?assertEqual([1, 2, 3, 4], al(beamtalk_set:union(s([3, 1]), s([4, 2, 1])))),
    ?assertEqual([1, 1.0], al(beamtalk_set:union(s([1]), s([1.0])))).
