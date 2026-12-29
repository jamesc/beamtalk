%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_hierarchy_docs_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
Unit tests for beamtalk_hierarchy_docs (coverage improvement).

Covers all four public functions:

- `metaclass_method_doc/1` — pure pattern match, all four clauses including
  the previously uncovered `<<"spawnWith:">>` clause.
- `find_defining_class/2` — the root-class (no superclass),
  unregistered-superclass terminal paths, and the `max_depth_exceeded`
  cycle-detection path.
- `find_defining_class_method/2` — same edge paths for the class-side walk.
- `collect_flattened_methods/1` — the root-class path, multi-level
  superclass inheritance chain, and the `max_depth_exceeded` cycle path.

The `metaclass_method_doc/1` tests run without any runtime process.
The hierarchy-walking tests start minimal classes via
`beamtalk_object_class:start/2` in the EUnit fixture setup and stop them
in teardown.
""".

-include_lib("eunit/include/eunit.hrl").

%%% ============================================================================
%%% metaclass_method_doc/1 — pure pattern match, no runtime needed
%%% ============================================================================

metaclass_method_doc_new_test() ->
    ?assertEqual(
        {ok, <<"Create a new instance of the class.">>},
        beamtalk_hierarchy_docs:metaclass_method_doc(<<"new">>)
    ).

metaclass_method_doc_spawn_test() ->
    ?assertEqual(
        {ok, <<"Create a new actor instance. Returns an actor reference.">>},
        beamtalk_hierarchy_docs:metaclass_method_doc(<<"spawn">>)
    ).

metaclass_method_doc_spawn_with_test() ->
    ?assertEqual(
        {ok, <<"Create a new actor with initial state from a Dictionary.">>},
        beamtalk_hierarchy_docs:metaclass_method_doc(<<"spawnWith:">>)
    ).

metaclass_method_doc_unknown_test() ->
    ?assertEqual(not_found, beamtalk_hierarchy_docs:metaclass_method_doc(<<"unknownMethod">>)).

metaclass_method_doc_empty_binary_test() ->
    ?assertEqual(not_found, beamtalk_hierarchy_docs:metaclass_method_doc(<<"">>)).

%%% ============================================================================
%%% Hierarchy-walking tests — require a registered class
%%% ============================================================================

%% Class names unique to this test module to avoid pg/registry collisions.
-define(ROOT_A, 'BT3087HierarchyDocsRootA').
-define(GHOST_B, 'BT3087HierarchyDocsGhostB').
-define(ROOT_C, 'BT3087HierarchyDocsRootC').
-define(GHOST_D, 'BT3087HierarchyDocsGhostD').
-define(ROOT_E, 'BT3087HierarchyDocsRootE').
-define(ROOT_F, 'BT3087HierarchyDocsRootF').
%% Superclass names for inheritance-chain tests:
-define(SUPERCLASS_H, 'BT3087HierarchyDocsSuperH').
-define(SUBCLASS_G, 'BT3087HierarchyDocsSubG').
%% Circular-chain classes for cycle-detection tests:
-define(CYCLE_X, 'BT3087HierarchyDocsCycleX').
-define(CYCLE_Y, 'BT3087HierarchyDocsCycleY').
%% Superclass names that are deliberately never registered:
-define(GHOST_SUPER_1, 'BT3087HierarchyDocsNeverRegistered1').
-define(GHOST_SUPER_2, 'BT3087HierarchyDocsNeverRegistered2').

hierarchy_docs_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(
        {ClassA, ClassB, ClassC, ClassD, _ClassE, _ClassF, _ClassG, _ClassH, ClassX, _ClassY}
    ) ->
        [
            {"find_defining_class: root class (no superclass) returns own name", fun() ->
                ?assertEqual(
                    ?ROOT_A,
                    beamtalk_hierarchy_docs:find_defining_class(ClassA, undefinedSel)
                )
            end},
            {"find_defining_class: unregistered superclass terminates with own name", fun() ->
                ?assertEqual(
                    ?GHOST_B,
                    beamtalk_hierarchy_docs:find_defining_class(ClassB, undefinedSel)
                )
            end},
            {"find_defining_class_method: root class returns own name", fun() ->
                ?assertEqual(
                    ?ROOT_C,
                    beamtalk_hierarchy_docs:find_defining_class_method(
                        ClassC, undefinedClassSel
                    )
                )
            end},
            {"find_defining_class_method: unregistered superclass terminates with own name",
                fun() ->
                    ?assertEqual(
                        ?GHOST_D,
                        beamtalk_hierarchy_docs:find_defining_class_method(
                            ClassD, undefinedClassSel
                        )
                    )
                end},
            {"collect_flattened_methods: root class with no methods returns empty map", fun() ->
                ?assertEqual(
                    #{},
                    beamtalk_hierarchy_docs:collect_flattened_methods(?ROOT_E)
                )
            end},
            {"collect_flattened_methods: root class methods tagged with defining class", fun() ->
                Result = beamtalk_hierarchy_docs:collect_flattened_methods(?ROOT_F),
                ?assertMatch(#{fakeMethod := {?ROOT_F, _}}, Result)
            end},
            {
                "collect_flattened_methods: superclass methods merged and tagged with defining "
                "class",
                fun() ->
                    Result = beamtalk_hierarchy_docs:collect_flattened_methods(
                        ?SUBCLASS_G
                    ),
                    ?assertMatch(
                        #{
                            ownMethod := {?SUBCLASS_G, _},
                            inheritedMethod := {?SUPERCLASS_H, _}
                        },
                        Result
                    )
                end
            },
            {"find_defining_class: cycle detection returns receiver class name", fun() ->
                ?assertEqual(
                    ?CYCLE_X,
                    beamtalk_hierarchy_docs:find_defining_class(ClassX, undefinedSel)
                )
            end},
            {"find_defining_class_method: cycle detection returns receiver class name", fun() ->
                ?assertEqual(
                    ?CYCLE_X,
                    beamtalk_hierarchy_docs:find_defining_class_method(
                        ClassX, undefinedClassSel
                    )
                )
            end},
            {"collect_flattened_methods: cycle detection returns partial accumulated result",
                fun() ->
                    ?assertMatch(
                        #{cycleMethod := {?CYCLE_X, _}},
                        beamtalk_hierarchy_docs:collect_flattened_methods(?CYCLE_X)
                    )
                end}
        ]
    end}.

%%% ====================================================================
%%% Fixture helpers
%%% ====================================================================

setup() ->
    beamtalk_test_boot:registry(),
    ClassA = beamtalk_test_class:start_or_get(?ROOT_A, class_info(?ROOT_A, none, #{}, #{})),
    ClassB = beamtalk_test_class:start_or_get(
        ?GHOST_B, class_info(?GHOST_B, ?GHOST_SUPER_1, #{}, #{})
    ),
    ClassC = beamtalk_test_class:start_or_get(?ROOT_C, class_info(?ROOT_C, none, #{}, #{})),
    ClassD = beamtalk_test_class:start_or_get(
        ?GHOST_D, class_info(?GHOST_D, ?GHOST_SUPER_2, #{}, #{})
    ),
    ClassE = beamtalk_test_class:start_or_get(?ROOT_E, class_info(?ROOT_E, none, #{}, #{})),
    ClassF = beamtalk_test_class:start_or_get(
        ?ROOT_F, class_info(?ROOT_F, none, #{fakeMethod => #{arity => 0}}, #{})
    ),
    %% Inheritance chain: SubG has ownMethod; its superclass SuperH has inheritedMethod.
    ClassH = beamtalk_test_class:start_or_get(
        ?SUPERCLASS_H, class_info(?SUPERCLASS_H, none, #{inheritedMethod => #{arity => 0}}, #{})
    ),
    ClassG = beamtalk_test_class:start_or_get(
        ?SUBCLASS_G, class_info(?SUBCLASS_G, ?SUPERCLASS_H, #{ownMethod => #{arity => 0}}, #{})
    ),
    %% Circular chain: CycleX → CycleY → CycleX → … triggers max_depth_exceeded.
    %% CycleX carries a method so the partial accumulator on cycle is non-empty,
    %% making the collect_flattened_methods cycle-detection assertion non-trivial.
    ClassX = beamtalk_test_class:start_or_get(
        ?CYCLE_X, class_info(?CYCLE_X, none, #{cycleMethod => #{arity => 0}}, #{})
    ),
    ClassY = beamtalk_test_class:start_or_get(?CYCLE_Y, class_info(?CYCLE_Y, ?CYCLE_X, #{}, #{})),
    %% No definition can close the circle (BT-7131).
    ok = beamtalk_test_class_row:put_facts(?CYCLE_X, #{superclass => ?CYCLE_Y}),
    {ClassA, ClassB, ClassC, ClassD, ClassE, ClassF, ClassG, ClassH, ClassX, ClassY}.

teardown({ClassA, ClassB, ClassC, ClassD, ClassE, ClassF, ClassG, ClassH, ClassX, ClassY}) ->
    lists:foreach(fun beamtalk_test_class:stop/1, [
        ClassA, ClassB, ClassC, ClassD, ClassE, ClassF, ClassG, ClassH, ClassX, ClassY
    ]).

class_info(Name, Superclass, InstanceMethods, ClassMethods) ->
    #{
        name => Name,
        superclass => Superclass,
        module => Name,
        instance_methods => InstanceMethods,
        class_methods => ClassMethods,
        fields => []
    }.

%% BT-7396: the modifiers in a help text, from `__method_info__`.
method_tags_test() ->
    Tags = fun beamtalk_hierarchy_docs:method_tags/1,
    ?assertEqual([], Tags(#{})),
    ?assertEqual([], Tags(#{visibility => public, is_sealed => false})),
    ?assertEqual([internal], Tags(#{visibility => internal})),
    ?assertEqual([internal, sealed], Tags(#{is_sealed => true, visibility => internal})),
    ?assertEqual([], Tags(nil)).

%% BT-7429
class_tags_test() ->
    Tags = fun beamtalk_hierarchy_docs:class_tags/1,
    ?assertEqual([], Tags(#{})),
    ?assertEqual([internal], Tags(#{is_internal => true, is_sealed => false})),
    ?assertEqual(
        [protocol, internal, sealed, abstract],
        Tags(#{is_abstract => true, is_sealed => true, is_internal => true, is_protocol => true})
    ).

tags_in_text_test() ->
    ?assertEqual(<<"foo">>, beamtalk_hierarchy_docs:append_tags(<<"foo">>, [])),
    ?assertEqual(
        <<"foo [internal] [sealed]">>,
        beamtalk_hierarchy_docs:append_tags(<<"foo">>, [internal, sealed])
    ),
    ?assertEqual(<<>>, beamtalk_hierarchy_docs:tag_line([])),
    ?assertEqual(<<"\n[internal]">>, beamtalk_hierarchy_docs:tag_line([internal])).
