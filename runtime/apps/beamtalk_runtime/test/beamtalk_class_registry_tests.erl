%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_class_registry_tests).

-moduledoc """
EUnit tests for beamtalk_class_registry.

Tests class lookup, hierarchy queries, process group management,
and class object identity functions.
""".
-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% Codegen writes a class's metaclass tag and its class objects as constants
%% (`util::metaclass_tag`, `class_object_tuple_doc` in beamtalk-codegen). The
%% shared fixture is the single source both sides are pinned to; the Rust side
%% asserts the identical cases in `util::tests::class_names_match_shared_fixture`.
class_names_match_shared_fixture_test() ->
    Cases = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "class_object_conformance.json"
    ]),
    ?assert(length(Cases) > 0),
    lists:foreach(
        fun(
            #{
                <<"class">> := Class,
                <<"tag">> := Tag,
                <<"class_object">> := ClassObject,
                <<"metaclass_object">> := MetaclassObject
            }
        ) ->
            Name = binary_to_atom(Class, utf8),
            ?assertEqual(
                binary_to_atom(Tag, utf8), beamtalk_class_registry:class_object_tag(Name)
            ),
            %% The class and metaclass objects: the terms a literal compiles to (ADR 0167 §2).
            ToTuple = fun(Atoms) -> list_to_tuple([binary_to_atom(A, utf8) || A <- Atoms]) end,
            ?assertEqual(ToTuple(ClassObject), beamtalk_class_object:new(Name)),
            ?assertEqual(ToTuple(MetaclassObject), beamtalk_class_object:new_meta(Name)),
            ?assert(beamtalk_class_object:is_class(ToTuple(ClassObject))),
            ?assert(beamtalk_class_object:is_metaclass(ToTuple(MetaclassObject)))
        end,
        Cases
    ).

%%% ============================================================================
%%% class_object_tag tests
%%% ============================================================================

class_object_tag_test() ->
    ?assertEqual('Point class', beamtalk_class_registry:class_object_tag('Point')).

class_object_tag_object_test() ->
    ?assertEqual('Object class', beamtalk_class_registry:class_object_tag('Object')).

%%% ============================================================================
%%% class_side_key_parse tests (the one reader of the opaque `'Foo class'` key)
%%% ============================================================================

class_side_key_parse_atom_test() ->
    ?assertEqual(
        {'Integer', true}, beamtalk_class_registry:class_side_key_parse('Integer class')
    ),
    ?assertEqual({'Object', true}, beamtalk_class_registry:class_side_key_parse('Object class')),
    ?assertEqual({'Integer', false}, beamtalk_class_registry:class_side_key_parse('Integer')),
    ?assertEqual({ab, false}, beamtalk_class_registry:class_side_key_parse(ab)).

class_side_key_parse_binary_test() ->
    ?assertEqual(
        {'Integer', true}, beamtalk_class_registry:class_side_key_parse(<<"Integer class">>)
    ),
    ?assertEqual(
        {'Integer', false}, beamtalk_class_registry:class_side_key_parse(<<"Integer">>)
    ),
    %% An unknown name is `error`: a binary never mints an atom.
    ?assertEqual(
        error,
        beamtalk_class_registry:class_side_key_parse(<<"Bt5939NeverInterned class">>)
    ).

%% BT-4265: pin the boundaries (the suffix alone, one byte short, the suffix
%% mid-name).
class_side_key_parse_boundaries_test() ->
    ?assertEqual({' class', false}, beamtalk_class_registry:class_side_key_parse(' class')),
    ?assertEqual({class, false}, beamtalk_class_registry:class_side_key_parse(class)),
    ?assertEqual(
        {'Foo classy', false}, beamtalk_class_registry:class_side_key_parse('Foo classy')
    ),
    ?assertEqual({'Metaclass', false}, beamtalk_class_registry:class_side_key_parse('Metaclass')).

%%% ============================================================================
%%% class object predicate tests (formerly `is_class_object/1`)
%%% ============================================================================

class_object_predicate_true_test() ->
    Obj = {?BT_CLASS_OBJECT_TAG, 'Counter'},
    ?assertEqual(true, beamtalk_class_object:is_class(Obj)).

class_object_predicate_false_instance_test() ->
    Obj = {beamtalk_object, 'Counter', counter, self()},
    ?assertEqual(false, beamtalk_class_object:is_class(Obj)).

class_object_predicate_non_tuple_test() ->
    ?assertEqual(false, beamtalk_class_object:is_class(42)).

class_object_predicate_wrong_tuple_test() ->
    ?assertEqual(false, beamtalk_class_object:is_class({wrong, tuple})).

%%% ============================================================================
%%% ensure_pg_started tests
%%% ============================================================================

ensure_pg_started_test() ->
    ?assertEqual(ok, beamtalk_class_registry:ensure_pg_started()),
    %% Calling again should also succeed (idempotent)
    ?assertEqual(ok, beamtalk_class_registry:ensure_pg_started()).

%%% ============================================================================
%%% beamtalk_class_metadata:new/0 tests
%%% ============================================================================

class_metadata_new_test_() ->
    {setup, fun beamtalk_test_class_row:save_metadata_rows/0,
        fun beamtalk_test_class_row:restore_metadata_rows/1, fun() ->
            ?assertEqual(ok, beamtalk_class_metadata:new()),
            ?assertNotEqual(undefined, ets:info(beamtalk_class_metadata)),
            %% Idempotent
            ?assertEqual(ok, beamtalk_class_metadata:new())
        end}.

%%% ============================================================================
%%% class_name_for_module / module_to_class_map (BT-4892: memoised, O(1))
%%% ============================================================================

module_to_class_lookup_test_() ->
    {setup,
        fun() ->
            beamtalk_class_metadata:new(),
            Saved = beamtalk_test_class_row:snapshot_tables(),
            beamtalk_test_class_row:drop_rows(),
            Saved
        end,
        fun(Saved) ->
            %% The test inserts write subclass edges too; restore the index.
            beamtalk_test_class_row:restore_tables(Saved)
        end,
        [
            {"known and unknown modules", fun() ->
                beamtalk_test_class_row:insert('BT4892A', bt4892_mod_a, [], 'Object', false),
                ?assertEqual(
                    {ok, 'BT4892A'}, beamtalk_class_registry:class_name_for_module(bt4892_mod_a)
                ),
                ?assertEqual(not_found, beamtalk_class_registry:class_name_for_module(bt4892_nope)),
                ?assertEqual(not_found, beamtalk_class_registry:class_name_for_module("string"))
            end},
            {"the map is served from the cache until a class write", fun() ->
                beamtalk_test_class_row:insert('BT4892B', bt4892_mod_b, [], 'Object', false),
                Map = beamtalk_class_registry:module_to_class_map(),
                ?assertEqual('BT4892B', maps:get(bt4892_mod_b, Map)),
                Gen = beamtalk_class_derived_cache:generation(),
                %% A raw row wipe bypasses the metadata API, so it does not
                %% flush the cache: the memoised map is still served. Skip the
                %% check if another process (a class from an earlier test
                %% terminating late) flushed the cache in between.
                beamtalk_test_class_row:drop_rows(),
                Map2 = beamtalk_class_registry:module_to_class_map(),
                %% Checked after the fetch: an unchanged generation means the
                %% fetch hit the entry stored at `Gen`.
                case beamtalk_class_derived_cache:generation() of
                    Gen -> ?assertEqual(Map, Map2);
                    _ -> ok
                end
            end},
            {"insert, module change and delete are seen on the next call", fun() ->
                beamtalk_class_derived_cache:invalidate(),
                beamtalk_test_class_row:insert('BT4892C', bt4892_mod_c1, [], 'Object', false),
                ?assertEqual(
                    {ok, 'BT4892C'}, beamtalk_class_registry:class_name_for_module(bt4892_mod_c1)
                ),
                %% A reload moving the class to another module.
                beamtalk_test_class_row:merge_identity(
                    'BT4892C', bt4892_mod_c2, [], 'Object', false
                ),
                ?assertEqual(
                    not_found, beamtalk_class_registry:class_name_for_module(bt4892_mod_c1)
                ),
                ?assertEqual(
                    {ok, 'BT4892C'}, beamtalk_class_registry:class_name_for_module(bt4892_mod_c2)
                ),
                beamtalk_test_class_row:delete('BT4892C'),
                ?assertEqual(
                    not_found, beamtalk_class_registry:class_name_for_module(bt4892_mod_c2)
                )
            end}
        ]}.

%%% ============================================================================
%%% inherits_from tests
%%% ============================================================================

inherits_from_test_() ->
    {setup,
        fun() ->
            beamtalk_class_metadata:new(),
            Saved = beamtalk_test_class_row:snapshot_tables(),
            beamtalk_test_class_row:drop_rows(),
            beamtalk_test_class_row:insert('Object', undefined, undefined, none, undefined),
            beamtalk_test_class_row:insert('Actor', undefined, undefined, 'Object', undefined),
            beamtalk_test_class_row:insert('Counter', undefined, undefined, 'Actor', undefined),
            Saved
        end,
        fun(Saved) ->
            beamtalk_test_class_row:restore_tables(Saved)
        end,
        [
            {"same class", fun() ->
                ?assertEqual(true, beamtalk_class_registry:inherits_from('Counter', 'Counter'))
            end},
            {"direct parent", fun() ->
                ?assertEqual(true, beamtalk_class_registry:inherits_from('Counter', 'Actor'))
            end},
            {"grandparent", fun() ->
                ?assertEqual(true, beamtalk_class_registry:inherits_from('Counter', 'Object'))
            end},
            {"not related", fun() ->
                ?assertEqual(false, beamtalk_class_registry:inherits_from('Object', 'Counter'))
            end},
            {"none ancestor", fun() ->
                ?assertEqual(false, beamtalk_class_registry:inherits_from(none, 'Object'))
            end},
            {"unknown class", fun() ->
                ?assertEqual(false, beamtalk_class_registry:inherits_from('Unknown', 'Object'))
            end}
        ]}.

%%% ============================================================================
%%% direct_subclasses tests
%%% ============================================================================

direct_subclasses_test_() ->
    {setup,
        fun() ->
            beamtalk_class_metadata:new(),
            Saved = beamtalk_test_class_row:snapshot_tables(),
            %% direct_subclasses/1 reads beamtalk_class_subclass_index,
            %% a table separate from beamtalk_class_metadata. Wiping only the main
            %% table (as before) leaves this test's real, currently-loaded classes
            %% still indexed, so 'Object'/'Actor' would resolve to their genuine
            %% subclasses instead of this fixture's synthetic ones — must be
            %% cleared/restored in lockstep with the main table.
            beamtalk_test_class_row:drop_rows(),
            ets:delete_all_objects(beamtalk_class_subclass_index),
            beamtalk_test_class_row:insert('Object', undefined, undefined, none, undefined),
            beamtalk_test_class_row:insert('Actor', undefined, undefined, 'Object', undefined),
            beamtalk_test_class_row:insert('Counter', undefined, undefined, 'Actor', undefined),
            beamtalk_test_class_row:insert('Timer', undefined, undefined, 'Actor', undefined),
            Saved
        end,
        fun(Saved) ->
            beamtalk_test_class_row:restore_tables(Saved)
        end,
        [
            {"direct children of Actor", fun() ->
                Result = beamtalk_class_registry:direct_subclasses('Actor'),
                ?assertEqual(['Counter', 'Timer'], Result)
            end},
            {"direct children of Object", fun() ->
                ?assertEqual(['Actor'], beamtalk_class_registry:direct_subclasses('Object'))
            end},
            {"leaf class has no children", fun() ->
                ?assertEqual([], beamtalk_class_registry:direct_subclasses('Counter'))
            end},
            {"unknown class", fun() ->
                ?assertEqual([], beamtalk_class_registry:direct_subclasses('Unknown'))
            end}
        ]}.

%%% ============================================================================
%%% all_subclasses tests
%%% ============================================================================

all_subclasses_test_() ->
    {setup,
        fun() ->
            beamtalk_class_metadata:new(),
            Saved = beamtalk_test_class_row:snapshot_tables(),
            %% See direct_subclasses_test_/0's setup for why the
            %% subclass index must be cleared/restored alongside the main table.
            beamtalk_test_class_row:drop_rows(),
            ets:delete_all_objects(beamtalk_class_subclass_index),
            beamtalk_test_class_row:insert('Object', undefined, undefined, none, undefined),
            beamtalk_test_class_row:insert('Actor', undefined, undefined, 'Object', undefined),
            beamtalk_test_class_row:insert('Counter', undefined, undefined, 'Actor', undefined),
            beamtalk_test_class_row:insert('Timer', undefined, undefined, 'Actor', undefined),
            Saved
        end,
        fun(Saved) ->
            beamtalk_test_class_row:restore_tables(Saved)
        end,
        [
            {"all subclasses of Object", fun() ->
                Result = beamtalk_class_registry:all_subclasses('Object'),
                ?assertEqual(['Actor', 'Counter', 'Timer'], Result)
            end},
            {"all subclasses of Actor", fun() ->
                Result = beamtalk_class_registry:all_subclasses('Actor'),
                ?assertEqual(['Counter', 'Timer'], Result)
            end},
            {"leaf class has no subclasses", fun() ->
                ?assertEqual([], beamtalk_class_registry:all_subclasses('Counter'))
            end},
            {"a superclass cycle terminates, each class listed once", fun() ->
                beamtalk_test_class_row:insert('CycA', undefined, undefined, 'CycB', undefined),
                beamtalk_test_class_row:insert('CycB', undefined, undefined, 'CycA', undefined),
                ?assertEqual(['CycB'], beamtalk_class_registry:all_subclasses('CycA'))
            end}
        ]}.

%%% ============================================================================
%%% class_exists tests
%%% ============================================================================

class_exists_unregistered_test() ->
    ?assertNot(beamtalk_class_registry:class_exists('NonExistentClass12345')).

%%% ============================================================================
%%% all_class_names tests
%%% ============================================================================

%% One name per class row, from the definition of the class to its removal.
all_class_names_test() ->
    beamtalk_class_registry:ensure_pg_started(),
    Name = beamtalk_test_unique:atom("AllClassNames"),
    Listed = fun() -> [N || N <- beamtalk_class_registry:all_class_names(), N =:= Name] end,
    ?assertEqual([], Listed()),
    Name = beamtalk_test_class:start(Name, #{superclass => none}),
    ?assertEqual([Name], Listed()),
    ok = beamtalk_test_class:stop(Name),
    ?assertEqual([], Listed()).

%%% ============================================================================
%%% live_class_entries tests
%%% ============================================================================

live_class_entries_test_() ->
    {setup,
        fun() ->
            beamtalk_class_registry:ensure_pg_started(),
            ClassInfo = #{superclass => none, methods => #{}, class_methods => #{}},
            beamtalk_test_class:start('LiveEntriesTestClass1090', ClassInfo)
        end,
        fun beamtalk_test_class:stop/1, [
            {"returns a list", fun() ->
                Result = beamtalk_class_registry:live_class_entries(),
                ?assert(is_list(Result))
            end},
            {"entries are {Name, Module} tuples", fun() ->
                Result = beamtalk_class_registry:live_class_entries(),
                lists:foreach(
                    fun({Name, Mod}) ->
                        ?assert(is_atom(Name)),
                        ?assert(is_atom(Mod))
                    end,
                    Result
                )
            end},
            {"includes the started class", fun() ->
                Result = beamtalk_class_registry:live_class_entries(),
                Names = [Name || {Name, _Mod} <- Result],
                ?assert(lists:member('LiveEntriesTestClass1090', Names))
            end}
        ]}.

%%% ============================================================================
%%% backing-module reverse index tests
%%% ============================================================================

meta_backing_module_test_() ->
    [
        {"a real atom is returned as-is", fun() ->
            ?assertEqual(
                bt_native_mod,
                beamtalk_class_registry:meta_backing_module(#{backing_module => bt_native_mod})
            )
        end},
        {"a missing backing_module key is none", fun() ->
            ?assertEqual(none, beamtalk_class_registry:meta_backing_module(#{}))
        end},
        {"an explicit `none` value is none", fun() ->
            ?assertEqual(
                none, beamtalk_class_registry:meta_backing_module(#{backing_module => none})
            )
        end},
        {"an explicit `undefined` value is none", fun() ->
            ?assertEqual(
                none, beamtalk_class_registry:meta_backing_module(#{backing_module => undefined})
            )
        end},
        {"a non-atom value is none", fun() ->
            ?assertEqual(
                none, beamtalk_class_registry:meta_backing_module(#{backing_module => "lists"})
            )
        end}
    ].

%% A class started through the normal lifecycle (init/1) with a `meta` map
%% carrying `backing_module` shows up in the reverse index (write side); a
%% class with no backing module never does. Passing `meta` directly in
%% ClassInfo (rather than compiling a fake module) exercises the exact same
%% code path init/1 uses for a real ADR 0056 `native:` facade, since init/1
%% only consults `Module:'__beamtalk_meta'()` when `meta` is absent.
backing_module_index_lifecycle_test_() ->
    {setup,
        fun() ->
            beamtalk_class_metadata:new()
        end,
        fun(_) -> ok end, [
            {"native-backed class appears under its backing module", fun() ->
                Class = 'BackingIndexLifecycle2736',
                Backing = bt_backing_lifecycle_2736,
                ?assertNot(
                    lists:member(Class, beamtalk_class_metadata:classes_backing_module(Backing))
                ),
                ClassInfo = #{
                    superclass => none,
                    methods => #{},
                    class_methods => #{},
                    meta => #{backing_module => Backing}
                },
                ClassRef = beamtalk_test_class:start(Class, ClassInfo),
                ?assert(
                    lists:member(Class, beamtalk_class_metadata:classes_backing_module(Backing))
                ),
                ok = beamtalk_test_class:stop(ClassRef),
                ?assertNot(
                    lists:member(Class, beamtalk_class_metadata:classes_backing_module(Backing))
                )
            end},
            {"a class with no backing module is never indexed", fun() ->
                Class = 'BackingIndexNoNative2736',
                ClassInfo = #{superclass => none, methods => #{}, class_methods => #{}},
                ClassRef = beamtalk_test_class:start(Class, ClassInfo),
                try
                    %% There is no module-less "none" bucket to check membership
                    %% against directly; instead confirm the class never appears
                    %% under a module name it was never given.
                    ?assertNot(
                        lists:member(
                            Class,
                            beamtalk_class_metadata:classes_backing_module(
                                bt_backing_never_assigned_2736
                            )
                        )
                    )
                after
                    beamtalk_test_class:stop(ClassRef)
                end
            end},
            {"reload to a new backing module moves the class, not duplicates it", fun() ->
                Class = 'BackingIndexReload2736',
                OldBacking = bt_backing_reload_old_2736,
                NewBacking = bt_backing_reload_new_2736,
                ClassInfo = #{
                    superclass => none,
                    methods => #{},
                    class_methods => #{},
                    meta => #{backing_module => OldBacking}
                },
                ClassName = beamtalk_test_class:start(Class, ClassInfo),
                try
                    ?assert(
                        lists:member(
                            Class, beamtalk_class_metadata:classes_backing_module(OldBacking)
                        )
                    ),
                    {ok, _} = beamtalk_object_class:update_class(Class, #{
                        meta => #{backing_module => NewBacking}
                    }),
                    ?assertNot(
                        lists:member(
                            Class, beamtalk_class_metadata:classes_backing_module(OldBacking)
                        )
                    ),
                    ?assertEqual(
                        [Class], beamtalk_class_metadata:classes_backing_module(NewBacking)
                    ),
                    %% Reloading to "no backing module" drops the class entirely
                    %% rather than leaving a stale row under NewBacking.
                    {ok, _} = beamtalk_object_class:update_class(Class, #{meta => #{}}),
                    ?assertNot(
                        lists:member(
                            Class, beamtalk_class_metadata:classes_backing_module(NewBacking)
                        )
                    )
                after
                    beamtalk_test_class:stop(ClassName)
                end
            end}
        ]}.

%% A definition over a row replaces its index row, and the removal drops it.
backing_module_index_follows_the_class_test() ->
    Class = 'BackingIndexPidGuard2736',
    Backing = bt_backing_pid_guard_2736,
    ok = beamtalk_test_class_row:put_backing_module(Class, Backing),
    ?assertEqual([Class], beamtalk_class_metadata:classes_backing_module(Backing)),
    ok = beamtalk_test_class_row:insert(Class, undefined, [], 'Object', false),
    ok = beamtalk_test_class_row:put_backing_module(Class, Backing),
    ?assertEqual([Class], beamtalk_class_metadata:classes_backing_module(Backing)),
    ?assert(beamtalk_class_metadata:delete(Class)),
    ?assertEqual([], beamtalk_class_metadata:classes_backing_module(Backing)).

%%% ============================================================================
%%% get_method_return_type / get_class_method_return_type tests
%%% ============================================================================

get_method_return_type_test_() ->
    {setup,
        fun() ->
            beamtalk_class_registry:ensure_pg_started(),
            beamtalk_class_metadata:new(),
            %% BT-3826: return types are read from the class's published metadata
            %% row, so the hierarchy edges below are merged into it (`insert/5`
            %% would overwrite the whole row, wiping the published reflection).
            Saved = beamtalk_test_class_row:snapshot_tables(),
            beamtalk_test_class_row:drop_rows(),
            %% Create a simple hierarchy: Child -> Parent -> Object
            ObjClass = beamtalk_test_class:start('TestObject1002', #{
                superclass => none,
                method_return_types => #{getValue => 'Integer'}
            }),
            beamtalk_test_class_row:merge_identity(
                'TestObject1002', undefined, undefined, none, undefined
            ),
            ParentClass = beamtalk_test_class:start('TestParent1002', #{
                superclass => 'TestObject1002',
                method_return_types => #{name => 'String'},
                class_method_return_types => #{'from:' => 'TestParent1002'}
            }),
            beamtalk_test_class_row:merge_identity(
                'TestParent1002', undefined, undefined, 'TestObject1002', undefined
            ),
            ChildClass = beamtalk_test_class:start('TestChild1002', #{
                superclass => 'TestParent1002',
                method_return_types => #{size => 'Integer'}
            }),
            beamtalk_test_class_row:merge_identity(
                'TestChild1002', undefined, undefined, 'TestParent1002', undefined
            ),
            {Saved, [ObjClass, ParentClass, ChildClass]}
        end,
        fun({Saved, Classes}) ->
            lists:foreach(fun beamtalk_test_class:stop/1, Classes),
            beamtalk_test_class_row:restore_tables(Saved)
        end,
        [
            {"local hit", fun() ->
                ?assertEqual(
                    {ok, 'Integer'},
                    beamtalk_class_registry:get_method_return_type('TestChild1002', size)
                )
            end},
            {"superclass chain hit", fun() ->
                ?assertEqual(
                    {ok, 'String'},
                    beamtalk_class_registry:get_method_return_type('TestChild1002', name)
                )
            end},
            {"grandparent chain hit", fun() ->
                ?assertEqual(
                    {ok, 'Integer'},
                    beamtalk_class_registry:get_method_return_type('TestChild1002', getValue)
                )
            end},
            {"not found anywhere", fun() ->
                ?assertEqual(
                    {error, not_found},
                    beamtalk_class_registry:get_method_return_type('TestChild1002', unknown)
                )
            end},
            {"none class", fun() ->
                ?assertEqual(
                    {error, not_found},
                    beamtalk_class_registry:get_method_return_type(none, size)
                )
            end},
            {"unknown class", fun() ->
                ?assertEqual(
                    {error, not_found},
                    beamtalk_class_registry:get_method_return_type('NoSuchClass1002', size)
                )
            end},
            {"class method chain hit", fun() ->
                ?assertEqual(
                    {ok, 'TestParent1002'},
                    beamtalk_class_registry:get_class_method_return_type('TestChild1002', 'from:')
                )
            end},
            {"class method not found", fun() ->
                ?assertEqual(
                    {error, not_found},
                    beamtalk_class_registry:get_class_method_return_type('TestChild1002', unknown)
                )
            end}
        ]}.

%%% ============================================================================
%%% user_classes tests
%%% ============================================================================

user_classes_test_() ->
    {setup,
        fun() ->
            beamtalk_class_registry:ensure_pg_started(),
            ClassInfo = #{superclass => none, methods => #{}, class_methods => #{}},
            Class = beamtalk_test_class:start('UserClassesTestClass1092', ClassInfo),
            Class
        end,
        fun(Class) ->
            (try
                beamtalk_test_class:stop(Class)
            catch
                _:_ -> ok
            end)
        end,
        [
            {"returns a list", fun() ->
                Result = beamtalk_class_registry:user_classes(),
                ?assert(is_list(Result))
            end},
            {"excludes classes without source file", fun() ->
                %% Test class has no compiled BEAM module with beamtalk_source
                %% attribute, so it should be filtered out by user_classes/0
                Result = beamtalk_class_registry:user_classes(),
                Tags = [Tag || {beamtalk_object, Tag, _Mod, _Pid} <- Result],
                ?assertNot(lists:member('UserClassesTestClass1092 class', Tags))
            end},
            {"entries are {'$beamtalk_class', Name} class objects", fun() ->
                Result = beamtalk_class_registry:user_classes(),
                lists:foreach(
                    fun({?BT_CLASS_OBJECT_TAG, Name}) ->
                        ?assert(is_atom(Name)),
                        ?assert(beamtalk_class_registry:class_exists(Name))
                    end,
                    Result
                )
            end}
        ]}.

%%% ============================================================================
%%% is_stdlib_module tests
%%% ============================================================================

is_stdlib_module_true_test() ->
    ?assert(beamtalk_class_registry:is_stdlib_module('bt@stdlib@Integer')).

is_stdlib_module_false_test() ->
    ?assertNot(beamtalk_class_registry:is_stdlib_module('bt@mypackage@MyClass')).

is_stdlib_module_non_atom_test() ->
    ?assertNot(beamtalk_class_registry:is_stdlib_module(<<"bt@stdlib@Integer">>)).

is_stdlib_module_plain_atom_test() ->
    ?assertNot(beamtalk_class_registry:is_stdlib_module(some_module)).

%%% ============================================================================
%%% ensure_class_warnings_table / collision warning tests
%%% ============================================================================

ensure_class_warnings_table_test() ->
    beamtalk_class_registry:ensure_class_warnings_table(),
    ?assertNotEqual(undefined, ets:info(beamtalk_class_warnings)),
    %% Idempotent
    beamtalk_class_registry:ensure_class_warnings_table(),
    ?assertNotEqual(undefined, ets:info(beamtalk_class_warnings)).

record_and_drain_warnings_by_names_test() ->
    beamtalk_class_registry:ensure_class_warnings_table(),
    %% Insert a collision warning
    beamtalk_class_registry:record_class_collision_warning(
        'TestWarningClass', 'bt@pkg1@TestWarningClass', 'bt@pkg2@TestWarningClass'
    ),
    %% Drain it
    Warnings = beamtalk_class_registry:drain_class_warnings_by_names(['TestWarningClass']),
    ?assertEqual(1, length(Warnings)),
    [{CN, OldMod, NewMod}] = Warnings,
    ?assertEqual('TestWarningClass', CN),
    ?assertEqual('bt@pkg1@TestWarningClass', OldMod),
    ?assertEqual('bt@pkg2@TestWarningClass', NewMod),
    %% Second drain should be empty (warnings consumed)
    ?assertEqual([], beamtalk_class_registry:drain_class_warnings_by_names(['TestWarningClass'])).

drain_warnings_by_names_empty_test() ->
    beamtalk_class_registry:ensure_class_warnings_table(),
    ?assertEqual(
        [],
        beamtalk_class_registry:drain_class_warnings_by_names(['NonExistentWarningClass'])
    ).

drain_warnings_by_qualified_names_test() ->
    beamtalk_class_registry:ensure_class_warnings_table(),
    beamtalk_class_registry:record_class_collision_warning(
        'QualDrainClass', 'bt@pkgA@QualDrainClass', 'bt@pkgB@QualDrainClass'
    ),
    %% Drain by the specific package of the new module (pkgB)
    Warnings = beamtalk_class_registry:drain_class_warnings_by_qualified_names(
        [{<<"pkgB">>, 'QualDrainClass'}]
    ),
    ?assertEqual(1, length(Warnings)),
    %% Draining with the wrong package should find nothing
    ?assertEqual(
        [],
        beamtalk_class_registry:drain_class_warnings_by_qualified_names(
            [{<<"pkgA">>, 'QualDrainClass'}]
        )
    ).

drain_warnings_no_table_test() ->
    %% If the table doesn't exist, drain should return []
    %% We can't easily delete the table if it's owned by another process,
    %% so we test the code path by verifying it handles both states gracefully.
    beamtalk_class_registry:ensure_class_warnings_table(),
    ?assertEqual(
        [],
        beamtalk_class_registry:drain_class_warnings_by_names([])
    ).

%%% ============================================================================
%%% pending load errors tests
%%% ============================================================================

ensure_pending_errors_table_test() ->
    beamtalk_class_registry:ensure_pending_errors_table(),
    ?assertNotEqual(undefined, ets:info(beamtalk_pending_load_errors)),
    %% Idempotent
    beamtalk_class_registry:ensure_pending_errors_table(),
    ?assertNotEqual(undefined, ets:info(beamtalk_pending_load_errors)).

record_and_drain_pending_errors_test() ->
    beamtalk_class_registry:ensure_pending_errors_table(),
    Error = beamtalk_error:new(stdlib_shadowing, 'ShadowTestClass'),
    beamtalk_class_registry:record_pending_load_error('ShadowTestClass', Error),
    Errors = beamtalk_class_registry:drain_pending_load_errors_by_names(['ShadowTestClass']),
    ?assertEqual(1, length(Errors)),
    [{CN, _Err}] = Errors,
    ?assertEqual('ShadowTestClass', CN),
    %% Second drain should be empty
    ?assertEqual(
        [],
        beamtalk_class_registry:drain_pending_load_errors_by_names(['ShadowTestClass'])
    ).

drain_pending_errors_empty_test() ->
    beamtalk_class_registry:ensure_pending_errors_table(),
    ?assertEqual(
        [],
        beamtalk_class_registry:drain_pending_load_errors_by_names(['NonExistentErrorClass'])
    ).

%%% ============================================================================
%%% validate_class_update tests
%%% ============================================================================

validate_class_update_same_module_test() ->
    beamtalk_class_registry:ensure_class_warnings_table(),
    ?assertEqual(
        ok,
        beamtalk_class_registry:validate_class_update(
            'ValTestClass', 'bt@pkg@ValTestClass', #{module => 'bt@pkg@ValTestClass'}
        )
    ).

validate_class_update_stdlib_shadowing_test() ->
    beamtalk_class_registry:ensure_class_warnings_table(),
    beamtalk_class_registry:ensure_pending_errors_table(),
    Result = beamtalk_class_registry:validate_class_update(
        'Integer', 'bt@stdlib@Integer', #{module => 'bt@user@Integer'}
    ),
    ?assertMatch({error, #beamtalk_error{}}, Result),
    %% Clean up the pending error
    beamtalk_class_registry:drain_pending_load_errors_by_names(['Integer']).

validate_class_update_cross_module_warning_test() ->
    beamtalk_class_registry:ensure_class_warnings_table(),
    %% Different non-stdlib modules should record a warning but return ok
    ok = beamtalk_class_registry:validate_class_update(
        'CrossModClass', 'bt@pkg1@CrossModClass', #{module => 'bt@pkg2@CrossModClass'}
    ),
    %% Verify the collision warning was recorded
    Warnings = beamtalk_class_registry:drain_class_warnings_by_names(['CrossModClass']),
    ?assertEqual(1, length(Warnings)).

validate_class_update_bootstrap_stub_replacement_test() ->
    beamtalk_class_registry:ensure_class_warnings_table(),
    %% Bootstrap stub being replaced by stdlib module should NOT generate a warning
    ok = beamtalk_class_registry:validate_class_update(
        'Class', beamtalk_class_bt, #{module => 'bt@stdlib@Class'}
    ),
    %% No collision warning should be recorded
    ?assertEqual(
        [],
        beamtalk_class_registry:drain_class_warnings_by_names(['Class'])
    ).

%%% ============================================================================
%%% Additional coverage
%%% ============================================================================

%% ensure_pg_started/0 is idempotent when pg is already running.
bt1982_ensure_pg_started_idempotent_test() ->
    ok = beamtalk_class_registry:ensure_pg_started(),
    ok = beamtalk_class_registry:ensure_pg_started(),
    ?assert(is_pid(beamtalk_local_pg:whereis_scope())).

%% maybe_set_heir runs when the ETS heir is alive; covers the heir-alive branch.
%% If the real heir is running (test suite with full app) we use it;
%% otherwise we register a fake pid temporarily.
bt1982_maybe_set_heir_with_heir_process_test() ->
    case whereis(beamtalk_ets_heir) of
        RealHeir when is_pid(RealHeir) ->
            %% Real heir running — exercise the branch directly.
            ok = beamtalk_class_registry:ensure_class_warnings_table(),
            ok = beamtalk_class_registry:ensure_class_warnings_table();
        undefined ->
            beamtalk_class_registry:ensure_pg_started(),
            FakeHeirPid = spawn(fun() ->
                receive
                    stop -> ok
                end
            end),
            try
                erlang:register(beamtalk_ets_heir, FakeHeirPid),
                case ets:info(beamtalk_class_warnings) of
                    undefined -> beamtalk_class_registry:ensure_class_warnings_table();
                    _ -> ok
                end,
                ok = beamtalk_class_registry:ensure_class_warnings_table()
            after
                try
                    erlang:unregister(beamtalk_ets_heir)
                catch
                    _:_ -> ok
                end,
                FakeHeirPid ! stop
            end
    end.

%% heir_option with a live heir process returns a non-empty list. Works whether
%% or not a real heir is registered.
bt1982_heir_option_with_heir_process_test() ->
    {Heir, Cleanup} =
        case whereis(beamtalk_ets_heir) of
            RealHeir when is_pid(RealHeir) ->
                {RealHeir, fun() -> ok end};
            undefined ->
                FakeHeirPid = spawn(fun() ->
                    receive
                        stop -> ok
                    end
                end),
                erlang:register(beamtalk_ets_heir, FakeHeirPid),
                {FakeHeirPid, fun() ->
                    try
                        erlang:unregister(beamtalk_ets_heir)
                    catch
                        _:_ -> ok
                    end,
                    FakeHeirPid ! stop
                end}
        end,
    try
        %% With a heir process registered, the heir option names it ...
        ?assertEqual([{heir, Heir, undefined}], beamtalk_ets_heir:heir_option()),
        %% ... and creating the shared table under it succeeds.
        ?assertEqual(ok, beamtalk_class_registry:ensure_pending_errors_table()),
        ?assertNotEqual(undefined, ets:whereis(beamtalk_pending_load_errors))
    after
        Cleanup()
    end.

%% user_classes/0 is callable and returns a list when pg is running.
bt1982_user_classes_returns_list_test() ->
    beamtalk_class_registry:ensure_pg_started(),
    Classes = beamtalk_class_registry:user_classes(),
    ?assert(is_list(Classes)).

%% drain_pending_load_errors_by_names no-table returns [].
bt1982_drain_pending_errors_no_table_test() ->
    %% Delete the table first if it exists.
    case ets:info(beamtalk_pending_load_errors) of
        undefined -> ok;
        %% White-box on purpose: drops the pending-errors table to reach the no-table branch.
        _ -> ets:delete(beamtalk_pending_load_errors)
    end,
    ?assertEqual(
        [], beamtalk_class_registry:drain_pending_load_errors_by_names(['Foo'])
    ),
    %% Restore table for subsequent tests.
    beamtalk_class_registry:ensure_pending_errors_table().

%% get_method_return_type walks to the superclass when the class has no return type.
bt1982_get_method_return_type_walks_to_superclass_test_() ->
    {setup,
        fun() ->
            beamtalk_class_registry:ensure_pg_started(),
            beamtalk_class_metadata:new(),
            %% Set up a parent class with a known return type, then register a
            %% child with none.
            ParentClass = beamtalk_test_class:start('BT1982RTParent', #{
                superclass => none,
                method_return_types => #{answer => 'Integer'}
            }),
            beamtalk_test_class_row:merge_identity(
                'BT1982RTParent', undefined, undefined, none, undefined
            ),
            ChildClass = beamtalk_test_class:start('BT1982RTChild', #{
                superclass => 'BT1982RTParent',
                method_return_types => #{}
            }),
            beamtalk_test_class_row:merge_identity(
                'BT1982RTChild', undefined, undefined, 'BT1982RTParent', undefined
            ),
            [ParentClass, ChildClass]
        end,
        fun(Classes) -> lists:foreach(fun beamtalk_test_class:stop/1, Classes) end, fun(_) ->
            [
                %% Child has no type but parent does — walk through hierarchy.
                ?_assertEqual(
                    {ok, 'Integer'},
                    beamtalk_class_registry:get_method_return_type(
                        'BT1982RTChild', answer
                    )
                ),
                %% Same for class-method variant.
                ?_assertEqual(
                    {error, not_found},
                    beamtalk_class_registry:get_class_method_return_type(
                        'BT1982RTChild', answer
                    )
                )
            ]
        end}.

%% drain_class_warnings_by_qualified_names returns [] when no table exists.
bt1982_drain_warnings_qualified_no_table_test() ->
    case ets:info(beamtalk_class_warnings) of
        undefined -> ok;
        %% White-box on purpose: drops the warnings table to reach the no-table branch.
        _ -> ets:delete(beamtalk_class_warnings)
    end,
    ?assertEqual(
        [],
        beamtalk_class_registry:drain_class_warnings_by_qualified_names(
            [{pkg, 'Foo'}]
        )
    ),
    beamtalk_class_registry:ensure_class_warnings_table().

%%% ============================================================================
%%% ADR 0032 Phase 1: invalidate_subclass_flattened_tables removed
%%% ============================================================================
%% The rebuild broadcast (invalidate_subclass_flattened_tables) was removed in
%% ADR 0032 Phase 1. Chain walk at dispatch time replaces the flattened table
%% cache, so no broadcast is needed when class methods change.
%%
%% Test removed: invalidate_subclass_flattened_tables_test

%%% ============================================================================
%%% Reading another class from inside a class method
%%% ============================================================================

%% Two classes whose class method `bt3826Probe` runs `Site(OtherName)`. Returns
%% `[{Name, Answer}]`. `Extra` is merged into both classes' ClassInfo.
bt3826_two_classes(Tag, Extra, Site) ->
    NameA = list_to_atom("BT3826" ++ Tag ++ "A"),
    NameB = list_to_atom("BT3826" ++ Tag ++ "B"),
    Info = fun(Other) ->
        Probe = fun(_ClassSelf) -> Site(Other) end,
        maps:merge(
            #{
                superclass => none,
                module => bt3826_no_module,
                class_methods => maps:merge(
                    maps:get(class_methods, Extra, #{}),
                    #{bt3826Probe => #{block => Probe, arity => 1}}
                )
            },
            maps:remove(class_methods, Extra)
        )
    end,
    Names = [
        beamtalk_test_class:start(NameA, Info(NameB)),
        beamtalk_test_class:start(NameB, Info(NameA))
    ],
    try
        [{Name, beamtalk_class_dispatch:class_send(Name, bt3826Probe, [])} || Name <- Names]
    after
        lists:foreach(fun beamtalk_test_class:stop/1, Names)
    end.

%% Reflection intrinsics (`Foo methods`, `fieldNames`, `allInstVarNames`,
%% `canUnderstand:`, `Foo class selectors`) read a *different* class's state from
%% inside a class handler.
bt3826_reflection_of_another_class_test() ->
    Extra = #{
        instance_methods => #{bt3826Foo => #{block => fun() -> ok end, arity => 0}},
        fields => [bt3826X, bt3826Y]
    },
    Site = fun(Other) ->
        Obj = beamtalk_class_registry:resolve_class_object(Other),
        Meta = beamtalk_class_object:to_meta(Obj),
        #{
            methods => beamtalk_behaviour_intrinsics:classLocalMethods(Obj),
            fields => beamtalk_behaviour_intrinsics:classFieldNames(Obj),
            all_fields => beamtalk_behaviour_intrinsics:classAllFieldNamesByName(Other),
            field_kinds => beamtalk_behaviour_intrinsics:classFieldKinds(Obj),
            includes => beamtalk_behaviour_intrinsics:classIncludesSelector(Obj, bt3826Foo),
            understands => beamtalk_behaviour_intrinsics:classCanUnderstandFromName(
                Other, bt3826Foo
            ),
            class_side => beamtalk_behaviour_intrinsics:metaclassLocalClassMethods(Meta),
            class_side_all => beamtalk_behaviour_intrinsics:metaclassClassMethods(Meta),
            class_side_has => beamtalk_behaviour_intrinsics:metaclassIncludesSelector(
                Meta, bt3826Probe
            )
        }
    end,
    Results = bt3826_two_classes("Reflect", Extra, Site),
    lists:foreach(
        fun({_Name, R}) ->
            ?assertMatch(#{}, R),
            ?assertEqual([bt3826Foo], maps:get(methods, R)),
            ?assertEqual([bt3826X, bt3826Y], maps:get(fields, R)),
            ?assertEqual([bt3826X, bt3826Y], maps:get(all_fields, R)),
            ?assertEqual(#{bt3826X => eager, bt3826Y => eager}, maps:get(field_kinds, R)),
            ?assert(maps:get(includes, R)),
            ?assert(maps:get(understands, R)),
            ?assertEqual([bt3826Probe], maps:get(class_side, R)),
            ?assertEqual([bt3826Probe], maps:get(class_side_all, R)),
            ?assert(maps:get(class_side_has, R))
        end,
        Results
    ).

%% `get_method_return_type/2` and `get_class_method_return_type/2` (the REPL
%% type-chain walk).
bt3826_return_type_of_another_class_test() ->
    Extra = #{
        method_return_types => #{bt3826Foo => 'Integer'},
        class_method_return_types => #{bt3826Make => 'String'}
    },
    Site = fun(Other) ->
        {
            beamtalk_class_registry:get_method_return_type(Other, bt3826Foo),
            beamtalk_class_registry:get_class_method_return_type(Other, bt3826Make),
            beamtalk_class_registry:get_method_return_type(Other, bt3826Missing)
        }
    end,
    Results = bt3826_two_classes("RetType", Extra, Site),
    lists:foreach(
        fun({_Name, Outcome}) ->
            ?assertEqual({{ok, 'Integer'}, {ok, 'String'}, {error, not_found}}, Outcome)
        end,
        Results
    ).

%% `beamtalk_protocol_registry:conforms_to/2` (what `conformingClasses` runs
%% inside class methods): instance-side `classCanUnderstandFromName/2` plus the
%% class-side chain check.
bt3826_conforms_to_of_another_class_test() ->
    beamtalk_protocol_registry:init(),
    Proto = 'BT3826Proto',
    ok = beamtalk_protocol_registry:register_protocol(#{
        name => Proto,
        required_methods => [#{selector => bt3826Foo, arity => 0}],
        required_class_methods => [#{selector => bt3826Probe, arity => 1}],
        type_params => []
    }),
    Extra = #{
        instance_methods => #{bt3826Foo => #{block => fun() -> ok end, arity => 0}}
    },
    Site = fun(Other) ->
        beamtalk_protocol_registry:invalidate_conforms_cache(),
        beamtalk_protocol_registry:conforms_to(Other, Proto)
    end,
    try
        Results = bt3826_two_classes("Conforms", Extra, Site),
        lists:foreach(
            fun({_Name, Outcome}) -> ?assert(Outcome) end,
            Results
        )
    after
        beamtalk_protocol_registry:unregister_protocol(Proto)
    end.

%% The miss path: a selector the *other* class does not define falls through the
%% local check to the module probe (`module_name_safe/1`) and up the hierarchy.
%% Every step of `has_method/2` / `canUnderstand:` / `conforms_to/2` must stay
%% message-free there too, not only on a hit.
bt3826_has_method_miss_of_another_class_test() ->
    Site = fun(Other) ->
        {
            beamtalk_behaviour_intrinsics:classCanUnderstandFromName(Other, bt3826Missing),
            beamtalk_object_class:has_method(Other, bt3826Missing),
            beamtalk_object_class:has_method_local(
                Other, bt3826Missing
            )
        }
    end,
    Results = bt3826_two_classes("Miss", #{}, Site),
    lists:foreach(
        fun({_Name, Outcome}) -> ?assertEqual({false, false, false}, Outcome) end,
        Results
    ).

%% The published reflection facts follow the class through hot-patching, so the
%% readers never answer an earlier definition.
bt3826_reflection_follows_class_mutation_test() ->
    beamtalk_class_registry:ensure_pg_started(),
    Name = 'BT3826MutationClass',
    Info = #{
        superclass => none,
        module => bt3826_no_module,
        instance_methods => #{bt3826Foo => #{block => fun() -> ok end, arity => 0}},
        fields => [bt3826X],
        method_return_types => #{bt3826Foo => 'Integer'}
    },
    Class = beamtalk_test_class:start(Name, Info),
    try
        ?assertEqual([bt3826Foo], beamtalk_object_class_read:instance_methods_safe(Class)),
        ?assertEqual([bt3826X], beamtalk_object_class_read:instance_variables_safe(Class)),
        ?assertEqual(
            {ok, 'Integer'}, beamtalk_class_registry:get_method_return_type(Name, bt3826Foo)
        ),
        %% installing a fun adds a selector and clears that selector's return type.
        ok = beamtalk_test_class_row:install_instance_fun(Class, bt3826Foo, fun(_Self) -> ok end),
        ok = beamtalk_test_class_row:install_instance_fun(Class, bt3826Bar, fun(_Self) -> ok end),
        ?assertEqual(
            lists:sort([bt3826Foo, bt3826Bar]),
            lists:sort(beamtalk_object_class_read:instance_methods_safe(Class))
        ),
        ?assertEqual(
            {error, not_found}, beamtalk_class_registry:get_method_return_type(Name, bt3826Foo)
        ),
        %% installing a class-side fun refreshes the class-side selectors.
        ok = beamtalk_test_class_row:install_class_fun(Class, bt3826Make, fun(_ClassSelf) -> ok end),
        ?assertEqual(
            [bt3826Make], beamtalk_object_class_read:local_class_method_selectors_safe(Class)
        ),
        %% update_class (hot reload) replaces fields and methods.
        {ok, _} = beamtalk_object_class:update_class(Name, #{
            instance_methods => #{bt3826Baz => #{block => fun() -> ok end, arity => 0}},
            fields => [bt3826Z],
            method_return_types => #{bt3826Baz => 'String'}
        }),
        ?assertEqual([bt3826Baz], beamtalk_object_class_read:instance_methods_safe(Class)),
        ?assertEqual([bt3826Z], beamtalk_object_class_read:instance_variables_safe(Class)),
        ?assertEqual(
            {ok, 'String'}, beamtalk_class_registry:get_method_return_type(Name, bt3826Baz)
        ),
        ?assert(beamtalk_object_class:has_method(Class, bt3826Baz)),
        ?assertNot(beamtalk_object_class:has_method(Class, bt3826Foo))
    after
        beamtalk_test_class:stop(Class)
    end.

%%% ============================================================================
%%% BT-3832: CompiledMethod lookups, class flags and hierarchy docs
%%% ============================================================================

%% `beamtalk_method_resolver:resolve/2` (`Behaviour >>`) returns a full
%% `CompiledMethod` for another class, instance side and class side.
bt3832_method_resolver_of_another_class_test() ->
    Extra = #{
        instance_methods => #{bt3832Foo => #{block => fun() -> ok end, arity => 0}},
        method_source => #{bt3832Foo => <<"bt3832Foo => 1">>},
        method_signatures => #{bt3832Foo => <<"bt3832Foo -> Integer">>},
        method_docs => #{bt3832Foo => <<"Foo doc.">>}
    },
    Site = fun(Other) ->
        Meta = beamtalk_class_object:new_meta(Other),
        {
            beamtalk_method_resolver:resolve(Other, bt3832Foo),
            beamtalk_method_resolver:resolve(Other, bt3832Missing),
            beamtalk_method_resolver:resolve(Meta, bt3826Probe),
            beamtalk_method_resolver:resolve(Meta, bt3832Missing)
        }
    end,
    Results = bt3826_two_classes("Resolver", Extra, Site),
    lists:foreach(
        fun({_Name, Outcome}) ->
            ?assertMatch({_, nil, _, nil}, Outcome),
            {Inst, nil, ClassSide, nil} = Outcome,
            ?assertMatch(
                #{
                    '__selector__' := bt3832Foo,
                    '__source__' := <<"bt3832Foo => 1">>,
                    '__signature__' := <<"bt3832Foo -> Integer">>,
                    '__doc__' := <<"Foo doc.">>
                },
                Inst
            ),
            ?assertMatch(#{'__selector__' := bt3826Probe}, ClassSide)
        end,
        Results
    ).

%% The published record tracks hot patches, doc updates and the class-side
%% inheritance walk.
bt3832_compiled_method_records_track_class_state_test() ->
    beamtalk_class_registry:ensure_pg_started(),
    SuperName = 'BT3832RecSuper',
    SubName = 'BT3832RecSub',
    SuperClass = beamtalk_test_class:start(SuperName, #{
        superclass => none,
        module => bt3832_no_module,
        class_methods => #{bt3832Make => #{block => fun(_) -> ok end, arity => 1}},
        class_method_source => #{bt3832Make => <<"class make => 1">>}
    }),
    SubClass = beamtalk_test_class:start(SubName, #{
        superclass => SuperName,
        module => bt3832_no_module
    }),
    try
        %% Inherited class-side method.
        Inherited = beamtalk_object_class_read:compiled_method_safe(SubClass, class, bt3832Make),
        ?assertMatch(
            #{'__selector__' := bt3832Make, '__source__' := <<"class make => 1">>}, Inherited
        ),
        ?assertEqual(
            nil, beamtalk_object_class_read:compiled_method_safe(SubClass, class, bt3832Nope)
        ),
        %% A fun-backed method and a doc update are visible immediately.
        ok = beamtalk_test_class_row:install_instance_fun(
            SuperClass, bt3832Patched, fun(_Self) -> 1 end, <<"p">>
        ),
        ok = beamtalk_class_registrar:set_method_doc(
            SuperName, bt3832Patched, <<"Patched doc.">>
        ),
        Patched = beamtalk_method_resolver:resolve(SubClass, bt3832Patched),
        ?assertMatch(
            #{
                '__selector__' := bt3832Patched,
                '__source__' := <<"p">>,
                '__doc__' := <<"Patched doc.">>
            },
            Patched
        ),
        %% Stopping the class drops its records.
        beamtalk_test_class:stop(SuperClass),
        ?assertEqual(
            not_found,
            beamtalk_class_metadata:lookup_method_record(SuperName, instance, bt3832Patched)
        ),
        ?assertEqual(#{}, beamtalk_class_metadata:lookup_method_records(SuperName, class))
    after
        lists:foreach(fun beamtalk_test_class:stop/1, [SubClass, SuperClass])
    end.

%% The class-flag accessors (`is_sealed`, `is_typed`, `is_abstract`,
%% `is_internal`, `shape_version`) read another class's flags.
bt3832_class_flags_of_another_class_test() ->
    Extra = #{
        is_sealed => true,
        is_typed => true,
        is_abstract => true,
        is_internal => true,
        shape_version => 3
    },
    Site = fun(Other) ->
        {
            beamtalk_object_class:is_sealed(Other),
            beamtalk_object_class:is_typed(Other),
            beamtalk_object_class:is_abstract(Other),
            beamtalk_object_class:is_internal(Other),
            beamtalk_object_class:shape_version(Other)
        }
    end,
    Results = bt3826_two_classes("Flags", Extra, Site),
    lists:foreach(
        fun({_Name, Outcome}) ->
            ?assertEqual({true, true, true, true, 3}, Outcome)
        end,
        Results
    ).

%% Flags follow an `update_class` (hot reload) without a call.
bt3832_class_flags_follow_update_class_test() ->
    beamtalk_class_registry:ensure_pg_started(),
    Name = 'BT3832FlagReload',
    Class = beamtalk_test_class:start(Name, #{
        superclass => none, module => bt3832_no_module
    }),
    try
        ?assertNot(beamtalk_object_class:is_sealed(Class)),
        ?assertEqual(1, beamtalk_object_class:shape_version(Class)),
        {ok, _} = beamtalk_object_class:update_class(Name, #{
            superclass => none,
            module => bt3832_no_module,
            is_sealed => true,
            shape_version => 2
        }),
        ?assert(beamtalk_object_class:is_sealed(Class)),
        ?assertEqual(2, beamtalk_object_class:shape_version(Class))
    after
        beamtalk_test_class:stop(Class)
    end.

%% `beamtalk_hierarchy_docs` (`Beamtalk help:`, REPL `:help`) walks another
%% class's hierarchy from inside a class method.
bt3832_hierarchy_docs_of_another_class_test() ->
    Extra = #{
        instance_methods => #{bt3832Foo => #{block => fun() -> ok end, arity => 0}}
    },
    Site = fun(Other) ->
        {
            beamtalk_hierarchy_docs:find_defining_class(Other, bt3832Foo),
            beamtalk_hierarchy_docs:find_defining_class_method(Other, bt3826Probe),
            maps:keys(beamtalk_hierarchy_docs:collect_flattened_methods(Other)),
            beamtalk_hierarchy_docs:collect_flattened_class_methods(Other)
        }
    end,
    Results = bt3826_two_classes("HierDocs", Extra, Site),
    lists:foreach(
        fun({Name, Outcome}) ->
            %% Site(Other) is given the *other* class's name.
            Other =
                case Name of
                    'BT3826HierDocsA' -> 'BT3826HierDocsB';
                    'BT3826HierDocsB' -> 'BT3826HierDocsA'
                end,
            ?assertEqual(
                {Other, Other, [bt3832Foo], #{bt3826Probe => Other}},
                Outcome
            )
        end,
        Results
    ).

%% BT-4622: the deliberate-stop reasons, shared by terminate/2 and
%% the reader of a constructor owner's exit.
is_deliberate_stop_test() ->
    ?assert(beamtalk_class_registry:is_deliberate_stop(normal)),
    ?assert(beamtalk_class_registry:is_deliberate_stop(shutdown)),
    ?assert(beamtalk_class_registry:is_deliberate_stop({shutdown, removed})),
    ?assertNot(beamtalk_class_registry:is_deliberate_stop(killed)),
    ?assertNot(beamtalk_class_registry:is_deliberate_stop({function_clause, []})),
    ?assertNot(beamtalk_class_registry:is_deliberate_stop(noproc)).

%%% ============================================================================
%%% Removal, rename and redefinition of a class
%%% ============================================================================

%% BT-4794, BT-4808: a class rebuilt under the same name while the earlier one is being removed
%% stays registered, with its own funs, method records, flags and subclass edge. The removal
%% is held after it has claimed the row and before it drops the first thing that hangs off
%% it; the rebuild waits for it.
bt4794_rebuild_during_removal_keeps_the_new_class_test() ->
    bt4794_rebuild_during_removal('BT4794Rebuilt', 'Object').

%% Rebuilt under another superclass: the old edge goes, the new one stays.
bt4794_rebuild_during_removal_under_another_superclass_test() ->
    bt4794_rebuild_during_removal('BT4794RebuiltValue', 'Value').

bt4794_rebuild_during_removal(Name, Super) ->
    Registrar = beamtalk_test_boot:ensure_server(beamtalk_class_registrar),
    Name = bt4808_builder_class(Name, 'Object'),
    ?assert(beamtalk_class_shadow_flags:is_set(runtime_fun, Name)),
    Test = self(),
    Once = counters:new(1, []),
    Mod = beamtalk_class_shadow_flags,
    ok = meck:new(Mod, [passthrough, no_link]),
    ok = meck:expect(Mod, clear, fun(Kind, N) ->
        case {Kind, N, counters:get(Once, 1)} of
            {runtime_fun, Name, 0} ->
                counters:add(Once, 1, 1),
                Test ! {bt4794_held, self()},
                ?awaitMessage(bt4794_go);
            _ ->
                ok
        end,
        meck:passthrough([Kind, N])
    end),
    try
        _Remover = spawn_link(fun() ->
            Test ! {bt4794_removed, beamtalk_class_registrar:remove(Name)}
        end),
        ?awaitMessage({bt4794_held, Held}),
        ?assertNot(beamtalk_class_registry:class_exists(Name)),
        Definer = spawn_link(fun() ->
            Test ! {bt4794_rebuilt, bt4808_builder_class(Name, Super)}
        end),
        ok = beamtalk_test_wait:until(fun() -> beamtalk_test_class_row:awaits_registrar(Definer) end),
        Held ! bt4794_go,
        ?awaitMessage({bt4794_removed, Removed}),
        ?assertEqual(ok, Removed),
        ?awaitMessage({bt4794_rebuilt, Name}),
        ?assert(beamtalk_class_registry:class_exists(Name)),
        bt4808_assert_dependents_intact(Name, Super),
        beamtalk_test_class:stop(Name)
    after
        meck:unload(Mod),
        beamtalk_test_boot:stop_server(Registrar)
    end.

bt4808_assert_dependents_intact(Name, Super) ->
    ?assert(beamtalk_class_metadata:has_runtime_class_methods(Name)),
    ?assertMatch({ok, _}, beamtalk_class_metadata:lookup_class_method_fun(Name, make)),
    ?assertMatch({ok, _}, beamtalk_class_metadata:lookup_method_record(Name, instance, ping)),
    ?assertMatch({ok, _}, beamtalk_class_metadata:lookup_method_record(Name, class, make)),
    ?assert(beamtalk_class_shadow_flags:is_set(runtime_fun, Name)),
    ?assertEqual([Name], [N || N <- beamtalk_class_metadata:match_subclasses(Super), N =:= Name]),
    %% The superclass the rebuild left has no edge from the removed class.
    case Super of
        'Object' ->
            ok;
        _ ->
            ?assertNot(lists:member(Name, beamtalk_class_metadata:match_subclasses('Object')))
    end.

%% A definition over a class that is there drops the funs and method records it does not define.
bt4808_define_drops_the_leftover_entries_test() ->
    Name = 'BT4808Orphans',
    ok = beamtalk_test_class_row:insert(Name, undefined, [], 'Object', false),
    ok = beamtalk_class_metadata:put_class_method_fun(Name, gone, #{
        block => fun() -> ok end, arity => 0
    }),
    beamtalk_test_class_row:put_facts(Name, #{
        method_records => #{
            instance => #{},
            class => #{gone => #{info => #{}, source => <<>>, signature => none, doc => none}}
        }
    }),
    ?assertMatch({ok, _}, beamtalk_class_metadata:lookup_method_record(Name, class, gone)),
    ok = beamtalk_test_class_row:insert(Name, undefined, [], 'Object', false),
    ?assertEqual(error, beamtalk_class_metadata:lookup_class_method_fun(Name, gone)),
    ?assertEqual(not_found, beamtalk_class_metadata:lookup_method_record(Name, class, gone)),
    true = beamtalk_class_metadata:delete(Name).

%% What a writer that was killed right after it dropped the row left is found, and a second
%% removal drops it (funs, records, flags, edge).
bt4808_delete_without_a_row_drops_the_dependents_test() ->
    Name = 'BT4808NoRow',
    Name = bt4808_builder_class(Name, 'Object'),
    ?assertNot(lists:member(Name, beamtalk_class_metadata:unfinished())),
    %% White-box on purpose: removes the class row directly to reach the "row already gone" teardown path.
    ok = beamtalk_test_class_row:drop_row(Name),
    ?assert(lists:member(Name, beamtalk_class_metadata:unfinished())),
    ?assertNot(beamtalk_class_metadata:delete(Name)),
    ?assertNot(lists:member(Name, beamtalk_class_metadata:unfinished())),
    ?assertEqual(error, beamtalk_class_metadata:lookup_class_method_fun(Name, make)),
    ?assertEqual(not_found, beamtalk_class_metadata:lookup_method_record(Name, instance, ping)),
    ?assertNot(beamtalk_class_shadow_flags:is_set(runtime_fun, Name)),
    ?assertNot(lists:member(Name, beamtalk_class_metadata:match_subclasses('Object'))).

%% A rename copies the process-bound selector list (and the rest) from the old name. A class
%% defined under the old name while the rename runs must not supply them. The rename is held
%% at `publish_class`; the define waits for it.
bt4808_rename_copies_its_own_facts_not_a_same_name_class_test() ->
    Old = 'BT4808RenameOld',
    New = 'BT4808RenameNew',
    Registrar = beamtalk_test_boot:ensure_server(beamtalk_class_registrar),
    Old = bt4808_builder_class(Old, 'Object'),
    ok = beamtalk_test_class_row:put_facts(Old, #{process_bound_selectors => [ping]}),
    Test = self(),
    ok = meck:new(beamtalk_class_publish, [passthrough, no_link]),
    ok = meck:expect(beamtalk_class_publish, publish_class, fun(Mode, View, Meta, Explicit, Xref) ->
        case maps:get(name, View) =:= New of
            true ->
                Test ! {bt4808_parked, self()},
                ?awaitMessage(bt4808_go);
            false ->
                ok
        end,
        meck:passthrough([Mode, View, Meta, Explicit, Xref])
    end),
    try
        _Renamer = spawn_link(fun() ->
            Test ! {bt4808_renamed, beamtalk_object_class:rename(Old, New)}
        end),
        Parked =
            begin
                ?awaitMessage({bt4808_parked, P}),
                P
            end,
        Definer = spawn_link(fun() ->
            Test ! {bt4808_defined, bt4808_builder_class(Old, 'Object')}
        end),
        ok = beamtalk_test_wait:until(fun() -> beamtalk_test_class_row:awaits_registrar(Definer) end),
        Parked ! bt4808_go,
        ?awaitMessage({bt4808_renamed, Result}),
        ?assertEqual({ok, New}, Result),
        ?awaitMessage({bt4808_defined, Old}),
        ok = beamtalk_test_class_row:put_facts(Old, #{process_bound_selectors => [make]}),
        ?assertEqual({ok, [ping]}, beamtalk_class_metadata:lookup_process_bound_selectors(New)),
        %% And the same-name class keeps its own fact.
        ?assertEqual({ok, [make]}, beamtalk_class_metadata:lookup_process_bound_selectors(Old)),
        lists:foreach(fun beamtalk_test_class:stop/1, [Old, New])
    after
        meck:unload(beamtalk_class_publish),
        beamtalk_test_boot:stop_server(Registrar)
    end.

%% BT-6486: a rename moves on the records that lead to the old name, and only those: a record
%% written for a class that takes the old name afterwards stays, and a class that registers a
%% renamed name ends the record that leaves it, for good.
bt6486_a_rename_moves_only_the_records_that_led_to_it_test() ->
    Old = 'BT6486RenameOld',
    New = 'BT6486RenameNew',
    Other = 'BT6486RenameOther',
    Earlier = 'BT6486RenameEarlier',
    Earlier = bt4808_builder_class(Earlier, 'Object'),
    Other = bt4808_builder_class(Other, 'Object'),
    {ok, Old} = beamtalk_object_class:rename(Earlier, Old),
    ?assertEqual({ok, New}, beamtalk_object_class:rename(Old, New)),
    ?assertEqual({ok, New}, beamtalk_class_registry:current_name(Earlier)),
    ?assertEqual({ok, Old}, beamtalk_object_class:rename(Other, Old)),
    ?assertEqual({ok, Old}, beamtalk_class_registry:current_name(Other)),
    ?assertEqual({ok, New}, beamtalk_class_registry:current_name(Earlier)),
    Earlier = bt4808_builder_class(Earlier, 'Object'),
    ?assertEqual({ok, Earlier}, beamtalk_class_registry:current_name(Earlier)),
    ok = beamtalk_test_class:stop(Earlier),
    ?assertEqual(not_found, beamtalk_class_registry:current_name(Earlier)),
    lists:foreach(fun beamtalk_test_class:stop/1, [Old, New]).

%% The old names that stand for a renamed class: all of them, until a class takes one of them or
%% the renamed class is gone.
renamed_names_are_those_no_class_has_test() ->
    First = 'RenamedNamesFirst',
    Second = 'RenamedNamesSecond',
    Last = 'RenamedNamesLast',
    Ours = fun() ->
        Names = beamtalk_class_registry:renamed_names(),
        lists:sort([P || {N, _} = P <- Names, lists:member(N, [First, Second])])
    end,
    First = bt4808_builder_class(First, 'Object'),
    ?assertEqual([], Ours()),
    {ok, Second} = beamtalk_object_class:rename(First, Second),
    ?assertEqual([{First, Second}], Ours()),
    {ok, Last} = beamtalk_object_class:rename(Second, Last),
    ?assertEqual([{First, Last}, {Second, Last}], Ours()),
    First = bt4808_builder_class(First, 'Object'),
    ?assertEqual([{Second, Last}], Ours()),
    lists:foreach(fun beamtalk_test_class:stop/1, [First, Last]),
    ?assertEqual([], Ours()).

%% BT-6492: an `update_class/2` of the class a rename is moving waits for the rename, which is
%% held at `publish_class`, and answers as if it ran after: there is no class `Old` any more.
bt6492_update_class_waits_for_rename_test() ->
    Old = 'BT6492RenameOld',
    New = 'BT6492RenameNew',
    Registrar = beamtalk_test_boot:ensure_server(beamtalk_class_registrar),
    Old = bt4808_builder_class(Old, 'Object'),
    Test = self(),
    ok = meck:new(beamtalk_class_publish, [passthrough, no_link]),
    ok = meck:expect(beamtalk_class_publish, publish_class, fun(Mode, View, Meta, Explicit, Xref) ->
        case maps:get(name, View) =:= New of
            true ->
                Test ! {bt6492_parked, self()},
                ?awaitMessage(bt6492_go);
            false ->
                ok
        end,
        meck:passthrough([Mode, View, Meta, Explicit, Xref])
    end),
    try
        _Renamer = spawn_link(fun() ->
            Test ! {bt6492_renamed, beamtalk_object_class:rename(Old, New)}
        end),
        ?awaitMessage({bt6492_parked, Parked}),
        Updater = spawn_link(fun() ->
            Test ! {bt6492_updated, beamtalk_object_class:update_class(Old, #{name => Old})}
        end),
        ok = beamtalk_test_wait:until(fun() -> beamtalk_test_class_row:awaits_registrar(Updater) end),
        Parked ! bt6492_go,
        ?awaitMessage({bt6492_renamed, Renamed}),
        ?assertEqual({ok, New}, Renamed),
        ?awaitMessage({bt6492_updated, Updated}),
        ?assertEqual({error, {class_not_found, Old}}, Updated),
        beamtalk_test_class:stop(New)
    after
        meck:unload(beamtalk_class_publish),
        beamtalk_test_boot:stop_server(Registrar)
    end.

%% BT-6501: a rename clears only its own mark. A class that took the old name while the rename
%% was finishing, and began a rename of its own, keeps the mark it wrote.
bt6501_clear_renaming_keeps_another_marks_test() ->
    Name = 'BT6501MarkOwner',
    First = spawn_link(fun() -> ?awaitMessage(bt6501_stop) end),
    Second = spawn_link(fun() -> ?awaitMessage(bt6501_stop) end),
    try
        ok = beamtalk_class_registry:mark_renaming(Name, 'BT6501MarkNew', First),
        ok = beamtalk_class_registry:mark_renaming(Name, 'BT6501MarkNew', Second),
        ok = beamtalk_class_registry:clear_renaming(Name, First),
        %% White-box: the mark is the registry's own table row; there is no reader of its owner.
        ?assertEqual([{Name, 'BT6501MarkNew', Second}], ets:lookup(beamtalk_class_renaming, Name)),
        ok = beamtalk_class_registry:clear_renaming(Name, Second),
        %% White-box: as above.
        ?assertEqual([], ets:lookup(beamtalk_class_renaming, Name))
    after
        First ! bt6501_stop,
        Second ! bt6501_stop
    end.

%% BT-6501: the reflection readers that answer from the row (`classDoc`, `classFieldKinds`,
%% `classSourceFile`) do not wait for a rename in flight. With the rename parked at
%% `publish_class` they answer at once, as before the rename: the doc the class had, not the
%% `nil` of a row the finished rename has dropped.
bt6501_reflection_readers_do_not_wait_for_rename_test() ->
    Old = 'BT6501ReflectOld',
    New = 'BT6501ReflectNew',
    beamtalk_class_registry:ensure_pg_started(),
    beamtalk_class_metadata:new(),
    {ok, Old} = beamtalk_class_builder:register(#{
        className => Old,
        superclassRef => 'Object',
        fieldSpecs => #{},
        methodSpecs => #{},
        classMethods => #{},
        classDoc => <<"Reflect doc">>
    }),
    Self = beamtalk_class_object:new(Old),
    Before = {
        beamtalk_behaviour_intrinsics:classDoc(Self),
        beamtalk_behaviour_intrinsics:classFieldKinds(Self),
        beamtalk_behaviour_intrinsics:classSourceFile(Self)
    },
    ?assertNotEqual(nil, element(1, Before)),
    Test = self(),
    ok = meck:new(beamtalk_class_publish, [passthrough, no_link]),
    ok = meck:expect(beamtalk_class_publish, publish_class, fun(Mode, View, Meta, Explicit, Xref) ->
        case maps:get(name, View) =:= New of
            true ->
                Test ! {bt6501_reflect_parked, self()},
                ?awaitMessage(bt6501_reflect_go);
            false ->
                ok
        end,
        meck:passthrough([Mode, View, Meta, Explicit, Xref])
    end),
    try
        _Renamer = spawn_link(fun() ->
            Test ! {bt6501_reflect_renamed, beamtalk_object_class:rename(Old, New)}
        end),
        ?awaitMessage({bt6501_reflect_parked, Parked}),
        _Reader = spawn_link(fun() ->
            Test !
                {
                    bt6501_reflect_read,
                    {
                        beamtalk_behaviour_intrinsics:classDoc(Self),
                        beamtalk_behaviour_intrinsics:classFieldKinds(Self),
                        beamtalk_behaviour_intrinsics:classSourceFile(Self)
                    }
                }
        end),
        %% Well under the registry's one-second rename wait: the readers did not wait.
        ?awaitMessage({bt6501_reflect_read, During}, 500),
        ?assertEqual(Before, During),
        Parked ! bt6501_reflect_go,
        ?awaitMessage({bt6501_reflect_renamed, Renamed}),
        ?assertEqual({ok, New}, Renamed),
        beamtalk_test_class:stop(New)
    after
        meck:unload(beamtalk_class_publish)
    end.

bt4808_builder_class(Name, Super) ->
    beamtalk_class_registry:ensure_pg_started(),
    beamtalk_class_metadata:new(),
    InstFun = fun(Self, _Args, State) -> {reply, inst_ok, State, Self} end,
    ClassFun = fun(_ClassSelf) -> class_ok end,
    {ok, Name} = beamtalk_class_builder:register(#{
        className => Name,
        superclassRef => Super,
        fieldSpecs => #{},
        methodSpecs => #{ping => InstFun},
        classMethods => #{make => ClassFun}
    }),
    Name.

delete_answers_whether_there_was_a_row_test() ->
    Name = 'BT4794Delete',
    ok = beamtalk_test_class_row:insert(Name, undefined, [], 'Object', false),
    ?assert(beamtalk_class_metadata:delete(Name)),
    ?assertNot(beamtalk_class_registry:class_exists(Name)),
    ?assertNot(beamtalk_class_metadata:delete(Name)).

%%% ============================================================================
%%% BT-4758: memoised class_object_tag/1 and change-only snapshot writes
%%% ============================================================================

bt4758_class_object_tag_memoised_test() ->
    Name = 'BT4758TagProbe',
    Expected = list_to_atom("BT4758TagProbe class"),
    ?assertEqual(Expected, beamtalk_class_registry:class_object_tag(Name)),
    %% Second call is served from the memo and answers the same atom.
    ?assertEqual(Expected, beamtalk_class_registry:class_object_tag(Name)),
    ?assertEqual(
        Expected,
        persistent_term:get({beamtalk_class_registry, class_object_tag, Name})
    ).

%% ADR 0153 Phase 3e: the class-state snapshot rows are gone. A class has no
%% state of its own, so the registry exports no snapshot API and no
%% `beamtalk_class_state_snapshot` table exists after the runtime boots.
snapshot_rows_removed_test() ->
    Exports = beamtalk_class_registry:module_info(exports),
    [
        ?assertEqual(false, lists:keymember(F, 1, Exports))
     || F <- [
            ensure_class_state_table,
            record_class_state_snapshot,
            record_class_state_snapshot_if_changed,
            class_state_snapshot_lookup,
            forget_class_state_snapshot
        ]
    ],
    ?assertEqual(undefined, ets:info(beamtalk_class_state_snapshot)).

%% BT-6544: a rename of a superclass carries its subclasses and its `uses:` list. Before the
%% fix the subclass's row still named the old superclass, so `direct_subclasses/1`,
%% `all_subclasses/1` and `inherits_from/2` of the new name answered nothing, an inherited
%% send to the subclass was not understood, and the `uses:` list stayed under the old name.
bt6544_rename_carries_subclasses_and_uses_test() ->
    Old = 'BT6544RenameOld',
    New = 'BT6544RenameNew',
    Sub = 'BT6544RenameSub',
    SubSub = 'BT6544RenameSubSub',
    Proto = 'BT6544RenameProto',
    ok = beamtalk_protocol_registry:init(),
    Old = bt6544_class(Old, 'Object', #{ping => fun(_Self) -> pong end}),
    Sub = bt6544_class(Sub, Old, #{}),
    SubSub = bt6544_class(SubSub, Sub, #{}),
    ok = beamtalk_protocol_registry:register_uses(Old, [Proto]),
    try
        ?assertEqual({ok, New}, beamtalk_object_class:rename(Old, New)),
        ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_superclass(Sub)),
        ?assertEqual([Sub], beamtalk_class_registry:direct_subclasses(New)),
        ?assertEqual([Sub, SubSub], beamtalk_class_registry:all_subclasses(New)),
        ?assertEqual([], beamtalk_class_registry:direct_subclasses(Old)),
        ?assert(beamtalk_class_registry:inherits_from(Sub, New)),
        ?assert(beamtalk_class_registry:inherits_from(SubSub, New)),
        ?assertEqual(New, beamtalk_object_class:superclass(Sub)),
        %% `ping` is defined only on the renamed class.
        ?assertMatch(
            {reply, pong, _}, beamtalk_dispatch:lookup(ping, [], bt6544_self, #{}, SubSub)
        ),
        ?assertEqual([Proto], beamtalk_protocol_registry:used_protocols(New)),
        ?assertEqual([], beamtalk_protocol_registry:used_protocols(Old)),
        ?assertEqual([New], beamtalk_protocol_registry:users_of(Proto)),
        %% An update of the subclass that names no superclass does not bring the old name back.
        ?assertMatch({ok, _}, beamtalk_object_class:update_class(Sub, #{instance_methods => #{}})),
        ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_superclass(Sub)),
        ?assertEqual([Sub], beamtalk_class_registry:direct_subclasses(New))
    after
        ok = beamtalk_protocol_registry:unregister_uses(New),
        ok = beamtalk_protocol_registry:unregister_uses(Old),
        lists:foreach(fun beamtalk_test_class:stop/1, [SubSub, Sub, New])
    end.

%% A ClassBuilder class under `Super` with the value-shaped methods `Methods`.
bt6544_class(Name, Super, Methods) ->
    {ok, Name} = beamtalk_class_builder:register(#{
        className => Name,
        superclassRef => Super,
        fieldSpecs => #{},
        methodSpecs => Methods
    }),
    Name.

%% BT-6544, BT-6558, BT-6561: a subclass that is defined while its superclass is being renamed,
%% and names the superclass as it was, is the renamed class's subclass, and stays it when an
%% unrelated class takes the old name. The rename is held at `publish_class`. The definition
%% goes through a module's load (`register/2`) and through the class builder.
subclass_defined_inside_a_rename_of_its_superclass_test_() ->
    [
        {"register/2",
            ?_test(
                subclass_defined_inside_a_rename('BT6544Inside', fun(Sub, Old) ->
                    beamtalk_class_registrar:register(Sub, #{
                        superclass => Old, instance_methods => #{}, class_methods => #{}
                    })
                end)
            )},
        {"ClassBuilder",
            ?_test(
                subclass_defined_inside_a_rename('BT6558Inside', fun(Sub, Old) ->
                    beamtalk_class_builder:register(#{
                        className => Sub,
                        superclassRef => Old,
                        fieldSpecs => #{},
                        methodSpecs => #{}
                    })
                end)
            )}
    ].

subclass_defined_inside_a_rename(Prefix, Define) ->
    [Old, New, Sub] = [
        list_to_atom(atom_to_list(Prefix) ++ Suffix)
     || Suffix <- ["Old", "New", "Sub"]
    ],
    Registrar = beamtalk_test_boot:ensure_server(beamtalk_class_registrar),
    Old = bt6544_class(Old, 'Object', #{ping => fun(_Self) -> pong end}),
    Test = self(),
    ok = meck:new(beamtalk_class_publish, [passthrough, no_link]),
    ok = meck:expect(beamtalk_class_publish, publish_class, fun(Mode, View, Meta, Explicit, Xref) ->
        case maps:get(name, View) =:= New of
            true ->
                Test ! {bt6544_parked, self()},
                ?awaitMessage(bt6544_go);
            false ->
                ok
        end,
        meck:passthrough([Mode, View, Meta, Explicit, Xref])
    end),
    Sub =
        try
            _Renamer = spawn_link(fun() ->
                Test ! {bt6544_renamed, beamtalk_object_class:rename(Old, New)}
            end),
            ?awaitMessage({bt6544_parked, Parked}),
            Definer = spawn_link(fun() -> Test ! {bt6544_defined, Define(Sub, Old)} end),
            ok = beamtalk_test_wait:until(fun() ->
                beamtalk_test_class_row:awaits_registrar(Definer) orelse
                    bt6558_waits_for_rename(Old, Definer)
            end),
            Parked ! bt6544_go,
            ?awaitMessage({bt6544_renamed, Renamed}),
            ?assertEqual({ok, New}, Renamed),
            ?awaitMessage({bt6544_defined, {ok, Defined}}),
            Defined
        after
            meck:unload(beamtalk_class_publish)
        end,
    Old = bt6544_class(Old, 'Object', #{}),
    try
        ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_superclass(Sub)),
        ?assertEqual(New, beamtalk_object_class:superclass(Sub)),
        ?assertEqual([Sub], beamtalk_class_registry:direct_subclasses(New)),
        ?assertEqual([], beamtalk_class_registry:direct_subclasses(Old)),
        %% `ping` is defined only on the renamed class.
        ?assertMatch({reply, pong, _}, beamtalk_dispatch:lookup(ping, [], bt6544_self, #{}, Sub))
    after
        lists:foreach(fun beamtalk_test_class:stop/1, [Sub, Old, New]),
        beamtalk_test_boot:stop_server(Registrar)
    end.

%% Whether `Waiter` waits for a rename of `Name` (`beamtalk_class_removal:await_mark/3`).
bt6558_waits_for_rename(Name, Waiter) ->
    %% White-box: the rename's waiters table is the only sign a define is parked in its wait.
    ets:whereis(beamtalk_class_removal_waiters) =/= undefined andalso
        lists:keymember(
            Waiter, 2, ets:lookup(beamtalk_class_removal_waiters, {rename, Name})
        ).
