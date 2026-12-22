%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_behaviour_intrinsics_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
EUnit tests for beamtalk_behaviour_intrinsics module.

Tests intrinsic functions for class reflection: metaclassNew, classClass,
className, classLocalMethods, classFieldNames, classIncludesSelector,
classDoc, classSetDoc, classSetMethodDoc, classSubclasses, classAllSubclasses,
classMethods (including inheritance and deduplication),
classCanUnderstandFromName (including inherited selectors),
classAllFieldNames (inherited),
classRemoveFromSystem, classRemoveFromSystemByName, metaclass primitives
(thisClass, classMethods, localClassMethods, includesSelector, allMethods).

Uses a minimal setup (pg + ETS hierarchy table) with dynamically-created
test classes via beamtalk_class_builder.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

%%% ============================================================================
%%% Setup / Teardown
%%% ============================================================================

setup() ->
    beamtalk_test_boot:registry(),
    [].

%% Like setup/0, but records workspace capabilities so the Behaviour
%% workspace guards (beamtalk_capability:require_workspace/1) pass.
setup_workspace() ->
    Result = setup(),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    %% BT-4792: install the workspace callback the way the capability guard does.
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    Result.

teardown_workspace(ClassNames) ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear(),
    teardown(ClassNames).

teardown(ClassNames) ->
    lists:foreach(
        fun(ClassName) ->
            case beamtalk_class_registry:whereis_class(ClassName) of
                undefined ->
                    ok;
                Pid when is_pid(Pid) ->
                    beamtalk_test_proc:stop(Pid)
            end
        end,
        ClassNames
    ),
    ok = beamtalk_test_repl:release_xref().

%% Create a class and return {ClassObj, Pid}.
register_class(ClassName, FieldSpecs, MethodSpecs) ->
    State = #{
        className => ClassName,
        superclassRef => 'Object',
        fieldSpecs => FieldSpecs,
        methodSpecs => MethodSpecs
    },
    {ok, Pid} = beamtalk_class_builder:register(State),
    Tag = beamtalk_class_registry:class_object_tag(ClassName),
    Module = beamtalk_object_class:module_name(Pid),
    ClassObj = beamtalk_class_object:new(ClassName, Pid),
    {ClassObj, Pid}.

%% Create a class with class methods and return {ClassObj, Pid}.
register_class_with_class_methods(ClassName, FieldSpecs, MethodSpecs, ClassMethodSpecs) ->
    State = #{
        className => ClassName,
        superclassRef => 'Object',
        fieldSpecs => FieldSpecs,
        methodSpecs => MethodSpecs,
        classMethods => ClassMethodSpecs
    },
    {ok, Pid} = beamtalk_class_builder:register(State),
    Tag = beamtalk_class_registry:class_object_tag(ClassName),
    Module = beamtalk_object_class:module_name(Pid),
    ClassObj = beamtalk_class_object:new(ClassName, Pid),
    {ClassObj, Pid}.

%% Create a class with a specific superclass and return {ClassObj, Pid}.
register_class_with_super(ClassName, SuperclassRef, FieldSpecs, MethodSpecs) ->
    State = #{
        className => ClassName,
        superclassRef => SuperclassRef,
        fieldSpecs => FieldSpecs,
        methodSpecs => MethodSpecs
    },
    {ok, Pid} = beamtalk_class_builder:register(State),
    Tag = beamtalk_class_registry:class_object_tag(ClassName),
    Module = beamtalk_object_class:module_name(Pid),
    ClassObj = beamtalk_class_object:new(ClassName, Pid),
    {ClassObj, Pid}.

%%% ============================================================================
%%% metaclassNew/0 — always raises instantiation_error
%%% ============================================================================

metaclass_new_raises_test() ->
    ?assertBtError(instantiation_error, beamtalk_behaviour_intrinsics:metaclassNew()).

metaclass_new_message_names_problem_test() ->
    %% BT-6197: the message says what went wrong (same form as `Integer new`);
    %% the hint says how to get a metaclass.
    ?assertBtErrorMatch(
        #beamtalk_error{
            kind = instantiation_error,
            class = 'Metaclass',
            selector = new,
            message = {beamtalk_string, <<"Cannot call 'new' on Metaclass">>},
            hint = {beamtalk_string, <<"Use x class class to obtain a metaclass">>}
        },
        beamtalk_behaviour_intrinsics:metaclassNew()
    ).

%%% ============================================================================
%%% classClass/1 — returns a Metaclass-tagged object
%%% ============================================================================

class_class_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1088BiClassClass', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                MetaObj = beamtalk_behaviour_intrinsics:classClass(ClassObj),
                ?assert(beamtalk_class_object:is_metaclass(MetaObj)),
                ?assertEqual(Pid, beamtalk_class_object:pid(MetaObj))
            end)
        end),
        %%% ============================================================================
        %%% className/1
        %%% ============================================================================
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1088BiClassName', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                ?assertEqual(
                    'BT1088BiClassName',
                    beamtalk_behaviour_intrinsics:className(ClassObj)
                )
            end)
        end),
        %%% ============================================================================
        %%% classLocalMethods/1
        %%% ============================================================================
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1088BiNoMethods', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                Methods = beamtalk_behaviour_intrinsics:classLocalMethods(ClassObj),
                ?assert(is_list(Methods)),
                ?assertEqual([], Methods)
            end)
        end),
        ?_test(begin
            MethodFun = fun(_Self, _Args, State) -> {reply, ok, State, _Self} end,
            {ClassObj, Pid} = register_class(
                'BT1088BiWithMethods',
                #{},
                #{'getValue' => MethodFun, 'setValue:' => MethodFun}
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                Methods = beamtalk_behaviour_intrinsics:classLocalMethods(ClassObj),
                ?assert(lists:member('getValue', Methods)),
                ?assert(lists:member('setValue:', Methods))
            end)
        end),
        %% classLocalMethods on metaclass object returns class methods
        ?_test(begin
            ClassMethodFun = fun(_Self) -> ok end,
            {_ClassObj, Pid} = register_class_with_class_methods(
                'BT1635MetaHasMethods',
                #{},
                #{},
                #{'myClassMethod' => ClassMethodFun, 'otherClassMethod' => ClassMethodFun}
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                %% Build metaclass object: class = 'Metaclass', same pid
                MetaObj = beamtalk_class_object:new_meta(
                    beamtalk_object_class_read:class_name_safe(Pid), Pid
                ),
                Methods = beamtalk_behaviour_intrinsics:classLocalMethods(MetaObj),
                ?assert(is_list(Methods)),
                ?assert(lists:member('myClassMethod', Methods)),
                ?assert(lists:member('otherClassMethod', Methods))
            end)
        end),
        %% classLocalMethods on metaclass with no class methods returns []
        ?_test(begin
            MethodFun = fun(_Self, _Args, State) -> {reply, ok, State, _Self} end,
            {_ClassObj, Pid} = register_class(
                'BT1635MetaNoMethods',
                #{},
                #{'instanceMethod' => MethodFun}
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                MetaObj = beamtalk_class_object:new_meta(
                    beamtalk_object_class_read:class_name_safe(Pid), Pid
                ),
                Methods = beamtalk_behaviour_intrinsics:classLocalMethods(MetaObj),
                ?assert(is_list(Methods)),
                ?assertEqual([], Methods),
                %% Verify instance methods are NOT returned
                ?assertNot(lists:member('instanceMethod', Methods))
            end)
        end),
        %% classIncludesSelector on metaclass checks class methods
        ?_test(begin
            ClassMethodFun = fun(_Self) -> ok end,
            {_ClassObj, Pid} = register_class_with_class_methods(
                'BT1635MetaIncludes',
                #{},
                #{},
                #{'myClassMethod' => ClassMethodFun}
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                MetaObj = beamtalk_class_object:new_meta(
                    beamtalk_object_class_read:class_name_safe(Pid), Pid
                ),
                ?assert(
                    beamtalk_behaviour_intrinsics:classIncludesSelector(
                        MetaObj, 'myClassMethod'
                    )
                ),
                ?assertNot(
                    beamtalk_behaviour_intrinsics:classIncludesSelector(
                        MetaObj, 'bogusMethod'
                    )
                )
            end)
        end),
        %%% ============================================================================
        %%% classFieldNames/1
        %%% ============================================================================
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1088BiNoFields', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                Fields = beamtalk_behaviour_intrinsics:classFieldNames(ClassObj),
                ?assert(is_list(Fields)),
                ?assertEqual([], Fields)
            end)
        end),
        ?_test(begin
            {ClassObj, Pid} = register_class(
                'BT1088BiWithFields',
                #{x => 0, y => 0},
                #{}
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                Fields = beamtalk_behaviour_intrinsics:classFieldNames(ClassObj),
                ?assert(is_list(Fields)),
                ?assert(lists:member(x, Fields)),
                ?assert(lists:member(y, Fields))
            end)
        end),
        %%% ============================================================================
        %%% classIncludesSelector/2
        %%% ============================================================================
        ?_test(begin
            MethodFun = fun(_Self, _Args, State) -> {reply, ok, State, _Self} end,
            {ClassObj, Pid} = register_class(
                'BT1088BiSelectorTrue',
                #{},
                #{'increment' => MethodFun}
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                ?assert(
                    beamtalk_behaviour_intrinsics:classIncludesSelector(ClassObj, 'increment')
                )
            end)
        end),
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1088BiSelectorFalse', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                ?assertNot(
                    beamtalk_behaviour_intrinsics:classIncludesSelector(ClassObj, 'nonExistent')
                )
            end)
        end),
        %%% ============================================================================
        %%% classDoc/1 and classSetDoc/2
        %%% ============================================================================
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1088BiDocNil', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                ?assertEqual(nil, beamtalk_behaviour_intrinsics:classDoc(ClassObj))
            end)
        end),
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1088BiDocSet', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                Doc = <<"This is a test class">>,
                RetObj = beamtalk_behaviour_intrinsics:classSetDoc(ClassObj, Doc),
                ?assertEqual(ClassObj, RetObj),
                ?assertEqual(
                    {beamtalk_string, Doc}, beamtalk_behaviour_intrinsics:classDoc(ClassObj)
                )
            end)
        end),
        %%% ============================================================================
        %%% classSetMethodDoc/3 and classDocForMethod/2
        %%% ============================================================================
        ?_test(begin
            MethodFun = fun(_Self, _Args, State) -> {reply, ok, State, _Self} end,
            {ClassObj, Pid} = register_class(
                'BT1088BiMethodDoc',
                #{},
                #{'myMethod' => MethodFun}
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                Doc = <<"Does something useful">>,
                RetObj = beamtalk_behaviour_intrinsics:classSetMethodDoc(
                    ClassObj, 'myMethod', Doc
                ),
                ?assertEqual(ClassObj, RetObj),
                ?assertEqual(
                    {beamtalk_string, Doc},
                    beamtalk_behaviour_intrinsics:classDocForMethod(ClassObj, 'myMethod')
                )
            end)
        end),
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1088BiDocForMethod', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                ?assertEqual(
                    nil,
                    beamtalk_behaviour_intrinsics:classDocForMethod(ClassObj, 'nosuchMethod')
                )
            end)
        end),
        %%% ============================================================================
        %%% metaclassSuperclass/1 — via beamtalk_object_class_read:superclass_safe(Pid)
        %%% ============================================================================
        %% metaclassSuperclass/1 now calls beamtalk_object_class_read:superclass_safe(Pid)
        %% directly (apply_class_info/2 ensures the gen_server always holds the correct superclass).
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1169BiSuperclassNoMeta', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                MetaObj = beamtalk_behaviour_intrinsics:classClass(ClassObj),
                Result = beamtalk_behaviour_intrinsics:metaclassSuperclass(MetaObj),
                %% If Object is registered (full test suite), returns its metaclass;
                %% otherwise nil.
                case beamtalk_class_registry:whereis_class('Object') of
                    undefined ->
                        ?assertEqual(nil, Result);
                    _ ->
                        ?assert(beamtalk_class_object:is_metaclass(Result))
                end
            end)
        end),
        ?_test(begin
            {_ParentObj, ParentPid} = register_class('BT1792BiMetaSuperParent', #{}, #{}),
            {ClassObj, ChildPid} = register_class_with_super(
                'BT1792BiMetaSuperChild', 'BT1792BiMetaSuperParent', #{}, #{}
            ),
            beamtalk_test_class:with_class([ChildPid, ParentPid], fun() ->
                MetaObj = beamtalk_behaviour_intrinsics:classClass(ClassObj),
                Result = beamtalk_behaviour_intrinsics:metaclassSuperclass(MetaObj),
                %% Should return the metaclass of the parent
                ?assert(beamtalk_class_object:is_metaclass(Result))
            end)
        end),
        %%% ============================================================================
        %%% classSubclasses/1
        %%% ============================================================================
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1088BiLeafClass', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                Subclasses = beamtalk_behaviour_intrinsics:classSubclasses(ClassObj),
                ?assert(is_list(Subclasses)),
                ?assertEqual([], Subclasses)
            end)
        end),
        %%% ============================================================================
        %%% classSuperclass/1
        %%% ============================================================================
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1792BiSuperclass', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                Super = beamtalk_behaviour_intrinsics:classSuperclass(ClassObj),
                %% Superclass is 'Object'. If Object is registered (full test suite),
                %% we get a class object; if not (isolated eunit), we get nil.
                case beamtalk_class_registry:whereis_class('Object') of
                    undefined ->
                        ?assertEqual(nil, Super);
                    _ ->
                        ?assert(beamtalk_class_object:is_class(Super)),
                        ?assertEqual(
                            'Object',
                            beamtalk_behaviour_intrinsics:className(Super)
                        )
                end
            end)
        end),
        ?_test(begin
            {_ParentObj, ParentPid} = register_class('BT1792BiSuperParent', #{}, #{}),
            {ChildObj, ChildPid} = register_class_with_super(
                'BT1792BiSuperChild', 'BT1792BiSuperParent', #{}, #{}
            ),
            beamtalk_test_class:with_class([ChildPid, ParentPid], fun() ->
                Super = beamtalk_behaviour_intrinsics:classSuperclass(ChildObj),
                ?assert(beamtalk_class_object:is_class(Super)),
                ?assertEqual(
                    'BT1792BiSuperParent',
                    beamtalk_behaviour_intrinsics:className(Super)
                )
            end)
        end),
        %%% ============================================================================
        %%% classAllSuperclasses/1
        %%% ============================================================================
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1792BiAllSupers', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                Supers = beamtalk_behaviour_intrinsics:classAllSuperclasses(ClassObj),
                ?assert(is_list(Supers))
            end)
        end),
        ?_test(begin
            {_GrandObj, GrandPid} = register_class('BT1792BiGrand', #{}, #{}),
            {_ParentObj, ParentPid} = register_class_with_super(
                'BT1792BiMiddle', 'BT1792BiGrand', #{}, #{}
            ),
            {ChildObj, ChildPid} = register_class_with_super(
                'BT1792BiBottom', 'BT1792BiMiddle', #{}, #{}
            ),
            beamtalk_test_class:with_class([ChildPid, ParentPid, GrandPid], fun() ->
                Supers = beamtalk_behaviour_intrinsics:classAllSuperclasses(ChildObj),
                SuperNames = [beamtalk_behaviour_intrinsics:className(S) || S <- Supers],
                ?assert(lists:member('BT1792BiMiddle', SuperNames)),
                ?assert(lists:member('BT1792BiGrand', SuperNames))
            end)
        end),
        %%% ============================================================================
        %%% classAllSubclasses/1
        %%% ============================================================================
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1792BiAllSubEmpty', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                AllSub = beamtalk_behaviour_intrinsics:classAllSubclasses(ClassObj),
                ?assert(is_list(AllSub)),
                ?assertEqual([], AllSub)
            end)
        end),
        ?_test(begin
            {ParentObj, ParentPid} = register_class('BT1792BiParent', #{}, #{}),
            {_ChildObj, ChildPid} = register_class_with_super(
                'BT1792BiChild', 'BT1792BiParent', #{}, #{}
            ),
            beamtalk_test_class:with_class([ChildPid, ParentPid], fun() ->
                Subclasses = beamtalk_behaviour_intrinsics:classSubclasses(ParentObj),
                SubNames = [beamtalk_behaviour_intrinsics:className(S) || S <- Subclasses],
                ?assert(lists:member('BT1792BiChild', SubNames)),
                %% Also test allSubclasses
                AllSub = beamtalk_behaviour_intrinsics:classAllSubclasses(ParentObj),
                AllSubNames = [beamtalk_behaviour_intrinsics:className(S) || S <- AllSub],
                ?assert(lists:member('BT1792BiChild', AllSubNames))
            end)
        end),
        %%% ============================================================================
        %%% classMethods/1 — full inheritance chain
        %%% ============================================================================
        ?_test(begin
            MethodFun = fun(_Self, _Args, State) -> {reply, ok, State, _Self} end,
            {ClassObj, Pid} = register_class(
                'BT1792BiMethodsFull',
                #{},
                #{'foo' => MethodFun, 'bar' => MethodFun}
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                Methods = beamtalk_behaviour_intrinsics:classMethods(ClassObj),
                ?assert(is_list(Methods)),
                ?assert(lists:member('foo', Methods)),
                ?assert(lists:member('bar', Methods))
            end)
        end),
        %%% ============================================================================
        %%% classCanUnderstandFromName/2
        %%% ============================================================================
        ?_test(begin
            MethodFun = fun(_Self, _Args, State) -> {reply, ok, State, _Self} end,
            {_ClassObj, Pid} = register_class(
                'BT1792BiCanUnderstandName',
                #{},
                #{'ping' => MethodFun}
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                ?assert(
                    beamtalk_behaviour_intrinsics:classCanUnderstandFromName(
                        'BT1792BiCanUnderstandName', 'ping'
                    )
                )
            end)
        end),
        ?_test(begin
            {_ClassObj, Pid} = register_class('BT1792BiCanUnderstandNameNo', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                ?assertNot(
                    beamtalk_behaviour_intrinsics:classCanUnderstandFromName(
                        'BT1792BiCanUnderstandNameNo', 'missing'
                    )
                )
            end)
        end)
    ]}.

class_can_understand_from_name_unregistered_test() ->
    %% An unregistered class name should return false
    ?assertNot(
        beamtalk_behaviour_intrinsics:classCanUnderstandFromName(
            'BT1792NoSuchClass', 'anything'
        )
    ).

%%% ============================================================================
%%% classAllFieldNames/1
%%% ============================================================================

class_all_field_names_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        ?_test(begin
            {ClassObj, Pid} = register_class(
                'BT1792BiAllFields',
                #{x => 0, y => 0},
                #{}
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                AllFields = beamtalk_behaviour_intrinsics:classAllFieldNames(ClassObj),
                ?assert(is_list(AllFields)),
                ?assert(lists:member(x, AllFields)),
                ?assert(lists:member(y, AllFields))
            end)
        end),
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1792BiAllFieldsEmpty', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                AllFields = beamtalk_behaviour_intrinsics:classAllFieldNames(ClassObj),
                ?assert(is_list(AllFields))
            end)
        end),
        %%% ============================================================================
        %%% metaclassThisClass/1
        %%% ============================================================================
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1792BiMetaThisClass', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                MetaObj = beamtalk_behaviour_intrinsics:classClass(ClassObj),
                ThisClass = beamtalk_behaviour_intrinsics:metaclassThisClass(MetaObj),
                ?assert(beamtalk_class_object:is_class(ThisClass)),
                ?assertEqual(
                    'BT1792BiMetaThisClass',
                    beamtalk_behaviour_intrinsics:className(ThisClass)
                )
            end)
        end),
        %%% ============================================================================
        %%% metaclassAllMethods/1
        %%% ============================================================================
        ?_test(begin
            ClassMethodFun = fun(_Self) -> ok end,
            {ClassObj, Pid} = register_class_with_class_methods(
                'BT1792BiMetaAllMethods',
                #{},
                #{},
                #{'myClassFn' => ClassMethodFun}
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                MetaObj = beamtalk_behaviour_intrinsics:classClass(ClassObj),
                AllMethods = beamtalk_behaviour_intrinsics:metaclassAllMethods(MetaObj),
                ?assert(is_list(AllMethods)),
                %% Should include the class method we defined
                ?assert(lists:member('myClassFn', AllMethods))
            end)
        end),
        %%% ============================================================================
        %%% metaclassClassMethods/1
        %%% ============================================================================
        ?_test(begin
            ClassMethodFun = fun(_Self) -> ok end,
            {ClassObj, Pid} = register_class_with_class_methods(
                'BT1792BiMetaClassMethods',
                #{},
                #{},
                #{'classM1' => ClassMethodFun, 'classM2' => ClassMethodFun}
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                MetaObj = beamtalk_behaviour_intrinsics:classClass(ClassObj),
                ClassMethods = beamtalk_behaviour_intrinsics:metaclassClassMethods(MetaObj),
                ?assert(is_list(ClassMethods)),
                ?assert(lists:member('classM1', ClassMethods)),
                ?assert(lists:member('classM2', ClassMethods))
            end)
        end),
        %%% ============================================================================
        %%% metaclassLocalClassMethods/1
        %%% ============================================================================
        ?_test(begin
            ClassMethodFun = fun(_Self) -> ok end,
            {ClassObj, Pid} = register_class_with_class_methods(
                'BT1792BiMetaLocalClassM',
                #{},
                #{},
                #{'localCM' => ClassMethodFun}
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                MetaObj = beamtalk_behaviour_intrinsics:classClass(ClassObj),
                LocalCM = beamtalk_behaviour_intrinsics:metaclassLocalClassMethods(MetaObj),
                ?assert(is_list(LocalCM)),
                ?assert(lists:member('localCM', LocalCM))
            end)
        end),
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1792BiMetaLocalEmpty', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                MetaObj = beamtalk_behaviour_intrinsics:classClass(ClassObj),
                LocalCM = beamtalk_behaviour_intrinsics:metaclassLocalClassMethods(MetaObj),
                ?assert(is_list(LocalCM)),
                ?assertEqual([], LocalCM)
            end)
        end),
        %%% ============================================================================
        %%% metaclassIncludesSelector/2
        %%% ============================================================================
        ?_test(begin
            ClassMethodFun = fun(_Self) -> ok end,
            {ClassObj, Pid} = register_class_with_class_methods(
                'BT1792BiMetaInclSel',
                #{},
                #{},
                #{'checkMe' => ClassMethodFun}
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                MetaObj = beamtalk_behaviour_intrinsics:classClass(ClassObj),
                ?assert(
                    beamtalk_behaviour_intrinsics:metaclassIncludesSelector(
                        MetaObj, 'checkMe'
                    )
                )
            end)
        end),
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1792BiMetaInclSelNo', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                MetaObj = beamtalk_behaviour_intrinsics:classClass(ClassObj),
                ?assertNot(
                    beamtalk_behaviour_intrinsics:metaclassIncludesSelector(
                        MetaObj, 'nope'
                    )
                )
            end)
        end),
        %%% ============================================================================
        %%% classConformsTo/2 and classProtocols/1
        %%% ============================================================================
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1792BiConformsTo', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                %% Unknown protocol returns false
                ?assertNot(
                    beamtalk_behaviour_intrinsics:classConformsTo(
                        ClassObj, 'NoSuchProtocol'
                    )
                )
            end)
        end),
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1792BiProtocols', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                Protocols = beamtalk_behaviour_intrinsics:classProtocols(ClassObj),
                ?assert(is_list(Protocols))
            end)
        end),
        %%% ============================================================================
        %%% classSourceFile/1
        %%% ============================================================================
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1792BiSourceFile', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                %% Dynamic classes have no source file
                ?assertEqual(
                    nil,
                    beamtalk_behaviour_intrinsics:classSourceFile(ClassObj)
                )
            end)
        end),
        %%% ============================================================================
        %%% classLiveName/1 (BT-6291; moved from beamtalk_interface:liveClassName/1)
        %%% ============================================================================
        ?_test(begin
            {ClassObj, Pid} = register_class('BT6291LiveName', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                MetaObj = {?BT_METACLASS_OBJECT_TAG, 'BT6291LiveName', Pid},
                ?assertEqual(
                    'BT6291LiveName', beamtalk_behaviour_intrinsics:classLiveName(ClassObj)
                ),
                ?assertEqual('BT6291LiveName', beamtalk_behaviour_intrinsics:classLiveName(MetaObj))
            end)
        end),
        ?_test(begin
            Dead = spawn(fun() -> ok end),
            MRef = monitor(process, Dead),
            ?awaitMessage({'DOWN', MRef, process, Dead, _}),
            ?assertEqual(
                nil,
                beamtalk_behaviour_intrinsics:classLiveName({?BT_CLASS_OBJECT_TAG, 'Gone', Dead})
            )
        end),
        %% A class killed untrappably keeps its reverse-index row (terminate/2 did
        %% not run) and is awaiting auto-restart: crashed, not removed.
        ?_test(begin
            Dead = spawn(fun() -> ok end),
            MRef = monitor(process, Dead),
            ?awaitMessage({'DOWN', MRef, process, Dead, _}),
            ok = beamtalk_class_registry:record_class_pid(Dead, 'BT6291Crashed'),
            try
                ?assertEqual(
                    'BT6291Crashed',
                    beamtalk_behaviour_intrinsics:classLiveName(
                        {?BT_CLASS_OBJECT_TAG, 'BT6291Crashed', Dead}
                    )
                )
            after
                ok = beamtalk_class_registry:forget_class_pids(Dead, 'BT6291Crashed')
            end
        end),
        %% BT-6776: a send through a removed class object goes to the class that
        %% holds the name now. If that one stops during the call, the caller gets
        %% `class_not_found`, not the raw `gen_server:call` exit.
        ?_test(begin
            {_ClassObj, Pid} = register_class('BT6776Holder', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                Removed = spawn(fun() -> ok end),
                MRef = monitor(process, Removed),
                ?awaitMessage({'DOWN', MRef, process, Removed, _}),
                ok = beamtalk_class_registry:record_class_pid(Removed, 'BT6776Holder'),
                ok = beamtalk_class_registry:forget_class_pids(Removed, 'BT6776Holder'),
                Stops = fun(Reason) ->
                    fun(Holder) -> exit({Reason, {gen_server, call, [Holder, message]}}) end
                end,
                Send = fun(Action) ->
                    beamtalk_class_dispatch_recovery:handle_class_crash_recovery(
                        Removed, answer, Action
                    )
                end,
                ?assertBtError(class_not_found, Send(Stops(normal))),
                ?assertBtError(class_not_found, Send(Stops(shutdown))),
                ?assertExit({killed, _}, Send(Stops(killed)))
            end)
        end),
        %% BT-6776: a removal drops the class's row before its reverse-index rows.
        %% The class is removed from that moment: its reads answer
        %% `class_not_found`, so `liveName` must not still name it, or a walk that
        %% rechecks a failed read (`liveClassesIn:`) re-raises.
        ?_test(begin
            {ClassObj, Pid} = register_class('BT6776MidRemoval', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                MetaObj = {?BT_METACLASS_OBJECT_TAG, 'BT6776MidRemoval', Pid},
                ok = beamtalk_class_removal:mark('BT6776MidRemoval'),
                try
                    %% Marked, row still there: not removed yet.
                    ?assertEqual(
                        'BT6776MidRemoval', beamtalk_behaviour_intrinsics:classLiveName(ClassObj)
                    ),
                    %% The teardown's first step, without the rest.
                    true = beamtalk_class_metadata:delete_if_owner('BT6776MidRemoval', Pid),
                    ?assertBtError(
                        class_not_found, beamtalk_behaviour_intrinsics:classLocalMethods(ClassObj)
                    ),
                    ?assertEqual(nil, beamtalk_behaviour_intrinsics:classLiveName(ClassObj)),
                    ?assertEqual(nil, beamtalk_behaviour_intrinsics:classLiveName(MetaObj)),
                    %% A real send is intercepted in class dispatch and never
                    %% reaches the primitive.
                    ?assertEqual(nil, beamtalk_message_dispatch:send(ClassObj, liveName, [])),
                    ?assertEqual(nil, beamtalk_message_dispatch:send(MetaObj, liveName, []))
                after
                    ok = beamtalk_class_removal:unmark('BT6776MidRemoval')
                end
            end)
        end),
        %%% ============================================================================
        %%% classClass/1 — idempotent on metaclass objects
        %%% ============================================================================
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1792BiClassClassIdem', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                MetaObj = beamtalk_behaviour_intrinsics:classClass(ClassObj),
                MetaMetaObj = beamtalk_behaviour_intrinsics:classClass(MetaObj),
                %% classClass is idempotent — MetaObj == MetaMetaObj
                ?assert(beamtalk_class_object:is_metaclass(MetaMetaObj)),
                ?assertEqual(
                    beamtalk_class_object:pid(MetaObj),
                    beamtalk_class_object:pid(MetaMetaObj)
                )
            end)
        end),
        %%% ============================================================================
        %%% Additional coverage tests
        %%% ============================================================================
        %%% --- classAllSubclasses/1 — multi-level hierarchy ---
        ?_test(begin
            {GrandObj, GrandPid} = register_class('BT1959AllSubGrand', #{}, #{}),
            {_ParentObj, ParentPid} = register_class_with_super(
                'BT1959AllSubParent', 'BT1959AllSubGrand', #{}, #{}
            ),
            {_ChildObj, ChildPid} = register_class_with_super(
                'BT1959AllSubChild', 'BT1959AllSubParent', #{}, #{}
            ),
            beamtalk_test_class:with_class([ChildPid, ParentPid, GrandPid], fun() ->
                AllSub = beamtalk_behaviour_intrinsics:classAllSubclasses(GrandObj),
                AllSubNames = [beamtalk_behaviour_intrinsics:className(S) || S <- AllSub],
                ?assert(lists:member('BT1959AllSubParent', AllSubNames)),
                ?assert(lists:member('BT1959AllSubChild', AllSubNames)),
                ?assertEqual(2, length(AllSub))
            end)
        end),
        %%% --- classMethods/1 — inherited methods from parent ---
        ?_test(begin
            MethodFun = fun(_Self, _Args, State) -> {reply, ok, State, _Self} end,
            {_ParentObj, ParentPid} = register_class(
                'BT1959MethodsParent',
                #{},
                #{'parentMethod' => MethodFun}
            ),
            {ChildObj, ChildPid} = register_class_with_super(
                'BT1959MethodsChild',
                'BT1959MethodsParent',
                #{},
                #{'childMethod' => MethodFun}
            ),
            beamtalk_test_class:with_class([ChildPid, ParentPid], fun() ->
                Methods = beamtalk_behaviour_intrinsics:classMethods(ChildObj),
                ?assert(lists:member('childMethod', Methods)),
                ?assert(lists:member('parentMethod', Methods))
            end)
        end),
        %% classMethods on metaclass receiver collects class methods
        ?_test(begin
            ClassMethodFun = fun(_Self) -> ok end,
            {_ClassObj, Pid} = register_class_with_class_methods(
                'BT1959MethodsMeta',
                #{},
                #{},
                #{'metaFoo' => ClassMethodFun}
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                MetaObj = beamtalk_class_object:new_meta(
                    beamtalk_object_class_read:class_name_safe(Pid), Pid
                ),
                Methods = beamtalk_behaviour_intrinsics:classMethods(MetaObj),
                ?assert(is_list(Methods)),
                ?assert(lists:member('metaFoo', Methods))
            end)
        end),
        %%% --- classCanUnderstandFromName/2 — inherited selectors ---
        ?_test(begin
            MethodFun = fun(_Self, _Args, State) -> {reply, ok, State, _Self} end,
            {_ParentObj, ParentPid} = register_class(
                'BT1959CanUndNameParent',
                #{},
                #{'fromParent' => MethodFun}
            ),
            {_ChildObj, ChildPid} = register_class_with_super(
                'BT1959CanUndNameChild', 'BT1959CanUndNameParent', #{}, #{}
            ),
            beamtalk_test_class:with_class([ChildPid, ParentPid], fun() ->
                ?assert(
                    beamtalk_behaviour_intrinsics:classCanUnderstandFromName(
                        'BT1959CanUndNameChild', 'fromParent'
                    )
                )
            end)
        end),
        %%% --- classAllFieldNames/1 — inherited fields from parent ---
        ?_test(begin
            {_ParentObj, ParentPid} = register_class(
                'BT1959FieldsParent',
                #{x => 0},
                #{}
            ),
            {ChildObj, ChildPid} = register_class_with_super(
                'BT1959FieldsChild',
                'BT1959FieldsParent',
                #{y => 0},
                #{}
            ),
            beamtalk_test_class:with_class([ChildPid, ParentPid], fun() ->
                AllFields = beamtalk_behaviour_intrinsics:classAllFieldNames(ChildObj),
                ?assert(lists:member(x, AllFields)),
                ?assert(lists:member(y, AllFields))
            end)
        end),
        %%% --- classSetDoc/2 — overwrite existing doc ---
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1959DocOverwrite', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                Doc1 = <<"First doc">>,
                Doc2 = <<"Updated doc">>,
                beamtalk_behaviour_intrinsics:classSetDoc(ClassObj, Doc1),
                ?assertEqual(
                    {beamtalk_string, Doc1}, beamtalk_behaviour_intrinsics:classDoc(ClassObj)
                ),
                beamtalk_behaviour_intrinsics:classSetDoc(ClassObj, Doc2),
                ?assertEqual(
                    {beamtalk_string, Doc2}, beamtalk_behaviour_intrinsics:classDoc(ClassObj)
                )
            end)
        end),
        %%% --- classDocForMethod/2 — method exists but no doc ---
        ?_test(begin
            MethodFun = fun(_Self, _Args, State) -> {reply, ok, State, _Self} end,
            {ClassObj, Pid} = register_class(
                'BT1959DocNoDoc',
                #{},
                #{'undocumented' => MethodFun}
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                %% Method exists but has no doc set — should return nil
                ?assertEqual(
                    nil,
                    beamtalk_behaviour_intrinsics:classDocForMethod(ClassObj, 'undocumented')
                )
            end)
        end),
        %%% --- classSetMethodDoc/3 — overwrite existing method doc ---
        ?_test(begin
            MethodFun = fun(_Self, _Args, State) -> {reply, ok, State, _Self} end,
            {ClassObj, Pid} = register_class(
                'BT1959MethodDocOvr',
                #{},
                #{'documented' => MethodFun}
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                Doc1 = <<"First method doc">>,
                Doc2 = <<"Updated method doc">>,
                beamtalk_behaviour_intrinsics:classSetMethodDoc(ClassObj, 'documented', Doc1),
                ?assertEqual(
                    {beamtalk_string, Doc1},
                    beamtalk_behaviour_intrinsics:classDocForMethod(ClassObj, 'documented')
                ),
                beamtalk_behaviour_intrinsics:classSetMethodDoc(ClassObj, 'documented', Doc2),
                ?assertEqual(
                    {beamtalk_string, Doc2},
                    beamtalk_behaviour_intrinsics:classDocForMethod(ClassObj, 'documented')
                )
            end)
        end)
    ]}.

%%% --- classRemoveFromSystemByName/1 — class not found ---

class_remove_from_system_by_name_not_found_test() ->
    ?assertBtError(
        class_not_found,
        beamtalk_behaviour_intrinsics:classRemoveFromSystemByName('BT1959NoSuchClass')
    ).

%%% --- classRemoveFromSystemByName/1 — has subclasses ---

class_remove_from_system_has_subclasses_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        ?_test(begin
            {_ParentObj, ParentPid} = register_class('BT1959RemoveParent', #{}, #{}),
            {_ChildObj, ChildPid} = register_class_with_super(
                'BT1959RemoveChild', 'BT1959RemoveParent', #{}, #{}
            ),
            beamtalk_test_class:with_class([ChildPid, ParentPid], fun() ->
                %% Should raise because parent has subclasses
                ?assertBtError(
                    runtime_error,
                    beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(
                        'BT1959RemoveParent'
                    )
                )
            end)
        end)
    ]}.

%%% --- classRemoveFromSystemByName/1 — busy class is waited for (BT-4290) ---
%%% The BT-4290 probe only runs when the class process is waiting on the
%%% caller. A class that is merely busy for longer than the probe timeout
%%% (here: suspended for 700 ms against a 200 ms probe timeout, BT-6081) is
%%% waited for and removed, as before.

class_remove_from_system_waits_for_busy_class_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {timeout, 30,
            ?_test(begin
                {_ClassObj, Pid} = register_class('BT4290RemoveBusy', #{}, #{}),
                beamtalk_test_class:with_class(Pid, fun() ->
                    %% Only the suspending process may resume, so one helper
                    %% does both.
                    Self = self(),
                    spawn(fun() ->
                        true = erlang:suspend_process(Pid),
                        Self ! suspended,
                        %% sleep: holds the class process busy past the probe timeout (class 2)
                        timer:sleep(700),
                        erlang:resume_process(Pid)
                    end),
                    receive
                        suspended -> ok
                    end,
                    ?assertEqual(
                        nil,
                        beamtalk_test_boot:with_app_env(
                            beamtalk_runtime,
                            class_responsive_timeout_ms,
                            200,
                            fun() ->
                                beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(
                                    'BT4290RemoveBusy'
                                )
                            end
                        )
                    ),
                    ?assertEqual(
                        undefined,
                        beamtalk_class_registry:whereis_class('BT4290RemoveBusy')
                    )
                end)
            end)}
    ]}.

%%% --- classRemoveFromSystemByName/1 — class dies between unwatch and stop (BT-6420) ---
%%% The class monitor is unwatched, then the class process is stopped. A class
%%% that dies in that window must not make the stop exit `noproc` into the
%%% caller: the class is gone either way. meck (passthrough) on
%%% beamtalk_class_monitor:unwatch/1 kills the class right after the real
%%% unwatch, which lands the kill exactly in the window.

class_remove_from_system_class_dies_after_unwatch_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        ?_test(begin
            {_ClassObj, Pid} = register_class('BT6420DiesAfterUnwatch', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                ok = meck:new(beamtalk_class_monitor, [passthrough, no_link]),
                try
                    meck:expect(beamtalk_class_monitor, unwatch, fun(Name) ->
                        ok = meck:passthrough([Name]),
                        exit(Pid, kill),
                        ok = beamtalk_test_wait:dead(Pid, 1000)
                    end),
                    ?assertEqual(
                        nil,
                        beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(
                            'BT6420DiesAfterUnwatch'
                        )
                    )
                after
                    meck:unload(beamtalk_class_monitor)
                end,
                ?assertEqual(
                    undefined,
                    beamtalk_class_registry:whereis_class('BT6420DiesAfterUnwatch')
                ),
                ?assertEqual(
                    not_found,
                    beamtalk_class_metadata:lookup_module('BT6420DiesAfterUnwatch')
                ),
                ?assertEqual(
                    not_found, beamtalk_class_registry:class_name_for_pid(Pid)
                ),
                ?assertEqual(
                    {error, not_registered},
                    beamtalk_class_registry:recover_class('BT6420DiesAfterUnwatch')
                ),
                ?assertNot(is_process_alive(Pid))
            end)
        end)
    ]}.

%%% A send to the dead class from another process lazily restarts it inside the
%%% same window. The replacement must not survive the removal.
class_remove_from_system_lazy_recovery_in_window_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        ?_test(begin
            Self = self(),
            {_ClassObj, Pid} = register_class('BT6420RecoveredInWindow', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                ok = meck:new(beamtalk_class_monitor, [passthrough, no_link]),
                try
                    meck:expect(beamtalk_class_monitor, unwatch, fun(Name) ->
                        ok = meck:passthrough([Name]),
                        exit(Pid, kill),
                        ok = beamtalk_test_wait:dead(Pid, 1000),
                        %% A lazy restart by another sender (only when
                        %% the name is free, i.e. the first unwatch) puts a new process under the name. A
                        %% module-less test class is removed by
                        %% recover_class/1 rather than restarted, so
                        %% register the replacement directly.
                        case beamtalk_class_registry:whereis_class(Name) of
                            undefined ->
                                {_, NewPid} = register_class(Name, #{}, #{}),
                                Self ! {replacement, NewPid};
                            _ ->
                                ok
                        end,
                        ok
                    end),
                    ?assertEqual(
                        nil,
                        beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(
                            'BT6420RecoveredInWindow'
                        )
                    )
                after
                    meck:unload(beamtalk_class_monitor)
                end,
                NewPid =
                    receive
                        {replacement, P} -> P
                    after 0 -> error(no_replacement_registered)
                    end,
                ?assertNot(is_process_alive(NewPid)),
                ?assertEqual(
                    undefined,
                    beamtalk_class_registry:whereis_class('BT6420RecoveredInWindow')
                ),
                ?assertEqual(
                    not_found,
                    beamtalk_class_metadata:lookup_module('BT6420RecoveredInWindow')
                )
            end)
        end)
    ]}.

%%% --- removeFromSystem of a down class (BT-6480) ---
%%% A class whose process is dead and whose restart limit is spent is down.
%%% `removeFromSystem` removes it through
%%% `beamtalk_object_class_teardown:remove_dead_class_registration/3` (`silent`, the
%%% announcement runs after the module is unloaded) and clears the restart history,
%%% instead of raising the restart-limit error.

%% A module-backed class that is dead with the limit spent. (A module-less class is removed
%% when its process dies, so it is never down.) No class monitor runs here, so nothing
%% restarts it; the spent slots make a lazy restart refuse too.
start_module_class(Name, Mod) ->
    beamtalk_test_module:meta_module(Mod, #{
        module_abi => beamtalk_module_abi:abi(),
        superclass => nil,
        fields => [],
        method_info => #{}
    }),
    {ok, Pid} = beamtalk_class_builder:start_or_update(Name, #{
        superclass => none,
        instance_methods => #{},
        class_methods => #{},
        module => Mod
    }),
    Pid.

spend_limit_and_kill(Name, Pid) ->
    {Max, _Window} = beamtalk_class_restart_limit:limit(),
    lists:foreach(fun(_) -> ok = beamtalk_class_restart_limit:record(Name) end, lists:seq(1, Max)),
    ok = beamtalk_test_proc:kill_and_wait(Pid),
    ?assertMatch({error, {restart_limit, _, _, _}}, beamtalk_class_restart_limit:check(Name)).

make_down_class(Name, Mod) ->
    spend_limit_and_kill(Name, start_module_class(Name, Mod)).

remove_from_system_of_a_down_class_test_() ->
    {foreach, fun setup_workspace/0, fun teardown_workspace/1, [
        ?_test(begin
            Name = 'BT6480DownRemove',
            make_down_class(Name, bt6480_down_remove),
            ?assertEqual(nil, beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Name)),
            ?assertEqual(not_found, beamtalk_class_metadata:lookup_owner(Name)),
            ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
            %% The shared restart history is cleared.
            ?assertEqual(ok, beamtalk_class_restart_limit:check(Name)),
            %% The BEAM module is unloaded, as for a live class.
            ?assertNot(erlang:module_loaded(bt6480_down_remove))
        end),
        %% The instances of a down class outlive its process: they are stopped.
        ?_test(begin
            Name = 'BT6480DownActors',
            make_down_class(Name, bt6480_down_actors),
            Parent = self(),
            ActorPid = spawn(fun() ->
                erlang:put('$beamtalk_actor', Name),
                Parent ! {ready, self()},
                %% sleep: bounds the fake actor's life if the test dies before the removal
                receive
                    stop -> ok
                after 10000 -> ok
                end
            end),
            receive
                {ready, ActorPid} -> ok
            end,
            try
                ?assertEqual(nil, beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Name)),
                ?assertNot(is_process_alive(ActorPid)),
                ?assertNot(erlang:module_loaded(bt6480_down_actors))
            after
                exit(ActorPid, kill)
            end
        end),
        %% A define after the removal starts with a full budget.
        ?_test(begin
            Name = 'BT6480DownThenDefine',
            make_down_class(Name, bt6480_down_define),
            ?assertEqual(nil, beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Name)),
            Pid = start_module_class(Name, bt6480_down_define),
            beamtalk_test_class:with_class(Pid, fun() ->
                ?assertEqual(Pid, beamtalk_class_registry:whereis_class(Name)),
                ?assertEqual(ok, beamtalk_class_restart_limit:check(Name))
            end),
            beamtalk_test_module:unload(bt6480_down_define)
        end),
        %% A down class with a subclass is refused like a live one.
        ?_test(begin
            Name = 'BT6480DownParent',
            ParentPid = start_module_class(Name, bt6480_down_parent),
            {_, ChildPid} = register_class_with_super('BT6480DownChild', Name, #{}, #{}),
            spend_limit_and_kill(Name, ParentPid),
            ?assertBtError(
                runtime_error, beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Name)
            ),
            beamtalk_test_proc:stop(ChildPid),
            ?assertEqual(nil, beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Name)),
            ?assertNot(erlang:module_loaded(bt6480_down_parent))
        end)
    ]}.

%%% --- the three windows of a removal's teardown (BT-6493) ---
%%% Each is forced by a meck passthrough on the step the window follows, so the other
%%% actor runs at exactly that point: a define registering during the teardown, a row that
%%% vanishes after `recover_class/1`, and a teardown that wins the claim first.

%% Count the `ClassRemoved` announcements of `Name` while `Fun` runs.
count_class_removed(Name, Fun) ->
    Counter = counters:new(1, []),
    ok = meck:new(beamtalk_announcements, [passthrough, no_link]),
    try
        ok = meck:expect(beamtalk_announcements, system_announce_safe, fun
            ('ClassRemoved', #{className := N}) when N =:= Name ->
                counters:add(Counter, 1, 1),
                ok;
            (_, _) ->
                ok
        end),
        Fun(),
        counters:get(Counter, 1)
    after
        meck:unload(beamtalk_announcements)
    end.

remove_from_system_windows_test_() ->
    {foreach, fun setup_workspace/0, fun teardown_workspace/1, [
        %% 1. A define registers the class after the rows are torn down and before the
        %% module is unloaded: the removal wins, and announces once.
        ?_test(begin
            Name = 'BT6493DefineDuringTeardown',
            Mod = bt6493_define_during,
            make_down_class(Name, Mod),
            Removed = count_class_removed(Name, fun() ->
                ok = meck:new(beamtalk_object_class_teardown, [passthrough, no_link]),
                Counter = counters:new(1, []),
                ok = meck:expect(
                    beamtalk_object_class_teardown, remove_dead_class_registration, fun(
                        N, M, A
                    ) ->
                        Result = meck:passthrough([N, M, A]),
                        case counters:get(Counter, 1) of
                            0 ->
                                counters:add(Counter, 1, 1),
                                _ = start_module_class(N, Mod);
                            _ ->
                                ok
                        end,
                        Result
                    end
                ),
                try
                    ?assertEqual(
                        nil, beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Name)
                    )
                after
                    meck:unload(beamtalk_object_class_teardown)
                end
            end),
            ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
            ?assertEqual(not_found, beamtalk_class_metadata:lookup_owner(Name)),
            ?assertNot(erlang:module_loaded(Mod)),
            ?assertEqual(1, Removed)
        end),
        %% 1b. The rerun on the class the define revived holds the removal's mark (BT-6497):
        %% a caller waiting for the removal is not woken between the two passes. The mark is
        %% read where each pass starts, before it marks the class itself.
        ?_test(begin
            Name = 'BT6497MarkAcrossRerun',
            Mod = bt6497_mark_across_rerun,
            make_down_class(Name, Mod),
            Starts = counters:new(1, []),
            ok = meck:new(beamtalk_object_class_teardown, [passthrough, no_link]),
            ok = meck:new(beamtalk_refactor_support, [passthrough, no_link]),
            try
                ok = meck:expect(
                    beamtalk_object_class_teardown, remove_dead_class_registration, fun(N, M, A) ->
                        Result = meck:passthrough([N, M, A]),
                        %% Only on the first pass's teardown: the define revives the class.
                        case counters:get(Starts, 1) of
                            1 -> _ = start_module_class(N, Mod);
                            _ -> ok
                        end,
                        Result
                    end
                ),
                Self = self(),
                ok = meck:expect(
                    beamtalk_refactor_support, capture_class_removal_snapshot, fun(Bin) ->
                        counters:add(Starts, 1, 1),
                        Self ! {pass_start, beamtalk_class_removal:in_progress(Name)},
                        meck:passthrough([Bin])
                    end
                ),
                ?assertEqual(nil, beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Name))
            after
                meck:unload([beamtalk_refactor_support, beamtalk_object_class_teardown])
            end,
            ?assertEqual(2, counters:get(Starts, 1)),
            ?assertEqual([false, true], [
                receive
                    {pass_start, Marked} -> Marked
                after 0 -> missing
                end
             || _ <- [1, 2]
            ]),
            ?assertNot(beamtalk_class_removal:in_progress(Name)),
            ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
            ?assertNot(erlang:module_loaded(Mod))
        end),
        %% 2. The row vanishes after `recover_class/1` answered that the class is down: the
        %% removal raises `class_not_found`, and the teardown that removed it announced once.
        ?_test(begin
            Name = 'BT6493RowVanishes',
            Mod = bt6493_row_vanishes,
            make_down_class(Name, Mod),
            Removed = count_class_removed(Name, fun() ->
                Counter = counters:new(1, []),
                ok = meck:new(beamtalk_class_registry, [passthrough, no_link]),
                ok = meck:expect(beamtalk_class_registry, recover_class, fun(N) ->
                    Result = meck:passthrough([N]),
                    case counters:get(Counter, 1) of
                        0 ->
                            counters:add(Counter, 1, 1),
                            ok = beamtalk_object_class_teardown:remove_dead_class_registration(
                                N, Mod
                            );
                        _ ->
                            ok
                    end,
                    Result
                end),
                try
                    ?assertBtError(
                        class_not_found,
                        beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Name)
                    )
                after
                    meck:unload(beamtalk_class_registry)
                end
            end),
            ?assertEqual(not_found, beamtalk_class_metadata:lookup_owner(Name)),
            ?assertEqual(1, Removed),
            beamtalk_test_module:unload(Mod)
        end),
        %% 3. Another teardown wins the claim on the row between this removal's look-ups and
        %% its delete: this one removed nothing, so it announces nothing.
        ?_test(begin
            Name = 'BT6493LostClaim',
            Mod = bt6493_lost_claim,
            make_down_class(Name, Mod),
            Removed = count_class_removed(Name, fun() ->
                ok = meck:new(beamtalk_class_metadata, [passthrough, no_link]),
                Counter = counters:new(1, []),
                ok = meck:expect(beamtalk_class_metadata, delete_if_owner, fun(N, Owner) ->
                    case counters:get(Counter, 1) of
                        0 ->
                            counters:add(Counter, 1, 1),
                            ok = beamtalk_object_class_teardown:remove_dead_class_registration(
                                N, Mod
                            );
                        _ ->
                            ok
                    end,
                    meck:passthrough([N, Owner])
                end),
                try
                    ?assertBtError(
                        class_not_found,
                        beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Name)
                    )
                after
                    meck:unload(beamtalk_class_metadata)
                end
            end),
            ?assertEqual(1, Removed),
            beamtalk_test_module:unload(Mod)
        end),
        %% The teardown says whether it removed anything.
        ?_test(begin
            Name = 'BT6493TeardownAnswer',
            Mod = bt6493_teardown_answer,
            make_down_class(Name, Mod),
            ?assertEqual(
                ok, beamtalk_object_class_teardown:remove_dead_class_registration(Name, Mod, silent)
            ),
            ?assertEqual(
                gone,
                beamtalk_object_class_teardown:remove_dead_class_registration(Name, Mod, silent)
            ),
            beamtalk_test_module:unload(Mod)
        end)
    ]}.

%%% --- classRemoveFromSystem/1 — dynamic (ClassBuilder) class, no BEAM module ---
%%% BT-3895: a dynamic class has no loaded module behind it, so code:delete
%%% answers false. That is not an unload failure; removal must succeed and
%%% leave the registry empty.

class_remove_from_system_dynamic_class_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1959RemoveCodeDel', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                ?assertNotEqual(
                    undefined,
                    beamtalk_class_registry:whereis_class('BT1959RemoveCodeDel')
                ),
                ?assertEqual(
                    nil, beamtalk_behaviour_intrinsics:classRemoveFromSystem(ClassObj)
                ),
                ?assertEqual(
                    undefined,
                    beamtalk_class_registry:whereis_class('BT1959RemoveCodeDel')
                )
            end)
        end),
        ?_test(begin
            {_ClassObj, Pid} = register_class('BT1959RemoveByNameFail', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                ?assertNotEqual(
                    undefined,
                    beamtalk_class_registry:whereis_class('BT1959RemoveByNameFail')
                ),
                ?assertEqual(
                    nil,
                    beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(
                        'BT1959RemoveByNameFail'
                    )
                ),
                ?assertEqual(
                    undefined,
                    beamtalk_class_registry:whereis_class('BT1959RemoveByNameFail')
                )
            end)
        end),
        %%% --- classMethods/1 — empty class returns list ---
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1959MethodsEmpty', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                Methods = beamtalk_behaviour_intrinsics:classMethods(ClassObj),
                ?assert(is_list(Methods))
            end)
        end),
        %%% --- classAllSuperclasses/1 — order is immediate parent to root ---
        ?_test(begin
            {_GrandObj, GrandPid} = register_class('BT1959OrderGrand', #{}, #{}),
            {_ParentObj, ParentPid} = register_class_with_super(
                'BT1959OrderMiddle', 'BT1959OrderGrand', #{}, #{}
            ),
            {ChildObj, ChildPid} = register_class_with_super(
                'BT1959OrderBottom', 'BT1959OrderMiddle', #{}, #{}
            ),
            beamtalk_test_class:with_class([ChildPid, ParentPid, GrandPid], fun() ->
                Supers = beamtalk_behaviour_intrinsics:classAllSuperclasses(ChildObj),
                SuperNames = [beamtalk_behaviour_intrinsics:className(S) || S <- Supers],
                %% First element should be immediate parent
                [First | _] = SuperNames,
                ?assertEqual('BT1959OrderMiddle', First)
            end)
        end),
        %%% --- classSubclasses/1 — multiple children ---
        ?_test(begin
            {ParentObj, ParentPid} = register_class('BT1959MultiParent', #{}, #{}),
            {_Child1Obj, Child1Pid} = register_class_with_super(
                'BT1959MultiChild1', 'BT1959MultiParent', #{}, #{}
            ),
            {_Child2Obj, Child2Pid} = register_class_with_super(
                'BT1959MultiChild2', 'BT1959MultiParent', #{}, #{}
            ),
            beamtalk_test_class:with_class([Child1Pid, Child2Pid, ParentPid], fun() ->
                Subclasses = beamtalk_behaviour_intrinsics:classSubclasses(ParentObj),
                SubNames = [beamtalk_behaviour_intrinsics:className(S) || S <- Subclasses],
                ?assert(lists:member('BT1959MultiChild1', SubNames)),
                ?assert(lists:member('BT1959MultiChild2', SubNames)),
                ?assertEqual(2, length(Subclasses))
            end)
        end),
        %%% --- metaclassClassMethods/1 — inherited class methods ---
        ?_test(begin
            ClassMethodFun = fun(_Self) -> ok end,
            {_ParentObj, ParentPid} = register_class_with_class_methods(
                'BT1959MetaCMParent',
                #{},
                #{},
                #{'parentCM' => ClassMethodFun}
            ),
            {ChildObj, ChildPid} = register_class_with_super(
                'BT1959MetaCMChild', 'BT1959MetaCMParent', #{}, #{}
            ),
            beamtalk_test_class:with_class([ChildPid, ParentPid], fun() ->
                MetaObj = beamtalk_behaviour_intrinsics:classClass(ChildObj),
                ClassMethods = beamtalk_behaviour_intrinsics:metaclassClassMethods(MetaObj),
                ?assert(is_list(ClassMethods)),
                ?assert(lists:member('parentCM', ClassMethods))
            end)
        end),
        %%% --- metaclassThisClass/1 — round-trip identity ---
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1959MetaRoundTrip', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                MetaObj = beamtalk_behaviour_intrinsics:classClass(ClassObj),
                ThisClass = beamtalk_behaviour_intrinsics:metaclassThisClass(MetaObj),
                %% Round-trip: classClass -> metaclassThisClass returns same name
                ?assertEqual(
                    beamtalk_behaviour_intrinsics:className(ClassObj),
                    beamtalk_behaviour_intrinsics:className(ThisClass)
                ),
                %% Same pid
                ?assertEqual(
                    beamtalk_class_object:pid(ClassObj),
                    beamtalk_class_object:pid(ThisClass)
                )
            end)
        end),
        %%% --- classClass/1 — answers the metaclass object of the same class ---
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1959ClassMod', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                MetaObj = beamtalk_behaviour_intrinsics:classClass(ClassObj),
                ?assertEqual(beamtalk_class_object:new_meta('BT1959ClassMod', Pid), MetaObj)
            end)
        end),
        %%% --- classMethods/1 — deduplication across hierarchy ---
        ?_test(begin
            MethodFun = fun(_Self, _Args, State) -> {reply, ok, State, _Self} end,
            {_ParentObj, ParentPid} = register_class(
                'BT1959DedupParent',
                #{},
                #{'shared' => MethodFun, 'parentOnly' => MethodFun}
            ),
            %% Child overrides 'shared'
            {ChildObj, ChildPid} = register_class_with_super(
                'BT1959DedupChild',
                'BT1959DedupParent',
                #{},
                #{'shared' => MethodFun, 'childOnly' => MethodFun}
            ),
            beamtalk_test_class:with_class([ChildPid, ParentPid], fun() ->
                Methods = beamtalk_behaviour_intrinsics:classMethods(ChildObj),
                %% 'shared' should appear only once (ordset dedup)
                SharedCount = length([M || M <- Methods, M =:= 'shared']),
                ?assertEqual(1, SharedCount),
                ?assert(lists:member('parentOnly', Methods)),
                ?assert(lists:member('childOnly', Methods))
            end)
        end),
        %%% --- classFieldNames/1 — multiple fields ---
        ?_test(begin
            {ClassObj, Pid} = register_class(
                'BT1959FieldsMulti',
                #{a => 1, b => 2, c => 3},
                #{}
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                Fields = beamtalk_behaviour_intrinsics:classFieldNames(ClassObj),
                ?assertEqual(3, length(Fields)),
                ?assert(lists:member(a, Fields)),
                ?assert(lists:member(b, Fields)),
                ?assert(lists:member(c, Fields))
            end)
        end),
        %%% --- classSuperclass/1 — chain parent to grandparent ---
        ?_test(begin
            {_GrandObj, GrandPid} = register_class('BT1959SuperChainGrand', #{}, #{}),
            {ChildObj, ChildPid} = register_class_with_super(
                'BT1959SuperChainChild', 'BT1959SuperChainGrand', #{}, #{}
            ),
            beamtalk_test_class:with_class([ChildPid, GrandPid], fun() ->
                Super = beamtalk_behaviour_intrinsics:classSuperclass(ChildObj),
                ?assert(beamtalk_class_object:is_class(Super)),
                ?assertEqual(
                    'BT1959SuperChainGrand',
                    beamtalk_behaviour_intrinsics:className(Super)
                ),
                %% Grandparent's superclass is Object (if registered) or nil
                GrandSuper = beamtalk_behaviour_intrinsics:classSuperclass(Super),
                case beamtalk_class_registry:whereis_class('Object') of
                    undefined ->
                        ?assertEqual(nil, GrandSuper);
                    _ ->
                        ?assert(beamtalk_class_object:is_class(GrandSuper))
                end
            end)
        end),
        %%% ============================================================================
        %%% Additional coverage for behaviour intrinsics
        %%% ============================================================================
        %% classReload/1 on a class with no source file (dynamic class) raises
        %% no_source_file — covers the nil branch of classReload/1.
        ?_test(begin
            {ClassObj, Pid} = register_class('BT1982ReloadNoSrc', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                ?assertBtError(
                    no_source_file, beamtalk_behaviour_intrinsics:classReload(ClassObj)
                )
            end)
        end),
        %% classRemoveFromSystemByName rejects stdlib-module classes with runtime_error +
        %% a "stdlib" hint. Creates a class whose module atom starts with bt@stdlib@
        %% to exercise the stdlib protection branch.
        ?_test(begin
            %% Construct a class whose module name looks like a stdlib module.
            %% start/2 allows any atom as module; the stdlib check is by name prefix.
            ClassInfo = #{
                name => 'BT1982StdlibProtectedX',
                module => 'bt@stdlib@BT1982StdlibProtectedX',
                superclass => none,
                instance_methods => #{},
                class_methods => #{}
            },
            {ok, Pid} = beamtalk_object_class:start(
                'BT1982StdlibProtectedX', ClassInfo
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                ?assertBtError(
                    runtime_error,
                    beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(
                        'BT1982StdlibProtectedX'
                    )
                )
            end)
        end),
        %% metaclassSuperclass on a root class (superclass=none) grounds the parallel
        %% chain into the instance-side `Class` (ADR 0036). Covers the none
        %% branch of metaclassSuperclass/1.
        ?_test(begin
            ClassInfo = #{
                name => 'BT1982RootMeta',
                module => test_class,
                superclass => none,
                instance_methods => #{},
                class_methods => #{}
            },
            %% The grounding target `Class` must be registered (production returns nil
            %% when it is absent, during early bootstrap); register it here instead of
            %% relying on an earlier module, and stop it only if this test started it.
            StartedClass = beamtalk_class_registry:whereis_class('Class') =:= undefined,
            %% Register the bootstrap stub only when `Class` is absent: replacing a
            %% registered stdlib `Class` with the stub would break every later
            %% suite that needs the real one (BT-4934).
            case StartedClass of
                true ->
                    ok = beamtalk_class_bt:register_class(),
                    ok = beamtalk_test_wait:class('Class');
                false ->
                    ok
            end,
            ClassPids =
                case StartedClass of
                    true -> [beamtalk_class_registry:whereis_class('Class')];
                    false -> []
                end,
            {ok, Pid} = beamtalk_object_class:start('BT1982RootMeta', ClassInfo),
            %% Metaclass receiver — what real metaclass objects look like.
            MetaObj = beamtalk_class_object:new_meta(
                beamtalk_object_class_read:class_name_safe(Pid), Pid
            ),
            beamtalk_test_class:with_class([Pid | ClassPids], fun() ->
                Result = beamtalk_behaviour_intrinsics:metaclassSuperclass(MetaObj),
                %% parallel chain grounds at `Class` — expect the
                %% instance-side Class class object, not nil.
                ?assertMatch(
                    {?BT_CLASS_OBJECT_TAG, 'Class', _},
                    Result
                )
            end)
        end),
        %% classSuperclass on a class whose module has no __beamtalk_meta/0 (dynamic /
        %% class_builder class) exercises the gen_server-fallback branch — and the
        %% 'none' result should normalize to nil.
        ?_test(begin
            ClassInfo = #{
                name => 'BT1982SuperRootFB',
                %% test_class doesn't export __beamtalk_meta/0.
                module => test_class,
                superclass => none,
                instance_methods => #{},
                class_methods => #{}
            },
            {ok, Pid} = beamtalk_object_class:start('BT1982SuperRootFB', ClassInfo),
            ClassObj = {?BT_CLASS_OBJECT_TAG, 'BT1982SuperRootFB', Pid},
            beamtalk_test_class:with_class(Pid, fun() ->
                ?assertEqual(
                    nil,
                    beamtalk_behaviour_intrinsics:classSuperclass(ClassObj)
                )
            end)
        end),
        %% stop_class_actors needs no actor registry process (it scans).
        %% It's exported as a plain function, but only called internally from
        %% classRemoveFromSystemByName — exercise that path by attempting a successful
        %% removal, which calls stop_class_actors in its success branch.
        ?_test(begin
            %% Register a class using a module name that permits code:delete.
            %% We install a freshly-compiled module so code:soft_purge/1 +
            %% code:delete/1 succeed (exercising the happy-path through
            %% ensure_code_step/publish_class_removed/stop_class_actors).
            ModAtom = bt1982_removable_mod,
            Forms = [
                {attribute, 1, module, ModAtom},
                {attribute, 2, export, []}
            ],
            ok = beamtalk_test_module:load(ModAtom, Forms),
            ClassName = 'BT1982Removable',
            ClassInfo = #{
                name => ClassName,
                module => ModAtom,
                superclass => none,
                instance_methods => #{},
                class_methods => #{}
            },
            {ok, _Pid} = beamtalk_object_class:start(ClassName, ClassInfo),

            %% Remove: this calls stop_class_actors, gen_server:stop,
            %% soft_purge, delete, soft_purge (again), publish_class_removed.
            ?assertEqual(
                nil,
                beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(ClassName)
            ),
            %% Verify the class is gone from the registry.
            ?assertEqual(
                undefined, beamtalk_class_registry:whereis_class(ClassName)
            )
        end),
        %% metaclassAllMethods returns the combined method set (class-side + Behaviour
        %% protocol). Even for a dynamic class without the stdlib Class hierarchy
        %% loaded, the function should at least return a list.
        ?_test(begin
            {ClassObj, Pid} = register_class_with_class_methods(
                'BT1982MetaAll', #{}, #{}, #{
                    'customFactory' => #{
                        arity => 0, block => fun(_, _, _) -> ok end
                    }
                }
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                Methods = beamtalk_behaviour_intrinsics:metaclassAllMethods(ClassObj),
                ?assert(is_list(Methods)),
                ?assert(lists:member('customFactory', Methods))
            end)
        end)
    ]}.

%%% ============================================================================
%%% Live method patch primitives — compile:source: / tryCompile:source:
%%% ============================================================================

%% ensure_source_binary/4 raises a type_error when the body is not a String
%% (binary). compile:source: form (durable) names compile:source: in the
%% message — covers the durable intent_selector/1 clause.
%% White-box: plants and clears the `'$beamtalk_author'` / `'$beamtalk_author_kind'` process-dictionary stamp that the compile op records as the changelog author.
compile_source_non_binary_raises_type_error_test_() ->
    {foreach, fun setup_workspace/0, fun teardown_workspace/1, [
        ?_test(begin
            {ClassObj, Pid} = register_class('BTCompileSrcBadType', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                %% Pass an atom (not a binary) as the source body.
                ?assertBtError(
                    type_error,
                    beamtalk_class_refactor:classCompileSource(
                        ClassObj, 'foo', not_a_binary
                    )
                )
            end)
        end),
        %% tryCompile:source: (ephemeral) with a non-binary body also raises a
        %% type_error — covers the ephemeral intent_selector/1 clause and the
        %% classTryCompileSource/3 entry point.
        ?_test(begin
            {ClassObj, Pid} = register_class('BTTryCompileSrcBadType', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                ?assertBtError(
                    type_error,
                    beamtalk_class_refactor:classTryCompileSource(
                        ClassObj, 'foo', 12345
                    )
                )
            end)
        end),
        %% A binary body that cannot be compiled (syntactic garbage) drives the full
        %% do_compile_source/4 path: current_author_context/0 (default repl/human),
        %% the erlang:apply into beamtalk_repl_eval:compile_method/7, and the
        %% {error, #beamtalk_error{}} re-raise (BT-5882: compile_error, not compile_failed).
        ?_test(begin
            {ClassObj, Pid} = register_class('BTCompileSrcInvalid', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                ?assertBtError(
                    compile_error,
                    _,
                    'compile:source:',
                    beamtalk_class_refactor:classCompileSource(
                        ClassObj, 'foo', <<"@@@ not valid beamtalk @@@">>
                    )
                )
            end)
        end),
        %% The agent author branch of current_author_context/0: stamp the process
        %% dictionary with $beamtalk_author_kind = agent and a custom author binary,
        %% then drive a (failing) compile. The compile still fails (invalid body) but
        %% the agent author-context branch is exercised on the way.
        ?_test(begin
            {ClassObj, Pid} = register_class('BTCompileSrcAgent', #{}, #{}),
            erlang:put('$beamtalk_author_kind', agent),
            erlang:put('$beamtalk_author', <<"copilot">>),
            try
                ?assertBtError(
                    compile_error,
                    _,
                    'compile:source:',
                    beamtalk_class_refactor:classCompileSource(
                        ClassObj, 'foo', <<"@@@ still invalid @@@">>
                    )
                )
                %% Extra teardown beside the class stop: kept as try/after (not with_class).
            after
                erlang:erase('$beamtalk_author_kind'),
                erlang:erase('$beamtalk_author'),
                beamtalk_test_proc:stop(Pid)
            end
        end)
    ]}.

%%% ============================================================================
%%% meta_for_module/1 — modules exporting __beamtalk_meta/0
%%% ============================================================================

%% A class backed by a module exporting __beamtalk_meta/0 takes the meta fast
%% path in classFieldNames/1, classLocalMethods/1 and
%% classIncludesSelector/2 instead of the gen_server fallback.
meta_fast_path_reflection_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        ?_test(begin
            MetaMod = load_meta_module(bt_meta_fixture_a, #{
                superclass => nil,
                fields => [alpha, beta],
                method_info => #{'doThing' => #{}, 'doOther' => #{}},
                class_method_info => #{'factory' => #{}}
            }),
            ClassName = 'BTMetaFixtureA',
            ClassInfo = #{
                name => ClassName,
                module => MetaMod,
                superclass => none,
                instance_methods => #{},
                class_methods => #{}
            },
            {ok, Pid} = beamtalk_object_class:start(ClassName, ClassInfo),
            ClassObj = {?BT_CLASS_OBJECT_TAG, 'BTMetaFixtureA', Pid},
            try
                %% classFieldNames -> maps:get(fields, Meta)
                ?assertEqual(
                    [alpha, beta],
                    beamtalk_behaviour_intrinsics:classFieldNames(ClassObj)
                ),
                %% classLocalMethods -> maps:keys(method_info)
                LocalMethods = beamtalk_behaviour_intrinsics:classLocalMethods(ClassObj),
                ?assert(lists:member('doThing', LocalMethods)),
                ?assert(lists:member('doOther', LocalMethods)),
                %% classIncludesSelector -> maps:is_key(_, method_info)
                ?assert(
                    beamtalk_behaviour_intrinsics:classIncludesSelector(ClassObj, 'doThing')
                ),
                ?assertNot(
                    beamtalk_behaviour_intrinsics:classIncludesSelector(ClassObj, 'nope')
                )
                %% Extra teardown beside the class stop: kept as try/after (not with_class).
            after
                beamtalk_test_proc:stop(Pid),
                purge_meta_module(MetaMod)
            end
        end),
        %% classIncludesSelector/2 on a metaclass-tagged object backed by a meta module
        %% uses the class_method_info fast path (maps:is_key over class_method_info).
        ?_test(begin
            MetaMod = load_meta_module(bt_meta_fixture_b, #{
                superclass => nil,
                fields => [],
                method_info => #{},
                class_method_info => #{'build' => #{}}
            }),
            ClassName = 'BTMetaFixtureB',
            ClassInfo = #{
                name => ClassName,
                module => MetaMod,
                superclass => none,
                instance_methods => #{},
                class_methods => #{}
            },
            {ok, Pid} = beamtalk_object_class:start(ClassName, ClassInfo),
            MetaObj = beamtalk_class_object:new_meta(
                beamtalk_object_class_read:class_name_safe(Pid), Pid
            ),
            try
                ?assert(
                    beamtalk_behaviour_intrinsics:classIncludesSelector(MetaObj, 'build')
                ),
                ?assertNot(
                    beamtalk_behaviour_intrinsics:classIncludesSelector(MetaObj, 'missing')
                )
                %% Extra teardown beside the class stop: kept as try/after (not with_class).
            after
                beamtalk_test_proc:stop(Pid),
                purge_meta_module(MetaMod)
            end
        end),
        %%% ============================================================================
        %%% stop_class_actors/1 — via removeFromSystem with a live actor registry
        %%% ============================================================================
        %% classRemoveFromSystemByName/1 calls stop_class_actors/1 in its success
        %% branch, which finds the class's actors by the process scan and kills them.
        ?_test(begin
            %% A removable module so code:delete succeeds on the happy path.
            ModAtom = bt_stopactors_removable_mod,
            Forms = [
                {attribute, 1, module, ModAtom},
                {attribute, 2, export, []}
            ],
            ok = beamtalk_test_module:load(ModAtom, Forms),
            ClassName = 'BTStopActorsClass',
            ClassInfo = #{
                name => ClassName,
                module => ModAtom,
                superclass => none,
                instance_methods => #{},
                class_methods => #{}
            },
            {ok, _ClassPid} = beamtalk_object_class:start(ClassName, ClassInfo),

            %% A fake actor belonging to this class: it carries the actor marker
            %% and is registered nowhere (ADR 0150: stop_class_actors scans).
            Parent = self(),
            ActorPid = spawn(fun() ->
                erlang:put('$beamtalk_actor', ClassName),
                Parent ! {ready, self()},
                %% sleep: bounds the fake actor's life if the test dies before sending stop
                receive
                    stop -> ok
                after 10000 -> ok
                end
            end),
            receive
                {ready, ActorPid} -> ok
            end,
            try
                ?assertEqual(
                    nil,
                    beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(ClassName)
                ),
                %% The class is gone from the registry, and its actor with it.
                ?assertEqual(undefined, beamtalk_class_registry:whereis_class(ClassName)),
                ?assertNot(is_process_alive(ActorPid))
            after
                try
                    exit(ActorPid, kill)
                catch
                    _:_ -> ok
                end
            end
        end),
        %%% ============================================================================
        %%% classRemoveFromSystemByName with a real class-spawned live actor
        %%% ============================================================================
        %% Unlike stop_class_actors_with_registry_test_ above (a bare `spawn/1` fun,
        %% never linked to anything), this spawns the actor *through* the class
        %% gen_server's real `{spawn, _}` handler — `erlang:apply(Module, spawn, [])`
        %% inside `handle_call({spawn, _}, ...)` — which is exactly how the now-removed
        %% link used to form (`beamtalk_actor:safe_spawn/2` ran with the class
        %% gen_server as `self()`, and `gen_server:start_link` linked it to the new
        %% actor). Before the fix, `stop_class_actors/1`'s kill below would take the
        %% class process down too, and the unconditional `gen_server:stop(ClassPid)`
        %% a few lines later in `classRemoveFromSystemByName/1` would then crash
        %% this test with `noproc` instead of returning cleanly.
        ?_test(begin
            %% A disposable class module whose own `spawn/0` delegates to
            %% the stable `test_class_actor` fixture as the actor's
            %% backing gen_server — so `code:delete/1` below only ever
            %% unloads this throwaway module, never a shared test fixture.
            ModAtom = bt_3243_removable_class_mod,
            Forms = beamtalk_test_erl_forms:parse_forms([
                "-module(" ++ atom_to_list(ModAtom) ++ ").",
                "-export([spawn/0]).",
                "spawn() -> beamtalk_actor:safe_spawn(test_class_actor, #{class => 'Bt3243RemovableActor'})."
            ]),
            ok = beamtalk_test_module:load(ModAtom, Forms),
            %% A private class name, stamped on the instance by the fixture's
            %% `class` option: `removeFromSystem` kills every process carrying
            %% the class marker, so a shared fixture name would hit other tests.
            ClassName = 'Bt3243RemovableActor',
            ClassInfo = #{
                name => ClassName,
                module => ModAtom,
                superclass => 'Actor',
                instance_methods => #{},
                class_methods => #{}
            },
            {ok, ClassPid} = beamtalk_object_class:start(ClassName, ClassInfo),

            %% Real spawn through the class gen_server's own process.
            {ok, #beamtalk_object{pid = ActorPid}} =
                gen_server:call(ClassPid, {spawn, []}),
            ?assert(is_process_alive(ActorPid)),

            try
                ?assertEqual(
                    nil,
                    beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(ClassName)
                ),
                ?assertEqual(undefined, beamtalk_class_registry:whereis_class(ClassName)),
                ?assertNot(is_process_alive(ActorPid))
            after
                try
                    exit(ActorPid, kill)
                catch
                    _:_ -> ok
                end
            end
        end),
        %%% ============================================================================
        %%% walk_hierarchy/3 — max depth cycle guard
        %%% ============================================================================
        %% A self-referential class (its own superclass) makes walk_hierarchy/3 loop;
        %% the ?MAX_HIERARCHY_DEPTH guard halts it and returns the accumulator. We drive
        %% it via classAllSuperclasses/1, which folds class objects up the chain.
        %%
        %% walk_ancestors/3's max_depth_exceeded now carries the last node
        %% visited (with its accumulator riding along inside it — see
        %% beamtalk_behaviour_intrinsics:walk_hierarchy/3's moduledoc), so
        %% walk_hierarchy/3 returns the PARTIAL fold built up before the guard
        %% tripped instead of discarding it in favour of the original (empty) `[]`
        %% accumulator. Assert the list is non-empty and bounded, not merely a list.
        ?_test(begin
            ClassName = 'BTCycleSelf',
            ClassInfo = #{
                name => ClassName,
                module => test_class,
                %% Superclass points back at itself — an artificial cycle.
                superclass => ClassName,
                instance_methods => #{},
                class_methods => #{}
            },
            {ok, Pid} = beamtalk_object_class:start(ClassName, ClassInfo),
            ClassObj = {?BT_CLASS_OBJECT_TAG, 'BTCycleSelf', Pid},
            beamtalk_test_class:with_class(Pid, fun() ->
                %% Must terminate (depth guard) and return a bounded,
                %% non-empty list: the partial fold collected from the
                %% (repeated, self-referencing) ancestor visited before
                %% the depth guard tripped, not the empty `[]` the walk
                %% started with.
                Supers = beamtalk_behaviour_intrinsics:classAllSuperclasses(ClassObj),
                ?assert(is_list(Supers)),
                ?assert(length(Supers) > 0),
                ?assert(length(Supers) =< ?MAX_HIERARCHY_DEPTH + 1),
                %% Every entry is the same self-referencing class, since
                %% the cycle never reaches a different ancestor.
                ?assert(
                    lists:all(
                        fun(Super) -> beamtalk_class_object:pid(Super) =:= Pid end,
                        Supers
                    )
                )
            end)
        end)
    ]}.

%%% ============================================================================
%%% BT-6234 -- reflection agrees after a runtime install or removal
%%% ============================================================================

%% The compiled module's `__beamtalk_meta/0` does not know about a method
%% installed (or removed) after it was compiled; the class row does (ADR 0158).
%% `methods`, `allMethods`, `includesSelector:` and `canUnderstand:`/`respondsTo:`
%% (`classCanUnderstandFromName/2`) must give one answer, read from the row.
reflection_agrees_with_row_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        %% A method added to the live class (BT-6239: by reloading its module,
        %% the effect of an edit) shows in every view.
        ?_test(begin
            Meta = #{method_info => #{'compiled' => #{arity => 0}}, class_method_info => #{}},
            with_meta_class(
                'BTAgreeAdded',
                bt_agree_added_mod,
                Meta,
                #{'compiled' => #{arity => 0}},
                none,
                fun(_Pid, Obj, Name) ->
                    ok = reload_with_method(Name, bt_agree_added_mod, Meta, 'added'),
                    assert_instance_agree(Obj, Name, 'added', true),
                    assert_instance_agree(Obj, Name, 'compiled', true),
                    assert_instance_agree(Obj, Name, 'bogus', false)
                end
            )
        end),
        %% A runtime class-side fun that is put and then removed is gone from
        %% every view of the metaclass.
        ?_test(begin
            with_meta_class(
                'BTAgreeRemoved',
                bt_agree_removed_mod,
                #{method_info => #{}, class_method_info => #{}},
                #{},
                none,
                fun(Pid, Obj, _Name) ->
                    Meta = beamtalk_class_object:to_meta(Obj),
                    ok = beamtalk_test_class_row:install_class_fun(Pid, 'gone', fun(_) -> 4 end),
                    ?assert(beamtalk_behaviour_intrinsics:classIncludesSelector(Meta, 'gone')),
                    removed = beamtalk_object_class:remove_class_method(Pid, 'gone'),
                    ?assertNot(beamtalk_behaviour_intrinsics:classIncludesSelector(Meta, 'gone')),
                    ?assertNot(
                        lists:member('gone', beamtalk_behaviour_intrinsics:classLocalMethods(Meta))
                    ),
                    ?assertNot(
                        lists:member('gone', beamtalk_behaviour_intrinsics:classMethods(Meta))
                    )
                end
            )
        end),
        %% The refactor operations ask "is there compiled source for this
        %% selector?": a runtime fun is not, a compiled method shadowed by a
        %% runtime fun still is, a selector the row dropped is not.
        ?_test(begin
            with_meta_class(
                'BTAgreeCompiled',
                bt_agree_compiled_mod,
                #{
                    method_info => #{'inst' => #{arity => 0}},
                    class_method_info => #{'shadowed' => #{arity => 0}}
                },
                #{'inst' => #{arity => 0}},
                none,
                fun(Pid, Obj, _Name) ->
                    Meta = beamtalk_class_object:to_meta(Obj),
                    ok = beamtalk_test_class_row:install_class_fun(Pid, 'runtimeCls', fun(_) ->
                        2
                    end),
                    ok = beamtalk_test_class_row:install_class_fun(Pid, 'shadowed', fun(_) -> 3 end),
                    ?assert(beamtalk_behaviour_intrinsics:compiled_includes_selector(Obj, 'inst')),
                    ?assert(
                        beamtalk_behaviour_intrinsics:compiled_includes_selector(Meta, 'shadowed')
                    ),
                    ?assertNot(
                        beamtalk_behaviour_intrinsics:compiled_includes_selector(Meta, 'runtimeCls')
                    ),
                    %% ... while reflection sees every one of them. (BT-6239: the
                    %% instance-side runtime fun that was part of this check can no
                    %% longer be put on a module-backed class.)
                    ?assert(beamtalk_behaviour_intrinsics:classIncludesSelector(Meta, 'runtimeCls'))
                end
            )
        end),
        %% A runtime class-side fun shows on the metaclass in every view.
        ?_test(begin
            with_meta_class(
                'BTAgreeClassSide',
                bt_agree_cls_mod,
                #{method_info => #{}, class_method_info => #{'made' => #{arity => 0}}},
                #{},
                none,
                fun(Pid, Obj, _Name) ->
                    ok = beamtalk_test_class_row:install_class_fun(Pid, 'built', fun(_) -> 2 end),
                    Meta = beamtalk_class_object:to_meta(Obj),
                    lists:foreach(
                        fun(Sel) ->
                            ?assert(beamtalk_behaviour_intrinsics:classIncludesSelector(Meta, Sel)),
                            ?assert(
                                lists:member(
                                    Sel, beamtalk_behaviour_intrinsics:classLocalMethods(Meta)
                                )
                            ),
                            ?assert(
                                lists:member(
                                    Sel, beamtalk_behaviour_intrinsics:classMethods(Meta)
                                )
                            )
                        end,
                        ['built']
                    )
                end
            )
        end),
        %% A method added to a superclass is understood by the subclass, and is
        %% not one of the subclass's own.
        ?_test(begin
            ParentMeta = #{method_info => #{}, class_method_info => #{}},
            with_meta_class(
                'BTAgreeParent',
                bt_agree_parent_mod,
                ParentMeta,
                #{},
                none,
                fun(_ParentPid, _ParentObj, ParentName) ->
                    with_meta_class(
                        'BTAgreeChild',
                        bt_agree_child_mod,
                        #{method_info => #{}, class_method_info => #{}},
                        #{},
                        'BTAgreeParent',
                        fun(_ChildPid, ChildObj, ChildName) ->
                            ok = reload_with_method(
                                ParentName, bt_agree_parent_mod, ParentMeta, 'inherited'
                            ),
                            assert_instance_agree(ChildObj, ChildName, 'inherited', inherited)
                        end
                    )
                end
            )
        end)
    ]}.

%% Start a class backed by a meta module and run Fun(Pid, ClassObj, Name).
with_meta_class(Name, ModAtom, Meta0, InstanceMethods, Super, Fun) ->
    MetaMod = load_meta_module(ModAtom, Meta0#{superclass => nil, fields => []}),
    ClassInfo = #{
        name => Name,
        module => MetaMod,
        superclass => Super,
        instance_methods => InstanceMethods,
        class_methods => #{}
    },
    {ok, Pid} = beamtalk_object_class:start(Name, ClassInfo),
    Obj = {?BT_CLASS_OBJECT_TAG, Name, Pid},
    try
        Fun(Pid, Obj, Name)
    after
        beamtalk_test_proc:stop(Pid),
        purge_meta_module(MetaMod)
    end.

%% Reload `Name` from a new version of its meta module that also defines `Sel`:
%% the effect an edit has on a module-backed class.
reload_with_method(Name, ModAtom, Meta0, Sel) ->
    MethodInfo = maps:get(method_info, Meta0),
    load_meta_module(ModAtom, Meta0#{
        superclass => nil, fields => [], method_info => MethodInfo#{Sel => #{arity => 0}}
    }),
    {ok, _} = beamtalk_object_class:update_class(Name, #{module => ModAtom}),
    ok.

%% `Expected` is true | false (local and understood), or `inherited`
%% (understood, not local).
assert_instance_agree(Obj, Name, Sel, Expected) ->
    {Local, Understood} =
        case Expected of
            true -> {true, true};
            false -> {false, false};
            inherited -> {false, true}
        end,
    ?assertEqual(Local, lists:member(Sel, beamtalk_behaviour_intrinsics:classLocalMethods(Obj))),
    ?assertEqual(Local, beamtalk_behaviour_intrinsics:classIncludesSelector(Obj, Sel)),
    ?assertEqual(Understood, lists:member(Sel, beamtalk_behaviour_intrinsics:classMethods(Obj))),
    ?assertEqual(
        Understood, beamtalk_behaviour_intrinsics:classCanUnderstandFromName(Name, Sel)
    ).

%%% ============================================================================
%%% Helpers for coverage additions
%%% ============================================================================

%% Compile and load a module exporting __beamtalk_meta/0 returning MetaMap.
%% Returns the module atom.
load_meta_module(ModAtom, MetaMap0) ->
    %% A module exporting `__beamtalk_meta/0` is inside the ADR 0130 module_abi
    %% load gate, so the fixture declares the current value like a compiled class.
    MetaMap = MetaMap0#{module_abi => beamtalk_module_abi:abi()},
    beamtalk_test_module:meta_module(ModAtom, MetaMap).

purge_meta_module(ModAtom) ->
    beamtalk_test_module:unload(ModAtom).

%%% ============================================================================
%%% classRenameTo/2 (ADR 0114 Phase 2)
%%% ============================================================================

%% A dynamic (ClassBuilder) class is the one classification the plain-EUnit
%% sandbox above (no live workspace/project) can drive through renameTo:'s
%% full success path end-to-end (an ordinary project class classifies as
%% "dependency" with no `beamtalk_workspace_meta` project_path configured,
%% and is correctly refused — see stdlib/test/rename_to_test.bt's own doc for
%% the same finding at the BUnit level). Confirms the registry identity
%% actually moves: old name gone, new name resolves to a *different* pid than
%% removeFromSystem's teardown-and-recreate would give (same live process,
%% re-keyed in place — beamtalk_object_class:rename/2's contract).
%% After the registry identity has moved, a no_workspace refusal from the
%% reference-site rewrite must come back as {error, workspace_unavailable} so
%% classRenameTo/2 reports a partial rename rather than a bare no_workspace.
rewrite_after_identity_move_no_workspace_is_error_tuple_test() ->
    ok = beamtalk_capability:clear(),
    ?assertEqual(
        {error, workspace_unavailable},
        beamtalk_class_refactor:rewrite_after_identity_move(
            'BTRewriteAfterMove', #{path => <<"x.bt">>}, [], #{
                not_flushable_reason => <<"dynamic">>
            }
        )
    ).

%% BT-5777, BT-5957: an edit the single writer refuses from inside the rewrite
%% (its structured busy error), once the identity has moved, comes back as an
%% error tuple, so classRenameTo/2 reports a partial rename rather than letting
%% the raise escape. (The raw `{class_lock_busy, _}` this used to raise is gone
%% with the class lock.)
rewrite_after_identity_move_inner_busy_is_error_tuple_test() ->
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => false}),
    ok = meck:new(beamtalk_workspace_callback, [passthrough, no_link]),
    Busy = beamtalk_error:new(load_error, 'Workspace'),
    try
        meck:expect(beamtalk_workspace_callback, rewrite_sites, fun(_, _) ->
            beamtalk_error:raise(Busy)
        end),
        ?assertEqual(
            {error, Busy},
            beamtalk_class_refactor:rewrite_after_identity_move(
                'BTRewriteAfterMove', #{path => <<"x.bt">>}, [], #{
                    not_flushable_reason => <<"dynamic">>
                }
            )
        )
    after
        meck:unload(beamtalk_workspace_callback),
        ok = beamtalk_capability:clear()
    end.

%% BT-5798: every other failure the rewrite raises once the identity has moved,
%% a structured error or a crash, comes back as an error tuple too, so
%% classRenameTo/2 (and a rename's revert) reports a partial rename rather than
%% letting the raise escape as if nothing changed.
rewrite_after_identity_move_any_raise_is_error_tuple_test_() ->
    Raises = [
        {fun() -> error(boom) end, fun(R) -> ?assertEqual({error, {error, boom}}, R) end},
        {fun() -> exit(gone) end, fun(R) -> ?assertEqual({error, {exit, gone}}, R) end},
        {
            fun() ->
                beamtalk_error:raise(beamtalk_error:new(compile_error, 'BTRewriteAfterMove'))
            end,
            fun(R) -> ?assertMatch({error, #beamtalk_error{kind = compile_error}}, R) end
        }
    ],
    [
        ?_test(begin
            ok = beamtalk_capability:set(#{mode => workspace, include_compiler => false}),
            ok = meck:new(beamtalk_workspace_callback, [passthrough, no_link]),
            try
                meck:expect(beamtalk_workspace_callback, rewrite_sites, fun(_, _) -> Raise() end),
                Check(
                    beamtalk_class_refactor:rewrite_after_identity_move(
                        'BTRewriteAfterMove', #{path => <<"x.bt">>}, [], #{
                            not_flushable_reason => <<"dynamic">>
                        }
                    )
                )
            after
                meck:unload(beamtalk_workspace_callback),
                ok = beamtalk_capability:clear()
            end
        end)
     || {Raise, Check} <- Raises
    ].

classRenameTo_dynamic_class_reregisters_test_() ->
    %% renameTo: classifies the class through the workspace callback.
    %% Own fixture (differs from the shared per-test setup): kept as {setup, ...}.
    {setup, fun setup_workspace/0, fun teardown_workspace/1, fun(_) ->
        {ClassObj, Pid} = register_class('BT3278RenameEUnitTarget', #{}, #{}),
        Result = beamtalk_class_refactor:classRenameTo(
            ClassObj, 'BT3278RenameEUnitRenamed'
        ),
        [
            ?_assertMatch({?BT_CLASS_OBJECT_TAG, 'BT3278RenameEUnitRenamed', _}, Result),
            ?_assertEqual(Pid, beamtalk_class_object:pid(Result)),
            ?_assertEqual(
                undefined, beamtalk_class_registry:whereis_class('BT3278RenameEUnitTarget')
            ),
            ?_assertEqual(Pid, beamtalk_class_registry:whereis_class('BT3278RenameEUnitRenamed')),
            ?_assertEqual('BT3278RenameEUnitRenamed', gen_server:call(Pid, class_name))
        ]
    end}.

%% A classification that crashes must refuse the rename BEFORE any mutation,
%% not be read as a "dynamic" class (which would let a stdlib class be renamed).
classRenameTo_refuses_without_mutation_when_classification_fails_test_() ->
    {foreach, fun setup_workspace/0, fun teardown_workspace/1, [
        ?_test(begin
            {ClassObj, Pid} = register_class('BT4792ClassifyFailTarget', #{}, #{}),
            Mod = beamtalk_workspace_callback_tests:load_crashing_workspace(),
            ok = beamtalk_workspace_callback:register(Mod),
            try
                ?assertError(
                    #{'$beamtalk_class' := _, error := #beamtalk_error{kind = runtime_error}},
                    beamtalk_class_refactor:classRenameTo(
                        ClassObj, 'BT4792ClassifyFailRenamed'
                    )
                ),
                ?assertEqual(
                    Pid, beamtalk_class_registry:whereis_class('BT4792ClassifyFailTarget')
                ),
                ?assertEqual(
                    undefined,
                    beamtalk_class_registry:whereis_class('BT4792ClassifyFailRenamed')
                )
                %% Extra teardown beside the class stop: kept as try/after (not with_class).
            after
                beamtalk_workspace_callback_tests:unload_crashing_workspace(Mod),
                beamtalk_test_proc:stop(Pid)
            end
        end)
    ]}.

%% Collision refusal (ADR 0114 § Decision): renaming to an already-loaded
%% class name raises a structured `class_already_exists` error, matching the
%% ADR's own worked example's message/hint text exactly (a literal grounding
%% em-dash, not an escape, to avoid the encoding mismatch a `\u{...}` escape
%% would introduce in a plain Erlang string).
classRenameTo_collision_refused_test_() ->
    %% Own fixture (differs from the shared per-test setup): kept as {setup, ...}.
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        {ClassObj, _Pid} = register_class('BT3278RenameEUnitSource', #{}, #{}),
        {_ExistingObj, _ExistingPid} = register_class('BT3278RenameEUnitExisting', #{}, #{}),
        [
            ?_test(
                ?assertError(
                    #{
                        '$beamtalk_class' := _,
                        error := #beamtalk_error{
                            kind = class_already_exists,
                            message =
                                {beamtalk_string, <<
                                    "cannot rename BT3278RenameEUnitSource to "
                                    "BT3278RenameEUnitExisting — BT3278RenameEUnitExisting already exists"/utf8
                                >>},
                            hint =
                                {beamtalk_string, <<"remove or rename the existing class first">>}
                        }
                    },
                    beamtalk_class_refactor:classRenameTo(
                        ClassObj, 'BT3278RenameEUnitExisting'
                    )
                )
            )
        ]
    end}.

%% Stdlib/dependency refusal (ADR 0114 § Refusal vs flushability) is covered
%% at the BUnit level (stdlib/test/rename_to_test.bt), which runs with the
%% full stdlib loaded — `beamtalk_runtime`'s own EUnit suite sits below
%% `beamtalk_stdlib` in the dependency graph and has no stdlib classes
%% registered to exercise that branch against.

%% TOCTOU guard (review feedback on PR #3523): a target name registered
%% AFTER `rename/2`'s own `whereis/1` pre-check would previously crash the
%% class gen_server on the plain `true = erlang:register(...)` inside the
%% `{rename_class, NewName}` handler. Simulated deterministically here by
%% calling that handler directly (`gen_server:call/2`, bypassing `rename/2`'s
%% pre-check entirely) against an already-registered target name — exactly
%% the state a real race would leave the registry in by the time the
%% handler runs. Asserts a clean `{error, {already_registered, _}}` reply,
%% the process stays alive, and its identity rolls back to the OLD name
%% rather than being left unreachable under either name.
object_class_rename_class_rejects_toctou_collision_test_() ->
    %% Own fixture (differs from the shared per-test setup): kept as {setup, ...}.
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        {_ClassObj, Pid} = register_class('BT3278RenameToctouSource', #{}, #{}),
        {_ExistingObj, _ExistingPid} = register_class('BT3278RenameToctouExisting', #{}, #{}),
        Reply = gen_server:call(Pid, {rename_class, 'BT3278RenameToctouExisting'}),
        [
            ?_assertEqual({error, {already_registered, 'BT3278RenameToctouExisting'}}, Reply),
            ?_assert(erlang:is_process_alive(Pid)),
            ?_assertEqual('BT3278RenameToctouSource', gen_server:call(Pid, class_name)),
            ?_assertEqual(
                Pid, beamtalk_class_registry:whereis_class('BT3278RenameToctouSource')
            )
        ]
    end}.

%% Closes the exact coverage gap the prior review round on PR #3523 flagged:
%% the test above calls the `{rename_class, ...}` handler DIRECTLY, bypassing
%% `beamtalk_object_class:rename/2`'s own `whereis/1` pre-check entirely — so
%% it never exercised the bug that pre-check's caller actually had (`ok =
%% gen_server:call(...)` badmatch-crashing on the handler's `{error, _}`
%% reply, moving the crash one process further out instead of fixing it).
%% This test goes through the real public `rename/2` API and forces the
%% precise TOCTOU window deterministically via `sys:suspend/resume` (a
%% standard technique for testing gen_server races without timing luck)
%% rather than bypassing anything: `Pid` is suspended before `rename/2` is
%% even called, so its `whereis/1` pre-check genuinely observes the target
%% name as free and proceeds to the (now-blocked) `gen_server:call`; the
%% colliding class is registered under that name while `Pid` is suspended;
%% only then is `Pid` resumed, so the handler's own `erlang:register/2`
%% genuinely loses the race `rename/2`'s pre-check could not have caught.
object_class_rename_toctou_through_public_api_test_() ->
    %% Own fixture (differs from the shared per-test setup): kept as {setup, ...}.
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        {_ClassObj, Pid} = register_class('BT3278RenamePublicApiSource', #{}, #{}),
        ok = sys:suspend(Pid),
        Caller = self(),
        _ = spawn(fun() ->
            Result = beamtalk_object_class:rename(
                'BT3278RenamePublicApiSource', 'BT3278RenamePublicApiExisting'
            ),
            Caller ! {rename_result, Result}
        end),
        %% `Pid` is suspended, so the spawned call's `whereis/1` pre-check
        %% (unaffected by suspension — a registry lookup, not a message to
        %% `Pid`) has already run once its `gen_server:call/2` request sits in
        %% the suspended `Pid`'s mailbox; wait for exactly that.
        ok = beamtalk_test_wait:until(fun() ->
            {message_queue_len, N} = process_info(Pid, message_queue_len),
            N >= 1
        end),
        {_ExistingObj, _ExistingPid} = register_class(
            'BT3278RenamePublicApiExisting', #{}, #{}
        ),
        ok = sys:resume(Pid),
        RenameResult =
            receive
                {rename_result, R} -> R
            after 5000 -> timeout
            end,
        [
            ?_assertEqual(
                {error, {already_registered, 'BT3278RenamePublicApiExisting'}}, RenameResult
            ),
            ?_assert(erlang:is_process_alive(Pid)),
            ?_assertEqual('BT3278RenamePublicApiSource', gen_server:call(Pid, class_name)),
            ?_assertEqual(
                Pid, beamtalk_class_registry:whereis_class('BT3278RenamePublicApiSource')
            )
        ]
    end}.

%%% ============================================================================
%%% classRemoveSelector/2 and classRemoveSelectorIfAbsent/3 (ADR 0112)
%%%
%%% The happy-path (local-method removal) is exercised by the REPL-protocol
%%% suite (`tests/repl-protocol/cases/remove_selector.btscript`) because it
%%% needs a live workspace.  These EUnit tests cover the paths that do NOT need
%%% a workspace: absent-selector errors and the no-workspace refusal of a local
%%% removal.
%%% ============================================================================

%% Absent selector raises selector_not_found — deliberately not
%% does_not_understand (ADR 0112 § Error behaviour on absent selector).
class_remove_selector_absent_raises_selector_not_found_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        ?_test(begin
            beamtalk_class_shadow_flags:mark_ready(),
            {ClassObj, Pid} = register_class('BTRmSelAbsent3186', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                ?assertBtError(
                    selector_not_found,
                    beamtalk_class_refactor:classRemoveSelector(
                        ClassObj, 'noSuchMethod3186'
                    )
                )
            end)
        end),
        %% classRemoveSelectorIfAbsent/3: absent selector evaluates the block and
        %% returns its value rather than raising.
        ?_test(begin
            beamtalk_class_shadow_flags:mark_ready(),
            {ClassObj, Pid} = register_class('BTRmSelIfAbsent3186', #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                Result = beamtalk_class_refactor:classRemoveSelectorIfAbsent(
                    ClassObj, 'noSuchMethod3186', fun() -> block_was_called end
                ),
                ?assertEqual(block_was_called, Result)
            end)
        end),
        %% Local-method removal on a node with no recorded workspace capabilities is
        %% refused by beamtalk_capability:require_workspace/1 with a no_workspace error.
        ?_test(begin
            beamtalk_class_shadow_flags:mark_ready(),
            MethodFun = fun(_Self, _Args, State) -> {reply, ok, State, _Self} end,
            {ClassObj, Pid} = register_class(
                'BTRmSelLocalNoWs3186', #{}, #{'localTestMethod3186' => MethodFun}
            ),
            beamtalk_test_class:with_class(Pid, fun() ->
                ?assertBtError(
                    no_workspace,
                    beamtalk_class_refactor:classRemoveSelector(
                        ClassObj, 'localTestMethod3186'
                    )
                )
            end)
        end)
    ]}.

%%% ============================================================================
%%% ADR 0127 §11: refuse removeSelector:/renameSelector:to: on a
%%% protocol-provided (trait) selector.
%%%
%%% Keyed off a `provenance := protocol` row in `beamtalk_xref` — inserted
%%% directly here (codegen does not bake this provenance into flattened
%%% methods yet, ADR 0127 §10) rather than via a real `uses:` compile, mirroring
%%% how `beamtalk_xref_tests.erl` hand-rolls `method_xref` payloads "mimicking
%%% what codegen will emit".
%%% ============================================================================

%% Ensure beamtalk_xref is running, standing up a fresh instance if this test
%% runs outside the supervised application (mirrors beamtalk_xref_tests.erl's
%% own setup/0).
ensure_xref_started() ->
    beamtalk_test_boot:ensure_server(beamtalk_xref),
    ok.

class_remove_selector_protocol_provided_refused_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        ?_test(begin
            beamtalk_class_shadow_flags:mark_ready(),
            ensure_xref_started(),
            ClassName = 'BT3592RmSelProtoProvided',
            MethodFun = fun(_Self, _Args, State) -> {reply, ok, State, _Self} end,
            {ClassObj, Pid} = register_class(
                ClassName, #{}, #{'maxOf:' => MethodFun}
            ),
            ok = beamtalk_xref:register_class(ClassName, [
                #{
                    class_side => false,
                    selector => 'maxOf:',
                    line => 1,
                    sends => [],
                    references => [],
                    source_status => indexed,
                    provenance => protocol,
                    origin => 'BT3592ComparableFixture'
                }
            ]),
            try
                ?assertBtError(
                    protocol_provided_selector,
                    beamtalk_class_refactor:classRemoveSelector(ClassObj, 'maxOf:')
                ),
                %% Refused before any mutation — the method is still there.
                ?assert(beamtalk_behaviour_intrinsics:classIncludesSelector(ClassObj, 'maxOf:'))
                %% Extra teardown beside the class stop: kept as try/after (not with_class).
            after
                beamtalk_xref:purge_class(ClassName),
                beamtalk_test_proc:stop(Pid)
            end
        end),
        %% A locally-defined selector (no `protocol` provenance row) removes as usual
        %% — the refusal must not fire for an ordinary class-body method.
        ?_test(begin
            beamtalk_class_shadow_flags:mark_ready(),
            ensure_xref_started(),
            ClassName = 'BT3592RmSelOrdinary',
            MethodFun = fun(_Self, _Args, State) -> {reply, ok, State, _Self} end,
            {ClassObj, _Pid} = register_class(
                ClassName, #{}, #{'ordinaryMethod3592' => MethodFun}
            ),
            %% No xref row at all for this class — method_origin/3 must
            %% answer `nil`, not crash, and the refusal must not fire.
            try
                ?assertBtError(
                    no_workspace,
                    beamtalk_class_refactor:classRemoveSelector(
                        ClassObj, 'ordinaryMethod3592'
                    )
                )
            after
                ok
            end
        end),
        ?_test(begin
            beamtalk_class_shadow_flags:mark_ready(),
            ensure_xref_started(),
            ClassName = 'BT3592RenSelProtoProvided',
            MethodFun = fun(_Self, _Args, State) -> {reply, ok, State, _Self} end,
            {ClassObj, Pid} = register_class(
                ClassName, #{}, #{'maxOf:' => MethodFun}
            ),
            ok = beamtalk_xref:register_class(ClassName, [
                #{
                    class_side => false,
                    selector => 'maxOf:',
                    line => 1,
                    sends => [],
                    references => [],
                    source_status => indexed,
                    provenance => protocol,
                    origin => 'BT3592ComparableFixture'
                }
            ]),
            try
                ?assertBtError(
                    protocol_provided_selector,
                    beamtalk_selector_refactor:classRenameSelector(
                        ClassObj, 'maxOf:', 'maxOfRenamed3592'
                    )
                ),
                %% Refused before any mutation — the old selector is
                %% still there, the new one is not.
                ?assert(
                    beamtalk_behaviour_intrinsics:classIncludesSelector(ClassObj, 'maxOf:')
                ),
                ?assertNot(
                    beamtalk_behaviour_intrinsics:classIncludesSelector(
                        ClassObj, 'maxOfRenamed3592'
                    )
                )
                %% Extra teardown beside the class stop: kept as try/after (not with_class).
            after
                beamtalk_xref:purge_class(ClassName),
                beamtalk_test_proc:stop(Pid)
            end
        end)
    ]}.

%%% ============================================================================
%%% objectIsKindOf/2 (BT-4065) — `self class includesBehaviour: aClass` in the
%%% caller, from the class table
%%% ============================================================================

%% The answer `includesBehaviour:` gives: `R == A or: [R allSuperclasses
%% includes: A]`, with R the receiver's class object.
includes_behaviour(Receiver, Behaviour) ->
    R = beamtalk_primitive:class_of_object(Receiver),
    R =:= Behaviour orelse
        lists:member(Behaviour, beamtalk_behaviour_intrinsics:classAllSuperclasses(R)).

outcome(F) ->
    try F() of
        V -> {value, V}
    catch
        C:#{error := #beamtalk_error{kind = K, selector = Sel}} -> {C, K, Sel};
        C:R -> {C, R}
    end.

object_is_kind_of_test_() ->
    Names = ['BT4065Grand', 'BT4065Middle', 'BT4065Bottom', 'BT4065Other'],
    %% Own fixture (differs from the shared per-test setup): kept as {setup, ...}.
    {setup, fun setup/0, fun(_) -> teardown(Names) end, fun(_) ->
        [
            ?_test(begin
                {Grand, _} = register_class('BT4065Grand', #{}, #{}),
                {Middle, _} = register_class_with_super('BT4065Middle', 'BT4065Grand', #{}, #{}),
                {Bottom, _} = register_class_with_super('BT4065Bottom', 'BT4065Middle', #{}, #{}),
                {Other, _} = register_class('BT4065Other', #{}, #{}),
                Classes = [Grand, Middle, Bottom, Other],
                Metas = [beamtalk_behaviour_intrinsics:classClass(C) || C <- Classes],
                %% An instance of each class (an actor-style ref), each class
                %% object and each metaclass object.
                Instances = [
                    #beamtalk_object{class = N, class_mod = undefined, pid = self()}
                 || N <- Names
                ],
                Receivers = Instances ++ Classes ++ Metas,
                Args = Classes ++ Metas,
                [
                    ?assertEqual(
                        {R, A, includes_behaviour(R, A)},
                        {R, A, beamtalk_behaviour_intrinsics:objectIsKindOf(R, A)}
                    )
                 || R <- Receivers, A <- Args
                ],
                BottomInstance = lists:nth(3, Instances),
                ?assert(beamtalk_behaviour_intrinsics:objectIsKindOf(BottomInstance, Grand)),
                ?assertNot(beamtalk_behaviour_intrinsics:objectIsKindOf(BottomInstance, Other)),
                ?assert(beamtalk_behaviour_intrinsics:objectIsKindOf(Bottom, lists:nth(1, Metas)))
            end),
            ?_test(begin
                %% Redefining a class's superclass (the metadata write a
                %% reload makes) is seen at once: the cached hierarchy is
                %% invalidated by that write.
                {Grand, _} = register_class('BT4065Grand', #{}, #{}),
                {_, _} = register_class_with_super('BT4065Bottom', 'BT4065Grand', #{}, #{}),
                Instance = #beamtalk_object{
                    class = 'BT4065Bottom', class_mod = undefined, pid = self()
                },
                ?assert(beamtalk_behaviour_intrinsics:objectIsKindOf(Instance, Grand)),
                ok = beamtalk_test_class_row:merge_identity(
                    'BT4065Bottom', undefined, undefined, 'Object', undefined
                ),
                ?assertNot(beamtalk_behaviour_intrinsics:objectIsKindOf(Instance, Grand)),
                ok = beamtalk_test_class_row:merge_identity(
                    'BT4065Bottom', undefined, undefined, 'BT4065Grand', undefined
                ),
                ?assert(beamtalk_behaviour_intrinsics:objectIsKindOf(Instance, Grand))
            end),
            ?_test(begin
                %% A class object from a class process that has since been
                %% replaced is not canonical, so it is not answered from the
                %% class table: it takes the original `includesBehaviour:`
                %% send, and answers (or raises) exactly what that send does.
                %% (Whether `Behaviour` is loaded depends on which other
                %% suites ran first, so compare outcomes, not a fixed value.)
                {Stale, StalePid} = register_class('BT4065Other', #{}, #{}),
                ok = gen_server:stop(StalePid, normal, 5000),
                {Fresh, _} = register_class('BT4065Other', #{}, #{}),
                ?assertNotEqual(StalePid, beamtalk_class_registry:whereis_class('BT4065Other')),
                Instance = #beamtalk_object{
                    class = 'BT4065Other', class_mod = undefined, pid = self()
                },
                ?assert(beamtalk_behaviour_intrinsics:objectIsKindOf(Instance, Fresh)),
                ?assertEqual(
                    outcome(fun() ->
                        beamtalk_message_dispatch:send(
                            beamtalk_primitive:class_of_object(Instance),
                            'includesBehaviour:',
                            [Stale]
                        )
                    end),
                    outcome(fun() ->
                        beamtalk_behaviour_intrinsics:objectIsKindOf(Instance, Stale)
                    end)
                )
            end)
        ]
    end}.

%%% ============================================================================
%%% objectIsKindOf/2 instance fast path (BT-4221) — one memoised decision per
%%% (receiver class, behaviour object)
%%% ============================================================================

%% `objectIsKindOf/2` against the `includesBehaviour:` send it replaces.
assert_same_as_send(Receiver, Behaviour) ->
    ?assertEqual(
        outcome(fun() ->
            beamtalk_message_dispatch:send(
                beamtalk_primitive:class_of_object(Receiver), 'includesBehaviour:', [Behaviour]
            )
        end),
        outcome(fun() -> beamtalk_behaviour_intrinsics:objectIsKindOf(Receiver, Behaviour) end)
    ).

%% White-box: reads the derived-cache `is_kind_of` row; the intrinsics answer the verdict, not whether a row was cached.
kind_of_entry(Class, Behaviour) ->
    [V || {_, _, V} <- ets:lookup(beamtalk_class_derived_cache, {is_kind_of, Class, Behaviour})].

stop_without_terminate(Pid) ->
    Ref = monitor(process, Pid),
    exit(Pid, kill),
    ?awaitMessage({'DOWN', Ref, process, Pid, _}).

object_is_kind_of_fast_path_test_() ->
    Names = ['BT4221Grand', 'BT4221Bottom', 'BT4221Other'],
    %% Own fixture (differs from the shared per-test setup): kept as {setup, ...}.
    {setup, fun setup/0, fun(_) -> teardown(Names) end, fun(_) ->
        [
            ?_test(begin
                %% A Value (tagged map) and an actor-style instance: later
                %% calls are answered from the memoised decision and agree
                %% with the first.
                {Grand, _} = register_class('BT4221Grand', #{}, #{}),
                {Bottom, _} = register_class_with_super('BT4221Bottom', 'BT4221Grand', #{}, #{}),
                {Other, _} = register_class('BT4221Other', #{}, #{}),
                GrandMeta = beamtalk_behaviour_intrinsics:classClass(Grand),
                Value = #{'$beamtalk_class' => 'BT4221Bottom'},
                Actor = #beamtalk_object{
                    class = 'BT4221Bottom', class_mod = undefined, pid = self()
                },
                [
                    begin
                        Expected = {R, A, includes_behaviour(R, A)},
                        ?assertEqual(
                            Expected, {R, A, beamtalk_behaviour_intrinsics:objectIsKindOf(R, A)}
                        ),
                        ?assertEqual(
                            Expected, {R, A, beamtalk_behaviour_intrinsics:objectIsKindOf(R, A)}
                        )
                    end
                 || R <- [Value, Actor], A <- [Grand, Bottom, Other, GrandMeta]
                ],
                ?assertMatch([{kind_of, true, _, _}], kind_of_entry('BT4221Bottom', Grand)),
                ?assertMatch([{kind_of, false, _, _}], kind_of_entry('BT4221Bottom', Other)),
                ?assertMatch([{kind_of, false, _, _}], kind_of_entry('BT4221Bottom', GrandMeta))
            end),
            ?_test(begin
                %% A class-object receiver is not an instance: it keeps the
                %% pid-based decision and memoises nothing under its tag.
                {Grand, _} = register_class('BT4221Grand', #{}, #{}),
                {Bottom, _} = register_class_with_super('BT4221Bottom', 'BT4221Grand', #{}, #{}),
                GrandMeta = beamtalk_behaviour_intrinsics:classClass(Grand),
                ?assert(beamtalk_behaviour_intrinsics:objectIsKindOf(Bottom, GrandMeta)),
                ?assertNot(beamtalk_behaviour_intrinsics:objectIsKindOf(Bottom, Grand)),
                ?assertEqual([], kind_of_entry('BT4221Bottom class', GrandMeta)),
                ?assertEqual([], kind_of_entry('BT4221Bottom class', Grand))
            end),
            ?_test(begin
                %% The behaviour's class process dies without terminate/2
                %% after its answer was memoised: the hit fails the liveness
                %% check, so the call answers exactly what the send does.
                {Grand, GrandPid} = register_class('BT4221Grand', #{}, #{}),
                {_, _} = register_class_with_super('BT4221Bottom', 'BT4221Grand', #{}, #{}),
                Value = #{'$beamtalk_class' => 'BT4221Bottom'},
                ?assert(beamtalk_behaviour_intrinsics:objectIsKindOf(Value, Grand)),
                ?assertMatch([{kind_of, true, _, _}], kind_of_entry('BT4221Bottom', Grand)),
                stop_without_terminate(GrandPid),
                assert_same_as_send(Value, Grand)
            end),
            ?_test(begin
                %% The same for the receiver's class process.
                {Grand, _} = register_class('BT4221Grand', #{}, #{}),
                {_, BottomPid} = register_class_with_super(
                    'BT4221Bottom', 'BT4221Grand', #{}, #{}
                ),
                Value = #{'$beamtalk_class' => 'BT4221Bottom'},
                ?assert(beamtalk_behaviour_intrinsics:objectIsKindOf(Value, Grand)),
                stop_without_terminate(BottomPid),
                assert_same_as_send(Value, Grand)
            end),
            ?_test(begin
                %% A replaced (reloaded) class: the stale class object takes
                %% the send, the fresh one is answered from the class table.
                {Stale, StalePid} = register_class('BT4221Other', #{}, #{}),
                Value = #{'$beamtalk_class' => 'BT4221Other'},
                ?assert(beamtalk_behaviour_intrinsics:objectIsKindOf(Value, Stale)),
                ok = gen_server:stop(StalePid, normal, 5000),
                {Fresh, _} = register_class('BT4221Other', #{}, #{}),
                ?assert(beamtalk_behaviour_intrinsics:objectIsKindOf(Value, Fresh)),
                ?assert(beamtalk_behaviour_intrinsics:objectIsKindOf(Value, Fresh)),
                assert_same_as_send(Value, Stale)
            end)
        ]
    end}.

%%% ============================================================================
%%% isKindOfNamed/2 — name-only `x isKindOf: UserClass` (BT-4757)
%%% ============================================================================

%% `Object>>isKindOf:`, which the full send runs for these receivers (the test
%% classes have no compiled module, so a literal send cannot dispatch to them);
%% the baseline the name-only check must match. The end-to-end send agreement
%% is in stdlib/test/is_kind_of_user_class_test.bt.
full_is_kind_of(Receiver, Behaviour) ->
    outcome(fun() -> beamtalk_behaviour_intrinsics:objectIsKindOf(Receiver, Behaviour) end).

%% The real `isKindOf:` send, the baseline for every dead case (BT-4768).
send_is_kind_of(Receiver, Behaviour) ->
    outcome(fun() -> beamtalk_message_dispatch:send(Receiver, 'isKindOf:', [Behaviour]) end).

named_is_kind_of(Receiver, Behaviour, Name) ->
    outcome(fun() ->
        beamtalk_behaviour_intrinsics:kind_of_named(Receiver, Behaviour, Name, false)
    end).

assert_named_agrees(Receivers, Classes) ->
    [
        ?assertEqual(
            {R, A, full_is_kind_of(R, A)},
            {R, A,
                named_is_kind_of(
                    R,
                    A,
                    beamtalk_class_object:name(A)
                )}
        )
     || R <- Receivers, A <- Classes
    ].

named_values(Names) ->
    [#beamtalk_object{class = N, class_mod = undefined, pid = self()} || N <- Names] ++
        [#{'$beamtalk_class' => N} || N <- Names].

is_kind_of_named_test_() ->
    Names = ['BT4757Grand', 'BT4757Middle', 'BT4757Bottom', 'BT4757Other'],
    %% Own fixture (differs from the shared per-test setup): kept as {setup, ...}.
    {setup, fun setup/0, fun(_) -> teardown(Names) end, fun(_) ->
        [
            ?_test(begin
                %% Instances of the class, subclasses, unrelated classes; Values and
                %% actors. Built-ins and nil need the stdlib classes, which this
                %% unit env lacks: stdlib/test/is_kind_of_user_class_test.bt.
                {Grand, _} = register_class('BT4757Grand', #{}, #{}),
                {Middle, _} = register_class_with_super('BT4757Middle', 'BT4757Grand', #{}, #{}),
                {Bottom, _} = register_class_with_super('BT4757Bottom', 'BT4757Middle', #{}, #{}),
                {Other, _} = register_class('BT4757Other', #{}, #{}),
                Classes = [Grand, Middle, Bottom, Other],
                Receivers = named_values(Names),
                assert_named_agrees(Receivers, Classes)
            end),
            ?_test(begin
                %% A class reloaded with a changed superclass is seen at once.
                {Grand, _} = register_class('BT4757Grand', #{}, #{}),
                {Other, OtherPid} = register_class('BT4757Other', #{}, #{}),
                {Bottom, BottomPid} = register_class_with_super(
                    'BT4757Bottom', 'BT4757Grand', #{}, #{}
                ),
                Value = #{'$beamtalk_class' => 'BT4757Bottom'},
                ?assertEqual({value, true}, named_is_kind_of(Value, Grand, 'BT4757Grand')),
                ?assertEqual({value, false}, named_is_kind_of(Value, Other, 'BT4757Other')),
                ok = gen_server:stop(BottomPid, normal, 5000),
                {Bottom2, _} = register_class_with_super('BT4757Bottom', 'BT4757Other', #{}, #{}),
                ?assertEqual({value, false}, named_is_kind_of(Value, Grand, 'BT4757Grand')),
                ?assertEqual({value, true}, named_is_kind_of(Value, Other, 'BT4757Other')),
                assert_named_agrees([Value], [Grand, Other, Bottom2]),
                _ = {Bottom, OtherPid}
            end),
            ?_test(begin
                %% BT-4768: a class killed without terminate/2 (its metadata row
                %% survives): the compiled caller's probe sends instead, and the
                %% runtime agrees for the receiver's side. Whatever the send
                %% answers or raises, the name-only entry answers.
                {Grand, _} = register_class('BT4757Grand', #{}, #{}),
                {_, GonePid} = register_class_with_super(
                    'BT4757Other', 'BT4757Grand', #{}, #{}
                ),
                Value = #{'$beamtalk_class' => 'BT4757Grand'},
                Dead = #{'$beamtalk_class' => 'BT4757Other'},
                stop_without_terminate(GonePid),
                %% Dead receiver class: the send raises; so does the name-only call.
                SentDead = send_is_kind_of(Dead, Grand),
                ?assertNotMatch({value, _}, SentDead),
                ?assertEqual(SentDead, named_is_kind_of(Dead, Grand, 'BT4757Grand')),
                %% The dead *literal* class is the compiled caller's probe (codegen
                %% test); a live receiver is still answered by name.
                ?assertEqual({value, true}, named_is_kind_of(Value, Grand, 'BT4757Grand'))
            end),
            ?_test(begin
                %% BT-4768: a dead actor receiver takes the send and raises as it
                %% did before the name-only path; a live one is answered by name.
                {Grand, _} = register_class('BT4757Grand', #{}, #{}),
                {Pid, Ref} = spawn_monitor(fun() -> ok end),
                ?awaitMessage({'DOWN', Ref, process, Pid, _}),
                DeadActor = #beamtalk_object{
                    class = 'BT4757Grand', class_mod = undefined, pid = Pid
                },
                LiveActor = #beamtalk_object{
                    class = 'BT4757Grand', class_mod = undefined, pid = self()
                },
                Sent = send_is_kind_of(DeadActor, Grand),
                ?assertNotMatch({value, _}, Sent),
                ?assertEqual(Sent, named_is_kind_of(DeadActor, Grand, 'BT4757Grand')),
                ?assertEqual({value, true}, named_is_kind_of(LiveActor, Grand, 'BT4757Grand'))
            end),
            ?_test(begin
                %% A class that does not inherit `Object` never runs
                %% `Object>>isKindOf:` (a `ProtoObject` proxy): it takes the
                %% send, not a by-name `false`.
                {Grand, _} = register_class('BT4757Grand', #{}, #{}),
                {_, _} = register_class_with_super('BT4757Other', 'ProtoObject', #{}, #{}),
                Proxy = #{'$beamtalk_class' => 'BT4757Other'},
                Sent = outcome(fun() ->
                    beamtalk_message_dispatch:send(Proxy, 'isKindOf:', [Grand])
                end),
                ?assertNotMatch({value, _}, Sent),
                ?assertEqual(Sent, named_is_kind_of(Proxy, Grand, 'BT4757Grand'))
            end),
            ?_test(begin
                %% The override flag set: the send runs, so an override takes
                %% effect (and the flag-set branch is the plain send). The class
                %% defines its own `isKindOf:` (a fun), so the send is told apart
                %% from the name-only answer; a class with none inherits `Object`'s
                %% (BT-6663), whose send also answers true.
                {Grand, _} = register_class(
                    'BT4757Grand', #{}, #{'isKindOf:' => fun(_Self, _Class) -> false end}
                ),
                Value = #{'$beamtalk_class' => 'BT4757Grand'},
                %% Raise the node-wide flag as a user override would
                %% (`note_override/2`; it is never lowered, which only sends more).
                ok = beamtalk_default_method:note_override('BT4757Grand', 'isKindOf:'),
                ?assert(beamtalk_default_method:overridden_anywhere('isKindOf:')),
                %% The name-only answer would be {value, true}; with the flag
                %% up the send runs instead, so it is not answered by name.
                Sent = outcome(fun() ->
                    beamtalk_message_dispatch:send(Value, 'isKindOf:', [Grand])
                end),
                ?assertNotEqual({value, true}, Sent),
                %% The flag is the compiled caller's guard (read in line, BT-4769):
                %% with it up the call site never reaches isKindOfNamed/2, and
                %% kind_of_named/4 with the flag passed in is the send.
                ?assertEqual(
                    Sent,
                    outcome(fun() ->
                        beamtalk_behaviour_intrinsics:kind_of_named(
                            Value, Grand, 'BT4757Grand', true
                        )
                    end)
                )
            end)
        ]
    end}.

%% BT-4769: the verdicts of `isKindOfNamed/2` (the answer by name, or
%% `undecided` for the send), its single cache entry, and the override-flag key
%% the compiled caller reads in line.
%% White-box: reads the derived-cache `is_kind_of` row to pin which verdicts are cached; the intrinsics answer the verdict, not whether a row was cached.
is_kind_of_named_verdicts_test_() ->
    Names = ['BT4769Grand', 'BT4769Bottom', 'BT4769Other', 'BT4769Proxy'],
    %% Own fixture (differs from the shared per-test setup): kept as {setup, ...}.
    {setup, fun setup/0, fun(_) -> teardown(Names) end, fun(_) ->
        [
            ?_test(begin
                {_, _} = register_class('BT4769Grand', #{}, #{}),
                {_, _} = register_class_with_super('BT4769Bottom', 'BT4769Grand', #{}, #{}),
                {_, _} = register_class('BT4769Other', #{}, #{}),
                Value = #{'$beamtalk_class' => 'BT4769Bottom'},
                ?assertEqual(
                    true, beamtalk_behaviour_intrinsics:isKindOfNamed(Value, 'BT4769Grand')
                ),
                ?assertEqual(
                    true, beamtalk_behaviour_intrinsics:isKindOfNamed(Value, 'BT4769Bottom')
                ),
                ?assertEqual(
                    false, beamtalk_behaviour_intrinsics:isKindOfNamed(Value, 'BT4769Other')
                ),
                %% One entry per (class, name), holding the whole verdict.
                ?assertMatch(
                    [true],
                    [
                        V
                     || {_, _, V} <- ets:lookup(
                            beamtalk_class_derived_cache,
                            {is_kind_of_named, 'BT4769Bottom', 'BT4769Grand'}
                        )
                    ]
                )
            end),
            ?_test(begin
                %% Not answered by name: a class-object receiver, a future, a
                %% proxy that does not inherit Object, a class not in the table.
                {Grand, _} = register_class('BT4769Grand', #{}, #{}),
                {_, _} = register_class_with_super('BT4769Proxy', 'ProtoObject', #{}, #{}),
                Proxy = #{'$beamtalk_class' => 'BT4769Proxy'},
                Unknown = #{'$beamtalk_class' => 'BT4769NoSuchClass'},
                ?assertEqual(
                    undecided, beamtalk_behaviour_intrinsics:isKindOfNamed(Grand, 'BT4769Grand')
                ),
                ?assertEqual(
                    undecided,
                    beamtalk_behaviour_intrinsics:isKindOfNamed(
                        {beamtalk_future, make_ref()}, 'BT4769Grand'
                    )
                ),
                ?assertEqual(
                    undecided, beamtalk_behaviour_intrinsics:isKindOfNamed(Proxy, 'BT4769Grand')
                ),
                ?assertEqual(
                    undecided, beamtalk_behaviour_intrinsics:isKindOfNamed(Unknown, 'BT4769Grand')
                ),
                %% An unregistered class is never cached.
                ?assertEqual(
                    [],
                    ets:lookup(
                        beamtalk_class_derived_cache,
                        {is_kind_of_named, 'BT4769NoSuchClass', 'BT4769Grand'}
                    )
                )
            end)
        ]
    end}.

%% BT-4754: `isKindOfNamed/3` takes the caller's `whereis` of the literal's
%% class. For a receiver of that class the pid is the liveness proof (no second
%% lookup); a receiver of any other class still has its own class checked.
is_kind_of_named_probe_pid_test_() ->
    Names = ['BT4754Grand', 'BT4754Bottom'],
    {foreach, fun setup/0, fun(_) -> teardown(Names) end, [
        ?_test(begin
            {_, GrandPid} = register_class('BT4754Grand', #{}, #{}),
            {_, BottomPid} = register_class_with_super(
                'BT4754Bottom', 'BT4754Grand', #{}, #{}
            ),
            Grand = #{'$beamtalk_class' => 'BT4754Grand'},
            Bottom = #{'$beamtalk_class' => 'BT4754Bottom'},
            %% Same class as the literal: answered from the probe's pid.
            ?assertEqual(
                true,
                beamtalk_behaviour_intrinsics:isKindOfNamed(Grand, 'BT4754Grand', GrandPid)
            ),
            %% Subclass instance: its own class process is still checked.
            ?assertEqual(
                true,
                beamtalk_behaviour_intrinsics:isKindOfNamed(Bottom, 'BT4754Grand', GrandPid)
            ),
            ?assertEqual(
                false,
                beamtalk_behaviour_intrinsics:isKindOfNamed(Grand, 'BT4754Bottom', BottomPid)
            ),
            %% /2 is /3 with the registry's own answer.
            ?assertEqual(
                true, beamtalk_behaviour_intrinsics:isKindOfNamed(Bottom, 'BT4754Grand')
            ),
            %% No pid for the literal's class: undecided, so the send raises.
            ?assertEqual(
                undecided,
                beamtalk_behaviour_intrinsics:isKindOfNamed(Grand, 'BT4754Grand', undefined)
            ),
            %% A dead receiver class is undecided even with a live probe pid.
            stop_without_terminate(BottomPid),
            ?assertEqual(
                undecided,
                beamtalk_behaviour_intrinsics:isKindOfNamed(Bottom, 'BT4754Grand', GrandPid)
            ),
            %% A dead local actor is undecided; a live one is answered.
            {Pid, Ref} = spawn_monitor(fun() -> ok end),
            ?awaitMessage({'DOWN', Ref, process, Pid, _}),
            Dead = #beamtalk_object{class = 'BT4754Grand', class_mod = undefined, pid = Pid},
            Live = #beamtalk_object{class = 'BT4754Grand', class_mod = undefined, pid = self()},
            ?assertEqual(
                undecided,
                beamtalk_behaviour_intrinsics:isKindOfNamed(Dead, 'BT4754Grand', GrandPid)
            ),
            ?assertEqual(
                true,
                beamtalk_behaviour_intrinsics:isKindOfNamed(Live, 'BT4754Grand', GrandPid)
            )
        end)
    ]}.

override_flag_key_matches_shared_fixture_test() ->
    Cases = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "override_flag_key_conformance.json"
    ]),
    ?assert(length(Cases) > 0),
    lists:foreach(
        fun(#{<<"selector">> := Selector, <<"key">> := Key}) ->
            ?assertEqual(
                list_to_tuple([binary_to_atom(K, utf8) || K <- Key]),
                beamtalk_default_method:override_flag_key(binary_to_atom(Selector, utf8))
            )
        end,
        Cases
    ).

%%% ============================================================================
%%% valueIsKindOfClass/2 — runtime test behind `x :: Class` on non-leaf classes
%%% (BT-4319)
%%% ============================================================================

value_is_kind_of_class_test_() ->
    Classes = ['BT4319Base', 'BT4319Mid', 'BT4319Leaf', 'BT4319Other'],
    {foreach, fun setup/0, fun(_) -> teardown(Classes) end, [
        ?_test(begin
            register_class('BT4319Base', #{}, #{}),
            register_class_with_super('BT4319Mid', 'BT4319Base', #{}, #{}),
            register_class_with_super('BT4319Leaf', 'BT4319Mid', #{}, #{}),
            register_class('BT4319Other', #{}, #{}),
            Leaf = #{'$beamtalk_class' => 'BT4319Leaf'},
            %% An instance matches its own class and every ancestor.
            ?assert(beamtalk_behaviour_intrinsics:valueIsKindOfClass(Leaf, 'BT4319Leaf')),
            ?assert(beamtalk_behaviour_intrinsics:valueIsKindOfClass(Leaf, 'BT4319Mid')),
            ?assert(beamtalk_behaviour_intrinsics:valueIsKindOfClass(Leaf, 'BT4319Base')),
            ?assert(beamtalk_behaviour_intrinsics:valueIsKindOfClass(Leaf, 'Object')),
            %% Not an unrelated class, and not a subclass of the instance's class.
            ?assertNot(beamtalk_behaviour_intrinsics:valueIsKindOfClass(Leaf, 'BT4319Other')),
            Base = #{'$beamtalk_class' => 'BT4319Base'},
            ?assertNot(beamtalk_behaviour_intrinsics:valueIsKindOfClass(Base, 'BT4319Mid')),
            %% An unregistered class name answers false.
            ?assertNot(beamtalk_behaviour_intrinsics:valueIsKindOfClass(Leaf, 'BT4319Nope')),
            %% Primitives and other representations never match a user class.
            lists:foreach(
                fun(V) ->
                    ?assertNot(
                        beamtalk_behaviour_intrinsics:valueIsKindOfClass(V, 'BT4319Base')
                    )
                end,
                [
                    1,
                    2.5,
                    nil,
                    true,
                    sym,
                    <<"b">>,
                    {beamtalk_string, <<"s">>},
                    [1],
                    #{a => 1},
                    {beamtalk_future, make_ref()}
                ]
            )
        end)
    ]}.

%%% Module-level fixture (BT-4962): loading a compiled `bt@stdlib@*` module starts
%%% class processes; with no runtime app to own them they would outlive this suite.
eunit_wrapper_(Tests) -> beamtalk_test_class_teardown:leak_free(Tests).

%% BT-5749: a structured rewrite failure after the identity moved (a busy
%% class) shows its own message in the partial-state error, not a printed record.
rename_partial_failure_error_uses_structured_message_test() ->
    Busy = beamtalk_error:with_message(
        beamtalk_error:new(load_error, 'Workspace'),
        <<"Class Foo is being changed by another edit">>
    ),
    #beamtalk_error{message = {beamtalk_string, Msg}} =
        beamtalk_class_refactor:rename_partial_failure_error('Foo', 'Bar', Busy),
    ?assertNotEqual(nomatch, binary:match(Msg, <<"Class Foo is being changed by another edit">>)),
    ?assertEqual(nomatch, binary:match(Msg, <<"beamtalk_error">>)).

%%% --- by-name readers: class dies between ensure_available/1 and the row read (BT-6431) ---
%%% `walk_hierarchy/3` resolves the class with `ensure_available/1` and then reads its row
%%% by pid. A class killed in that window must not make the reader exit `noproc`
%%% into the caller: the walk re-resolves, and a class that is gone answers as an
%%% unknown class does. meck (passthrough) on `ensure_available/1` kills the class (a
%%% module-less one, so its recovery removes it) right after the real lookup returned its pid, the first time only.

from_name_reader_class_dies_after_lookup_test_() ->
    Readers = [
        {"classCanUnderstandFromName", false, fun(N) ->
            beamtalk_behaviour_intrinsics:classCanUnderstandFromName(N, 'bt6431Sel')
        end},
        {"selectorProviderFromName", none, fun(N) ->
            beamtalk_behaviour_intrinsics:selectorProviderFromName(N, 'bt6431Sel')
        end},
        {"overridesDoesNotUnderstandFromName", false, fun(N) ->
            beamtalk_behaviour_intrinsics:overridesDoesNotUnderstandFromName(N)
        end},
        {"overridesCollectionSelectorFromName", false, fun(N) ->
            beamtalk_behaviour_intrinsics:overridesCollectionSelectorFromName(N)
        end},
        {"speciesConstructionOverriddenFromName", false, fun(N) ->
            beamtalk_behaviour_intrinsics:speciesConstructionOverriddenFromName(N, 'collect:')
        end},
        {"speciesDependentThroughCollectionFromName", false, fun(N) ->
            beamtalk_behaviour_intrinsics:speciesDependentThroughCollectionFromName(N, 'collect:')
        end},
        {"foldsOverDoFromName", false, fun(N) ->
            beamtalk_behaviour_intrinsics:foldsOverDoFromName(N, 'select:')
        end}
    ],
    {foreach, fun setup/0, fun teardown/1, [
        {Label,
            ?_test(begin
                Name = beamtalk_test_unique:atom("BT6431Dies"),
                {_ClassObj, Pid} = register_class(Name, #{}, #{}),
                beamtalk_test_class:with_class(Pid, fun() ->
                    ok = meck:new(beamtalk_class_registry, [passthrough, no_link]),
                    try
                        meck:expect(beamtalk_class_registry, ensure_available, fun(N) ->
                            Real = meck:passthrough([N]),
                            case N =:= Name andalso Real =:= Pid of
                                true ->
                                    %% Killed, then removed: its row and reverse index
                                    %% are gone when the reader asks for them.
                                    exit(Pid, kill),
                                    ok = beamtalk_test_wait:dead(Pid, 1000),
                                    %% A module-less class is removed by its recovery.
                                    {error, _} = beamtalk_class_registry:recover_class(N),
                                    ok;
                                false ->
                                    ok
                            end,
                            Real
                        end),
                        ?assertEqual(Expected, Reader(Name))
                    after
                        meck:unload(beamtalk_class_registry)
                    end
                end)
            end)}
     || {Label, Expected, Reader} <- Readers
    ]}.

%%% `Foo >> #sel` resolves a name through `beamtalk_method_resolver:resolve/2`, which reads
%%% the class and each ancestor by pid after `ensure_available/1` (BT-6431). A class killed in
%%% that window is not found, as an unregistered one is; no exit reaches the caller.
method_resolver_class_dies_after_lookup_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        ?_test(begin
            Name = beamtalk_test_unique:atom("BT6431Resolve"),
            {_ClassObj, Pid} = register_class(Name, #{}, #{}),
            beamtalk_test_class:with_class(Pid, fun() ->
                ok = meck:new(beamtalk_class_registry, [passthrough, no_link]),
                try
                    meck:expect(beamtalk_class_registry, ensure_available, fun(N) ->
                        Real = meck:passthrough([N]),
                        case N =:= Name andalso Real =:= Pid of
                            true ->
                                exit(Pid, kill),
                                ok = beamtalk_test_wait:dead(Pid, 1000),
                                {error, _} = beamtalk_class_registry:recover_class(N),
                                ok;
                            false ->
                                ok
                        end,
                        Real
                    end),
                    ?assertBtError(
                        does_not_understand,
                        beamtalk_method_resolver:resolve(Name, 'bt6431Sel')
                    )
                after
                    meck:unload(beamtalk_class_registry)
                end
            end)
        end)
    ]}.
