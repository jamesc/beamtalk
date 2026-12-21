%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_class_builder_tests).

-moduledoc """
EUnit tests for beamtalk_class_builder:register/1 (ADR 0038 Phase 1).

Tests:
  - happy path: successful class registration
  - hot reload: registering an existing class updates it
  - missing superclass error: superclassRef = nil
  - sealed superclass rejected (stdlibMode bypasses this for stdlib loading)
  - bad name error: className is not an atom (nil or non-atom)
  - bootstrap assertion: Class respondsTo: #classBuilder
  - missing className key defaults to nil error
  - missing superclassRef key defaults to nil error
  - integer className rejected
  - non-map methodSpecs rejected
  - builder pid stopped after successful registration
  - builder pid = self() skips stop
  - compiled class metadata passthrough
  - method specs with compiled method info map
  - sealed and abstract modifiers applied
  - hot reload updates methods
  - superclass resolution via pid reference
  - class_load_callback notification
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

%% Stub workspace callback (BT-5850).
-export([with_free_class_edit_lock/3]).

%% ADR 0166 decision 12: a compiled-looking class-side function this module "exports".
-export([class_bt6609Shadowed/1]).

%%====================================================================
%% Setup / Teardown
%%====================================================================

setup() ->
    %% Ensure pg is started (required by class registry)
    beamtalk_test_boot:registry(),
    %% Track class names created during each test for cleanup
    [].

teardown(ClassNames) ->
    %% Stop and unregister any classes created during the test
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
    ).

%%====================================================================
%% Happy Path
%%====================================================================

register_happy_path_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        ?_test(begin
            State = #{
                className => 'BT835TestClassA',
                superclassRef => 'Object',
                fieldSpecs => #{x => 0, y => 0},
                methodSpecs => #{}
            },
            Result = beamtalk_class_builder:register(State),
            ?assertMatch({ok, _Pid}, Result),
            {ok, Pid} = Result,
            ?assert(is_pid(Pid)),
            ?assert(is_process_alive(Pid)),
            %% Verify class is registered
            ?assertEqual(Pid, beamtalk_class_registry:whereis_class('BT835TestClassA')),
            %% Verify superclass recorded
            ?assertEqual('Object', beamtalk_object_class:superclass(Pid)),
            %% Cleanup
            gen_server:stop(Pid, normal, 5000)
        end),
        ?_test(begin
            MethodFun = fun(Self, _Args, State) ->
                {reply, maps:get(val, State, 0), State, Self}
            end,
            State = #{
                className => 'BT835TestClassB',
                superclassRef => 'Object',
                fieldSpecs => #{val => 0},
                methodSpecs => #{'getValue' => MethodFun}
            },
            {ok, Pid} = beamtalk_class_builder:register(State),
            ?assert(is_process_alive(Pid)),
            %% Verify method is registered
            ?assert(beamtalk_object_class:has_method(Pid, 'getValue')),
            gen_server:stop(Pid, normal, 5000)
        end),
        %%====================================================================
        %% Hot Reload
        %%====================================================================
        ?_test(begin
            State1 = #{
                className => 'BT835HotReloadClass',
                superclassRef => 'Object',
                fieldSpecs => #{a => 0},
                methodSpecs => #{}
            },
            {ok, Pid1} = beamtalk_class_builder:register(State1),
            ?assert(is_process_alive(Pid1)),

            %% Register again (hot reload): should update, not crash
            State2 = #{
                className => 'BT835HotReloadClass',
                superclassRef => 'Object',
                fieldSpecs => #{a => 0, b => 1},
                methodSpecs => #{}
            },
            Result2 = beamtalk_class_builder:register(State2),
            ?assertMatch({ok, _}, Result2),

            %% The class gen_server should still be alive (same or new pid)
            CurrentPid = beamtalk_class_registry:whereis_class('BT835HotReloadClass'),
            ?assert(is_pid(CurrentPid)),
            ?assert(is_process_alive(CurrentPid)),

            gen_server:stop(CurrentPid, normal, 5000)
        end),
        %%====================================================================
        %% Validation Errors
        %%====================================================================
        ?_test(begin
            State = #{
                className => 'BT835NoSuperclass',
                superclassRef => nil,
                fieldSpecs => #{},
                methodSpecs => #{}
            },
            Result = beamtalk_class_builder:register(State),
            ?assertMatch({error, #beamtalk_error{kind = no_superclass}}, Result)
        end),
        %% Sealed-superclass enforcement is done at runtime for user code.
        %% StdlibMode = true bypasses this for stdlib on_load hooks.
        ?_test(begin
            %% Register a sealed class first
            SealedClassInfo = #{
                name => 'BT835SealedClass',
                superclass => 'Object',
                module => beamtalk_class_builder_bt,
                fields => [],
                class_methods => #{},
                instance_methods => #{},
                is_sealed => true
            },
            {ok, SealedPid} = beamtalk_object_class:start('BT835SealedClass', SealedClassInfo),

            %% Subclassing a sealed class fails for user code (no stdlibMode)
            State = #{
                className => 'BT835SealedSubclass',
                superclassRef => 'BT835SealedClass',
                fieldSpecs => #{},
                methodSpecs => #{}
            },
            Result = beamtalk_class_builder:register(State),
            ?assertMatch({error, #beamtalk_error{kind = instantiation_error}}, Result),

            %% Subclassing succeeds when stdlibMode = true
            StdlibState = State#{stdlibMode => true},
            StdlibResult = beamtalk_class_builder:register(StdlibState),
            ?assertMatch({ok, _Pid}, StdlibResult),
            {ok, SubPid} = StdlibResult,

            %% Cleanup
            gen_server:stop(SubPid, normal, 5000),
            gen_server:stop(SealedPid, normal, 5000)
        end),
        ?_test(begin
            State = #{
                className => nil,
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{}
            },
            Result = beamtalk_class_builder:register(State),
            ?assertMatch({error, #beamtalk_error{kind = missing_parameter}}, Result)
        end),
        ?_test(begin
            State = #{
                className => <<"NotAnAtom">>,
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{}
            },
            Result = beamtalk_class_builder:register(State),
            ?assertMatch({error, #beamtalk_error{kind = type_error}}, Result)
        end),
        ?_test(begin
            State = #{
                className => 'BT835BadSuperRef',
                superclassRef => <<"NotValidRef">>,
                fieldSpecs => #{},
                methodSpecs => #{}
            },
            Result = beamtalk_class_builder:register(State),
            ?assertMatch({error, #beamtalk_error{kind = type_error}}, Result)
        end),
        ?_test(begin
            State = #{
                className => 'BT835BadSpecs',
                superclassRef => 'Object',
                fieldSpecs => not_a_map,
                methodSpecs => #{}
            },
            Result = beamtalk_class_builder:register(State),
            ?assertMatch({error, #beamtalk_error{kind = type_error}}, Result)
        end)
    ]}.

%%====================================================================
%% Bootstrap Assertion: Class respondsTo: #classBuilder
%%====================================================================

class_responds_to_classbuilder_test_() ->
    %% Own fixture (differs from the shared per-test setup): kept as {setup, ...}.
    {setup,
        fun() ->
            %% Need a running bootstrap to have the Class stub registered
            beamtalk_test_boot:registry(),
            beamtalk_class_bt:register_class(),
            []
        end,
        fun teardown/1, fun(_) ->
            [
                ?_test(begin
                    ClassPid = beamtalk_class_registry:whereis_class('Class'),
                    ?assert(is_pid(ClassPid)),
                    %% Post-bootstrap assertion: Class respondsTo: #classBuilder
                    %% (ADR 0038 Phase 1 acceptance criterion)
                    ?assert(beamtalk_object_class:has_method(ClassPid, 'classBuilder'))
                end)
            ]
        end}.

%%====================================================================
%% Bootstrap Sequence: ClassBuilder is registered after Metaclass
%%====================================================================

classbuilder_registered_in_bootstrap_test_() ->
    %% Own fixture (differs from the shared per-test setup): kept as {setup, ...}.
    {setup,
        fun() ->
            beamtalk_test_boot:registry(),
            beamtalk_class_bt:register_class(),
            beamtalk_metaclass_bt:register_class(),
            beamtalk_class_builder_bt:register_class(),
            []
        end,
        fun teardown/1, fun(_) ->
            [
                ?_test(begin
                    ClassBuilderPid = beamtalk_class_registry:whereis_class('ClassBuilder'),
                    ?assert(is_pid(ClassBuilderPid)),
                    ?assert(is_process_alive(ClassBuilderPid)),
                    %% ClassBuilder has superclass 'Actor'
                    ?assertEqual('Actor', beamtalk_object_class:superclass(ClassBuilderPid))
                end)
            ]
        end}.

%%====================================================================
%% Missing keys default to nil → error
%%====================================================================

register_missing_classname_key_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        ?_test(begin
            %% className key absent entirely — defaults to nil via maps:get/3
            State = #{
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{}
            },
            Result = beamtalk_class_builder:register(State),
            ?assertMatch({error, #beamtalk_error{kind = missing_parameter}}, Result)
        end),
        ?_test(begin
            %% superclassRef key absent entirely — defaults to nil
            State = #{
                className => 'BT1967NoSuperKey',
                fieldSpecs => #{},
                methodSpecs => #{}
            },
            Result = beamtalk_class_builder:register(State),
            ?assertMatch({error, #beamtalk_error{kind = no_superclass}}, Result)
        end),
        %%====================================================================
        %% Integer className rejected
        %%====================================================================
        ?_test(begin
            State = #{
                className => 42,
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{}
            },
            Result = beamtalk_class_builder:register(State),
            ?assertMatch({error, #beamtalk_error{kind = type_error}}, Result)
        end),
        %%====================================================================
        %% Non-map methodSpecs rejected
        %%====================================================================
        ?_test(begin
            State = #{
                className => 'BT1967BadMethodSpecs',
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => not_a_map
            },
            Result = beamtalk_class_builder:register(State),
            ?assertMatch({error, #beamtalk_error{kind = type_error}}, Result)
        end),
        %%====================================================================
        %% Builder pid stopped after successful registration
        %%====================================================================
        ?_test(begin
            %% Spawn a dummy gen_server to act as the builder pid
            {ok, BuilderPid} = gen_server:start(
                {local, bt1967_dummy_builder},
                beamtalk_test_gen_server,
                [],
                []
            ),
            ?assert(is_process_alive(BuilderPid)),

            State = #{
                className => 'BT1967BuilderStop',
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{},
                builderPid => BuilderPid
            },
            {ok, ClassPid} = beamtalk_class_builder:register(State),
            ?assert(is_process_alive(ClassPid)),

            beamtalk_test_wait:dead(BuilderPid),
            ?assertNot(is_process_alive(BuilderPid)),

            gen_server:stop(ClassPid, normal, 5000)
        end),
        %%====================================================================
        %% Builder pid = self skips stop (no deadlock)
        %%====================================================================
        ?_test(begin
            %% When builderPid is self(), the stop should be skipped
            %% (can't stop yourself synchronously).
            %% We pass self() as the builderPid and verify we're still alive after.
            State = #{
                className => 'BT1967SelfBuilder',
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{},
                builderPid => self()
            },
            {ok, ClassPid} = beamtalk_class_builder:register(State),
            ?assert(is_process_alive(ClassPid)),
            ?assert(is_process_alive(self())),
            gen_server:stop(ClassPid, normal, 5000)
        end),
        %%====================================================================
        %% Compiled class metadata passthrough
        %%====================================================================
        ?_test(begin
            State = #{
                className => 'BT1967CompiledMeta',
                superclassRef => 'Object',
                fieldSpecs => #{x => 0},
                methodSpecs => #{},
                moduleName => 'bt1967_compiled_meta_bt',
                classMethods => #{'factory' => #{arity => 0}},
                classDoc => <<"A test class for metadata passthrough">>,
                methodDocs => #{'x' => <<"accessor for x">>}
            },
            {ok, ClassPid} = beamtalk_class_builder:register(State),
            ?assert(is_process_alive(ClassPid)),

            %% Verify module name was passed through
            ?assertEqual(
                'bt1967_compiled_meta_bt',
                beamtalk_object_class:module_name(ClassPid)
            ),

            gen_server:stop(ClassPid, normal, 5000)
        end),
        %%====================================================================
        %% Method specs with compiled method info (map form)
        %%====================================================================
        ?_test(begin
            %% Method specs as maps (compiled method references) rather than funs
            State = #{
                className => 'BT1967CompiledMethods',
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{
                    'getValue' => #{arity => 0},
                    'setValue:' => #{arity => 1}
                }
            },
            {ok, ClassPid} = beamtalk_class_builder:register(State),
            ?assert(is_process_alive(ClassPid)),
            ?assert(beamtalk_object_class:has_method(ClassPid, 'getValue')),
            ?assert(beamtalk_object_class:has_method(ClassPid, 'setValue:')),
            gen_server:stop(ClassPid, normal, 5000)
        end),
        %%====================================================================
        %% Sealed and abstract modifiers applied
        %%====================================================================
        ?_test(begin
            State = #{
                className => 'BT1967SealedClass',
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{},
                modifiers => [sealed]
            },
            {ok, ClassPid} = beamtalk_class_builder:register(State),
            ?assert(beamtalk_object_class:is_sealed(ClassPid)),
            ?assertNot(beamtalk_object_class:is_abstract(ClassPid)),
            gen_server:stop(ClassPid, normal, 5000)
        end),
        ?_test(begin
            State = #{
                className => 'BT1967AbstractClass',
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{},
                modifiers => [abstract]
            },
            {ok, ClassPid} = beamtalk_class_builder:register(State),
            ?assert(beamtalk_object_class:is_abstract(ClassPid)),
            ?assertNot(beamtalk_object_class:is_sealed(ClassPid)),
            gen_server:stop(ClassPid, normal, 5000)
        end),
        %%====================================================================
        %% Hot reload updates methods
        %%====================================================================
        ?_test(begin
            %% Initial registration with one method
            State1 = #{
                className => 'BT1967HotReloadMethods',
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{'alpha' => #{arity => 0}}
            },
            {ok, _Pid1} = beamtalk_class_builder:register(State1),
            Pid = beamtalk_class_registry:whereis_class('BT1967HotReloadMethods'),
            ?assert(beamtalk_object_class:has_method(Pid, 'alpha')),

            %% Hot reload with different method
            State2 = #{
                className => 'BT1967HotReloadMethods',
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{'beta' => #{arity => 0}}
            },
            {ok, _Pid2} = beamtalk_class_builder:register(State2),
            ReloadPid = beamtalk_class_registry:whereis_class('BT1967HotReloadMethods'),
            ?assert(beamtalk_object_class:has_method(ReloadPid, 'beta')),

            gen_server:stop(ReloadPid, normal, 5000)
        end),
        %%====================================================================
        %% Superclass resolution via pid reference
        %%====================================================================
        ?_test(begin
            %% Register a parent class first
            ParentInfo = #{
                name => 'BT1967Parent',
                superclass => 'Object',
                module => beamtalk_class_builder_bt,
                fields => [],
                class_methods => #{},
                instance_methods => #{},
                is_sealed => false
            },
            {ok, ParentPid} = beamtalk_object_class:start('BT1967Parent', ParentInfo),

            %% Register child using pid as superclass reference
            State = #{
                className => 'BT1967Child',
                superclassRef => ParentPid,
                fieldSpecs => #{},
                methodSpecs => #{}
            },
            {ok, ChildPid} = beamtalk_class_builder:register(State),
            ?assert(is_process_alive(ChildPid)),

            %% Superclass should resolve to the parent's name
            ?assertEqual('BT1967Parent', beamtalk_object_class:superclass(ChildPid)),

            gen_server:stop(ChildPid, normal, 5000),
            gen_server:stop(ParentPid, normal, 5000)
        end),
        %%====================================================================
        %% class_load_callback notification
        %%====================================================================
        ?_test(begin
            %% Register a nonexistent callback module in application env.
            %% The undef error should be caught gracefully by notify_class_loaded/1.
            OldVal = application:get_env(beamtalk_runtime, class_load_callback),
            application:set_env(
                beamtalk_runtime,
                class_load_callback,
                beamtalk_test_class_load_callback
            ),
            State = #{
                className => 'BT1967CallbackTest',
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{}
            },
            %% Registration should succeed even if callback module doesn't exist
            {ok, ClassPid} = beamtalk_class_builder:register(State),
            ?assert(is_process_alive(ClassPid)),

            %% Restore original env
            case OldVal of
                undefined -> application:unset_env(beamtalk_runtime, class_load_callback);
                {ok, V} -> application:set_env(beamtalk_runtime, class_load_callback, V)
            end,

            gen_server:stop(ClassPid, normal, 5000)
        end),

        %% Register passing a #beamtalk_object{} record as
        %% superclassRef — exercises the object-clause of
        %% resolve_superclass_name/1 and validate_superclass_not_sealed/1.
        ?_test(begin
            %% First register a parent class.
            ParentState = #{
                className => 'BT1982ObjSuperParent',
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{}
            },
            {ok, ParentPid} = beamtalk_class_builder:register(ParentState),
            ParentModule = beamtalk_object_class:module_name(ParentPid),
            ParentObj = {?BT_CLASS_OBJECT_TAG, 'BT1982ObjSuperParent', ParentPid},
            ChildState = #{
                className => 'BT1982ObjSuperChild',
                superclassRef => ParentObj,
                fieldSpecs => #{},
                methodSpecs => #{}
            },
            {ok, ChildPid} = beamtalk_class_builder:register(ChildState),
            ?assertEqual(
                'BT1982ObjSuperParent', beamtalk_object_class:superclass(ChildPid)
            ),
            gen_server:stop(ChildPid, normal, 5000),
            gen_server:stop(ParentPid, normal, 5000)
        end),

        %% The maybe_stop_builder/1 branch (class_builder lines
        %% 436-439) is not directly unit-testable because stopping a fake
        %% non-gen_server builderPid forces the class_builder's terminate
        %% callback to block for the full stop-timeout and then propagate
        %% an exit through the link, which exceeds EUnit's per-test budget.
        %% Coverage of this branch would require a real gen_server stand-in
        %% wired into the class_builder lifecycle (out of scope here).

        %% build_method_map/1 skips entries with unexpected shapes
        %% (neither function nor map) — covers the catch-all fold branch.
        ?_test(begin
            State = #{
                className => 'BT1982BuildMapWeird',
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{
                    %% Both valid and invalid entries — the invalid one hits
                    %% the fold catch-all (line 407).
                    'good' => #{arity => 0},
                    'bad' => weird_atom
                }
            },
            {ok, ClassPid} = beamtalk_class_builder:register(State),
            Methods = beamtalk_object_class:methods(ClassPid),
            ?assert(lists:member('good', Methods)),
            ?assertNot(lists:member('bad', Methods)),
            gen_server:stop(ClassPid, normal, 5000)
        end),

        %% Callback module that exists but raises a non-undef error
        %% exercises the generic `Kind:Reason:Stacktrace` branch of
        %% notify_class_loaded/1. We dynamically compile a tiny module whose
        %% on_class_loaded/1 raises.
        ?_test(begin
            OldVal = application:get_env(beamtalk_runtime, class_load_callback),
            Forms = [
                {attribute, 1, module, bt1982_callback_raiser},
                {attribute, 2, export, [{on_class_loaded, 1}]},
                {function, 3, on_class_loaded, 1, [
                    {clause, 3, [{var, 3, '_'}], [], [
                        {call, 3, {atom, 3, error}, [{atom, 3, deliberate_failure}]}
                    ]}
                ]}
            ],
            Mod = beamtalk_test_module:load(Forms),
            application:set_env(
                beamtalk_runtime, class_load_callback, Mod
            ),
            State = #{
                className => 'BT1982CallbackRaises',
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{}
            },
            %% Registration still succeeds — the generic catch-all eats the error.
            {ok, ClassPid} = beamtalk_class_builder:register(State),
            ?assert(is_process_alive(ClassPid)),

            %% Restore original env
            case OldVal of
                undefined -> application:unset_env(beamtalk_runtime, class_load_callback);
                {ok, V} -> application:set_env(beamtalk_runtime, class_load_callback, V)
            end,
            gen_server:stop(ClassPid, normal, 5000)
        end),
        %%====================================================================
        %% ADR 0084: callable builder class methods + reload precedence
        %%====================================================================
        %% A builder class method supplied as a fun is wrapped through build_method_map,
        %% seeded into the retrieval store, and callable via class_send.
        ?_test(begin
            Factory = fun(_ClassSelf) -> made_by_factory end,
            State = #{
                className => 'BT2266BuilderFactory',
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{},
                classMethods => #{factory => Factory}
            },
            {ok, Pid} = beamtalk_class_builder:register(State),
            ?assert(
                beamtalk_class_metadata:has_runtime_class_methods('BT2266BuilderFactory')
            ),
            ?assertEqual(
                made_by_factory,
                beamtalk_class_dispatch:class_send(Pid, factory, [])
            ),
            gen_server:stop(Pid, normal, 5000)
        end),
        %% `self new` inside a fun-backed class method of a module-less builder
        %% class returns a usable generic instance. ADR 0153 §5 (BT-5161): the
        %% fun runs in the caller, so it calls what class-method codegen emits
        %% for a `self new` send, `class_self_new/3` with the class name and
        %% module taken from `ClassSelf`, not a send to `self()`.
        ?_test(begin
            Make = fun(ClassSelf) -> self_instantiate(ClassSelf, []) end,
            State = #{
                className => 'BT2275SelfNew',
                superclassRef => 'Object',
                fieldSpecs => #{a => 1},
                methodSpecs => #{},
                classMethods => #{make => Make}
            },
            {ok, Pid} = beamtalk_class_builder:register(State),
            Instance = beamtalk_class_dispatch:class_send(Pid, make, []),
            ?assert(is_map(Instance)),
            ?assertEqual('BT2275SelfNew', maps:get('$beamtalk_class', Instance)),
            ?assertEqual(1, maps:get(a, Instance)),
            gen_server:stop(Pid, normal, 5000)
        end),

        %% `self new: #{...}` self-instantiation merges the initialiser map.
        ?_test(begin
            MakeWith = fun(ClassSelf) -> self_instantiate(ClassSelf, [#{a => 42}]) end,
            State = #{
                className => 'BT2275SelfNewWith',
                superclassRef => 'Object',
                fieldSpecs => #{a => 1},
                methodSpecs => #{},
                classMethods => #{makeWith => MakeWith}
            },
            {ok, Pid} = beamtalk_class_builder:register(State),
            Instance = beamtalk_class_dispatch:class_send(Pid, makeWith, []),
            ?assertEqual(42, maps:get(a, Instance)),
            gen_server:stop(Pid, normal, 5000)
        end),

        %% `self new` on an abstract module-less class raises
        %% instantiation_error — the generic path screens abstractness via
        %% the class's abstract flag, matching the external `X new` rejection.
        ?_test(begin
            MakeAbstract = fun(ClassSelf) -> self_instantiate(ClassSelf, []) end,
            State = #{
                className => 'BT2275SelfNewAbstract',
                superclassRef => 'Object',
                fieldSpecs => #{a => 1},
                methodSpecs => #{},
                classMethods => #{make => MakeAbstract},
                modifiers => [abstract]
            },
            {ok, Pid} = beamtalk_class_builder:register(State),
            ?assertBtError(
                instantiation_error, beamtalk_class_dispatch:class_send(Pid, make, [])
            ),
            gen_server:stop(Pid, normal, 5000)
        end),
        %% Reload precedence (ADR 0082): a hot reload with no class methods drops the
        %% memory-only runtime class-method fun — disk wins, mirroring instance-side
        %% put_method reload semantics.
        ?_test(begin
            Factory = fun(_ClassSelf) -> from_runtime end,
            State1 = #{
                className => 'BT2266ReloadDrop',
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{},
                classMethods => #{factory => Factory}
            },
            {ok, Pid1} = beamtalk_class_builder:register(State1),
            ?assertEqual(
                from_runtime, beamtalk_class_dispatch:class_send(Pid1, factory, [])
            ),
            ?assert(
                beamtalk_class_metadata:has_runtime_class_methods('BT2266ReloadDrop')
            ),

            %% Hot reload without the class method → runtime fun is dropped.
            State2 = State1#{classMethods => #{}},
            {ok, Pid2} = beamtalk_class_builder:register(State2),
            ?assertNot(
                beamtalk_class_metadata:has_runtime_class_methods('BT2266ReloadDrop')
            ),
            ?assertEqual(
                error,
                beamtalk_class_metadata:lookup_class_method_fun(
                    'BT2266ReloadDrop', factory
                )
            ),
            %% The selector no longer dispatches.
            ?assertBtError(
                does_not_understand, beamtalk_class_dispatch:class_send(Pid2, factory, [])
            ),
            gen_server:stop(Pid2, normal, 5000)
        end)
    ]}.

%%====================================================================
%% Selector utility functions: is_keyword_selector/1, selector_arity/1
%%
%% CI run 31645733960 showed the atom clause of is_keyword_selector/1
%% (L657-658) and eight is_binary_selector_char/1 clauses (L684-695)
%% were uncovered.  Both functions are exported and pure — no OTP
%% processes required.
%%====================================================================

%% is_keyword_selector/1 — atom clause coverage (L657-658).
is_keyword_selector_atom_keyword_test() ->
    ?assert(beamtalk_class_builder:is_keyword_selector('foo:')).

is_keyword_selector_atom_unary_test() ->
    ?assertNot(beamtalk_class_builder:is_keyword_selector('foo')).

is_keyword_selector_atom_multi_keyword_test() ->
    ?assert(beamtalk_class_builder:is_keyword_selector('at:put:')).

%% Remaining overloads — binary and string.
is_keyword_selector_binary_keyword_test() ->
    ?assert(beamtalk_class_builder:is_keyword_selector(<<"foo:">>)).

is_keyword_selector_binary_unary_test() ->
    ?assertNot(beamtalk_class_builder:is_keyword_selector(<<"foo">>)).

is_keyword_selector_binary_empty_test() ->
    ?assertNot(beamtalk_class_builder:is_keyword_selector(<<>>)).

is_keyword_selector_string_keyword_test() ->
    ?assert(beamtalk_class_builder:is_keyword_selector("foo:")).

is_keyword_selector_string_unary_test() ->
    ?assertNot(beamtalk_class_builder:is_keyword_selector("foo")).

is_keyword_selector_string_empty_test() ->
    ?assertNot(beamtalk_class_builder:is_keyword_selector([])).

%% selector_arity/1 — exercises the 8 is_binary_selector_char/1 clauses that
%% were uncovered: $-, $<, $~, $%, $&, $?, $,, $\.  Each single-char atom
%% consists entirely of operator characters so resolves to arity 1.
selector_arity_uncovered_binary_chars_test() ->
    ?assertEqual(1, beamtalk_class_builder:selector_arity('-')),
    ?assertEqual(1, beamtalk_class_builder:selector_arity('<')),
    ?assertEqual(1, beamtalk_class_builder:selector_arity('~')),
    ?assertEqual(1, beamtalk_class_builder:selector_arity('%')),
    ?assertEqual(1, beamtalk_class_builder:selector_arity('&')),
    ?assertEqual(1, beamtalk_class_builder:selector_arity('?')),
    ?assertEqual(1, beamtalk_class_builder:selector_arity(',')),
    ?assertEqual(1, beamtalk_class_builder:selector_arity('\\')).

%% BT-4901: the binary-selector character set and selector shapes are shared
%% with the compiler through `selector_shape_conformance.json`
%% (crates/beamtalk-core/src/source_analysis/mod.rs reads the same file). Edit
%% the JSON only: both sides pick it up.
selector_shape_conformance_test_() ->
    Corpus = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "selector_shape_conformance.json"
    ]),
    #{<<"binary_chars">> := Chars, <<"selectors">> := Selectors} = Corpus,
    ?assertNotEqual([], Chars),
    ?assertNotEqual([], Selectors),
    CharTests = [
        {"char " ++ [C], fun() ->
            Expected =
                case IsBinary of
                    true -> 1;
                    false -> 0
                end,
            ?assertEqual(Expected, beamtalk_class_builder:selector_arity(list_to_atom([C])))
        end}
     || #{<<"char">> := <<C/utf8>>, <<"binary">> := IsBinary} <- Chars
    ],
    SelectorTests = [
        {binary_to_list(Sel), fun() ->
            ?assertEqual(Arity, beamtalk_class_builder:selector_arity(binary_to_atom(Sel)))
        end}
     || #{<<"selector">> := Sel, <<"arity">> := Arity} <- Selectors, Arity =/= null
    ],
    CharTests ++ SelectorTests.

%% class_method_fun_arity/2 — the single class-method arity rule.
class_method_fun_arity_match_test() ->
    ?assertEqual(ok, beamtalk_class_builder:class_method_fun_arity(answer, fun(_Self) -> 42 end)),
    ?assertEqual(
        ok, beamtalk_class_builder:class_method_fun_arity('+', fun(_Self, _Other) -> 42 end)
    ).

class_method_fun_arity_mismatch_test() ->
    %% Expected/Actual are dispatch arities (selector_arity + 1).
    ?assertEqual(
        {error, {1, 2}},
        beamtalk_class_builder:class_method_fun_arity(answer, fun(_Self, _Extra) -> 42 end)
    ),
    ?assertEqual(
        {error, {2, 1}},
        beamtalk_class_builder:class_method_fun_arity('at:', fun(_Self) -> 42 end)
    ).

class_method_fun_arity_non_atom_selector_skipped_test() ->
    ?assertEqual(ok, beamtalk_class_builder:class_method_fun_arity(<<"x">>, fun() -> 42 end)).

%% Sanity checks for the other arity branches.
selector_arity_keyword_test() ->
    ?assertEqual(1, beamtalk_class_builder:selector_arity('foo:')),
    ?assertEqual(2, beamtalk_class_builder:selector_arity('at:put:')).

selector_arity_unary_test() ->
    ?assertEqual(0, beamtalk_class_builder:selector_arity('foo')).

selector_arity_covered_binary_chars_test() ->
    ?assertEqual(1, beamtalk_class_builder:selector_arity('+')),
    ?assertEqual(1, beamtalk_class_builder:selector_arity('*')),
    ?assertEqual(1, beamtalk_class_builder:selector_arity('/')),
    ?assertEqual(1, beamtalk_class_builder:selector_arity('>')),
    ?assertEqual(1, beamtalk_class_builder:selector_arity('=')).

%%====================================================================
%% ADR 0087 Phase 4: ClassBuilder methods reach beamtalk_xref
%%====================================================================

%% Setup that also stands up (and clears) a beamtalk_xref gen_server so the
%% ClassBuilder install path's method_xref forwarding has somewhere to write.
xref_setup() ->
    Acc = setup(),
    ok = beamtalk_test_repl:ensure_xref(),
    Acc.

xref_teardown(Acc) ->
    beamtalk_test_repl:clear_xref(),
    teardown(Acc),
    ok = beamtalk_test_repl:release_xref().

%% True when the compiler AST FFI walker that backs runtime xref send-parsing
%% is loaded and reachable. A bare EUnit node may lack the compiler port, in
%% which case the index degrades to empty sends; send-row assertions gate on
%% this so they don't fail spuriously.
compiler_walker_available() ->
    erlang:function_exported(beamtalk_compiler, find_all_sends_in_source, 1) andalso
        case
            try
                beamtalk_compiler:find_all_sends_in_source(<<"x => self foo">>)
            catch
                _:_ -> error
            end
        of
            {ok, [_ | _]} -> true;
            _ -> false
        end.

%% BT-6292 (D10): a ClassBuilder class built from runtime funs only (`methods:`,
%% no source text) is indexed with `unindexed_runtime_fun` rows, so implementors
%% come from the index and the class is not in `loaded_unindexed_classes/0`.
classbuilder_sourceless_methods_indexed_test_() ->
    {foreach, fun xref_setup/0, fun xref_teardown/1, [
        ?_test(begin
            Fun = fun(Self, _Args, State) -> {reply, ok, State, Self} end,
            State = #{
                className => 'BT6292DynTwo',
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{'bt6292A' => Fun, 'bt6292B' => Fun},
                classMethods => #{'bt6292Cls' => fun(_ClassSelf) -> ok end}
            },
            {ok, _Pid} = beamtalk_class_builder:register(State),
            ?assertEqual(
                [{'BT6292DynTwo', false}], beamtalk_xref:implementors_of('bt6292A')
            ),
            ?assertEqual(
                [{'BT6292DynTwo', false}], beamtalk_xref:implementors_of('bt6292B')
            ),
            ?assertEqual(
                [{'BT6292DynTwo', true}], beamtalk_xref:implementors_of('bt6292Cls')
            ),
            ?assertNot(
                lists:member('BT6292DynTwo', beamtalk_xref:loaded_unindexed_classes())
            ),
            ?assertMatch(
                #{source_status := unindexed_runtime_fun, provenance := class_builder},
                hd([
                    E
                 || E <- beamtalk_class_builder:builder_method_xref(State),
                    maps:get(selector, E) =:= 'bt6292A'
                ])
            )
        end),
        %% Specs that are not installable (non-atom key, non-fun/map value) get
        %% no row and do not crash registration.
        ?_test(begin
            Fun = fun(Self, _Args, State) -> {reply, ok, State, Self} end,
            State = #{
                className => 'BT6292Odd',
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{"ping" => Fun, 'bt6292Num' => 42, 'bt6292Ok' => Fun}
            },
            ?assertEqual(
                ['bt6292Ok'],
                [maps:get(selector, R) || R <- beamtalk_class_builder:builder_method_xref(State)]
            ),
            {ok, _Pid} = beamtalk_class_builder:register(State),
            ?assertEqual([], beamtalk_xref:implementors_of('bt6292Num'))
        end),
        %% Mixed: the sourced selector stays `indexed`, the sourceless one is added.
        ?_test(begin
            Fun = fun(Self, _Args, State) -> {reply, ok, State, Self} end,
            State = #{
                className => 'BT6292Mixed',
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{'bt6292Src' => Fun, 'bt6292Bare' => Fun},
                methodSource => #{'bt6292Src' => <<"bt6292Src => 1">>}
            },
            Rows = beamtalk_class_builder:builder_method_xref(State),
            ?assertEqual(
                [{'bt6292Bare', unindexed_runtime_fun}, {'bt6292Src', indexed}],
                lists:sort([{maps:get(selector, R), maps:get(source_status, R)} || R <- Rows])
            )
        end)
    ]}.

%% BT-6292 (D12): a method-bearing class with no `method_xref` logs one warning
%% at publish and is still accepted (warn, never refuse).
load_warning_for_unindexed_class_test_() ->
    {foreach, fun xref_setup/0, fun xref_teardown/1, [
        ?_test(begin
            Fun = fun(Self, _Args, State) -> {reply, ok, State, Self} end,
            Capture = beamtalk_test_log:start_capture(warning),
            try
                ok = beamtalk_class_publish:warn_if_unindexed(
                    'BT6292NoRows', #{instance_methods => #{'m' => Fun}, class_methods => #{}}
                ),
                %% No warning for an empty class, nor for one that has rows.
                ok = beamtalk_class_publish:warn_if_unindexed(
                    'BT6292Empty', #{instance_methods => #{}, class_methods => #{}}
                ),
                ok = beamtalk_class_publish:warn_if_unindexed(
                    'BT6292Rows', #{instance_methods => #{'m' => Fun}, method_xref => [#{}]}
                ),
                Warned = [
                    C
                 || #{
                        level := warning,
                        msg := {report, #{event := class_loaded_unindexed, class := C}}
                    } <-
                        beamtalk_test_log:drain()
                ],
                ?assertEqual(['BT6292NoRows'], Warned)
            after
                beamtalk_test_log:stop_capture(Capture)
            end
        end)
    ]}.

classbuilder_methods_appear_in_xref_test_() ->
    {foreach, fun xref_setup/0, fun xref_teardown/1, [
        ?_test(begin
            %% Build a class via ClassBuilder with methodSource: populated
            %% (but no codegen-baked methodXref). The runtime derives the
            %% xref index from the method sources, so the built methods are
            %% discoverable in beamtalk_xref.
            MethodFun = fun(Self, _Args, State) -> {reply, ok, State, Self} end,
            State = #{
                className => 'BT2301BuilderXref',
                superclassRef => 'Object',
                fieldSpecs => #{count => 0},
                methodSpecs => #{'greet' => MethodFun},
                methodSource => #{'greet' => <<"greet => self count asString">>}
            },
            {ok, Pid} = beamtalk_class_builder:register(State),
            ?assert(is_process_alive(Pid)),

            %% The built `greet` method is an implementor in xref.
            ?assertEqual(
                [{'BT2301BuilderXref', false}],
                beamtalk_xref:implementors_of('greet')
            ),

            %% Its source-derived sends (`count`, `asString`) are indexed —
            %% but only when the compiler AST walker is reachable. A bare
            %% EUnit node without the compiler port degrades to empty sends;
            %% the implementor row above is always recorded.
            case compiler_walker_available() of
                false ->
                    ok;
                true ->
                    AsStringSites = beamtalk_xref:senders_of('asString'),
                    ?assert(
                        lists:any(
                            fun(S) ->
                                maps:get(owner, S) =:= 'BT2301BuilderXref' andalso
                                    maps:get(method, S) =:= 'greet'
                            end,
                            AsStringSites
                        )
                    )
            end,

            gen_server:stop(Pid, normal, 5000)
        end)
    ]}.

%%====================================================================
%% BT-5850: the superclass is resolved again inside the registration edit
%%====================================================================

%% `with_free_class_edit_lock/3` of the stub workspace callback below: the
%% superclass is removed after `register/1` resolved it and before the
%% registration runs, as a `removeFromSystem` of the superclass would.
with_free_class_edit_lock(ClassNames, Fun, StartedAt) ->
    persistent_term:put({?MODULE, bt5850_locked}, ClassNames),
    persistent_term:put({?MODULE, bt6558_started_at}, StartedAt),
    case persistent_term:get({?MODULE, bt5956_refuse}, undefined) of
        undefined -> ok;
        Refusal -> beamtalk_error:raise(Refusal)
    end,
    case persistent_term:get({?MODULE, bt5850_remove}, undefined) of
        undefined ->
            ok;
        Name ->
            case beamtalk_class_registry:whereis_class(Name) of
                undefined -> ok;
                Pid -> beamtalk_test_proc:stop(Pid)
            end
    end,
    Fun().

register_refused_when_superclass_removed_before_lock_test_() ->
    {setup,
        fun() ->
            setup(),
            beamtalk_workspace_callback:install(?MODULE)
        end,
        fun(_) ->
            persistent_term:erase({?MODULE, bt5850_remove}),
            beamtalk_workspace_callback:uninstall(),
            teardown(['BT5850Super', 'BT5850Child'])
        end,
        ?_test(begin
            {ok, _} = beamtalk_class_builder:register(#{
                className => 'BT5850Super', superclassRef => 'Object'
            }),
            persistent_term:put({?MODULE, bt5850_remove}, 'BT5850Super'),
            Result = beamtalk_class_builder:register(#{
                className => 'BT5850Child',
                superclassRef => 'BT5850Super',
                builderPid => self()
            }),
            ?assertMatch({error, #beamtalk_error{kind = class_not_found}}, Result),
            %% Nothing was installed.
            ?assertEqual(undefined, beamtalk_class_registry:whereis_class('BT5850Child'))
        end)}.

%% The re-check must not refuse a superclass that is still registered.
register_succeeds_when_superclass_unchanged_under_lock_test_() ->
    {setup,
        fun() ->
            setup(),
            beamtalk_workspace_callback:install(?MODULE)
        end,
        fun(_) ->
            beamtalk_workspace_callback:uninstall(),
            teardown(['BT5850Super2', 'BT5850Child2'])
        end,
        ?_test(begin
            {ok, _} = beamtalk_class_builder:register(#{
                className => 'BT5850Super2', superclassRef => 'Object'
            }),
            ?assertMatch(
                {ok, _},
                beamtalk_class_builder:register(#{
                    className => 'BT5850Child2',
                    superclassRef => 'BT5850Super2',
                    builderPid => self()
                })
            ),
            %% The registration is one edit of the single writer (BT-5957), so a
            %% rename or removal of the superclass cannot land between check and
            %% install, and sibling registrations queue rather than refuse each
            %% other (BT-5858): only the class's own name is handed to the edit.
            ?assertEqual(
                ['BT5850Child2'],
                persistent_term:get({?MODULE, bt5850_locked})
            ),
            persistent_term:erase({?MODULE, bt5850_locked})
        end)}.

%% BT-5956: the registration is an executor edit, so its refusals include the
%% class-process rule's (a `load_error` naming the class, not `'Workspace'`) and
%% the executor's stopped/job-died errors. `register/1` answers every one as
%% `{error, _}`, as its contract says, and installs nothing.
register_answers_every_edit_refusal_as_error_test_() ->
    {setup,
        fun() ->
            setup(),
            beamtalk_workspace_callback:install(?MODULE)
        end,
        fun(_) ->
            persistent_term:erase({?MODULE, bt5956_refuse}),
            persistent_term:erase({?MODULE, bt5850_locked}),
            beamtalk_workspace_callback:uninstall(),
            teardown(['BT5956Super', 'BT5956Child'])
        end,
        ?_test(begin
            {ok, _} = beamtalk_class_builder:register(#{
                className => 'BT5956Super', superclassRef => 'Object'
            }),
            Refusal = beamtalk_error:new(load_error, 'BT5956Child'),
            persistent_term:put({?MODULE, bt5956_refuse}, Refusal),
            ?assertMatch(
                {error, #beamtalk_error{kind = load_error, class = 'BT5956Child'}},
                beamtalk_class_builder:register(#{
                    className => 'BT5956Child',
                    superclassRef => 'BT5956Super',
                    builderPid => self()
                })
            ),
            ?assertEqual(undefined, beamtalk_class_registry:whereis_class('BT5956Child'))
        end)}.

%%% Module-level fixture (BT-4962): loading a compiled `bt@stdlib@*` module starts
%%% class processes; with no runtime app to own them they would outlive this suite.
eunit_wrapper_(Tests) -> beamtalk_test_class_teardown:leak_free(Tests).

%% What class-method codegen emits for `self new` / `self new:` (the
%% instantiation intrinsic): `class_self_new/3` with the class name taken from
%% `ClassSelf`'s name slot and the module looked up by that name.
self_instantiate({?BT_CLASS_OBJECT_TAG, ClassName, _Pid}, Args) ->
    Module = beamtalk_class_instantiation:resolve_module_or_raise(ClassName, 'new'),
    beamtalk_class_instantiation:class_self_new(ClassName, Module, Args).

%%====================================================================
%% start_or_update/2 races (BT-6430, BT-6433)
%%====================================================================

%% A reload whose class is removed between `start/2` (`already_started`) and
%% `update_class/2` answers what remove-then-define answers: the class is started
%% again (BT-6430, define wins).
start_or_update_removal_race_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {"a removal between start and update_class: the define wins",
            {setup, fun() -> ok end, fun(_) -> catch meck:unload(beamtalk_object_class) end,
                fun() ->
                    Name = 'BT6430RaceClass',
                    Info = #{superclass => none, instance_methods => #{}, class_methods => #{}},
                    {ok, _} = beamtalk_class_builder:start_or_update(Name, Info),
                    Counter = counters:new(1, []),
                    ok = meck:new(beamtalk_object_class, [passthrough]),
                    ok = meck:expect(beamtalk_object_class, update_class, fun(N, I) ->
                        case counters:get(Counter, 1) of
                            0 ->
                                counters:add(Counter, 1, 1),
                                %% The removal finishes between the two calls.
                                ok = beamtalk_class_monitor:unwatch(N),
                                Pid = beamtalk_class_registry:whereis_class(N),
                                ok = beamtalk_behaviour_intrinsics:stop_class_gen_server(N, Pid);
                            _ ->
                                ok
                        end,
                        meck:passthrough([N, I])
                    end),
                    ?assertMatch(
                        {ok, P} when is_pid(P), beamtalk_class_builder:start_or_update(Name, Info)
                    ),
                    ?assert(is_pid(beamtalk_class_registry:whereis_class(Name))),
                    ?assertEqual(1, counters:get(Counter, 1)),
                    teardown([Name])
                end}}
    ]}.

%% A class killed in `init/1` after its row is published: `start_or_update/2`
%% retries `start/2` once (BT-6433). A second kill answers `{error, start, killed}`
%% and `start/2` leaves no row behind.
start_or_update_killed_start_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {"killed once: the retry starts the class",
            {setup, fun() -> ok end, fun(_) -> catch meck:unload(beamtalk_class_publish) end,
                fun() ->
                    Name = 'BT6433KilledOnce',
                    kill_after_row(1),
                    Info = #{superclass => none, instance_methods => #{}, class_methods => #{}},
                    ?assertMatch(
                        {ok, P} when is_pid(P), beamtalk_class_builder:start_or_update(Name, Info)
                    ),
                    ?assert(is_pid(beamtalk_class_registry:whereis_class(Name))),
                    teardown([Name])
                end}},
        {"killed twice: an error answer leaves no class behind",
            {setup, fun() -> ok end, fun(_) -> catch meck:unload(beamtalk_class_publish) end,
                fun() ->
                    Name = 'BT6433KilledTwice',
                    kill_after_row(2),
                    Info = #{superclass => none, instance_methods => #{}, class_methods => #{}},
                    ?assertEqual(
                        {error, start, killed}, beamtalk_class_builder:start_or_update(Name, Info)
                    ),
                    ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
                    ?assertEqual(not_found, beamtalk_class_metadata:lookup_owner(Name))
                end}},
        {"a killed crash restart keeps the row for lazy recovery",
            {setup, fun() -> ok end, fun(_) -> catch meck:unload(beamtalk_class_publish) end,
                fun() ->
                    Name = 'BT6433CrashedRestart',
                    Info = #{superclass => none, instance_methods => #{}, class_methods => #{}},
                    {ok, Old} = beamtalk_object_class:start(Name, Info),
                    ok = beamtalk_class_monitor:unwatch(Name),
                    ok = beamtalk_test_proc:kill_and_wait(Old),
                    kill_after_row(1),
                    ?assertEqual({error, killed}, beamtalk_object_class:restart(Name, Info)),
                    %% The restart's failure leaves a row (a dead owner), for `ensure_class/1`.
                    ?assertMatch({ok, _}, beamtalk_class_metadata:lookup_owner(Name))
                end}},
        {"a killed define over a crashed class leaves no trace of either incarnation",
            {setup, fun() -> ok end, fun(_) -> catch meck:unload(beamtalk_class_publish) end,
                fun() ->
                    Name = 'BT6433OverwrittenRow',
                    Info = #{superclass => none, instance_methods => #{}, class_methods => #{}},
                    {ok, Old} = beamtalk_object_class:start(Name, Info),
                    ok = beamtalk_class_monitor:unwatch(Name),
                    ok = beamtalk_test_proc:kill_and_wait(Old),
                    ?assertEqual({ok, Name}, beamtalk_class_registry:class_name_for_pid(Old)),
                    kill_after_row(1),
                    ?assertEqual({error, killed}, beamtalk_object_class:start(Name, Info)),
                    ?assertEqual(not_found, beamtalk_class_metadata:lookup_owner(Name)),
                    ?assertEqual(not_found, beamtalk_class_registry:class_name_for_pid(Old))
                end}},
        {"start/2 alone: the killed start removes the row it published",
            {setup, fun() -> ok end, fun(_) -> catch meck:unload(beamtalk_class_publish) end,
                fun() ->
                    Name = 'BT6433StartAlone',
                    kill_after_row(1),
                    Info = #{superclass => none, instance_methods => #{}, class_methods => #{}},
                    ?assertEqual({error, killed}, beamtalk_object_class:start(Name, Info)),
                    ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
                    ?assertEqual(not_found, beamtalk_class_metadata:lookup_owner(Name))
                end}}
    ]}.

%% A reader does not see a class whose first start is still inside `init/1` (BT-6484): the
%% name is registered before `init/1` runs, but the class is acknowledged only once
%% `start/2` returns. A kill there makes `start_or_update/2` retry (BT-6433), and the
%% define answers `ok` with the second process. To a reader the kill is invisible: it
%% sees no class, then the class the define answered, so kill-then-define holds for
%% readers too (BT-6483 pinned the old answer, the first start).
start_or_update_reader_misses_first_start_test_() ->
    {setup, fun setup/0, fun teardown/1, fun() ->
        Name = 'BT6483FirstStartSeen',
        Test = self(),
        ok = meck:new(beamtalk_class_publish, [passthrough]),
        try
            Counter = counters:new(1, []),
            ok = meck:expect(beamtalk_class_publish, register_xref, fun(N, X) ->
                %% The first start stops here, inside `init/1`, until it is killed.
                case counters:get(Counter, 1) of
                    0 ->
                        counters:add(Counter, 1, 1),
                        Test ! {in_init, self()},
                        receive
                            never -> ok
                        end;
                    _ ->
                        ok
                end,
                meck:passthrough([N, X])
            end),
            Info = #{superclass => none, instance_methods => #{}, class_methods => #{}},
            {Definer, DefRef} = spawn_monitor(fun() ->
                exit({define, beamtalk_class_builder:start_or_update(Name, Info)})
            end),
            First =
                receive
                    {in_init, P} -> P
                after 5000 -> erlang:error(no_first_start)
                end,
            %% The start has not returned: every reader by name answers a missing class,
            %% at once, though the name is registered and the row is published.
            ?assertEqual(First, beamtalk_class_registry:whereis_class(Name)),
            ?assertMatch({ok, _}, beamtalk_class_metadata:lookup_owner(Name)),
            ?assertEqual(undefined, beamtalk_class_registry:ensure_class(Name)),
            ?assertEqual(
                {error, not_registered}, beamtalk_class_registry:recover_class(Name)
            ),
            ?assertEqual(
                not_found, beamtalk_object_class_read:lookup_named_selectors(class_selectors, Name)
            ),
            ?assertEqual(none, beamtalk_object_class_read:named_superclass(Name)),
            ?assertNot(beamtalk_behaviour_intrinsics:classCanUnderstandFromName(Name, foo)),
            ok = beamtalk_test_proc:kill_and_wait(First),
            %% Killed in `init/1`: the reader never answers that process, and never
            %% restarts it (the define's own retry is the only start that follows).
            ?assertNotEqual(First, beamtalk_class_registry:ensure_class(Name)),
            Answer =
                receive
                    {'DOWN', DefRef, process, Definer, {define, A}} -> A
                after 5000 -> erlang:error(no_define_answer)
                end,
            ?assertMatch({ok, P2} when is_pid(P2) andalso P2 =/= First, Answer),
            {ok, Second} = Answer,
            ?assertEqual(Second, beamtalk_class_registry:ensure_class(Name)),
            teardown([Name])
        after
            meck:unload(beamtalk_class_publish)
        end
    end}.

%% A define that finds another define's first start still inside `init/1` (BT-6484) gets
%% `already_started` and updates that class: the update waits for `init/1` to return, so
%% the second define answers the first's process and acknowledges it, and a reader sees
%% the class as soon as either define has answered.
start_or_update_updates_unacknowledged_first_start_test_() ->
    {setup, fun setup/0, fun teardown/1, fun() ->
        Name = 'BT6484SecondDefine',
        Test = self(),
        ok = meck:new(beamtalk_class_publish, [passthrough]),
        try
            Counter = counters:new(1, []),
            ok = meck:expect(beamtalk_class_publish, register_xref, fun(N, X) ->
                %% The first start waits here, inside `init/1`, until released.
                case counters:get(Counter, 1) of
                    0 ->
                        counters:add(Counter, 1, 1),
                        Test ! {in_init, self()},
                        receive
                            release -> ok
                        end;
                    _ ->
                        ok
                end,
                meck:passthrough([N, X])
            end),
            Info = #{superclass => none, instance_methods => #{}, class_methods => #{}},
            Define = fun() ->
                spawn_monitor(fun() ->
                    exit({define, beamtalk_class_builder:start_or_update(Name, Info)})
                end)
            end,
            {D1, R1} = Define(),
            First =
                receive
                    {in_init, P} -> P
                after 5000 -> erlang:error(no_first_start)
                end,
            {D2, R2} = Define(),
            %% The second define is blocked on the first start's `init/1`.
            ok = beamtalk_test_wait:until(fun() ->
                {status, S} = erlang:process_info(D2, status),
                S =:= waiting
            end),
            ?assertEqual(undefined, beamtalk_class_registry:ensure_class(Name)),
            First ! release,
            Answer = fun(D, R) ->
                receive
                    {'DOWN', R, process, D, {define, A}} -> A
                after 5000 -> erlang:error(no_define_answer)
                end
            end,
            ?assertEqual({ok, First}, Answer(D2, R2)),
            ?assertEqual(First, beamtalk_class_registry:ensure_class(Name)),
            ?assertEqual({ok, First}, Answer(D1, R1)),
            teardown([Name])
        after
            meck:unload(beamtalk_class_publish)
        end
    end}.

%% A first start whose starter dies inside the start still becomes visible (BT-6484): the
%% class acknowledges itself once its `init/1` has returned (`handle_continue/2`), so the
%% mark does not depend on the starter living to see `{ok, Pid}`. `ClassLoaded` goes out
%% once, after the mark, whichever of the two set it, and the class process asks the
%% monitor to watch it, so it keeps its eager crash restart.
start_or_update_starter_death_still_acknowledges_test_() ->
    {setup, fun setup/0, fun teardown/1, fun() ->
        Name = 'BT6484StarterDies',
        Test = self(),
        Mon = beamtalk_test_boot:ensure_server(beamtalk_class_monitor),
        ok = meck:new(beamtalk_class_publish, [passthrough]),
        try
            ok = meck:expect(beamtalk_class_publish, register_xref, fun(N, X) ->
                case N of
                    Name ->
                        Test ! {in_init, self()},
                        receive
                            release -> ok
                        end;
                    _ ->
                        ok
                end,
                meck:passthrough([N, X])
            end),
            Info = #{superclass => none, instance_methods => #{}, class_methods => #{}},
            {Starter, Ref} = spawn_monitor(fun() ->
                beamtalk_class_builder:start_or_update(Name, Info)
            end),
            First =
                receive
                    {in_init, P} -> P
                after 5000 -> erlang:error(no_first_start)
                end,
            exit(Starter, kill),
            receive
                {'DOWN', Ref, process, Starter, killed} -> ok
            after 5000 -> erlang:error(starter_not_dead)
            end,
            ?assertEqual(undefined, beamtalk_class_registry:ensure_class(Name)),
            First ! release,
            ok = beamtalk_test_wait:until(fun() ->
                beamtalk_class_registry:ensure_class(Name) =:= First
            end),
            %% The announcement follows the mark in `handle_continue/2`.
            ok = beamtalk_test_wait:sync(First),
            ?assertEqual(
                1,
                meck:num_calls(
                    beamtalk_class_publish, announce_class_lifecycle, ['ClassLoaded', Name]
                )
            ),
            ?assert(watched(First)),
            ok = beamtalk_class_monitor:unwatch(Name),
            teardown([Name])
        after
            meck:unload(beamtalk_class_publish),
            beamtalk_test_boot:stop_server(Mon)
        end
    end}.

%% A define over a crashed class's surviving row is a first start whose row is born
%% acknowledged (it keeps the crashed row's mark, BT-6484): nobody flips the mark, so
%% `init/1` announces the class itself. `ClassLoaded` goes out exactly once, and the
%% class is watched.
start_or_update_over_crashed_row_announces_once_test_() ->
    {setup, fun setup/0, fun teardown/1, fun() ->
        Name = 'BT6484OverCrashedRow',
        Mon = beamtalk_test_boot:ensure_server(beamtalk_class_monitor),
        Info = #{superclass => none, instance_methods => #{}, class_methods => #{}},
        ok = meck:new(beamtalk_class_publish, [passthrough]),
        try
            {ok, Old} = beamtalk_object_class:start(Name, Info),
            ok = beamtalk_class_monitor:unwatch(Name),
            ok = beamtalk_test_proc:kill_and_wait(Old),
            ?assert(beamtalk_class_metadata:is_acknowledged(Name)),
            %% Count only the define's announcements, not the first incarnation's.
            meck:reset(beamtalk_class_publish),
            {ok, New} = beamtalk_class_builder:start_or_update(Name, Info),
            ok = beamtalk_test_wait:sync(New),
            ?assertEqual(New, beamtalk_class_registry:ensure_class(Name)),
            ?assertEqual(
                1,
                meck:num_calls(
                    beamtalk_class_publish, announce_class_lifecycle, ['ClassLoaded', Name]
                )
            ),
            ?assert(watched(New)),
            ok = beamtalk_class_monitor:unwatch(Name),
            teardown([Name])
        after
            meck:unload(beamtalk_class_publish),
            beamtalk_test_boot:stop_server(Mon)
        end
    end}.

%% Whether the class monitor watches `Pid`.
watched(Pid) ->
    {monitored_by, By} = erlang:process_info(Pid, monitored_by),
    lists:member(whereis(beamtalk_class_monitor), By).

%% A first start that has not returned is not on any superclass chain (BT-6484). B is
%% defined first, with C as its superclass; C's first start then waits inside `init/1`.
%% Every walk up B's chain stops at C as at a missing class: the class-side send
%% (`find_class_side_method/3`), the instance-side probe (`classCanUnderstandFromName/2`)
%% and the held-object reader (`classMethods`). Once C's start returns, the same reads see
%% C, so nothing memoised while C was hidden outlives the acknowledgement.
start_or_update_chain_misses_first_start_test_() ->
    {setup, fun setup/0, fun teardown/1, fun() ->
        Super = 'BT6484ChainSuper',
        Sub = 'BT6484ChainSub',
        Test = self(),
        SubInfo = #{
            superclass => Super, instance_methods => #{beta => #{arity => 0}}, class_methods => #{}
        },
        {ok, SubPid} = beamtalk_class_builder:start_or_update(Sub, SubInfo),
        SubObj = beamtalk_class_object:new(Sub, SubPid),
        ok = meck:new(beamtalk_class_publish, [passthrough]),
        try
            ok = meck:expect(beamtalk_class_publish, register_xref, fun(N, X) ->
                case N of
                    Super ->
                        Test ! {in_init, self()},
                        receive
                            release -> ok
                        end;
                    _ ->
                        ok
                end,
                meck:passthrough([N, X])
            end),
            SuperInfo = #{
                superclass => none,
                instance_methods => #{alpha => #{arity => 0}},
                field_defaults => #{inheritedField => 7},
                class_methods => #{
                    alpha => #{block => fun(_ClassSelf) -> from_super end, arity => 1}
                }
            },
            {Definer, Ref} = spawn_monitor(fun() ->
                exit({define, beamtalk_class_builder:start_or_update(Super, SuperInfo)})
            end),
            First =
                receive
                    {in_init, P} -> P
                after 5000 -> erlang:error(no_first_start)
                end,
            %% C's row is published, its start has not returned: B's chain ends at C.
            ?assertMatch({ok, _}, beamtalk_class_metadata:lookup_owner(Super)),
            ?assertBtError(
                does_not_understand, beamtalk_message_dispatch:send(SubObj, alpha, [])
            ),
            ?assertNot(beamtalk_behaviour_intrinsics:classCanUnderstandFromName(Sub, alpha)),
            ?assertEqual([beta], lists:sort(beamtalk_behaviour_intrinsics:classMethods(SubObj))),
            %% BT-6496: so do `inherits_from/2` and the field defaults of an instantiation.
            ?assertNot(beamtalk_class_registry:inherits_from(Sub, Super)),
            ?assertNot(beamtalk_class_registry:inherits_from(Super, Super)),
            ?assertNot(
                maps:is_key(inheritedField, beamtalk_message_dispatch:send(SubObj, new, []))
            ),
            First ! release,
            ?assertEqual(
                {ok, First},
                receive
                    {'DOWN', Ref, process, Definer, {define, A}} -> A
                after 5000 -> erlang:error(no_define_answer)
                end
            ),
            %% Acknowledged: the same reads now see C.
            ?assertEqual(from_super, beamtalk_message_dispatch:send(SubObj, alpha, [])),
            ?assert(beamtalk_behaviour_intrinsics:classCanUnderstandFromName(Sub, alpha)),
            ?assertEqual(
                [alpha, beta], lists:sort(beamtalk_behaviour_intrinsics:classMethods(SubObj))
            ),
            ?assert(beamtalk_class_registry:inherits_from(Sub, Super)),
            ?assertEqual(
                7, maps:get(inheritedField, beamtalk_message_dispatch:send(SubObj, new, []))
            ),
            teardown([Sub, Super])
        after
            meck:unload(beamtalk_class_publish)
        end
    end}.

%% The first `Kills` class processes to reach `register_xref/2` (which `init/1` calls
%% after the metadata row is published) are killed there.
kill_after_row(Kills) ->
    Counter = counters:new(1, []),
    ok = meck:new(beamtalk_class_publish, [passthrough]),
    ok = meck:expect(beamtalk_class_publish, register_xref, fun(N, X) ->
        case counters:get(Counter, 1) < Kills of
            true ->
                counters:add(Counter, 1, 1),
                exit(self(), kill);
            false ->
                meck:passthrough([N, X])
        end
    end).

%%====================================================================
%% start_or_update/2 meets a removal in flight (BT-6444)
%%====================================================================

%% A removal that has set its mark and stopped the class, but has not unmarked yet,
%% parked in a process of its own until `release/1`. `update_class/2` is made to meet
%% it: its first call lets the removal run to the parked point, then answers as usual.
meet_removal_in_flight(Name) ->
    Remover = spawn_link(fun() ->
        Caller =
            receive
                {go, From} -> From
            end,
        ok = beamtalk_class_removal:mark(Name),
        ok = beamtalk_class_monitor:unwatch(Name),
        %% The class process is gone and its row is not: what `update_class/2` recovers.
        ok = beamtalk_test_proc:kill_and_wait(beamtalk_class_registry:whereis_class(Name)),
        Caller ! {parked, self()},
        receive
            release -> ok
        end,
        ok = beamtalk_class_removal:unmark(Name)
    end),
    Counter = counters:new(1, []),
    ok = meck:new(beamtalk_object_class, [passthrough]),
    ok = meck:expect(beamtalk_object_class, update_class, fun(N, I) ->
        case counters:get(Counter, 1) of
            0 ->
                counters:add(Counter, 1, 1),
                Remover ! {go, self()},
                receive
                    {parked, Remover} -> ok
                end;
            _ ->
                ok
        end,
        meck:passthrough([N, I])
    end),
    Remover.

removal_in_flight_test_() ->
    %% A class with a backing module is recovered from its row (a class without one is
    %% removed by `restart_class/1`, which is the BT-6430 answer).
    Mod = bt6444_backed_class,
    Info = #{
        superclass => none, instance_methods => #{}, class_methods => #{}, module => Mod
    },
    Setup = fun() ->
        _ = setup(),
        beamtalk_test_module:meta_module(Mod, #{
            module_abi => beamtalk_module_abi:abi(),
            superclass => nil,
            fields => [],
            method_info => #{}
        })
    end,
    Cleanup = fun(_) ->
        catch meck:unload(beamtalk_object_class),
        beamtalk_test_module:unload(Mod)
    end,
    {foreach, fun() -> ok end, fun(_) -> ok end, [
        {"a reload that meets a removal in flight waits for it, then defines",
            {setup, Setup, Cleanup, fun() ->
                Name = 'BT6444WaitsForRemoval',
                {ok, _} = beamtalk_class_builder:start_or_update(Name, Info),
                Remover = meet_removal_in_flight(Name),
                Test = self(),
                Define = spawn_link(fun() ->
                    Test ! {defined, beamtalk_class_builder:start_or_update(Name, Info)}
                end),
                %% The define is waiting: it registered with the removal's waiters.
                beamtalk_test_wait:until(fun() ->
                    ets:whereis(beamtalk_class_removal_waiters) =/= undefined andalso
                        [
                            W
                         || {_, W, _} <- ets:lookup(beamtalk_class_removal_waiters, {removal, Name})
                        ] =:=
                            [Define]
                end),
                Remover ! release,
                receive
                    {defined, Answer} -> ?assertMatch({ok, P} when is_pid(P), Answer)
                after 5000 -> error(define_never_answered)
                end,
                ?assert(is_pid(beamtalk_class_registry:whereis_class(Name))),
                teardown([Name])
            end}},
        {"a removal that outlasts the deadline: a typed error and no effect",
            {setup, Setup, Cleanup, fun() ->
                Name = 'BT6444StuckRemoval',
                {ok, _} = beamtalk_class_builder:start_or_update(Name, Info),
                Remover = meet_removal_in_flight(Name),
                Answer = beamtalk_test_boot:with_app_env(
                    beamtalk_runtime,
                    class_removal_wait_ms,
                    100,
                    fun() -> beamtalk_class_builder:start_or_update(Name, Info) end
                ),
                ?assertEqual(
                    {error, update_class, {class_unavailable, Name, {removal_stuck, Name}}},
                    Answer
                ),
                ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
                Remover ! release,
                _ = beamtalk_object_class_teardown:remove_dead_class_registration(Name, Name)
            end}}
    ]}.

%%====================================================================
%% ADR 0166 decision 12 (BT-6609): install-time shadow warning
%%====================================================================

class_bt6609Shadowed(_ClassSelf) -> compiled.

shadow_warning_test_() ->
    {foreach, fun shadow_setup/0, fun shadow_cleanup/1, [
        {"a fun over a selector the compiled module exports: one warning, still installed", fun() ->
                Name = 'BT6609Shadow',
                Fun = fun(_ClassSelf) -> runtime end,
                Warned = shadow_warnings(Name, #{bt6609Shadowed => Fun}),
                ?assertEqual([{Name, bt6609Shadowed, ?MODULE}], Warned),
                %% Nothing is refused: the fun is the installed class method.
                ?assertMatch(
                    {ok, _},
                    beamtalk_class_metadata:lookup_method_record(Name, class, bt6609Shadowed)
                )
            end},
        {"a fun under a selector the module does not export: no warning", fun() ->
            Warned = shadow_warnings(
                'BT6609NoShadow', #{bt6609Other => fun(_ClassSelf) -> ok end}
            ),
            ?assertEqual([], Warned)
        end},
        {"a registration that fails logs no warning", fun() ->
            Name = 'BT6609Refused',
            Refusal = beamtalk_error:new(load_error, Name),
            persistent_term:put({?MODULE, bt5956_refuse}, Refusal),
            ?assertEqual(
                [],
                shadow_warnings(
                    Name, #{bt6609Shadowed => fun(_ClassSelf) -> runtime end}, self()
                )
            ),
            %% The refused install changed nothing.
            ?assertEqual(
                not_found,
                beamtalk_class_metadata:lookup_method_record(Name, class, bt6609Shadowed)
            )
        end}
    ]}.

shadow_setup() ->
    setup(),
    beamtalk_workspace_callback:install(?MODULE).

shadow_cleanup(_) ->
    persistent_term:erase({?MODULE, bt5956_refuse}),
    persistent_term:erase({?MODULE, bt5850_locked}),
    persistent_term:erase({?MODULE, bt6558_started_at}),
    beamtalk_workspace_callback:uninstall(),
    teardown(['BT6609Shadow', 'BT6609NoShadow', 'BT6609Refused']).

shadow_warnings(Name, ClassMethods) ->
    shadow_warnings(Name, ClassMethods, undefined).

shadow_warnings(Name, ClassMethods, BuilderPid) ->
    State = #{
        className => Name,
        superclassRef => 'Object',
        fieldSpecs => #{},
        methodSpecs => #{},
        moduleName => ?MODULE
    },
    %% The compiled class first (its module is the "current compiled module")...
    {ok, _} = beamtalk_class_builder:register(State),
    Capture = beamtalk_test_log:start_capture(warning),
    try
        %% ...then the runtime fun install over it (refused when `BuilderPid` is set and
        %% the stub edit lock refuses).
        Installing = State#{classMethods => ClassMethods},
        _ = beamtalk_class_builder:register(
            case BuilderPid of
                undefined -> Installing;
                _ -> Installing#{builderPid => BuilderPid}
            end
        ),
        [
            {C, Sel, Mod}
         || #{level := warning, meta := #{class := C, selector := Sel, compiled_module := Mod}} <-
                beamtalk_test_log:drain()
        ]
    after
        beamtalk_test_log:stop_capture(Capture)
    end.
