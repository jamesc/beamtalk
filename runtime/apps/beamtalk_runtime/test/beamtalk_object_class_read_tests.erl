%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Runtime Context

-module(beamtalk_object_class_read_tests).

-moduledoc """
EUnit tests for `beamtalk_object_class_read` (BT-5369).

Covers the paths `beamtalk_class_registry_tests` (BT-3826 / BT-3832) does not
reach: a name with no row, a module-less class and the
`published_compiled_method/3` miss paths.
""".
-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%====================================================================
%% Fixtures
%%====================================================================

with_registry(Fun) ->
    {setup, fun() -> beamtalk_test_boot:registry() end, fun(_) -> ok end, fun(_) -> Fun() end}.

%%====================================================================
%% A name with no row
%%====================================================================

no_row_raises_class_not_found_test_() ->
    with_registry(fun() ->
        [
            {atom_to_list(Selector), fun() ->
                ?assertBtError(class_not_found, 'BT6240NoRow', Read('BT6240NoRow'))
            end}
         || {Selector, Read} <- [
                {methods, fun beamtalk_object_class_read:instance_methods_safe/1},
                {instance_variables, fun beamtalk_object_class_read:instance_variables_safe/1},
                {superclass, fun beamtalk_object_class_read:superclass_safe/1},
                {module_name, fun beamtalk_object_class_read:module_safe/1},
                {get_instance_methods,
                    fun beamtalk_object_class_read:local_instance_method_infos_safe/1},
                {get_local_class_methods,
                    fun beamtalk_object_class_read:local_class_method_selectors_safe/1},
                {compiled_method, fun(Name) ->
                    beamtalk_object_class_read:compiled_method_safe(Name, class, make)
                end}
            ]
        ]
    end).

%% A module-less (ClassBuilder) class stores no module in its row; its module is
%% `undefined`, not an exit.
module_less_class_answers_undefined_test_() ->
    with_registry(fun() ->
        {"module_safe/1", fun() ->
            beamtalk_class_registry:ensure_pg_started(),
            Class = beamtalk_test_class:start('BT6240ModuleLess', #{
                superclass => 'Object',
                module => undefined,
                instance_methods => #{}
            }),
            try
                ?assertEqual(undefined, beamtalk_object_class_read:module_safe(Class))
            after
                beamtalk_test_class:stop(Class)
            end
        end}
    end).

%%====================================================================
%% Published reads and misses
%%====================================================================

published_misses_test_() ->
    with_registry(fun() ->
        {"published_compiled_method/3 answers nil for unknown selectors", fun() ->
            beamtalk_class_registry:ensure_pg_started(),
            ClassName = beamtalk_test_class:start('BT5369Orphan', #{
                superclass => 'BT5369MissingSuper',
                module => bt5369_no_module,
                instance_methods => #{bt5369Foo => #{block => fun() -> ok end, arity => 0}}
            }),
            try
                ?assertEqual(
                    nil,
                    beamtalk_object_class_read:published_compiled_method(
                        'BT5369Orphan', instance, bt5369Nope
                    )
                ),
                %% Class side walks to a superclass that was never published:
                %% the walk ends in a miss rather than crashing.
                ?assertEqual(
                    nil,
                    beamtalk_object_class_read:published_compiled_method(
                        'BT5369Orphan', class, bt5369Nope
                    )
                ),
                ?assertEqual(
                    nil,
                    beamtalk_object_class_read:compiled_method_safe(ClassName, instance, bt5369Nope)
                ),
                ?assertMatch(
                    #{'__selector__' := bt5369Foo, '__defining_class__' := 'BT5369Orphan'},
                    beamtalk_object_class_read:compiled_method_safe(ClassName, instance, bt5369Foo)
                )
            after
                beamtalk_test_class:stop(ClassName)
            end
        end}
    end).

%%====================================================================
%% compiled_method_map/7
%%====================================================================

compiled_method_map_shape_test() ->
    Map = beamtalk_object_class_read:compiled_method_map(
        'Foo', class, bar, #{arity => 1}, <<"bar => 1">>, <<"bar -> Integer">>, <<"Doc.">>
    ),
    ?assertEqual(
        #{
            ?BT_CLASS_TAG_KEY => 'CompiledMethod',
            '__selector__' => bar,
            '__source__' => <<"bar => 1">>,
            '__signature__' => <<"bar -> Integer">>,
            '__method_info__' => #{arity => 1},
            '__doc__' => <<"Doc.">>,
            '__defining_class__' => 'Foo',
            '__side__' => class
        },
        Map
    ).

%%====================================================================
%% Reads during a slow write (BT-6240, ADR 0158)
%%====================================================================

%% A class row is the single store: a reader outside the class modules answers from
%% it and never queues behind the registrar that writes it, which is suspended here.
reads_do_not_wait_for_the_writer_test_() ->
    with_registry(fun() ->
        fun() ->
            Registrar = beamtalk_test_boot:ensure_server(
                beamtalk_class_registrar, [], #{unlink => true}
            ),
            Name = 'BT6240SlowWrite',
            Old = #{
                superclass => none,
                module => bt6240_no_module,
                instance_methods => #{oldMethod => #{arity => 0}},
                class_methods => #{oldClassMethod => #{arity => 0}},
                fields => [oldField],
                field_defaults => #{oldField => <<"1">>},
                doc => <<"Old doc.">>
            },
            New = Old#{
                instance_methods => #{newMethod => #{arity => 0}},
                class_methods => #{newClassMethod => #{arity => 0}},
                fields => [newField],
                field_defaults => #{newField => <<"2">>},
                doc => <<"New doc.">>
            },
            {ok, Name} = beamtalk_object_class:start(Name, Old),
            Reads = fun() ->
                #{
                    methods => beamtalk_object_class_read:instance_methods_safe(Name),
                    api_methods => beamtalk_runtime_api:class_methods(Name),
                    api_local_instance_methods => beamtalk_runtime_api:local_instance_methods(Name),
                    class_methods => beamtalk_object_class_read:local_class_method_selectors_safe(
                        Name
                    ),
                    api_local_class_methods => beamtalk_runtime_api:local_class_methods(Name),
                    fields => beamtalk_object_class_read:instance_variables_safe(Name),
                    api_fields => beamtalk_runtime_api:instance_variables(Name),
                    defaults => beamtalk_object_class_read:field_defaults_safe(Name),
                    api_defaults => beamtalk_runtime_api:field_defaults(Name),
                    doc => beamtalk_object_class_read:class_doc_safe(Name),
                    api_doc => beamtalk_runtime_api:class_doc(Name),
                    superclass => beamtalk_runtime_api:superclass(Name),
                    name => Name,
                    instance_method_selector => selector_of(
                        beamtalk_runtime_api:compiled_method(Name, instance, oldMethod)
                    ),
                    class_method_selector => selector_of(
                        beamtalk_runtime_api:compiled_method(Name, class, oldClassMethod)
                    ),
                    is_abstract => beamtalk_runtime_api:is_abstract(Name),
                    is_sealed => beamtalk_runtime_api:is_sealed(Name)
                }
            end,
            Self = self(),
            try
                Before = Reads(),
                ?assertEqual([oldMethod], maps:get(methods, Before)),
                ?assertEqual(<<"Old doc.">>, maps:get(doc, Before)),
                ok = sys:suspend(beamtalk_class_registrar),
                %% Read in a spawned process and wait ~1 s for it: a reader that still
                %% calls the suspended registrar fails here, by name, long before the 5 s
                %% `gen_server:call` timeout (or EUnit's) would fire.
                ReadsRef = make_ref(),
                _Reader = spawn(fun() -> Self ! {reads_done, ReadsRef, Reads()} end),
                During =
                    receive
                        {reads_done, ReadsRef, Result} -> Result
                    after 1000 -> error(reader_waited_on_the_registrar)
                    end,
                ?assertEqual(Before, During),
                ok = sys:resume(beamtalk_class_registrar),
                {ok, _} = beamtalk_object_class:update_class(Name, New),
                After = Reads(),
                ?assertEqual([newMethod], maps:get(methods, After)),
                ?assertEqual([newMethod], maps:get(api_methods, After)),
                ?assertEqual([newClassMethod], maps:get(class_methods, After)),
                ?assertEqual([newField], maps:get(fields, After)),
                ?assertEqual(#{newField => <<"2">>}, maps:get(defaults, After)),
                ?assertEqual(<<"New doc.">>, maps:get(doc, After))
            after
                try
                    sys:resume(beamtalk_class_registrar)
                catch
                    _:_ -> ok
                end,
                beamtalk_test_class:stop(Name),
                beamtalk_test_boot:stop_server(Registrar)
            end
        end
    end).

selector_of(#{'__selector__' := Selector}) -> Selector;
selector_of(nil) -> nil.

%%====================================================================
%% Reads by class name (BT-6714)
%%====================================================================

by_name_readers() ->
    [
        {superclass_safe, fun beamtalk_object_class_read:superclass_safe/1, 'ReadNamedSuper'},
        {instance_methods_safe, fun beamtalk_object_class_read:instance_methods_safe/1, [foo]},
        {instance_variables_safe, fun beamtalk_object_class_read:instance_variables_safe/1, [bar]},
        {module_safe, fun beamtalk_object_class_read:module_safe/1, read_named_module},
        {local_class_method_selectors_safe,
            fun beamtalk_object_class_read:local_class_method_selectors_safe/1, [make]},
        {class_doc_safe, fun beamtalk_object_class_read:class_doc_safe/1, none},
        {field_defaults_safe, fun beamtalk_object_class_read:field_defaults_safe/1, #{}},
        {local_instance_method_infos_safe,
            fun beamtalk_object_class_read:local_instance_method_infos_safe/1, #{}},
        {compiled_method_safe,
            fun(Class) ->
                beamtalk_object_class_read:compiled_method_safe(Class, instance, zork)
            end,
            nil},
        {is_sealed, fun beamtalk_object_class:is_sealed/1, false},
        {is_abstract, fun beamtalk_object_class:is_abstract/1, false}
    ].

%% The row alone answers: the class has no process at all.
a_name_is_read_from_the_row_without_a_process_test_() ->
    with_registry(fun() ->
        Name = 'ReadNamedClass',
        beamtalk_test_class_row:insert(Name, read_named_module, [make], 'ReadNamedSuper', false),
        beamtalk_test_class_row:put_reflection(Name, #{
            instance_methods => [foo],
            instance_variables => [bar],
            is_sealed => false,
            doc => none,
            method_return_types => #{},
            class_method_return_types => #{}
        }),
        try
            [
                ?assertEqual({Reader, Expected}, {Reader, Read(Name)})
             || {Reader, Read, Expected} <- by_name_readers()
            ],
            []
        after
            beamtalk_test_class_row:delete(Name)
        end
    end).

a_name_without_a_row_raises_class_not_found_test_() ->
    with_registry(fun() ->
        [
            {atom_to_list(Reader), fun() ->
                ?assertBtError(class_not_found, Read('ReadNoSuchClass'))
            end}
         || {Reader, Read, _} <- by_name_readers()
        ]
    end).

%% `beamtalk_class_registry:backing_module/1` answers from the row of a class that is there and
%% never raises (the beamtalk-exdura package calls it).
backing_module_answers_undefined_without_a_class_test_() ->
    with_registry(fun() ->
        [
            ?_assertEqual(undefined, beamtalk_class_registry:backing_module('ReadNoSuchClass')),
            fun() ->
                Class = beamtalk_test_class:start('ReadBackedClass', #{
                    superclass => none, module => read_backed_module
                }),
                beamtalk_test_class:with_class(Class, fun() ->
                    ?assertEqual(
                        read_backed_module,
                        beamtalk_class_registry:backing_module('ReadBackedClass')
                    )
                end)
            end
        ]
    end).
