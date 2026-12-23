%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Runtime Context

-module(beamtalk_object_class_read_tests).

-moduledoc """
EUnit tests for `beamtalk_object_class_read` (BT-5369).

Covers the paths `beamtalk_class_registry_tests` (BT-3826 / BT-3832) does not
reach: the `self()` process-dictionary branches, registry misses, the `noproc`
exit for a pid with no row (the row is the only store, BT-6240), and the
`published_compiled_method/3` miss paths.
""".
-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%====================================================================
%% Fixtures
%%====================================================================

%% A process that answers `gen_server:call/2` requests from `Replies`
%% (`Request => Reply`), standing in for a class process the node-local
%% reverse index does not know and that has no row.
fake_class(Replies) ->
    Pid = spawn(fun() -> fake_class_loop(Replies) end),
    Pid.

fake_class_loop(Replies) ->
    receive
        {'$gen_call', From, stop} ->
            gen_server:reply(From, ok);
        {'$gen_call', From, Request} ->
            gen_server:reply(From, maps:get(Request, Replies, undefined)),
            fake_class_loop(Replies)
    end.

stop_fake(Pid) ->
    ok = gen_server:call(Pid, stop).

with_registry(Fun) ->
    {setup, fun() -> beamtalk_test_boot:registry() end, fun(_) -> ok end, fun(_) -> Fun() end}.

%%====================================================================
%% self() branches
%%====================================================================

self_branches_read_the_row_test_() ->
    with_registry(fun() ->
        [
            {"a class process reads its own name and superclass from the index and row", fun() ->
                beamtalk_test_class_row:insert(
                    'ReadSelfClass', undefined, [], 'ReadSelfSuper', false
                ),
                beamtalk_test_class_row:as_class_process('ReadSelfClass'),
                try
                    ?assertEqual(
                        'ReadSelfClass', beamtalk_object_class_read:class_name_safe(self())
                    ),
                    ?assertEqual(
                        'ReadSelfClass', beamtalk_object_class_read:class_name_or_undefined(self())
                    ),
                    ?assertEqual('ReadSelfClass', beamtalk_object_class_read:live_name(self())),
                    ?assertEqual(
                        'ReadSelfSuper', beamtalk_object_class_read:superclass_safe(self())
                    ),
                    ?assertEqual(
                        {ok, 'ReadSelfClass'},
                        beamtalk_object_class_read:reflection_class_name(self())
                    )
                after
                    beamtalk_test_class_row:forget_class_process('ReadSelfClass'),
                    beamtalk_test_class_row:delete('ReadSelfClass')
                end
            end},
            {"a process that is not a class process has no identity", fun() ->
                ?assertEqual(not_found, beamtalk_object_class_read:reflection_class_name(self())),
                ?assertEqual(undefined, beamtalk_object_class_read:own_class_name())
            end}
        ]
    end).

%%====================================================================
%% Registry hit / miss
%%====================================================================

registry_test_() ->
    with_registry(fun() ->
        [
            {"class_name_or_undefined/1 is undefined for an unregistered pid", fun() ->
                Pid = fake_class(#{}),
                try
                    ?assertEqual(
                        undefined, beamtalk_object_class_read:class_name_or_undefined(Pid)
                    ),
                    ?assertEqual(nil, beamtalk_object_class_read:live_name(Pid)),
                    ?assertEqual(not_found, beamtalk_object_class_read:reflection_class_name(Pid))
                after
                    stop_fake(Pid)
                end
            end},
            {"readers resolve a registered class from the reverse index", fun() ->
                beamtalk_class_registry:ensure_pg_started(),
                {ok, Pid} = beamtalk_object_class:start_link('BT5369Named', #{
                    superclass => none, module => bt5369_no_module
                }),
                try
                    ?assertEqual(
                        'BT5369Named', beamtalk_object_class_read:class_name_or_undefined(Pid)
                    ),
                    ?assertEqual('BT5369Named', beamtalk_object_class_read:class_name_safe(Pid)),
                    ?assertEqual('BT5369Named', beamtalk_object_class_read:live_name(Pid)),
                    ?assertEqual(
                        {ok, 'BT5369Named'}, beamtalk_object_class_read:reflection_class_name(Pid)
                    ),
                    ?assertEqual(none, beamtalk_object_class_read:superclass_safe(Pid))
                after
                    gen_server:stop(Pid, normal, 5000)
                end
            end},
            {"class_name_safe/1 falls back to the class call on a miss", fun() ->
                Pid = fake_class(#{class_name => 'RemoteClass'}),
                try
                    ?assertEqual('RemoteClass', beamtalk_object_class_read:class_name_safe(Pid))
                after
                    stop_fake(Pid)
                end
            end}
        ]
    end).

%%====================================================================
%% A pid with no row (BT-6240): the row is the only store
%%====================================================================

%% The process is asked its name, never a fact: a process that answers only
%% `class_name`, and names a class with no row, gets `noproc` from every reader.
no_row_exits_noproc_test_() ->
    with_registry(fun() ->
        Pid = fake_class(#{class_name => 'BT6240NoRow'}),
        Exits = fun(Tag, Fun) ->
            ?assertExit({noproc, {gen_server, call, [Pid, Tag]}}, Fun(Pid))
        end,
        [
            {"instance_methods_safe/1", fun() ->
                Exits(methods, fun beamtalk_object_class_read:instance_methods_safe/1)
            end},
            {"instance_variables_safe/1", fun() ->
                Exits(instance_variables, fun beamtalk_object_class_read:instance_variables_safe/1)
            end},
            {"superclass_safe/1", fun() ->
                Exits(superclass, fun beamtalk_object_class_read:superclass_safe/1)
            end},
            {"module_safe/1", fun() ->
                Exits(module_name, fun beamtalk_object_class_read:module_safe/1)
            end},
            {"local_instance_method_infos_safe/1", fun() ->
                Exits(
                    get_instance_methods,
                    fun beamtalk_object_class_read:local_instance_method_infos_safe/1
                )
            end},
            {"local_class_method_selectors_safe/1", fun() ->
                Exits(
                    get_local_class_methods,
                    fun beamtalk_object_class_read:local_class_method_selectors_safe/1
                )
            end},
            {"compiled_method_safe/3", fun() ->
                Exits(
                    {compiled_method, class, make},
                    fun(P) -> beamtalk_object_class_read:compiled_method_safe(P, class, make) end
                )
            end},
            {"stop", fun() -> stop_fake(Pid) end}
        ]
    end).

%% A pid on another node is asked its name (the one remote call) and answered from
%% this node's row of that name, as a class reference from a peer resolves by name
%% (ADR 0126); with no such class here the read raises `class_not_found`. The peer
%% runs a stand-in class process that answers only `class_name`.
remote_pid_is_read_by_name_test_() ->
    {timeout, 60,
        {setup,
            fun() ->
                {ok, Peer, PeerNode} = beamtalk_dist_test_helper:start_peer("bt6240_read"),
                {Peer, PeerNode}
            end,
            fun({Peer, _PeerNode}) -> beamtalk_dist_test_helper:stop_peer(Peer) end, fun(
                {_Peer, PeerNode}
            ) ->
                [
                    {"a remote class with a local class of its name is read from this node's row",
                        fun() ->
                            Name = beamtalk_test_unique:atom("Bt6240RemoteKnown"),
                            {ok, Remote} = rpc:call(PeerNode, test_wirecheck_fakeclass, start, [
                                Name
                            ]),
                            ok = beamtalk_test_class_row:insert(Name, ?MODULE, [], none, false),
                            ok = beamtalk_test_class_row:put_reflection(Name, #{
                                instance_methods => [remoteFoo],
                                instance_variables => [],
                                method_return_types => #{},
                                class_method_return_types => #{}
                            }),
                            try
                                ?assertEqual(
                                    [remoteFoo],
                                    beamtalk_object_class_read:instance_methods_safe(Remote)
                                ),
                                ?assertEqual(
                                    none, beamtalk_object_class_read:superclass_safe(Remote)
                                )
                            after
                                beamtalk_test_class_row:delete(Name),
                                rpc:call(PeerNode, gen_server, stop, [Remote])
                            end
                        end},
                    {"a remote class with no local class of its name raises class_not_found",
                        fun() ->
                            Name = beamtalk_test_unique:atom("Bt6240RemoteUnknown"),
                            {ok, Remote} = rpc:call(PeerNode, test_wirecheck_fakeclass, start, [
                                Name
                            ]),
                            try
                                ?assertBtError(
                                    class_not_found,
                                    Name,
                                    methods,
                                    beamtalk_object_class_read:instance_methods_safe(Remote)
                                )
                            after
                                rpc:call(PeerNode, gen_server, stop, [Remote])
                            end
                        end}
                ]
            end}}.

%% A live class the reverse index does not hold (the table was lost with its
%% heir, BT-4934) says who it is and is then read from its row.
live_class_missing_from_the_index_reads_its_row_test_() ->
    with_registry(fun() ->
        {"instance_methods_safe/1 and module_safe/1", fun() ->
            beamtalk_class_registry:ensure_pg_started(),
            {ok, Pid} = beamtalk_object_class:start_link('BT6240Lost', #{
                superclass => 'Object',
                module => bt6240_no_module,
                instance_methods => #{bt6240Foo => #{block => fun() -> ok end, arity => 0}}
            }),
            try
                ok = beamtalk_class_registry:forget_class_pids(Pid, 'BT6240Lost'),
                ?assertEqual(not_found, beamtalk_class_registry:class_name_for_pid(Pid)),
                ?assertEqual([bt6240Foo], beamtalk_object_class_read:instance_methods_safe(Pid)),
                ?assertEqual(bt6240_no_module, beamtalk_object_class_read:module_safe(Pid))
            after
                gen_server:stop(Pid)
            end
        end}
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
                beamtalk_test_class:stop_graceful(Class)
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
                beamtalk_test_class:stop_graceful(ClassName)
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
%% it and never queues behind the class process. The class process is suspended
%% (so a write sent to it is stuck in its mailbox, the shape of a slow write) while
%% every row reader runs. Each must return at once with the *old* row; a reader that
%% still called the process would hang until the 5 s `gen_server:call` timeout and
%% exit. Once the process runs again, the write lands and the readers see the new row.
reads_during_a_slow_write_return_the_old_row_without_waiting_test_() ->
    with_registry(fun() ->
        fun() ->
            beamtalk_class_registry:ensure_pg_started(),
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
            {ok, Pid} = beamtalk_object_class:start_link(Name, Old),
            Reads = fun() ->
                #{
                    methods => beamtalk_object_class_read:instance_methods_safe(Pid),
                    api_methods => beamtalk_runtime_api:class_methods(Pid),
                    api_local_instance_methods => beamtalk_runtime_api:local_instance_methods(Pid),
                    class_methods => beamtalk_object_class_read:local_class_method_selectors_safe(
                        Pid
                    ),
                    api_local_class_methods => beamtalk_runtime_api:local_class_methods(Pid),
                    fields => beamtalk_object_class_read:instance_variables_safe(Pid),
                    api_fields => beamtalk_runtime_api:instance_variables(Pid),
                    defaults => beamtalk_object_class_read:field_defaults_safe(Pid),
                    api_defaults => beamtalk_runtime_api:field_defaults(Pid),
                    doc => beamtalk_object_class_read:class_doc_safe(Pid),
                    api_doc => beamtalk_runtime_api:class_doc(Pid),
                    superclass => beamtalk_runtime_api:superclass(Pid),
                    name => beamtalk_object_class_read:class_name_safe(Pid),
                    instance_method_selector => selector_of(
                        beamtalk_runtime_api:compiled_method(Pid, instance, oldMethod)
                    ),
                    class_method_selector => selector_of(
                        beamtalk_runtime_api:compiled_method(Pid, class, oldClassMethod)
                    ),
                    is_abstract => beamtalk_runtime_api:is_abstract(Pid),
                    is_sealed => beamtalk_runtime_api:is_sealed(Pid)
                }
            end,
            Self = self(),
            try
                Before = Reads(),
                ?assertEqual([oldMethod], maps:get(methods, Before)),
                ?assertEqual(<<"Old doc.">>, maps:get(doc, Before)),
                ok = sys:suspend(Pid),
                %% Read in a spawned process and wait ~1 s for it: a reader that still
                %% calls the suspended class fails here, by name, long before the 5 s
                %% `gen_server:call` timeout (or EUnit's) would fire.
                ReadsRef = make_ref(),
                _Reader = spawn(fun() -> Self ! {reads_done, ReadsRef, Reads()} end),
                During =
                    receive
                        {reads_done, ReadsRef, Result} -> Result
                    after 1000 -> error(reader_waited_on_the_class_process)
                    end,
                ?assertEqual(Before, During),
                %% ADR 0167 §1: nor does a write wait for the class process.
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
                    sys:resume(Pid)
                catch
                    _:_ -> ok
                end,
                gen_server:stop(Pid, normal, 5000)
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
            ?assertEqual(undefined, beamtalk_class_registry:whereis_class(Name)),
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
