%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Runtime Context

-module(beamtalk_object_class_read_tests).

-moduledoc """
EUnit tests for `beamtalk_object_class_read` (BT-5369).

Covers the paths `beamtalk_class_registry_tests` (BT-3826 / BT-3832) does not
reach: the `self()` process-dictionary branches, registry misses, the blocking
`gen_server:call` fallbacks taken for a pid with no published reflection row,
and the `published_compiled_method/3` miss paths.
""".
-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").

%%====================================================================
%% Fixtures
%%====================================================================

%% A process that answers `gen_server:call/2` requests from `Replies`
%% (`Request => Reply`), standing in for a class process the node-local
%% reverse index does not know (the fallback path of every `*_safe` reader).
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

%% White-box: plants the `beamtalk_class_name` / `beamtalk_class_superclass` process-dictionary keys that the `self()` branches of `class_name_safe` read.
self_branches_read_the_process_dictionary_test() ->
    OldName = put(beamtalk_class_name, 'ReadSelfClass'),
    OldSuper = put(beamtalk_class_superclass, 'ReadSelfSuper'),
    try
        ?assertEqual('ReadSelfClass', beamtalk_object_class_read:class_name_safe(self())),
        ?assertEqual('ReadSelfClass', beamtalk_object_class_read:class_name_or_undefined(self())),
        ?assertEqual('ReadSelfSuper', beamtalk_object_class_read:superclass_safe(self())),
        ?assertEqual(
            {ok, 'ReadSelfClass'}, beamtalk_object_class_read:reflection_class_name(self())
        )
    after
        restore(beamtalk_class_name, OldName),
        restore(beamtalk_class_superclass, OldSuper)
    end.

%% White-box: clears the `beamtalk_class_name` process-dictionary key to test a `self()` with no class identity.
reflection_class_name_self_without_identity_is_not_found_test() ->
    Old = erase(beamtalk_class_name),
    try
        ?assertEqual(not_found, beamtalk_object_class_read:reflection_class_name(self()))
    after
        restore(beamtalk_class_name, Old)
    end.

restore(_Key, undefined) -> ok;
restore(Key, Value) -> put(Key, Value).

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
%% Fallback calls for a pid with no published reflection
%%====================================================================

fallback_test_() ->
    with_registry(fun() ->
        Pid = fake_class(#{
            methods => [foo, bar],
            instance_variables => [x, y],
            superclass => 'RemoteSuper',
            get_instance_methods => {ok, #{foo => #{arity => 0}}},
            {method, foo} => #{'__selector__' => foo},
            {class_method, make} => #{'__selector__' => make}
        }),
        [
            {"instance_methods_safe/1", fun() ->
                ?assertEqual([foo, bar], beamtalk_object_class_read:instance_methods_safe(Pid))
            end},
            {"instance_variables_safe/1", fun() ->
                ?assertEqual([x, y], beamtalk_object_class_read:instance_variables_safe(Pid))
            end},
            {"superclass_safe/1", fun() ->
                ?assertEqual('RemoteSuper', beamtalk_object_class_read:superclass_safe(Pid))
            end},
            {"local_instance_method_infos_safe/1", fun() ->
                ?assertEqual(
                    #{foo => #{arity => 0}},
                    beamtalk_object_class_read:local_instance_method_infos_safe(Pid)
                )
            end},
            {"compiled_method_safe/3 instance side", fun() ->
                ?assertEqual(
                    #{'__selector__' => foo},
                    beamtalk_object_class_read:compiled_method_safe(Pid, instance, foo)
                )
            end},
            {"compiled_method_safe/3 class side", fun() ->
                ?assertEqual(
                    #{'__selector__' => make},
                    beamtalk_object_class_read:compiled_method_safe(Pid, class, make)
                )
            end},
            {"stop", fun() -> stop_fake(Pid) end}
        ]
    end).

local_class_method_selectors_fallback_test_() ->
    with_registry(fun() ->
        {"local_class_method_selectors_safe/1 falls back to the class call", fun() ->
            Pid = fake_class(#{get_local_class_methods => #{make => #{arity => 0}}}),
            try
                ?assertEqual(
                    [make], beamtalk_object_class_read:local_class_method_selectors_safe(Pid)
                )
            after
                stop_fake(Pid)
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
            {ok, Pid} = beamtalk_object_class:start_link('BT5369Orphan', #{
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
                    nil, beamtalk_object_class_read:compiled_method_safe(Pid, instance, bt5369Nope)
                ),
                ?assertMatch(
                    #{'__selector__' := bt5369Foo, '__defining_class__' := 'BT5369Orphan'},
                    beamtalk_object_class_read:compiled_method_safe(Pid, instance, bt5369Foo)
                )
            after
                gen_server:stop(Pid, normal, 5000)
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
