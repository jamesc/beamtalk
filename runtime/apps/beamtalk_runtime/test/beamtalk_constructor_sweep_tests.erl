%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_constructor_sweep_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
Every class-side constructor of the stdlib that runs in the caller creates nothing tied to that
process (ADR 0167 §4), and the sweep that tests it catches one that does.
""".

-include_lib("eunit/include/eunit.hrl").

setup() ->
    beamtalk_test_boot:boot_real_stdlib('Object').

stdlib_classes() ->
    [
        Class
     || {Module, Class} <- maps:to_list(beamtalk_class_registry:module_to_class_map()),
        beamtalk_class_registry:is_stdlib_module(Module)
    ].

%% Sweep a class whose published facts put its constructor in the caller.
sweep_forced(Class, Module, ClassMethods, Meta) ->
    {module, Module} = code:ensure_loaded(Module),
    ClassName = beamtalk_test_class:start(Class, #{
        superclass => none, module => Module, class_methods => ClassMethods, meta => Meta
    }),
    try
        beamtalk_constructor_sweep:sweep([Class])
    after
        beamtalk_test_class:stop_graceful(ClassName)
    end.

sweep_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"the stdlib's constructors leave nothing with the caller", fun() ->
            {Swept, Failures} = beamtalk_constructor_sweep:sweep(stdlib_classes()),
            ?assertEqual([], Failures),
            ?assert(Swept > 0)
        end},
        {"the sweep includes the stdlib's own constructors that are proven", fun() ->
            [
                ?assertEqual(
                    {Class, true},
                    {Class, lists:member(Selector, beamtalk_constructor_sweep:constructors(Class))}
                )
             || {Class, Selector} <- [
                    {'Reference', new},
                    {'Random', new},
                    {'Queue', new},
                    {'List', 'new:'},
                    {'Set', 'new:'},
                    {'Array', 'new:'},
                    {'Tuple', 'new:'},
                    {'AtomicCounter', 'new:'}
                ]
            ]
        end},
        {"a constructor that leaves resources with the caller fails, by class and selector",
            fun() ->
                {1, [{{'SweepLeaky', new}, {left, Left}}]} = sweep_forced(
                    'SweepLeaky', beamtalk_leaky_constructor_helper, #{}, #{
                        direct_constructors => [new]
                    }
                ),
                ?assertEqual([link, monitor, table], lists:sort([Kind || {Kind, _} <- Left]))
            end},
        {"a constructor without representative arguments fails and is not skipped", fun() ->
            ok = beamtalk_test_class:ensure_fixture_loaded(
                'CheckedConstructor', 'bt@checked_constructor'
            ),
            ?assertEqual(
                {2, [{{'CheckedConstructor', 'new:'}, no_arguments}]},
                beamtalk_constructor_sweep:sweep(['CheckedConstructor'])
            )
        end}
    ]}.
