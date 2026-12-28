%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_constructor_sweep_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
Every class-side constructor of the stdlib creates nothing tied to the process that runs it
(ADR 0167 §4), and the sweep that tests it catches one that does.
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

%% Sweep a class over an Erlang module.
sweep_forced(Class, Module, ClassMethods, Meta) ->
    {module, Module} = code:ensure_loaded(Module),
    ClassName = beamtalk_test_class:start(Class, #{
        superclass => none, module => Module, class_methods => ClassMethods, meta => Meta
    }),
    try
        beamtalk_constructor_sweep:sweep([Class])
    after
        beamtalk_test_class:stop(ClassName)
    end.

sweep_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"the stdlib's constructors leave nothing with the caller", fun() ->
            {Swept, Failures} = beamtalk_constructor_sweep:sweep(stdlib_classes()),
            ?assertEqual([], Failures),
            ?assert(Swept > 0)
        end},
        {"the sweep includes the stdlib's own constructors", fun() ->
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
                    'SweepLeaky', beamtalk_leaky_constructor_helper, #{}, #{}
                ),
                ?assertEqual([link, monitor, table], lists:sort([Kind || {Kind, _} <- Left]))
            end},
        {"a startLink may leave the process it answers, and nothing else", fun() ->
            ok = beamtalk_test_class:ensure_fixture_loaded(
                'CheckedStartLink', 'bt@checked_start_link'
            ),
            ?assertMatch(
                {3, [
                    {{'CheckedStartLink', new}, {left, [{link, _}, {table, checked_start_link}]}},
                    {{'CheckedStartLink', 'startLink:'}, no_arguments}
                ]},
                beamtalk_constructor_sweep:sweep(['CheckedStartLink'])
            )
        end},
        {"a startLink that answers its caller does not stop the sweep", fun() ->
            ok = beamtalk_test_class:ensure_fixture_loaded(
                'CheckedStartLinkSelf', 'bt@checked_start_link_self'
            ),
            %% Its generated `new` and `new:` too.
            ?assertEqual({3, []}, beamtalk_constructor_sweep:sweep(['CheckedStartLinkSelf']))
        end},
        {"a startLink that answers a process that ran before does not end it", fun() ->
            ok = beamtalk_test_class:ensure_fixture_loaded(
                'CheckedStartLinkRunning', 'bt@checked_start_link_running'
            ),
            Running = beamtalk_test_proc:spawn_idle(),
            true = register(checked_start_link_running, Running),
            try
                ?assertEqual(
                    {3, []}, beamtalk_constructor_sweep:sweep(['CheckedStartLinkRunning'])
                ),
                ?assert(is_process_alive(Running))
            after
                beamtalk_test_proc:kill_and_wait(Running)
            end
        end},
        {"the sweep ends a process that a startLink started without a link", fun() ->
            ok = beamtalk_test_class:ensure_fixture_loaded(
                'CheckedStartLinkUnlinked', 'bt@checked_start_link_unlinked'
            ),
            Sleepers = fun() ->
                [
                    P
                 || P <- processes(),
                    {initial_call, {timer, sleep, 1}} =:= process_info(P, initial_call)
                ]
            end,
            Before = Sleepers(),
            ?assertEqual(
                {3, []}, beamtalk_constructor_sweep:sweep(['CheckedStartLinkUnlinked'])
            ),
            ?assertEqual([], Sleepers() -- Before)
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
