%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_direct_constructor_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
EUnit tests for direct construction on dynamic `new` / `new:` sends.

`beamtalk_class_dispatch:class_send/3` asks what the look-up of the selector ends at
(`beamtalk_class_dispatch:constructor_answer/2`, ADR 0170) and calls `Module:new()` /
`Module:new(Map)` in the caller when that is no user's method, or the class's own `class new`
that the compiler proved (`direct_constructors`); a user's constructor that is not proven runs
in the class's constructor owner (ADR 0167 §4). So a test describes a class by its methods
(`class_method_info`) and the compiler's facts about them.
Keyword constructors are ordinary class methods: the in-caller path of ADR
0142 runs them (BT-4300), and a static send is the guarded direct call
(BT-4301).
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").

-define(HELPER, beamtalk_class_direct_ctor_helper).
-define(NEW1_HELPER, beamtalk_class_direct_ctor_new1_helper).
%% A class-side `new:` and `new` as `class_method_info` carries them for a compiled class.
-define(USER_NEW1, #{'new:' => #{arity => 1}}).
-define(USER_NEW0, #{new => #{arity => 0}}).
%% The meta of a class with a `class new` of its own; `Direct` is `[new]` when it is proven.
-define(OWN_NEW(Direct), #{
    class_method_info => ?USER_NEW0,
    defines_user_class_new0 => true,
    direct_constructors => Direct
}).
%% No `new/0` / `new/1` exports: the "missing export falls through" module.
-define(PLAIN_HELPER, beamtalk_class_dispatch_test_helper).

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    ok.

%% The process that runs the constructors of `Class` that are not direct.
owner(Class) ->
    {ok, Owner} = beamtalk_constructor_owner:ensure(Class),
    Owner.

class_info(Meta) ->
    class_info_with_module(?HELPER, Meta).

class_info_with_module(Module, Meta) ->
    class_info_with_module(Module, none, Meta).

class_info_with_module(Module, Superclass, Meta) ->
    %% `function_exported/3` only inspects loaded code: a class whose module
    %% nobody has touched yet fails the export check and takes one owner
    %% fallback (which loads it) before going direct. Production classes hit
    %% that fallback naturally; the tests preload so the FIRST send is direct.
    {module, Module} = code:ensure_loaded(Module),
    #{
        superclass => Superclass,
        module => Module,
        class_methods => #{},
        meta => Meta
    }.

direct_constructor_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"eligible new builds in the caller's process", fun() ->
            Class = beamtalk_test_class:start(
                'BT4099DirectNew', class_info(#{direct_constructors => [new]})
            ),
            try
                ?assertEqual(self(), beamtalk_class_dispatch:class_send(Class, new, []))
            after
                beamtalk_test_class:stop(Class)
            end
        end},
        {"eligible new: with a map builds in the caller's process", fun() ->
            Class = beamtalk_test_class:start(
                'BT4099DirectNew1', class_info(#{direct_constructors => ['new:']})
            ),
            try
                ?assertEqual(
                    {self(), #{a => 1}},
                    beamtalk_class_dispatch:class_send(Class, 'new:', [#{a => 1}])
                )
            after
                beamtalk_test_class:stop(Class)
            end
        end},
        {"a class new of its own that is not proven runs in the class's owner", fun() ->
            Class = beamtalk_test_class:start('BT4099Gated', class_info(?OWN_NEW([]))),
            try
                ?assertEqual(
                    owner('BT4099Gated'), beamtalk_class_dispatch:class_send(Class, new, [])
                )
            after
                beamtalk_test_class:stop(Class)
            end
        end},
        {"a class without a constructor of its own builds in the caller, listed or not", fun() ->
            Class = beamtalk_test_class:start('BT7081Unlisted', class_info(#{})),
            try
                ?assertEqual(self(), beamtalk_class_dispatch:class_send(Class, new, [])),
                ?assertEqual(
                    {self(), #{a => 1}},
                    beamtalk_class_dispatch:class_send(Class, 'new:', [#{a => 1}])
                )
            after
                beamtalk_test_class:stop(Class)
            end
        end},
        {"constructors whose class publishes no facts never build directly", fun() ->
            Class = beamtalk_test_class:start(
                'BT4099NoKey',
                class_info_with_module(?NEW1_HELPER, #{
                    class_method_info => maps:merge(?USER_NEW0, ?USER_NEW1)
                })
            ),
            try
                ?assertEqual(
                    owner('BT4099NoKey'), beamtalk_class_dispatch:class_send(Class, new, [])
                ),
                ?assertEqual(
                    {ancestor_new1, owner('BT4099NoKey'), #{a => 1}},
                    beamtalk_class_dispatch:class_send(Class, 'new:', [#{a => 1}])
                )
            after
                beamtalk_test_class:stop(Class)
            end
        end},
        {"new: of a class with a class new of its own is never eligible", fun() ->
            %% Its `new/1` merges into what that `new` answers, which need not be a map.
            Class = beamtalk_test_class:start('BT7081OwnNew', class_info(?OWN_NEW([new]))),
            try
                ?assertMatch(
                    {ok, _},
                    beamtalk_class_dispatch:lookup_direct_constructor('BT7081OwnNew', new, [])
                ),
                ?assertEqual(
                    error,
                    beamtalk_class_dispatch:lookup_direct_constructor('BT7081OwnNew', 'new:', [#{}])
                )
            after
                beamtalk_test_class:stop(Class)
            end
        end},
        {"an abstract class is never eligible", fun() ->
            Class = beamtalk_test_class:start('BT7081Abstract', class_info(#{})),
            try
                ok = beamtalk_test_class_row:put_facts(Class, #{is_abstract => true}),
                [
                    ?assertEqual(
                        error,
                        beamtalk_class_dispatch:lookup_direct_constructor(Class, Selector, Args)
                    )
                 || {Selector, Args} <- [{new, []}, {'new:', [#{}]}]
                ]
            after
                beamtalk_test_class:stop(Class)
            end
        end},
        {"new: with a non-map argument is never eligible", fun() ->
            Class = beamtalk_test_class:start(
                'BT4099NonMap', class_info(#{direct_constructors => [new, 'new:']})
            ),
            try
                %% The owner path has the legacy fallbacks for this
                %% shape; the direct path must decline before the export check.
                ?assertEqual(
                    error,
                    beamtalk_class_dispatch:lookup_direct_constructor('BT4099NonMap', 'new:', [1])
                )
            after
                beamtalk_test_class:stop(Class)
            end
        end},
        {"missing new/1 export is not called directly", fun() ->
            Class = beamtalk_test_class:start(
                'BT4099NoNew1',
                class_info_with_module(?PLAIN_HELPER, #{direct_constructors => ['new:']})
            ),
            try
                ?assertEqual(
                    error,
                    beamtalk_class_dispatch:lookup_direct_constructor('BT4099NoNew1', 'new:', [#{}])
                )
            after
                beamtalk_test_class:stop(Class)
            end
        end},
        {"missing new/0 export is not called directly", fun() ->
            Class = beamtalk_test_class:start(
                'BT4099NoNew0',
                class_info_with_module(?PLAIN_HELPER, #{direct_constructors => [new]})
            ),
            try
                ?assertEqual(
                    error,
                    beamtalk_class_dispatch:lookup_direct_constructor('BT4099NoNew0', new, [])
                )
            after
                beamtalk_test_class:stop(Class)
            end
        end},
        {"reload with a changed verdict set updates construction", fun() ->
            Class = beamtalk_test_class:start(
                'BT4099Reload', class_info(?OWN_NEW([new]))
            ),
            try
                ?assertEqual(self(), beamtalk_class_dispatch:class_send(Class, new, [])),
                {ok, _} = beamtalk_object_class:update_class('BT4099Reload', #{
                    module => ?HELPER, meta => ?OWN_NEW([])
                }),
                ?assertEqual(
                    owner('BT4099Reload'), beamtalk_class_dispatch:class_send(Class, new, [])
                ),
                {ok, _} = beamtalk_object_class:update_class('BT4099Reload', #{
                    module => ?HELPER, meta => ?OWN_NEW([new])
                }),
                ?assertEqual(self(), beamtalk_class_dispatch:class_send(Class, new, []))
            after
                beamtalk_test_class:stop(Class)
            end
        end},
        {"runtime class-method funs disable the direct path", fun() ->
            Class = beamtalk_test_class:start(
                'BT4099Funs', class_info(#{direct_constructors => [new]})
            ),
            try
                ok = beamtalk_class_metadata:put_class_method_fun('BT4099Funs', new, #{
                    block => fun(_, CV) -> CV end, arity => 2
                }),
                beamtalk_test_class_row:set_runtime_class_methods('BT4099Funs', [new]),
                ?assertEqual(
                    error,
                    beamtalk_class_metadata:lookup_direct_constructor('BT4099Funs', new)
                )
            after
                beamtalk_test_class:stop(Class)
            end
        end},
        {"eligible keyword ctor builds in the caller's process", fun() ->
            %% A keyword ctor is a class method of a stateless class, so the
            %% in-caller path runs it (ADR 0142, BT-4300).
            Class = beamtalk_test_class:start(
                'BT4099Kw',
                class_info(#{
                    class_method_info => #{'x:y:' => #{arity => 2}},
                    process_bound_class_selectors => [new, 'new:']
                })
            ),
            try
                ?assertEqual(
                    {self(), 1, 2},
                    beamtalk_class_dispatch:class_send(Class, 'x:y:', [1, 2])
                )
            after
                beamtalk_test_class:stop(Class)
            end
        end},
        {"concurrent builders all construct correctly", fun() ->
            %% The fast path touches no shared process: 64 builders × 100
            %% iterations of `new` / `new:` must all build in their own
            %% process (the helper answers the builder pid). Pre-change this
            %% serialized on one process; now nothing is shared.
            Class = beamtalk_test_class:start(
                'BT4099Conc', class_info(#{direct_constructors => [new, 'new:']})
            ),
            try
                Parent = self(),
                Worker = fun(N) ->
                    Rs = lists:map(
                        fun(_) ->
                            {
                                beamtalk_class_dispatch:class_send(Class, new, []),
                                beamtalk_class_dispatch:class_send(Class, 'new:', [#{n => N}])
                            }
                        end,
                        lists:seq(1, 100)
                    ),
                    Parent ! {done, self(), N, Rs}
                end,
                Workers = [spawn(fun() -> Worker(N) end) || N <- lists:seq(1, 64)],
                Results = [
                    receive
                        {done, W, N, Rs} -> {W, N, Rs}
                    end
                 || W <- Workers
                ],
                ?assertEqual(64, length(Results)),
                lists:foreach(
                    fun({W, N, Rs}) ->
                        ?assertEqual(100, length(Rs)),
                        lists:foreach(
                            fun({Built, {Built1, Map}}) ->
                                ?assertEqual(W, Built),
                                ?assertEqual(W, Built1),
                                ?assertEqual(#{n => N}, Map)
                            end,
                            Rs
                        )
                    end,
                    Results
                )
            after
                beamtalk_test_class:stop(Class)
            end
        end}
    ]}.

%%====================================================================
%% BT-4126: reload-time warning for stale baked verdicts
%%====================================================================

start_subclass(Name, Superclass, Meta) ->
    beamtalk_test_class:start(Name, class_info_with_module(?HELPER, Superclass, Meta)).

reload(Name, Meta) ->
    {ok, _} = beamtalk_object_class:update_class(Name, #{module => ?HELPER, meta => Meta}),
    ok.

%% Run Fun with a logger handler forwarding every event to this process, and
%% return the BT-4126 warnings (the metadata maps carrying `Key`) it logged.
%% Lifts the primary level to `all` for the run and restores whatever it was
%% (test/sys.config sets `warning` so the warnings_file sink captures them).
stale_warnings(Key, Fun) ->
    beamtalk_test_log:with_capture(all, fun() ->
        Fun(),
        [Meta || #{level := warning, meta := #{Key := _} = Meta} <- beamtalk_test_log:drain()]
    end).

stale_verdict_warning_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"reload gaining new: warns naming every transitive stale subclass", fun() ->
            Parent = beamtalk_test_class:start(
                'BT4126Parent', class_info(#{class_method_info => #{}})
            ),
            Child = start_subclass('BT4126Child', 'BT4126Parent', #{
                direct_constructors => [new, 'new:']
            }),
            %% Only `new` baked: `new/0` is its own override slot, never stale.
            NewOnly = start_subclass('BT4126NewOnly', 'BT4126Parent', #{
                direct_constructors => [new]
            }),
            Grandchild = start_subclass('BT4126Grandchild', 'BT4126Child', #{
                direct_constructors => ['new:']
            }),
            try
                Warnings = stale_warnings(stale_direct_constructors, fun() ->
                    reload('BT4126Parent', #{class_method_info => ?USER_NEW1})
                end),
                ?assertMatch(
                    [#{class := 'BT4126Parent', stale_direct_constructors := _}], Warnings
                ),
                [#{stale_direct_constructors := Stale}] = Warnings,
                ?assertEqual(['BT4126Child', 'BT4126Grandchild'], lists:sort(Stale))
            after
                [
                    beamtalk_test_class:stop(Name)
                 || Name <- [Grandchild, NewOnly, Child, Parent]
                ]
            end
        end},
        {"reload without a new: change stays silent", fun() ->
            Parent = beamtalk_test_class:start(
                'BT4126Quiet', class_info(#{class_method_info => #{}})
            ),
            Child = start_subclass('BT4126QuietChild', 'BT4126Quiet', #{
                direct_constructors => ['new:']
            }),
            try
                ?assertEqual(
                    [],
                    stale_warnings(stale_direct_constructors, fun() ->
                        reload('BT4126Quiet', #{
                            class_method_info => #{'x' => #{arity => 0}}
                        })
                    end)
                )
            after
                [beamtalk_test_class:stop(Name) || Name <- [Child, Parent]]
            end
        end},
        {"reload keeping an existing new: stays silent", fun() ->
            %% Already had `new:`: any stale child was reported when it was
            %% gained, so reloading again must not repeat the warning.
            Parent = beamtalk_test_class:start(
                'BT4126Kept', class_info(#{class_method_info => ?USER_NEW1})
            ),
            Child = start_subclass('BT4126KeptChild', 'BT4126Kept', #{
                direct_constructors => ['new:']
            }),
            try
                ?assertEqual(
                    [],
                    stale_warnings(stale_direct_constructors, fun() ->
                        reload('BT4126Kept', #{class_method_info => ?USER_NEW1})
                    end)
                )
            after
                [beamtalk_test_class:stop(Name) || Name <- [Child, Parent]]
            end
        end},
        {"reload gaining new: with no stale subclass stays silent", fun() ->
            Parent = beamtalk_test_class:start(
                'BT4126Fresh', class_info(#{class_method_info => #{}})
            ),
            %% Recompiled against the new parent: verdict already omits `new:`.
            Child = start_subclass('BT4126FreshChild', 'BT4126Fresh', #{
                direct_constructors => [new]
            }),
            try
                ?assertEqual(
                    [],
                    stale_warnings(stale_direct_constructors, fun() ->
                        reload('BT4126Fresh', #{class_method_info => ?USER_NEW1})
                    end)
                )
            after
                [beamtalk_test_class:stop(Name) || Name <- [Child, Parent]]
            end
        end},
        {"installing a class-side new: fun warns naming the stale subclass", fun() ->
            Parent = beamtalk_test_class:start(
                'BT4126PutParent', class_info(#{class_method_info => #{}})
            ),
            Child = start_subclass('BT4126PutChild', 'BT4126PutParent', #{
                direct_constructors => ['new:']
            }),
            try
                Warnings = stale_warnings(stale_direct_constructors, fun() ->
                    ok = beamtalk_test_class_row:reload_class_fun(
                        Parent, 'new:', fun(_Self, Args) -> Args end
                    )
                end),
                ?assertMatch(
                    [
                        #{
                            class := 'BT4126PutParent',
                            stale_direct_constructors := ['BT4126PutChild']
                        }
                    ],
                    Warnings
                ),
                %% Patching it again is not a gain: no repeat.
                ?assertEqual(
                    [],
                    stale_warnings(stale_direct_constructors, fun() ->
                        ok = beamtalk_test_class_row:install_class_fun(
                            Parent, 'new:', fun(_Self, Args) -> Args end
                        )
                    end)
                )
            after
                [beamtalk_test_class:stop(Name) || Name <- [Child, Parent]]
            end
        end},
        {"class-method changes leave no stale static verdict to warn about", fun() ->
            %% BT-4301: every static class-method call site is guarded by
            %% `direct_call_ok/2` (ADR 0142 §2), which a runtime fun turns
            %% off, so nothing is baked that a reload or a runtime fun
            %% could strand: the BT-4126 class-method warning is gone.
            Info = #{'x:y:' => #{arity => 2}, 'make' => #{arity => 0}},
            Class = beamtalk_test_class:start(
                'BT4301NoStale', class_info(#{class_method_info => Info})
            ),
            try
                ?assertEqual(
                    [],
                    stale_warnings(stale_direct_class_methods, fun() ->
                        reload('BT4301NoStale', #{class_method_info => #{}}),
                        ok = beamtalk_test_class_row:install_class_fun(
                            Class, 'make', fun(_Self) -> made end
                        )
                    end)
                ),
                ?assertNot(
                    beamtalk_class_shadow_flags:direct_call_ok(
                        beamtalk_class_registry:class_object_tag('BT4301NoStale'),
                        'BT4301NoStale'
                    )
                )
            after
                beamtalk_test_class:stop(Class)
            end
        end}
    ]}.

%%====================================================================
%% BT-4409: the constructor fast path behind the ADR 0142 guard
%%====================================================================

reload_with(Name, Module, Meta) ->
    {module, Module} = code:ensure_loaded(Module),
    {ok, _} = beamtalk_object_class:update_class(Name, #{module => Module, meta => Meta}),
    ok.

ctor_key(Name) -> {?HELPER, new, beamtalk_class_registry:class_object_tag(Name)}.

ctor_target(Name) ->
    beamtalk_class_shadow_flags:static_call_target(ctor_key(Name), Name, new, 0).

ctor_key_value(Name) ->
    beamtalk_class_shadow_flags:static_call_key_value(ctor_key(Name)).

new1_chain_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"an ancestor reloaded with a user new: is honoured by a loaded descendant", fun() ->
            %% The descendant's baked verdict still lists `new:`; only the look-up
            %% at run time can see the parent's `new:`.
            Parent = beamtalk_test_class:start(
                'BT4409Parent', class_info(#{defines_user_class_new1 => false})
            ),
            Child = start_subclass('BT4409Child', 'BT4409Parent', #{
                direct_constructors => [new, 'new:'], defines_user_class_new1 => false
            }),
            try
                ?assertEqual(
                    {self(), #{a => 1}},
                    beamtalk_class_dispatch:class_send(Child, 'new:', [#{a => 1}])
                ),
                ok = reload_with('BT4409Parent', ?NEW1_HELPER, #{
                    class_method_info => ?USER_NEW1, defines_user_class_new1 => true
                }),
                ?assertEqual(
                    user, beamtalk_class_dispatch:constructor_answer('BT4409Child', 'new:')
                ),
                ?assertEqual(
                    {ancestor_new1, owner('BT4409Child'), #{a => 1}},
                    beamtalk_class_dispatch:class_send(Child, 'new:', [#{a => 1}])
                ),
                %% `new/0` is its own override slot: `new` stays direct.
                ?assertEqual(self(), beamtalk_class_dispatch:class_send(Child, new, [])),
                %% Dropping the parent's `new:` brings the fast path back.
                ok = reload_with('BT4409Parent', ?HELPER, #{
                    class_method_info => #{}, defines_user_class_new1 => false
                }),
                ?assertEqual(
                    allocator, beamtalk_class_dispatch:constructor_answer('BT4409Child', 'new:')
                ),
                ?assertEqual(
                    {self(), #{a => 1}},
                    beamtalk_class_dispatch:class_send(Child, 'new:', [#{a => 1}])
                )
            after
                [beamtalk_test_class:stop(Name) || Name <- [Child, Parent]]
            end
        end},
        {"an ancestor's runtime new: fun turns a descendant's direct new: off", fun() ->
            Parent = beamtalk_test_class:start(
                'BT4409FunParent', class_info(#{defines_user_class_new1 => false})
            ),
            Child = start_subclass('BT4409FunChild', 'BT4409FunParent', #{
                direct_constructors => ['new:'], defines_user_class_new1 => false
            }),
            try
                ?assertEqual(
                    {self(), #{a => 1}},
                    beamtalk_class_dispatch:class_send(Child, 'new:', [#{a => 1}])
                ),
                ok = beamtalk_test_class_row:install_class_fun(
                    Parent, 'new:', fun(_Self, Init) -> {from_fun, Init} end
                ),
                ?assertEqual(
                    user, beamtalk_class_dispatch:constructor_answer('BT4409FunChild', 'new:')
                ),
                ?assertEqual(
                    error,
                    beamtalk_class_dispatch:lookup_direct_constructor('BT4409FunChild', 'new:', [
                        #{a => 1}
                    ])
                )
            after
                [beamtalk_test_class:stop(Name) || Name <- [Child, Parent]]
            end
        end},
        {"an ancestor that never published the fact keeps new: in the owner", fun() ->
            %% Whose `new:` it is, is unknown, so it counts as a user's.
            Parent = beamtalk_test_class:start(
                'BT4409OldParent',
                class_info_with_module(?NEW1_HELPER, #{class_method_info => ?USER_NEW1})
            ),
            Child = start_subclass('BT4409OldChild', 'BT4409OldParent', #{
                direct_constructors => [new, 'new:'], defines_user_class_new1 => false
            }),
            try
                ?assertEqual(
                    {ancestor_new1, owner('BT4409OldChild'), #{a => 1}},
                    beamtalk_class_dispatch:class_send(Child, 'new:', [#{a => 1}])
                ),
                ?assertEqual(self(), beamtalk_class_dispatch:class_send(Child, new, []))
            after
                [beamtalk_test_class:stop(Name) || Name <- [Child, Parent]]
            end
        end},
        {"what the look-up of new and new: ends at, over the shapes a chain can have", fun() ->
            Names =
                [Root, Leaf, Orphan, CycA, CycB] =
                ['BT7081Root', 'BT7081Leaf', 'BT7081Orphan', 'BT7081CycA', 'BT7081CycB'],
            Row = fun(Name, Selectors, Superclass) ->
                ok = beamtalk_test_class_row:insert(Name, ?HELPER, Selectors, Superclass, false)
            end,
            Answers = fun(Name) ->
                [
                    beamtalk_class_dispatch:constructor_answer(Name, Selector)
                 || Selector <- [new, 'new:']
                ]
            end,
            Facts = fun(Name, Value) ->
                ok = beamtalk_test_class_row:put_facts(Name, #{
                    defines_user_class_new0 => Value, defines_user_class_new1 => Value
                })
            end,
            try
                %% No row at all.
                ?assertEqual([allocator, allocator], Answers('BT7081NeverRegistered')),
                %% Rows, and no method in the chain.
                Row(Root, [], none),
                Row(Leaf, [], Root),
                ?assertEqual([allocator, allocator], Answers(Leaf)),
                %% An ancestor's method, by what the ancestor publishes about it.
                Row(Root, [new, 'new:'], none),
                ?assertEqual([user, user], Answers(Leaf)),
                Facts(Root, false),
                ?assertEqual([allocator, allocator], Answers(Leaf)),
                Facts(Root, true),
                ?assertEqual([user, user], Answers(Leaf)),
                ?assertEqual([own, user], Answers(Root)),
                %% The nearest method decides, not the one above it.
                ok = beamtalk_test_class_row:put_facts(Leaf, #{selectors => [new, 'new:']}),
                Facts(Leaf, false),
                ?assertEqual([allocator, allocator], Answers(Leaf)),
                Facts(Leaf, true),
                Facts(Root, false),
                ?assertEqual([own, user], Answers(Leaf)),
                ?assertEqual([allocator, allocator], Answers(Root)),
                %% A missing ancestor and a cycle end the look-up, as for any class method.
                Row(Orphan, [], 'BT7081NoSuchClass'),
                ?assertEqual([allocator, allocator], Answers(Orphan)),
                Row(CycA, [], CycB),
                Row(CycB, [], CycA),
                ?assertEqual([allocator, allocator], Answers(CycA))
            after
                [beamtalk_test_class_row:delete(N) || N <- Names]
            end
        end},
        {"chain_has_user_new1 walks only the ancestors and fails closed", fun() ->
            M = beamtalk_class_metadata,
            Names = [
                'BT4409Root',
                'BT4409Leaf',
                'BT4409Orphan',
                'BT4409NoLink',
                'BT4409NoLinkLeaf',
                'BT4409CycA',
                'BT4409CycB'
            ],
            try
                ok = beamtalk_test_class_row:insert('BT4409Root', ?HELPER, [], none, false),
                ok = beamtalk_test_class_row:put_facts('BT4409Root', #{
                    defines_user_class_new1 => false
                }),
                ok = beamtalk_test_class_row:insert('BT4409Leaf', ?HELPER, [], 'BT4409Root', false),
                ?assertNot(M:chain_has_user_new1('BT4409Leaf')),
                ?assertNot(M:chain_has_user_new1('BT4409Root')),
                %% The class's own fact is not part of the chain answer.
                ok = beamtalk_test_class_row:put_facts('BT4409Leaf', #{
                    defines_user_class_new1 => true
                }),
                ?assertNot(M:chain_has_user_new1('BT4409Leaf')),
                %% An ancestor's user `new:`.
                ok = beamtalk_test_class_row:put_facts('BT4409Root', #{
                    defines_user_class_new1 => true
                }),
                ?assert(M:chain_has_user_new1('BT4409Leaf')),
                %% A missing fact (a module compiled before the key existed).
                ok = beamtalk_test_class_row:put_facts('BT4409Root', #{
                    defines_user_class_new1 => undefined
                }),
                ?assert(M:chain_has_user_new1('BT4409Leaf')),
                ok = beamtalk_test_class_row:put_facts('BT4409Root', #{
                    defines_user_class_new1 => false
                }),
                ?assertNot(M:chain_has_user_new1('BT4409Leaf')),
                %% A missing ancestor row.
                ok = beamtalk_test_class_row:insert(
                    'BT4409Orphan', ?HELPER, [], 'BT4409NoSuchClass', false
                ),
                ?assert(M:chain_has_user_new1('BT4409Orphan')),
                %% A missing superclass link above an ancestor.
                ok = beamtalk_test_class_row:insert('BT4409NoLink', ?HELPER, [], undefined, false),
                ok = beamtalk_test_class_row:put_facts('BT4409NoLink', #{
                    defines_user_class_new1 => false
                }),
                ok = beamtalk_test_class_row:insert(
                    'BT4409NoLinkLeaf', ?HELPER, [], 'BT4409NoLink', false
                ),
                ?assert(M:chain_has_user_new1('BT4409NoLinkLeaf')),
                %% A missing link on the class itself, and no row at all.
                ?assert(M:chain_has_user_new1('BT4409NoLink')),
                ?assert(M:chain_has_user_new1('BT4409NeverRegistered')),
                %% A hierarchy cycle.
                ok = beamtalk_test_class_row:insert('BT4409CycA', ?HELPER, [], 'BT4409CycB', false),
                ok = beamtalk_test_class_row:insert('BT4409CycB', ?HELPER, [], 'BT4409CycA', false),
                ok = beamtalk_test_class_row:put_facts('BT4409CycA', #{
                    defines_user_class_new1 => false
                }),
                ok = beamtalk_test_class_row:put_facts('BT4409CycB', #{
                    defines_user_class_new1 => false
                }),
                ?assert(M:chain_has_user_new1('BT4409CycA'))
            after
                [beamtalk_test_class_row:delete(N) || N <- Names]
            end
        end}
    ]}.

%% BT-6859: a constructor that a class gets at run time is a fun, so neither an export nor a fact
%% of the compiler says that it is there. A subclass that was there before finds it.
runtime_constructor_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {
            atom_to_list(Selector) ++ " added to a superclass at run time is run by its subclasses",
            fun() -> inherited_at_run_time(Selector, Args) end
        }
     || {Selector, Args} <- [{new, []}, {'new:', [#{}]}]
    ]}.

inherited_at_run_time(Selector, Args) ->
    [Parent, Compiled, Grandchild, Built] =
        Names = [
            beamtalk_test_unique:atom(Prefix)
         || Prefix <- ["Bt6859Parent", "Bt6859Compiled", "Bt6859Grandchild", "Bt6859Built"]
        ],
    NoUserNew = #{defines_user_class_new0 => false, defines_user_class_new1 => false},
    Direct = NoUserNew#{direct_constructors => [new, 'new:']},
    _ = beamtalk_test_class:start(Parent, class_info(NoUserNew)),
    _ = start_subclass(Compiled, Parent, Direct),
    _ = start_subclass(Grandchild, Compiled, Direct),
    {ok, _} = beamtalk_class_registrar:register(Built, #{superclass => Parent}),
    Install = fun(Tag) ->
        Fun =
            case Selector of
                new -> fun(Self) -> {Tag, beamtalk_class_object:name(Self)} end;
                'new:' -> fun(Self, _) -> {Tag, beamtalk_class_object:name(Self)} end
            end,
        ok = beamtalk_test_class_row:install_class_fun(Parent, Selector, Fun)
    end,
    Answers = fun() ->
        [
            beamtalk_class_dispatch:class_send(Name, Selector, Args)
         || Name <- [Compiled, Grandchild, Built]
        ]
    end,
    Tagged = fun(Tag) -> [{Tag, Name} || Name <- [Compiled, Grandchild, Built]] end,
    try
        Before = Answers(),
        ok = Install(first),
        ?assertEqual(Tagged(first), Answers()),
        ok = Install(second),
        ?assertEqual(Tagged(second), Answers()),
        removed = beamtalk_object_class:remove_class_method(Parent, Selector),
        ?assertEqual(Before, Answers())
    after
        [beamtalk_test_class:stop(Name) || Name <- lists:reverse(Names)]
    end.

-define(NEW0_HELPER, beamtalk_class_direct_ctor_new0_helper).

%% BT-4479: a class with no `new` of its own runs an ancestor's user
%% class-side `new`, on the direct path and in the class's owner alike.
new0_chain_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"an ancestor's user new is honoured by a loaded descendant, both paths", fun() ->
            Parent = beamtalk_test_class:start(
                'BT4479Parent',
                class_info_with_module(?NEW0_HELPER, #{
                    defines_user_class_new0 => true, class_method_info => ?USER_NEW0
                })
            ),
            Child = start_subclass('BT4479Child', 'BT4479Parent', #{
                direct_constructors => [new], defines_user_class_new0 => false
            }),
            Grand = start_subclass('BT4479Grand', 'BT4479Child', #{
                direct_constructors => [new], defines_user_class_new0 => false
            }),
            try
                ?assertEqual(
                    user, beamtalk_class_dispatch:constructor_answer('BT4479Child', new)
                ),
                ?assertEqual(
                    user, beamtalk_class_dispatch:constructor_answer('BT4479Grand', new)
                ),
                %% The class that defines it is not "inheriting" it.
                ?assertEqual(
                    own, beamtalk_class_dispatch:constructor_answer('BT4479Parent', new)
                ),
                %% Direct path declines...
                ?assertEqual(
                    error, beamtalk_class_dispatch:lookup_direct_constructor('BT4479Child', new, [])
                ),
                ?assertEqual(
                    error, beamtalk_class_dispatch:lookup_direct_constructor('BT4479Grand', new, [])
                ),
                %% ...and the dynamic send runs the ancestor's `new`, in the owner.
                ?assertMatch(
                    {ancestor_new0, _}, beamtalk_class_dispatch:class_send(Child, new, [])
                ),
                ?assertMatch({ok, _}, beamtalk_constructor_owner:lookup('BT4479Child')),
                ?assertMatch(
                    {ancestor_new0, _}, beamtalk_class_dispatch:class_send(Grand, new, [])
                ),
                %% Dropping the parent's user `new` brings the fast path back.
                ok = reload_with('BT4479Parent', ?HELPER, #{
                    defines_user_class_new0 => false, class_method_info => #{}
                }),
                ?assertEqual(
                    allocator, beamtalk_class_dispatch:constructor_answer('BT4479Child', new)
                ),
                ?assertMatch(
                    {ok, _},
                    beamtalk_class_dispatch:lookup_direct_constructor('BT4479Child', new, [])
                ),
                ?assertEqual(self(), beamtalk_class_dispatch:class_send(Child, new, [])),
                %% A warmed static call key on the child (BT-4316) is erased when
                %% the ancestor gains a user `new`, so a compiled `Child new`
                %% call site stops calling the synthesized `new/0`.
                ?assertNotEqual(false, ctor_target('BT4479Child')),
                ?assertNotEqual(false, ctor_key_value('BT4479Child')),
                %% Gaining one again turns it off without recompiling the child.
                ok = reload_with('BT4479Parent', ?NEW0_HELPER, #{
                    defines_user_class_new0 => true, class_method_info => ?USER_NEW0
                }),
                ?assertEqual(
                    user, beamtalk_class_dispatch:constructor_answer('BT4479Child', new)
                ),
                ?assertEqual(
                    error, beamtalk_class_dispatch:lookup_direct_constructor('BT4479Child', new, [])
                ),
                ?assertEqual(false, ctor_key_value('BT4479Child')),
                ?assertEqual(false, ctor_target('BT4479Child'))
            after
                [beamtalk_test_class:stop(Name) || Name <- [Grand, Child, Parent]]
            end
        end},
        {"flipping an ancestor's fact alone erases a descendant's static new key", fun() ->
            Parent = beamtalk_test_class:start(
                'BT4479KeyParent',
                class_info(#{class_method_info => ?USER_NEW0, defines_user_class_new0 => false})
            ),
            Child = start_subclass('BT4479KeyChild', 'BT4479KeyParent', #{
                direct_constructors => [new], defines_user_class_new0 => false
            }),
            try
                ?assertNotEqual(false, ctor_target('BT4479KeyChild')),
                ?assertNotEqual(false, ctor_key_value('BT4479KeyChild')),
                ok = beamtalk_test_class_row:put_facts('BT4479KeyParent', #{
                    defines_user_class_new0 => true
                }),
                ?assertEqual(false, ctor_key_value('BT4479KeyChild')),
                ?assertEqual(false, ctor_target('BT4479KeyChild'))
            after
                [beamtalk_test_class:stop(Name) || Name <- [Child, Parent]]
            end
        end},
        {"a class with its own user new wins over the chain", fun() ->
            Parent = beamtalk_test_class:start(
                'BT4479OwnParent',
                class_info_with_module(?NEW0_HELPER, ?OWN_NEW([]))
            ),
            Child = start_subclass('BT4479OwnChild', 'BT4479OwnParent', ?OWN_NEW([new])),
            try
                ?assertEqual(
                    own, beamtalk_class_dispatch:constructor_answer('BT4479OwnChild', new)
                ),
                ?assertMatch(
                    {ok, _},
                    beamtalk_class_dispatch:lookup_direct_constructor('BT4479OwnChild', new, [])
                )
            after
                [beamtalk_test_class:stop(Name) || Name <- [Child, Parent]]
            end
        end},
        {"chain_has_user_new0 walks only the ancestors and fails open", fun() ->
            M = beamtalk_class_metadata,
            Names = [
                'BT4479Root',
                'BT4479Leaf',
                'BT4479Orphan',
                'BT4479CycA',
                'BT4479CycB'
            ],
            try
                ok = beamtalk_test_class_row:insert('BT4479Root', ?HELPER, [], none, false),
                ok = beamtalk_test_class_row:put_facts('BT4479Root', #{
                    defines_user_class_new0 => false
                }),
                ok = beamtalk_test_class_row:insert('BT4479Leaf', ?HELPER, [], 'BT4479Root', false),
                ?assertNot(M:chain_has_user_new0('BT4479Leaf')),
                ?assertNot(M:chain_has_user_new0('BT4479Root')),
                %% The class's own fact is not part of the chain answer.
                ok = beamtalk_test_class_row:put_facts('BT4479Leaf', #{
                    defines_user_class_new0 => true
                }),
                ?assertNot(M:chain_has_user_new0('BT4479Leaf')),
                %% An ancestor's user `new`.
                ok = beamtalk_test_class_row:put_facts('BT4479Root', #{
                    defines_user_class_new0 => true
                }),
                ?assert(M:chain_has_user_new0('BT4479Leaf')),
                %% A missing fact (older module, dynamic class) reads as none.
                ok = beamtalk_test_class_row:put_facts('BT4479Root', #{
                    defines_user_class_new0 => undefined
                }),
                ?assertEqual(unknown, M:lookup_defines_user_class_new0('BT4479Root')),
                ?assertNot(M:chain_has_user_new0('BT4479Leaf')),
                %% A missing ancestor row, no row at all.
                ok = beamtalk_test_class_row:insert(
                    'BT4479Orphan', ?HELPER, [], 'BT4479NoSuchClass', false
                ),
                ?assertNot(M:chain_has_user_new0('BT4479Orphan')),
                ?assertNot(M:chain_has_user_new0('BT4479NeverRegistered')),
                %% A hierarchy cycle.
                ok = beamtalk_test_class_row:insert('BT4479CycA', ?HELPER, [], 'BT4479CycB', false),
                ok = beamtalk_test_class_row:insert('BT4479CycB', ?HELPER, [], 'BT4479CycA', false),
                ok = beamtalk_test_class_row:put_facts('BT4479CycA', #{
                    defines_user_class_new0 => false
                }),
                ok = beamtalk_test_class_row:put_facts('BT4479CycB', #{
                    defines_user_class_new0 => false
                }),
                ?assertNot(M:chain_has_user_new0('BT4479CycA'))
            after
                [beamtalk_test_class_row:delete(N) || N <- Names]
            end
        end}
    ]}.

static_new_key_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"a static new key is installed while the dynamic path builds in the caller", fun() ->
            Name = 'BT4409StaticNew',
            Class = beamtalk_test_class:start(Name, class_info(#{direct_constructors => [new]})),
            try
                Ref = {?BT_CLASS_OBJECT_TAG, Name},
                ?assertEqual(Ref, ctor_target(Name)),
                ?assertEqual(Ref, ctor_key_value(Name))
            after
                beamtalk_test_class:stop(Class)
            end
        end},
        {"a runtime new fun erases the key and is honoured", fun() ->
            Name = 'BT4409FunNew',
            Class = beamtalk_test_class:start(Name, class_info(#{direct_constructors => [new]})),
            try
                ?assertNotEqual(false, ctor_target(Name)),
                ok = beamtalk_test_class_row:reload_class_fun(Class, new, fun(_Self) -> from_fun end),
                ?assertEqual(false, ctor_key_value(Name)),
                ?assertEqual(false, ctor_target(Name)),
                ?assertEqual(from_fun, beamtalk_class_dispatch:class_send(Class, new, []))
            after
                beamtalk_test_class:stop(Class)
            end
        end},
        {"a reload dropping new from the baked set erases the key", fun() ->
            Name = 'BT4409ReloadNew',
            Class = beamtalk_test_class:start(Name, class_info(?OWN_NEW([new]))),
            try
                ?assertNotEqual(false, ctor_target(Name)),
                ok = reload_with(Name, ?HELPER, ?OWN_NEW([])),
                ?assertEqual(false, ctor_key_value(Name)),
                ?assertEqual(false, ctor_target(Name)),
                ?assertEqual(
                    owner('BT4409ReloadNew'), beamtalk_class_dispatch:class_send(Class, new, [])
                )
            after
                beamtalk_test_class:stop(Class)
            end
        end},
        {"a static new install racing a reload's key erase cannot survive it", fun() ->
            %% A call site's miss path that runs right after any erase of this
            %% class's keys re-derives from what is visible then. If the
            %% memoised constructor verdict were flushed only after the erase,
            %% that install would read the old `[new]` verdict and the key
            %% would outlive the reload.
            Name = 'BT4409RaceNew',
            Class = beamtalk_test_class:start(Name, class_info(?OWN_NEW([new]))),
            meck:new(beamtalk_class_shadow_flags, [passthrough, no_link]),
            meck:expect(beamtalk_class_shadow_flags, invalidate, fun(N) ->
                Result = meck:passthrough([N]),
                N =:= Name andalso ctor_target(Name),
                Result
            end),
            try
                ?assertNotEqual(false, ctor_target(Name)),
                ok = reload_with(Name, ?HELPER, ?OWN_NEW([])),
                ?assertEqual(false, ctor_key_value(Name)),
                ?assertEqual(
                    owner('BT4409RaceNew'), beamtalk_class_dispatch:class_send(Class, new, [])
                )
            after
                meck:unload(beamtalk_class_shadow_flags),
                beamtalk_test_class:stop(Class)
            end
        end},
        {"a static new: key follows the look-up of new:, own and inherited", fun() ->
            NoUserNew = #{defines_user_class_new0 => false, defines_user_class_new1 => false},
            Parent = beamtalk_test_class:start('BT7082Parent', class_info(NoUserNew)),
            Child = start_subclass('BT7082Child', 'BT7082Parent', NoUserNew),
            Key = {?HELPER, 'new:', beamtalk_class_registry:class_object_tag(Child)},
            Target = fun() ->
                beamtalk_class_shadow_flags:static_call_target(Key, Child, 'new:', 1)
            end,
            Installed = fun() -> beamtalk_class_shadow_flags:static_call_key_value(Key) end,
            Ref = beamtalk_class_object:new(Child),
            Warm = fun() ->
                ?assertEqual(Ref, Target()),
                ?assertEqual(Ref, Installed())
            end,
            Gone = fun() ->
                ?assertEqual(false, Installed()),
                ?assertEqual(false, Target())
            end,
            try
                Warm(),
                %% An ancestor gets a `new:`, by a reload and at run time, and loses it.
                ok = reload_with(Parent, ?NEW1_HELPER, NoUserNew#{
                    class_method_info => ?USER_NEW1, defines_user_class_new1 => true
                }),
                Gone(),
                ok = reload_with(Parent, ?HELPER, NoUserNew),
                Warm(),
                ok = beamtalk_test_class_row:install_class_fun(
                    Parent, 'new:', fun(_Self, Init) -> Init end
                ),
                Gone(),
                removed = beamtalk_object_class:remove_class_method(Parent, 'new:'),
                Warm(),
                %% The class becomes abstract, and is not any more.
                ok = beamtalk_test_class_row:put_facts(Child, #{is_abstract => true}),
                Gone(),
                ok = beamtalk_test_class_row:put_facts(Child, #{is_abstract => false}),
                Warm(),
                %% What its own `class new` answers need not be a map.
                ok = reload_with(Child, ?HELPER, (?OWN_NEW([new]))#{
                    defines_user_class_new1 => false
                }),
                Gone()
            after
                [beamtalk_test_class:stop(Name) || Name <- [Child, Parent]]
            end
        end},
        {"a key naming another module or an unregistered class is declined", fun() ->
            Name = 'BT4409OtherMod',
            Class = beamtalk_test_class:start(Name, class_info(#{direct_constructors => [new]})),
            Tag = beamtalk_class_registry:class_object_tag(Name),
            try
                ?assertEqual(
                    false,
                    beamtalk_class_shadow_flags:static_call_target(
                        {?NEW1_HELPER, new, Tag}, Name, new, 0
                    )
                ),
                ?assertEqual(
                    false,
                    beamtalk_class_shadow_flags:static_call_target(
                        ctor_key('BT4409Unregistered'), 'BT4409Unregistered', new, 0
                    )
                )
            after
                beamtalk_test_class:stop(Class)
            end
        end}
    ]}.

%%====================================================================
%% BT-4132: indirect Value subclasses carry direct-construction verdicts
%%====================================================================

indirect_value_subclass_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"an indirect subclass is named when its ancestor gains new:, and routes new: to it",
            fun() ->
                %% Mid is the `Value subclass:`; Leaf is an indirect Value
                %% subclass whose verdicts BT-4132 bakes (`new` and `new:`).
                Mid = start_subclass('BT4132Mid', 'Value', #{
                    direct_constructors => [new, 'new:'], defines_user_class_new1 => false
                }),
                Leaf = start_subclass('BT4132Leaf', 'BT4132Mid', #{
                    direct_constructors => [new, 'new:'], defines_user_class_new1 => false
                }),
                try
                    ?assertEqual(
                        allocator, beamtalk_class_dispatch:constructor_answer('BT4132Leaf', 'new:')
                    ),
                    ?assertEqual(
                        {self(), #{a => 1}},
                        beamtalk_class_dispatch:class_send(Leaf, 'new:', [#{a => 1}])
                    ),
                    Warnings = stale_warnings(stale_direct_constructors, fun() ->
                        ok = reload_with('BT4132Mid', ?NEW1_HELPER, #{
                            class_method_info => ?USER_NEW1,
                            direct_constructors => [new],
                            defines_user_class_new1 => true
                        })
                    end),
                    ?assertMatch(
                        [#{class := 'BT4132Mid', stale_direct_constructors := ['BT4132Leaf']}],
                        Warnings
                    ),
                    %% The guard (BT-4409) makes the warning informational:
                    %% the loaded Leaf's dynamic `new:` already routes through
                    %% Mid's user `new:` in Leaf's owner.
                    ?assertEqual(
                        user, beamtalk_class_dispatch:constructor_answer('BT4132Leaf', 'new:')
                    ),
                    ?assertEqual(
                        error,
                        beamtalk_class_dispatch:lookup_direct_constructor('BT4132Leaf', 'new:', [
                            #{a => 1}
                        ])
                    ),
                    ?assertEqual(
                        {ancestor_new1, owner('BT4132Leaf'), #{a => 1}},
                        beamtalk_class_dispatch:class_send(Leaf, 'new:', [#{a => 1}])
                    ),
                    %% `new/0` is its own override slot: Leaf's `new` stays direct.
                    ?assertEqual(self(), beamtalk_class_dispatch:class_send(Leaf, new, []))
                after
                    [beamtalk_test_class:stop(Name) || Name <- [Leaf, Mid]]
                end
            end},
        {"the compiled stdlib publishes the facts that let Bag's dynamic new: build in the caller",
            fun() ->
                %% Over the real compiled stdlib chain, not a fixture: if
                %% ProtoObject/Object/Value stop publishing
                %% `defines_user_class_new1 => false`, or Bag (an indirect
                %% Value, `Collection(E) subclass:`) loses its anchor, the
                %% dynamic `new:` fast path is silently gone.
                [
                    ?assertEqual(
                        false, beamtalk_class_metadata:lookup_defines_user_class_new1(C), C
                    )
                 || C <- ['ProtoObject', 'Object', 'Value', 'Collection', 'Bag']
                ],
                ?assertEqual(
                    [new, 'new:'], beamtalk_class_metadata:lookup_direct_constructors('Bag')
                ),
                ?assertEqual(
                    allocator, beamtalk_class_dispatch:constructor_answer('Bag', 'new:')
                ),
                {module, BagMod} = code:ensure_loaded('bt@stdlib@bag'),
                ?assertEqual(
                    {ok, BagMod},
                    beamtalk_class_dispatch:lookup_direct_constructor('Bag', 'new:', [#{}])
                ),
                ?assertEqual(
                    {ok, BagMod}, beamtalk_class_dispatch:lookup_direct_constructor('Bag', new, [])
                ),
                %% Set defines a user `class new:` (stdlib/src/set.bt): its
                %% own fact is true and its baked set keeps `new` only.
                ?assert(beamtalk_class_metadata:lookup_defines_user_class_new1('Set')),
                ?assertEqual([new], beamtalk_class_metadata:lookup_direct_constructors('Set')),
                ?assertEqual(
                    error, beamtalk_class_dispatch:lookup_direct_constructor('Set', 'new:', [#{}])
                ),
                %% Abstract Collection bakes nothing.
                ?assertEqual([], beamtalk_class_metadata:lookup_direct_constructors('Collection'))
            end}
    ]}.

%% BT-4464: a stdlib class whose own explicit `class new` is a plain FFI
%% forward (or `self delegate` on a `native:` class) bakes `new` into its
%% `direct_constructors`, so `X new` builds in the caller. Over the real compiled stdlib.
explicit_class_new_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {atom_to_list(Class) ++ " new builds in the caller", fun() ->
            assert_new_in_caller(Class, Module, Check)
        end}
     || {Class, Module, Check} <- [
            %% A fresh reference each time, not one cached value.
            {'Reference', 'bt@stdlib@reference', fun(R) ->
                is_reference(R) andalso R =/= erlang:get(bt4464_last_ref) andalso
                    erlang:put(bt4464_last_ref, R) =/= R
            end},
            {'Random', 'bt@stdlib@random', fun(#{'$beamtalk_class' := C}) -> C =:= 'Random' end},
            {'Queue', 'bt@stdlib@queue', fun(#{'$beamtalk_class' := C}) -> C =:= 'Queue' end}
            %% `Announcer` is not here (BT-4479): its `class new` passes
            %% `self` to the FFI so a subclass's instances carry the
            %% subclass name. That is not a literal-argument FFI forward, so
            %% it takes the owner like any other explicit `new`.
        ]
    ]}.

%% BT-4475: a stdlib class whose own explicit `class new:` forwards to one of
%% its own in-caller class methods (`self withAll: elements`) publishes no
%% `new:` among its process-bound selectors, so `X new: aList` runs that
%% class method in the caller.
explicit_class_new1_test_() ->
    {setup, fun setup/0, fun(_) -> ok end,
        [
            {atom_to_list(Class) ++ " new: builds in the caller", fun() ->
                assert_new1_in_caller(Class, Module, Check)
            end}
         || {Class, Module, Check} <- [
                {'List', 'bt@stdlib@list', fun(R) -> R =:= [1, 2] end},
                {'Tuple', 'bt@stdlib@tuple', fun(R) -> R =:= {1, 2} end},
                {'Set', 'bt@stdlib@set', fun(R) ->
                    beamtalk_primitive:class_of(R) =:= 'Set' andalso
                        beamtalk_primitive:send(R, size, []) =:= 2
                end},
                {'Array', 'bt@stdlib@array', fun(R) ->
                    beamtalk_primitive:class_of(R) =:= 'Array' andalso
                        beamtalk_primitive:send(R, size, []) =:= 2
                end}
            ]
        ] ++
            [
                %% `AtomicCounter new:` is `self delegate` to a function on the
                %% compiler's safe table: a counter belongs to the runtime, not
                %% to the process that creates it (ADR 0167 section 4).
                {"AtomicCounter new: runs in the caller", fun() ->
                    {module, _} = code:ensure_loaded('bt@stdlib@atomic_counter'),
                    {ok, Bound} =
                        beamtalk_class_metadata:lookup_process_bound_selectors('AtomicCounter'),
                    ?assertNot(lists:member('new:', Bound)),
                    ?assertNotEqual(
                        decline, beamtalk_class_dispatch:in_caller_owner('AtomicCounter', 'new:')
                    )
                end},
                %% The in-caller path raises what the forwarded method raises,
                %% exactly as `beamtalk_class_constructor` does.
                {"new: with a bad argument answers or raises exactly what withAll: does", fun() ->
                    Outcomes = [
                        {Class, outcome(Class, 'new:', [42]), outcome(Class, 'withAll:', [42])}
                     || Class <- ['List', 'Set', 'Array', 'Tuple']
                    ],
                    [
                        ?assertEqual({Class, WithAll}, {Class, New})
                     || {Class, New, WithAll} <- Outcomes
                    ],
                    %% At least one of them raises, so the error path is covered.
                    ?assert(
                        lists:any(fun({_, New, _}) -> element(1, New) =/= returned end, Outcomes)
                    )
                end}
            ]}.

%% What a class-side send answers, or the class and kind of what it raises.
outcome(Class, Selector, Args) ->
    try beamtalk_class_dispatch:class_send(Class, Selector, Args) of
        V -> {returned, V}
    catch
        Kind:#{error := #beamtalk_error{kind = ErrKind}} -> {Kind, ErrKind};
        Kind:Reason -> {Kind, Reason}
    end.

assert_new1_in_caller(Class, Module, Check) ->
    {module, Module} = code:ensure_loaded(Module),
    {ok, Bound} = beamtalk_class_metadata:lookup_process_bound_selectors(Class),
    ?assertNot(lists:member('new:', Bound)),
    ?assertMatch(
        {owner, Class, _, Module, Class, Module, 'class_new:'},
        beamtalk_class_dispatch:in_caller_owner(Class, 'new:')
    ),
    Results = [
        beamtalk_class_dispatch:class_send(Class, 'new:', [[1, 2]])
     || _ <- lists:seq(1, 100)
    ],
    ?assert(lists:all(Check, Results)).

assert_new_in_caller(Class, Module, Check) ->
    {module, Module} = code:ensure_loaded(Module),
    ?assertEqual([new], beamtalk_class_metadata:lookup_direct_constructors(Class)),
    ?assertEqual({ok, Module}, beamtalk_class_dispatch:lookup_direct_constructor(Class, new, [])),
    Results = [beamtalk_class_dispatch:class_send(Class, new, []) || _ <- lists:seq(1, 100)],
    ?assert(lists:all(Check, Results)).
