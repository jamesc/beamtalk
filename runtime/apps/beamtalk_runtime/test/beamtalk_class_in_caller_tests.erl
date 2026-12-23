%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_in_caller_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
ADR 0142 Phase 1b (BT-4300), ADR 0153 Phase 3a (BT-5158): a dynamic class
send (`beamtalk_class_dispatch:class_send/3`) to a class that nothing shadows
runs the class method in the caller, resolved through the
`[ClassName | Selector]` owner memo. Class variables, in the class
or its chain, are no input. Each decline (a process-bound selector, a
class-side extension) keeps the class
process. An error has the same value on both paths.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

-define(HELPER, beamtalk_class_dispatch_test_helper).

-define(METHODS, #{
    testSelf => #{arity => 0},
    testClassSelf => #{arity => 0},
    testRaise => #{arity => 0},
    testSignal => #{arity => 0},
    testDnu => #{arity => 0},
    testInternalUndef => #{arity => 0},
    testScriptExit => #{arity => 0},
    testNlrThrow => #{arity => 0},
    'testWith:' => #{arity => 1},
    'run:' => #{arity => 1}
}).

%% The process-bound list a compiled class carries (ADR 0142 §1 rule 3), here as a build
%% before ADR 0167 §3 wrote it: only `run:` matters, which such a class keeps process-bound.
-define(META, #{process_bound_class_selectors => ['run:', runAll, new, spawn]}).

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    ok.

class_info(Superclass, Methods) ->
    #{
        superclass => Superclass,
        module => ?HELPER,
        class_methods => Methods,
        meta => ?META
    }.

tag(Name) -> beamtalk_class_registry:class_object_tag(Name).

send(Receiver, Selector, Args) -> beamtalk_class_dispatch:class_send(Receiver, Selector, Args).

%% The outcome of a send, comparable across paths.
outcome(Receiver, Selector) ->
    try send(Receiver, Selector, []) of
        V -> {returned, V}
    catch
        Class:Reason -> {Class, strip_stacktrace(Reason)}
    end.

strip_stacktrace(#{} = Wrapped) -> maps:remove(raw_stacktrace, Wrapped);
strip_stacktrace(Other) -> Other.

with_class(Name, Superclass, Fun) ->
    Name = beamtalk_test_class:start(Name, class_info(Superclass, ?METHODS)),
    try
        Fun(Name)
    after
        beamtalk_test_class:stop_graceful(Name)
    end.

in_caller_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"a stateless class's method runs in the caller", fun() ->
            with_class('Bt4300Stateless', none, fun(Receiver) ->
                ?assertEqual(self(), send(Receiver, testSelf, [])),
                ?assertEqual({with_arg, 7}, send(Receiver, 'testWith:', [7])),
                %% Memoised under the class's name, with the defining
                %% class's tag: the key of its derived flag (BT-5267).
                ?assertMatch(
                    {owner, 'Bt4300Stateless', _, ?HELPER, 'Bt4300Stateless', ?HELPER,
                        class_testSelf, 'Bt4300Stateless class'},
                    memo_entry(Receiver, testSelf)
                )
            end)
        end},
        {"the method receives the real class reference as ClassSelf", fun() ->
            with_class('Bt4300ClassSelf', none, fun(Receiver) ->
                ?assertEqual(
                    {?BT_CLASS_OBJECT_TAG, 'Bt4300ClassSelf'},
                    send(Receiver, testClassSelf, [])
                )
            end)
        end},
        {"class-variable defaults no longer keep the class process (ADR 0153)", fun() ->
            with_class('Bt5158Stateful', none, fun(Receiver) ->
                ?assertEqual(self(), send(Receiver, testSelf, [])),
                ?assertMatch({owner, 'Bt5158Stateful', _, _, _, _, _}, memo(Receiver, testSelf))
            end)
        end},
        {"a subclass of a class with class-variable defaults runs in the caller", fun() ->
            with_class('Bt5158Parent', none, fun(_Parent) ->
                Child = beamtalk_test_class:start(
                    'Bt5158Child', class_info('Bt5158Parent', #{})
                ),
                try
                    ?assertEqual(self(), send(Child, testSelf, []))
                after
                    beamtalk_test_class:stop_graceful(Child)
                end
            end)
        end},
        {"an inherited method of a stateless chain runs in the caller", fun() ->
            with_class('Bt4300Root', none, fun(_Root) ->
                Leaf = beamtalk_test_class:start('Bt4300Leaf', class_info('Bt4300Root', #{})),
                try
                    ?assertEqual(self(), send(Leaf, testSelf, [])),
                    %% `self` is the receiving subclass.
                    ?assertMatch(
                        {?BT_CLASS_OBJECT_TAG, 'Bt4300Leaf'},
                        send(Leaf, testClassSelf, [])
                    )
                after
                    beamtalk_test_class:stop_graceful(Leaf)
                end
            end)
        end},
        {"a listed selector has no owner in the memo", fun() ->
            with_class('Bt4300Bound', none, fun(Receiver) ->
                Fun = fun() -> self() end,
                %% The helper does not export 'class_run:'.
                ?assertMatch({error, _}, outcome_with(Receiver, 'run:', [Fun])),
                ?assertEqual(
                    decline,
                    memo_entry(Receiver, 'run:')
                )
            end)
        end},
        {"an instance-field reflection selector a class does not define is DNU", fun() ->
            with_class('Bt4300Reflect', none, fun(Receiver) ->
                %% ADR 0153 decision 7 (BT-5155): a class has no fields; no
                %% class method answers it, so the owner memo's verdict is the
                %% `Class` chain (BT-6237: not `decline`, which is for a listed
                %% selector) and the `Class` protocol
                %% fallthrough refuses it.
                ?assertBtError(does_not_understand, send(Receiver, 'hasField:', [count])),
                ?assertEqual(
                    {class_chain, 'Bt4300Reflect'},
                    memo_entry(Receiver, 'hasField:')
                )
            end)
        end},
        {"every error has the value it has without a memoised owner", fun() ->
            %% Both paths log the failing method; keep the test output quiet.
            #{level := Level} = logger:get_primary_config(),
            ok = logger:set_primary_config(level, none),
            try
                errors_match()
            after
                logger:set_primary_config(level, Level)
            end
        end}
    ]}.

errors_match() ->
    with_class('Bt4300Errors', none, fun(Receiver) ->
        Selectors = [
            testRaise, testSignal, testDnu, testInternalUndef, testScriptExit, testNlrThrow
        ],
        InCaller = [outcome(Receiver, S) || S <- Selectors],
        %% Listed as process-bound the selectors have no owner in the memo, so the same
        %% sends take the other route to the method, in the caller too (BT-6714).
        ok = beamtalk_test_class_row:put_facts('Bt4300Errors', #{
            process_bound_selectors => [testSelf | Selectors]
        }),
        ?assertEqual(self(), send(Receiver, testSelf, [])),
        ?assertEqual(decline, memo(Receiver, testSelf)),
        ?assertEqual(InCaller, [outcome(Receiver, S) || S <- Selectors])
    end).

%% ADR 0153 §5 (BT-5161): a class method that is an ADR 0084 runtime fun runs
%% in the caller, like any other class method, unless its selector is
%% process-bound.
runtime_fun_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"a ClassBuilder class's own fun, shadowing nothing, runs in the caller", fun() ->
            with_builder_class(
                'Bt5161Builder',
                'Object',
                #{
                    whereAmI => fun(_Self) -> self() end,
                    'echo:' => fun(Self, X) -> {Self, X} end,
                    'run:' => fun(_Self, _X) -> self() end,
                    'spawnAs:' => fun(_Self, _X) -> self() end,
                    'startLink:' => fun(_Self, _X) -> self() end
                },
                fun(Receiver) ->
                    ?assertEqual(self(), send(Receiver, whereAmI, [])),
                    ?assertEqual(self(), send(Receiver, 'run:', [x])),
                    %% Only `Actor`'s own `spawnAs:` has a route of its own.
                    ?assertEqual(self(), send(Receiver, 'spawnAs:', [x])),
                    ?assertMatch(
                        {owner, 'Bt5161Builder', _, 'Bt5161Builder', 'Bt5161Builder', _, _},
                        memo(Receiver, whereAmI)
                    ),
                    %% `self` is the class's real reference.
                    ?assertMatch(
                        {{?BT_CLASS_OBJECT_TAG, 'Bt5161Builder'}, 3},
                        send(Receiver, 'echo:', [3])
                    ),
                    %% A constructor's fun runs in the class's constructor owner.
                    Owner = send(Receiver, 'startLink:', [x]),
                    ?assertEqual({ok, Owner}, beamtalk_constructor_owner:lookup('Bt5161Builder')),
                    ?assertEqual(decline, memo(Receiver, 'startLink:'))
                end
            )
        end},
        {"a fun that replaces a proven constructor runs in the constructor owner", fun() ->
            %% The compiled class's list leaves `new:` out because its method is proven to
            %% create nothing (ADR 0167 §4). The class the builder puts in its place has no
            %% list of its own and takes its ancestors', which name every constructor.
            Class = 'CheckedConstructor',
            Module = 'bt@checked_constructor',
            ok = beamtalk_test_class:ensure_fixture_loaded(Class, Module),
            ?assertEqual([1], send(Class, 'new:', [[1]])),
            ?assertMatch({owner, Class, _, Module, Class, Module, _}, memo(Class, 'new:')),
            try
                {ok, _} = beamtalk_class_builder:register(#{
                    className => Class,
                    superclassRef => 'Object',
                    fieldSpecs => #{},
                    methodSpecs => #{},
                    classMethods => #{'new:' => fun(_Self, _Items) -> self() end}
                }),
                Owner = send(Class, 'new:', [[]]),
                ?assertNotEqual(self(), Owner),
                ?assertEqual({ok, Owner}, beamtalk_constructor_owner:lookup(Class))
            after
                ok = beamtalk_test_class:stop(Class)
            end
        end},
        {"self new in a ClassBuilder fun builds with the class's field defaults", fun() ->
            %% The fun runs in the caller, which has none of the class
            %% process's dictionary: the class's own defaults come from its
            %% metadata row. `Make` is what codegen emits for `self new`.
            Make = fun({?BT_CLASS_OBJECT_TAG, ClassName}) ->
                Module = beamtalk_class_instantiation:resolve_module_or_raise(ClassName, 'new'),
                {self(), beamtalk_class_instantiation:class_self_new(ClassName, Module, [])}
            end,
            {ok, Pid} = beamtalk_class_builder:register(#{
                className => 'Bt5161SelfNew',
                superclassRef => 'Object',
                fieldSpecs => #{a => 7},
                methodSpecs => #{},
                classMethods => #{make => Make}
            }),
            try
                Me = self(),
                %% Warm the owner memo, then suspend the class process: the
                %% in-caller `self new` must not need it (the defaults come
                %% from the metadata row, not a call that a busy class would
                %% time out into an instance without them).
                {Me, _} = send('Bt5161SelfNew', make, []),
                ok = sys:suspend(Pid),
                try
                    {Me, Instance} = send('Bt5161SelfNew', make, []),
                    ?assertEqual(7, maps:get(a, Instance))
                after
                    sys:resume(Pid)
                end
            after
                beamtalk_test_class:stop('Bt5161SelfNew')
            end
        end},
        {"self new inherits a busy ClassBuilder ancestor's field defaults", fun() ->
            %% Inherited module-less defaults come from the ancestor's row
            %% too: suspending the ancestor neither stalls the send nor drops
            %% its defaults.
            Make = fun({?BT_CLASS_OBJECT_TAG, ClassName}) ->
                Module = beamtalk_class_instantiation:resolve_module_or_raise(ClassName, 'new'),
                beamtalk_class_instantiation:class_self_new(ClassName, Module, [])
            end,
            {ok, Parent} = beamtalk_class_builder:register(#{
                className => 'Bt5161DefaultsParent',
                superclassRef => 'Object',
                fieldSpecs => #{p => 10, shared => 1},
                methodSpecs => #{}
            }),
            try
                with_builder_class_fields(
                    'Bt5161DefaultsChild',
                    'Bt5161DefaultsParent',
                    #{c => 20, shared => 2},
                    #{make => Make},
                    fun(Child) ->
                        ok = sys:suspend(Parent),
                        ChildPid = beamtalk_class_registry:whereis_class(Child),
                        ok = sys:suspend(ChildPid),
                        try
                            Instance = send(Child, make, []),
                            ?assertEqual(
                                {10, 20, 2},
                                {
                                    maps:get(p, Instance),
                                    maps:get(c, Instance),
                                    maps:get(shared, Instance)
                                }
                            )
                        after
                            sys:resume(ChildPid),
                            sys:resume(Parent)
                        end
                    end
                )
            after
                beamtalk_test_class:stop(Parent)
            end
        end},
        {"is_module_less/1 names ClassBuilder classes only", fun() ->
            with_builder_class('Bt5161ModuleLess', 'Object', #{}, fun(_Receiver) ->
                ?assert(beamtalk_class_metadata:is_module_less('Bt5161ModuleLess'))
            end),
            with_class('Bt5161Compiled', none, fun(_Receiver) ->
                ?assertNot(beamtalk_class_metadata:is_module_less('Bt5161Compiled'))
            end),
            ?assertNot(beamtalk_class_metadata:is_module_less('Bt5161NoSuchClass'))
        end},
        {"a module-less subclass runs its ancestor's fun in the caller", fun() ->
            with_builder_class(
                'Bt5161BuilderRoot',
                'Object',
                #{whereAmI => fun(_Self) -> self() end},
                fun(_Root) ->
                    with_builder_class(
                        'Bt5161BuilderLeaf',
                        'Bt5161BuilderRoot',
                        #{},
                        fun(Leaf) -> ?assertEqual(self(), send(Leaf, whereAmI, [])) end
                    )
                end
            )
        end},
        {"a module-less class keeps every selector any ancestor lists as process-bound", fun() ->
            %% BT-4475's own-class `new:` exemption is not inherited: a
            %% compiled parent whose list leaves `new:` out does not take
            %% it out for a ClassBuilder subclass, because `Object` lists it.
            Root = beamtalk_test_class:start('Bt5161NoNew1Root', #{
                superclass => 'Object',
                module => ?HELPER,
                class_methods => #{testSelf => #{arity => 0}},
                meta => #{process_bound_class_selectors => [new]}
            }),
            try
                with_builder_class(
                    'Bt5161NoNew1Leaf',
                    'Bt5161NoNew1Root',
                    #{'new:' => fun(_Self, _X) -> self() end},
                    fun(Leaf) ->
                        Owner = send(Leaf, 'new:', [#{}]),
                        ?assertEqual(
                            {ok, Owner}, beamtalk_constructor_owner:lookup('Bt5161NoNew1Leaf')
                        ),
                        ?assertEqual(decline, memo(Leaf, 'new:')),
                        %% The parent's compiled method runs in the caller.
                        ?assertEqual(self(), send(Leaf, testSelf, []))
                    end
                )
            after
                beamtalk_test_class:stop_graceful(Root)
            end
        end},
        {"re-registering a ClassBuilder class never hides a fun it keeps", fun() ->
            %% The reload seeds the incoming funs before dropping stale ones,
            %% so a caller looping on a selector defined before and after
            %% never sees it missing (a `does_not_understand`).
            Methods = #{whereAmI => fun(_Self) -> self() end},
            with_builder_class('Bt5161Reregister', 'Object', Methods, fun(Receiver) ->
                Self = self(),
                Looper = spawn_link(fun() -> loop_in_caller(Receiver, Self, 0) end),
                ?awaitMessage({looping, Looper}),
                lists:foreach(
                    fun(_) ->
                        {ok, _} = beamtalk_class_builder:register(#{
                            className => 'Bt5161Reregister',
                            superclassRef => 'Object',
                            fieldSpecs => #{},
                            methodSpecs => #{},
                            classMethods => Methods
                        })
                    end,
                    lists:seq(1, 200)
                ),
                Looper ! stop,
                ?awaitMessage({stopped, Looper})
            end)
        end},
        {"a fun shadowing a compiled method runs in the caller; no static key binds it", fun() ->
            with_class('Bt5161Shadow', none, fun(Receiver) ->
                Tag = tag('Bt5161Shadow'),
                Key = {?HELPER, class_testSelf, Tag},
                Target = fun() ->
                    beamtalk_class_shadow_flags:static_call_target(
                        Key, 'Bt5161Shadow', testSelf, 1
                    )
                end,
                %% Unshadowed: the static key binds the compiled function.
                ?assertMatch({?BT_CLASS_OBJECT_TAG, _}, Target()),
                ?assertMatch(
                    {?BT_CLASS_OBJECT_TAG, _},
                    beamtalk_class_shadow_flags:static_call_key_value(Key)
                ),
                ok = beamtalk_test_class_row:install_class_fun(
                    Receiver, testSelf, fun(_Self) -> {from_fun, self()} end
                ),
                %% The fun answers, in the caller.
                ?assertEqual({from_fun, self()}, send(Receiver, testSelf, [])),
                ?assertMatch(
                    {owner, 'Bt5161Shadow', _, _, 'Bt5161Shadow', _, _}, memo(Receiver, testSelf)
                ),
                %% The install erased the key, and none may bind the
                %% compiled function while the fun shadows it.
                ?assertEqual(false, beamtalk_class_shadow_flags:static_call_key_value(Key)),
                ?assertEqual(false, Target()),
                ?assertEqual(false, beamtalk_class_shadow_flags:static_call_key_value(Key)),
                ?assertNot(beamtalk_class_shadow_flags:direct_call_ok(Tag, 'Bt5161Shadow')),
                %% Removing the fun brings the compiled method back.
                removed = beamtalk_object_class:remove_class_method(Receiver, testSelf),
                ?assertEqual(self(), send(Receiver, testSelf, [])),
                ?assertMatch({?BT_CLASS_OBJECT_TAG, _}, Target())
            end)
        end},
        {"a fun installed while a caller loops is seen once installed, in the caller", fun() ->
            with_class('Bt5161Loop', none, fun(Receiver) ->
                Self = self(),
                Looper = spawn_link(fun() -> loop_until_fun(Receiver, Self, 0) end),
                ?awaitMessage({looping, Looper}),
                ok = beamtalk_test_class_row:install_class_fun(
                    Receiver, testSelf, fun(_Self) -> {from_fun, self()} end
                ),
                %% Every send after the first that saw the fun sees it too,
                %% and runs in the looping process.
                ?awaitMessage({saw_fun, Looper, Looper, 100})
            end)
        end}
    ]}.

%% Send `testSelf` until the fun answers, then 99 more, each of which must be
%% the fun run in this process. Reports how many fun answers it saw.
loop_until_fun(Receiver, Parent, 0) ->
    Me = self(),
    case send(Receiver, testSelf, []) of
        Me ->
            Parent ! {looping, Me},
            spin_until_fun(Receiver, Parent);
        Other ->
            exit({unexpected, Other})
    end.

spin_until_fun(Receiver, Parent) ->
    Me = self(),
    case send(Receiver, testSelf, []) of
        Me -> spin_until_fun(Receiver, Parent);
        {from_fun, Runner} -> after_fun(Receiver, Parent, Runner, 1);
        Other -> exit({unexpected, Other})
    end.

after_fun(_Receiver, Parent, Runner, 100) ->
    Parent ! {saw_fun, Runner, self(), 100};
after_fun(Receiver, Parent, Runner, N) ->
    case send(Receiver, testSelf, []) of
        {from_fun, Runner} -> after_fun(Receiver, Parent, Runner, N + 1);
        Other -> exit({unexpected, Other})
    end.

%% Send `whereAmI` until told to stop; every answer must be this process.
loop_in_caller(Receiver, Parent, N) ->
    Me = self(),
    case send(Receiver, whereAmI, []) of
        Me -> ok;
        Other -> exit({unexpected, Other})
    end,
    case N of
        0 -> Parent ! {looping, Me};
        _ -> ok
    end,
    receive
        stop -> Parent ! {stopped, Me}
    after 0 -> loop_in_caller(Receiver, Parent, N + 1)
    end.

%% Register a module-less class through `ClassBuilder`'s backing
%% (`beamtalk_class_builder:register/1`) with `ClassMethods` as its runtime
%% class-method funs, run `Fun(Name)`, and remove it.
with_builder_class(Name, Superclass, ClassMethods, Fun) ->
    with_builder_class_fields(Name, Superclass, #{}, ClassMethods, Fun).

%% `with_builder_class/4` with `Fields` as the class's field defaults.
with_builder_class_fields(Name, Superclass, Fields, ClassMethods, Fun) ->
    {ok, _} = beamtalk_class_builder:register(#{
        className => Name,
        superclassRef => Superclass,
        fieldSpecs => Fields,
        methodSpecs => #{},
        classMethods => ClassMethods
    }),
    try
        Fun(Name)
    after
        beamtalk_test_class:stop(Name)
    end.

%% Waits until `Base`'s metadata row is gone (a stand-in install's wait).
wait_until_row_gone(Base) ->
    beamtalk_test_wait:until(fun() ->
        beamtalk_class_metadata:lookup_superclass(Base) =:= not_found
    end).

outcome_with(Receiver, Selector, Args) ->
    try send(Receiver, Selector, Args) of
        V -> {returned, V}
    catch
        Class:Reason -> {Class, Reason}
    end.

%% ADR 0142 §2 (BT-4301), ADR 0153 §5: the guard of every static class-side
%% direct call, `beamtalk_class_shadow_flags:direct_call_ok/2`, has no
%% class-variable or chain input; only readiness and shadows count.
static_guard_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"the guard holds whatever an ancestor's class-variable defaults", fun() ->
            with_class('Bt4301Root', none, fun(_Root) ->
                Leaf = beamtalk_test_class:start('Bt4301Leaf', class_info('Bt4301Root', #{})),
                try
                    ?assert(
                        beamtalk_class_shadow_flags:direct_call_ok(tag('Bt4301Leaf'), 'Bt4301Leaf')
                    )
                after
                    beamtalk_test_class:stop_graceful(Leaf)
                end
            end),
            with_class('Bt4301StatefulRoot', none, fun(_Root) ->
                Leaf = beamtalk_test_class:start(
                    'Bt4301StatefulLeaf', class_info('Bt4301StatefulRoot', #{})
                ),
                try
                    ?assert(
                        beamtalk_class_shadow_flags:direct_call_ok(
                            tag('Bt4301StatefulLeaf'), 'Bt4301StatefulLeaf'
                        )
                    )
                after
                    beamtalk_test_class:stop_graceful(Leaf)
                end
            end)
        end},
        {"re-parenting erases the descendant's derived flag (BT-4134)", fun() ->
            with_class('Bt4301ReparentPlain', none, fun(_Plain) ->
                with_class('Bt4301ReparentStateful', none, fun(_Stateful) ->
                    Leaf = beamtalk_test_class:start(
                        'Bt4301ReparentLeaf', class_info('Bt4301ReparentPlain', #{})
                    ),
                    LeafTag = tag('Bt4301ReparentLeaf'),
                    try
                        ?assert(
                            beamtalk_class_shadow_flags:direct_call_ok(
                                LeafTag, 'Bt4301ReparentLeaf'
                            )
                        ),
                        {ok, _} = beamtalk_object_class:update_class('Bt4301ReparentLeaf', #{
                            module => ?HELPER,
                            meta => maps:put(superclass, 'Bt4301ReparentStateful', ?META)
                        }),
                        ?assertEqual(false, beamtalk_class_shadow_flags:direct_flag_value(LeafTag)),
                        ?assert(
                            beamtalk_class_shadow_flags:direct_call_ok(
                                LeafTag, 'Bt4301ReparentLeaf'
                            )
                        ),
                        ?assertEqual(self(), send(Leaf, testSelf, []))
                    after
                        beamtalk_test_class:stop_graceful(Leaf)
                    end
                end)
            end)
        end},
        {"an ancestor with no published facts, or no row, does not bar the guard", fun() ->
            %% Before ADR 0153 the guard failed closed on such a chain
            %% (BT-5154's window); the chain is no input now.
            Parent = 'Bt4301UnpubParent',
            Leaf = 'Bt4301UnpubLeaf',
            beamtalk_class_metadata:new(),
            ok = beamtalk_test_class_row:insert(Parent, undefined, [], 'Object', false),
            ok = beamtalk_test_class_row:insert(Leaf, undefined, [], Parent, false),
            try
                ?assert(beamtalk_class_shadow_flags:direct_call_ok(tag(Leaf), Leaf)),
                ok = beamtalk_test_class_row:delete(Parent),
                ?assert(beamtalk_class_shadow_flags:direct_call_ok(tag(Leaf), Leaf))
            after
                beamtalk_test_class_row:delete(Leaf),
                beamtalk_test_class_row:delete(Parent)
            end
        end},
        {"a legacy direct_class_methods meta key is never read", fun() ->
            %% Before BT-4301 a dynamic send consulted the baked
            %% `direct_class_methods` table and called the method in the
            %% caller with a `nil` class self, bypassing any shadow. A class
            %% without a process-bound list takes the same route as any other,
            %% whatever the meta carries.
            ClassInfo = #{
                superclass => none,
                module => ?HELPER,
                class_methods => ?METHODS,
                meta => #{direct_class_methods => #{testSelf => class_testSelf}}
            },
            Receiver = beamtalk_test_class:start('Bt4301Legacy', ClassInfo),
            try
                ?assertEqual(self(), send(Receiver, testSelf, [])),
                ?assertEqual(
                    {?BT_CLASS_OBJECT_TAG, 'Bt4301Legacy'}, send(Receiver, testClassSelf, [])
                )
            after
                beamtalk_test_class:stop_graceful(Receiver)
            end
        end}
    ]}.

invalidation_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"an install in flight when an ancestor's metadata is written leaves no stale flag",
            fun() ->
                %% BT-4301: a static call key's install reads published
                %% metadata, so an install holding `Leaf`'s tag lock may
                %% already have derived its answer from the ancestor's old
                %% row. The ancestor's erase must wait for it (it always takes
                %% the lock, even with no flag installed yet) and then remove
                %% what it put.
                Base = 'Bt4301RaceBase',
                Leaf = 'Bt4301RaceLeaf',
                LeafTag = tag(Leaf),
                beamtalk_class_metadata:new(),
                ok = beamtalk_test_class_row:insert(Base, undefined, [], 'Object', false),
                ok = beamtalk_test_class_row:insert(Leaf, undefined, [], Base, false),
                _ = persistent_term:erase(LeafTag),
                Self = self(),
                %% The install: under Leaf's lock, having derived `true` from
                %% the old rows, it puts that value only once released.
                Installer = spawn(fun() ->
                    beamtalk_class_shadow_flags:with_tag_lock(LeafTag, fun() ->
                        Self ! derived,
                        receive
                            release -> persistent_term:put(LeafTag, true)
                        end
                    end),
                    Self ! installed
                end),
                ?awaitMessage(derived),
                %% The writer: a metadata write to Base erases the
                %% descendants' flags (as reload and `removeSelector:` do).
                Writer = spawn(fun() ->
                    ok = beamtalk_class_shadow_flags:invalidate(Base),
                    Self ! written
                end),
                try
                    %% With no flag installed, the erase still waits for the lock.
                    %% sleep: proves the erase stays blocked on the lock the installer holds
                    receive
                        written -> error(erase_skipped_the_lock)
                    after 300 -> ok
                    end,
                    Installer ! release,
                    ?awaitMessage(installed),
                    ?awaitMessage(written),
                    ?assertEqual(false, beamtalk_class_shadow_flags:direct_flag_value(LeafTag))
                after
                    exit(Installer, kill),
                    exit(Writer, kill),
                    beamtalk_test_class_row:delete(Leaf),
                    beamtalk_test_class_row:delete(Base),
                    persistent_term:erase(LeafTag)
                end
            end},
        {"deleting an ancestor's row leaves no descendant flag derived from it", fun() ->
            %% BT-4301: an install of `Leaf`'s flag that read `Base`'s row
            %% before `delete(Base)` removed it derives `true`. Here it holds
            %% `Leaf`'s tag lock from before the delete until the row is gone,
            %% then puts that stale value. `delete/1` must erase the
            %% descendants' flags after the row is gone, waiting for the lock,
            %% so the stale value is removed. (Erasing before the removal
            %% would wait on the install, which waits on the removal: the
            %% delete never returns.)
            Base = 'Bt4301DelBase',
            Leaf = 'Bt4301DelLeaf',
            LeafTag = tag(Leaf),
            beamtalk_class_metadata:new(),
            ok = beamtalk_test_class_row:insert(Base, undefined, [], 'Object', false),
            ok = beamtalk_test_class_row:insert(Leaf, undefined, [], Base, false),
            _ = persistent_term:erase(LeafTag),
            Self = self(),
            Installer = spawn(fun() ->
                beamtalk_class_shadow_flags:with_tag_lock(LeafTag, fun() ->
                    Self ! derived,
                    wait_until_row_gone(Base),
                    persistent_term:put(LeafTag, true)
                end),
                Self ! {installed, self()}
            end),
            ?awaitMessage(derived),
            Writer = spawn(fun() ->
                ok = beamtalk_test_class_row:delete(Base),
                Self ! {deleted, self()}
            end),
            try
                ?awaitMessage({deleted, Writer}),
                ?awaitMessage({installed, Installer}),
                ?assertEqual(false, beamtalk_class_shadow_flags:direct_flag_value(LeafTag))
            after
                exit(Installer, kill),
                exit(Writer, kill),
                beamtalk_test_class_row:delete(Leaf),
                persistent_term:erase(LeafTag)
            end
        end}
    ]}.

%% The in-caller owner memo is retired by every write that can change which
%% method runs. Each case reads the memo through a probe fetch (a miss computes
%% nothing) and checks the send's behaviour.
owner_memo_invalidation_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"a redefinition that removes the selector retires the owner", fun() ->
            with_class('Bt4771Redefine', none, fun(Receiver) ->
                ?assertEqual(self(), send(Receiver, testSelf, [])),
                ?assertMatch({owner, _, _, _, _, _, _}, memo(Receiver, testSelf)),
                {ok, _} = beamtalk_object_class:update_class('Bt4771Redefine', #{
                    module => ?HELPER, class_methods => #{}, meta => ?META
                }),
                %% The selector is gone: the memo must not run it in the
                %% caller as if it were still defined.
                ?assertNotMatch({owner, _, _, _, _, _, _}, memo(Receiver, testSelf)),
                ?assertMatch({error, _}, outcome(Receiver, testSelf)),
                ?assertNotMatch({owner, _, _, _, _, _, _}, memo(Receiver, testSelf)),
                {ok, _} = beamtalk_object_class:update_class('Bt4771Redefine', #{
                    module => ?HELPER, class_methods => ?METHODS, meta => ?META
                }),
                ?assertEqual(self(), send(Receiver, testSelf, [])),
                ?assertMatch({owner, _, _, _, _, _, _}, memo(Receiver, testSelf))
            end)
        end}
    ]}.

%% BT-5267: a dynamic send to a class held in a variable reads two
%% `persistent_term` keys, the owner memo's generation and the defining
%% class's derived flag, and still sees every write that changes which body
%% runs between two sends: a runtime fun installed on an ancestor,
%% `removeSelector:` of that fun, and a hot reload of the defining class.
class_in_variable_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"a send reads only the generation and the defining class's derived flag", fun() ->
            with_class('Bt5267ReadsRoot', none, fun(Root) ->
                Leaf = beamtalk_test_class:start(
                    'Bt5267ReadsLeaf', class_info('Bt5267ReadsRoot', #{})
                ),
                %% By pid: a send by name looks the class up as well, until BT-6714 removes
                %% the class process.
                [RootPid, LeafPid] = [
                    beamtalk_class_registry:whereis_class(C)
                 || C <- [Root, Leaf]
                ],
                try
                    %% BT-6629: the memo generation, one key (the retired counter was
                    %% a second read, then `atomics:get/2`).
                    Generation = {beamtalk_class_derived_cache, memo_generation},
                    %% Own method: the receiving class is the definer.
                    ?assertEqual(
                        [Generation, tag('Bt5267ReadsRoot')],
                        persistent_term_reads(fun() -> send(RootPid, testSelf, []) end)
                    ),
                    %% Inherited method: the definer's flag, not the receiver's.
                    ?assertEqual(
                        [Generation, tag('Bt5267ReadsRoot')],
                        persistent_term_reads(fun() -> send(LeafPid, testSelf, []) end)
                    ),
                    %% A shadowed definer: the derived flag misses, readiness and
                    %% the raw flag are read once each, then the fun store.
                    ok = beamtalk_test_class_row:install_class_fun(
                        Root, testSelf, fun(_Self) -> from_fun end
                    ),
                    ?assertEqual(
                        [
                            Generation,
                            tag('Bt5267ReadsRoot'),
                            beamtalk_class_shadow_ready,
                            {beamtalk_class_shadow, runtime_fun, 'Bt5267ReadsRoot'}
                        ],
                        persistent_term_reads(fun() -> from_fun = send(LeafPid, testSelf, []) end)
                    )
                after
                    beamtalk_test_class:stop_graceful(Leaf)
                end
            end)
        end},
        {"an ancestor's runtime fun shadows an inherited method between two sends", fun() ->
            with_class('Bt5267ShadowRoot', none, fun(Root) ->
                Leaf = beamtalk_test_class:start(
                    'Bt5267ShadowLeaf', class_info('Bt5267ShadowRoot', #{})
                ),
                try
                    ?assertEqual(self(), send(Leaf, testSelf, [])),
                    ?assert(
                        beamtalk_class_shadow_flags:direct_call_ok(
                            tag('Bt5267ShadowRoot'), 'Bt5267ShadowRoot'
                        )
                    ),
                    ok = beamtalk_test_class_row:install_class_fun(
                        Root, testSelf, fun(_Self) -> {from_fun, self()} end
                    ),
                    ?assertEqual({from_fun, self()}, send(Leaf, testSelf, [])),
                    ?assertEqual({from_fun, self()}, send(Root, testSelf, []))
                after
                    beamtalk_test_class:stop_graceful(Leaf)
                end
            end)
        end},
        {"removeSelector: of a class-side fun takes effect between two sends", fun() ->
            with_class('Bt5267RemoveRoot', none, fun(Root) ->
                Leaf = beamtalk_test_class:start(
                    'Bt5267RemoveLeaf', class_info('Bt5267RemoveRoot', #{})
                ),
                try
                    ok = beamtalk_test_class_row:install_class_fun(
                        Root, testSelf, fun(_Self) -> {from_fun, self()} end
                    ),
                    ?assertEqual({from_fun, self()}, send(Leaf, testSelf, [])),
                    %% `BtRoot class removeSelector: #testSelf`.
                    Metaclass = beamtalk_class_object:new_meta(
                        beamtalk_object_class_read:class_name_safe(Root)
                    ),
                    _ = beamtalk_class_refactor:classRemoveSelector(Metaclass, testSelf),
                    %% The compiled method is back, on the derived-flag route.
                    ?assertEqual(self(), send(Leaf, testSelf, [])),
                    ?assertEqual(self(), send(Root, testSelf, []))
                after
                    beamtalk_test_class:stop_graceful(Leaf)
                end
            end)
        end},
        {"a hot reload of the defining class takes effect between two sends", fun() ->
            Module = bt5267_reload_mod,
            ok = load_versioned_module(Module, v1),
            try
                Root = beamtalk_test_class:start('Bt5267ReloadRoot', #{
                    superclass => none,
                    module => Module,
                    class_methods => #{testSelf => #{arity => 0}},
                    meta => ?META
                }),
                try
                    Leaf = beamtalk_test_class:start(
                        'Bt5267ReloadLeaf', class_info('Bt5267ReloadRoot', #{})
                    ),
                    try
                        ?assertEqual(v1, send(Leaf, testSelf, [])),
                        ?assertEqual(v1, send(Root, testSelf, [])),
                        %% A recompile: new code, then the `-on_load` registration.
                        ok = load_versioned_module(Module, v2),
                        {ok, _} = beamtalk_object_class:update_class('Bt5267ReloadRoot', #{
                            module => Module,
                            class_methods => #{testSelf => #{arity => 0}},
                            meta => ?META
                        }),
                        ?assertEqual(v2, send(Leaf, testSelf, [])),
                        ?assertEqual(v2, send(Root, testSelf, []))
                    after
                        beamtalk_test_class:stop_graceful(Leaf)
                    end
                after
                    beamtalk_test_class:stop_graceful(Root)
                end
            after
                _ = code:purge(Module),
                _ = code:delete(Module),
                _ = code:purge(Module)
            end
        end}
    ]}.

%% The `persistent_term:get/2` keys one call of `Fun` reads, in order, in a
%% fresh process (after a warm-up call there, so first-send installs are not
%% counted).
persistent_term_reads(Fun) ->
    Self = self(),
    Worker = spawn_link(fun() ->
        _ = Fun(),
        Self ! {warm, self()},
        receive
            go -> ok
        end,
        _ = Fun(),
        Self ! {done, self()}
    end),
    ?awaitMessage({warm, Worker}),
    Session = trace:session_create(bt5267_reads, self(), []),
    try
        1 = trace:process(Session, Worker, true, [call]),
        _ = trace:function(Session, {persistent_term, get, 2}, true, [local]),
        Worker ! go,
        ?awaitMessage({done, Worker}),
        %% Every call trace message is in the mailbox before it is read.
        Ref = erlang:trace_delivered(Worker),
        ?awaitMessage({trace_delivered, Worker, Ref})
    after
        trace:session_destroy(Session)
    end,
    collect_reads(Worker, []).

collect_reads(Worker, Acc) ->
    receive
        {trace, Worker, call, {persistent_term, get, [Key, _Default]}} ->
            collect_reads(Worker, [Key | Acc])
    after 0 ->
        lists:reverse(Acc)
    end.

%% Load `Module` with `class_testSelf/1` answering `Version`: a stand-in for a
%% recompile of a class's module.
load_versioned_module(Module, Version) ->
    Src = io_lib:format(
        "-module(~p).~n-export([class_testSelf/1]).~nclass_testSelf(_ClassSelf) -> ~p.~n",
        [Module, Version]
    ),
    {Module, Bin} = beamtalk_test_module:compile(lists:flatten(Src)),
    _ = code:purge(Module),
    {module, Module} = code:load_binary(Module, atom_to_list(Module) ++ ".erl", Bin),
    ok.

%% The memo entry for a selector, without computing one: the owner (its
%% defining class's tag dropped), `decline` or `miss`.
memo(Class, Selector) ->
    case memo_entry(Class, Selector) of
        {owner, C, T, M, DC, DM, F, _DefiningTag} -> {owner, C, T, M, DC, DM, F};
        Other -> Other
    end.

%% The memo is keyed by the name of the class, here `Receiver`.
memo_entry(Class, Selector) ->
    beamtalk_class_derived_cache:fetch([Class | Selector], fun() -> {nocache, miss} end).
