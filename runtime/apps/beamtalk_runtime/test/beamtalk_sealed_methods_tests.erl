%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_sealed_methods_tests).

%%% **DDD Context:** Object System

-moduledoc """
BT-6769: the runtime half of "a sealed method cannot be overridden": the
`ClassBuilder` refusal, and the warning when a reload seals a method that a
loaded subclass overrides.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("kernel/include/logger.hrl").
-include("beamtalk.hrl").

%% Stub workspace callback, see `builder_checks_under_the_registration_lock/0`.
-export([with_free_class_edit_lock/3]).

-define(BASE, 'BT6769Base').
-define(MID, 'BT6769Mid').
-define(SUB, 'BT6769Sub').

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    ok.

sealed_methods_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"builder: instance method", fun builder_refuses_an_instance_override/0},
        {"builder: class method", fun builder_refuses_a_class_side_override/0},
        {"builder: Value new", fun builder_refuses_new_on_a_value/0},
        {"the seal on every route: ClassBuilder", fun builder_refuses_both_constructors/0},
        {"the seal on every route: a module with `new` from before the seal",
            fun an_old_new_is_refused/0},
        {"the seal on every route: a module with `new:` from before the seal",
            fun an_old_new_with_is_refused/0},
        {"builder: isKindOf:", fun builder_refuses_is_kind_of/0},
        {"builder: hash", fun builder_refuses_hash/0},
        {"builder: what the compiler answers", fun builder_refuses_what_the_compiler_answers/0},
        {"builder: allowed definitions", fun builder_accepts_what_is_not_sealed/0},
        {"builder: a reload just before the lock",
            fun builder_checks_under_the_registration_lock/0},
        {"compiled class is not refused", fun a_compiled_class_still_loads/0},
        {"compiled class with its own hash and isNil",
            fun a_compiled_class_with_answered_selectors_still_loads/0},
        {"reload names the subclass", fun a_reload_that_seals_warns/0},
        {"reload stays quiet", fun a_reload_that_seals_nothing_new_is_quiet/0},
        {"a bootstrap stub is not named", fun a_bootstrap_stub_is_not_named/0}
    ]}.

method(Sealed) ->
    #{arity => 0, is_sealed => Sealed}.

base_info(InstanceMethods, ClassMethods) ->
    #{
        superclass => 'Object',
        module => ?BASE,
        meta => #{
            superclass => 'Object',
            method_info => InstanceMethods,
            class_method_info => ClassMethods
        }
    }.

sub_info(Super, InstanceMethods) ->
    #{
        superclass => Super,
        module => ?SUB,
        meta => #{superclass => Super, method_info => InstanceMethods, class_method_info => #{}}
    }.

%% `Mid`, which seals nothing, sits between the sealed methods and the builder.
with_chain(Fun) ->
    Base = beamtalk_test_class:start(
        ?BASE, base_info(#{foo => method(true), bar => method(false)}, #{make => method(true)})
    ),
    Mid = beamtalk_test_class:start(?MID, (sub_info(?BASE, #{}))#{module => ?MID}),
    beamtalk_test_class:with_class([Mid, Base], Fun).

builder(Super, Methods, ClassMethods) ->
    #{
        className => ?SUB,
        superclassRef => Super,
        methodSpecs => Methods,
        classMethods => ClassMethods
    }.

assert_refused(Selector, Owner, State) ->
    {error, #beamtalk_error{
        kind = instantiation_error, hint = {beamtalk_string, Hint}, details = Details
    }} =
        beamtalk_class_builder:register(State),
    ?assertMatch(#{class := ?SUB, selector := Selector, sealed_in := Owner}, Details),
    ?assertNotEqual(nomatch, binary:match(Hint, atom_to_binary(Owner))),
    ?assertNot(beamtalk_class_registry:class_exists(?SUB)).

builder_refuses_an_instance_override() ->
    with_chain(fun() ->
        assert_refused(foo, ?BASE, builder(?BASE, #{foo => fun(_Self) -> 2 end}, #{})),
        assert_refused(foo, ?BASE, builder(?MID, #{foo => fun(_Self) -> 2 end}, #{}))
    end).

%% BT-6998: `Object` seals `isKindOf:`.
builder_refuses_is_kind_of() ->
    Override = #{'isKindOf:' => fun(_Self, _Class) -> true end},
    assert_refused('isKindOf:', 'Object', builder('Object', Override, #{})),
    with_chain(fun() ->
        assert_refused('isKindOf:', 'Object', builder(?MID, Override, #{}))
    end).

builder_refuses_a_class_side_override() ->
    with_chain(fun() ->
        assert_refused(make, ?BASE, builder(?MID, #{}, #{make => fun(_ClassSelf) -> 2 end}))
    end).

builder_refuses_new_on_a_value() ->
    assert_refused(new, 'Value', builder('Value', #{}, #{new => fun(_ClassSelf) -> 2 end})).

%% "The seal on every route" (ADR 0170 §1). The compiler's refusals, of a subclass and of an
%% extension, are in tests/repl-protocol/cases/sealed_across_files.btscript.
builder_refuses_both_constructors() ->
    with_old_module(new, fun(_) ->
        [
            assert_refused(Selector, 'Value', builder(Super, #{}, #{Selector => Fun}))
         || Super <- ['Value', 'BT7083Old', 'BT7083Child'],
            {Selector, Fun} <- [
                {new, fun(_ClassSelf) -> 2 end}, {'new:', fun(_ClassSelf, _Arg) -> 2 end}
            ]
        ]
    end).

%% Without the error each of these sends runs for ever, until EUnit's limit stops the test.
an_old_new_is_refused() ->
    with_old_module(new, fun(Sends) ->
        [assert_old('BT7083Old', new, Send('BT7083Old', new, [])) || Send <- Sends],
        %% The child's instance starts with its parent's.
        [assert_old('BT7083Old', new, Send('BT7083Child', new, [])) || Send <- Sends],
        assert_old('BT7083Old', new, fun bt7083_old:new/0),
        assert_old('BT7083Old', new, fun bt7083_child:new/0)
    end).

an_old_new_with_is_refused() ->
    with_old_module('new:', fun(Sends) ->
        [assert_old('BT7083Old', 'new:', Send('BT7083Old', 'new:', [#{x => 5}])) || Send <- Sends],
        %% The child has a `new/1`, so the inherited method's `super new:` is answered.
        [
            ?assertEqual(
                #{'$beamtalk_class' => 'BT7083Child', x => 5, y => 1},
                (Send('BT7083Child', 'new:', [#{x => 5}]))()
            )
         || Send <- Sends
        ]
    end).

assert_old(Class, Selector, Send) ->
    Hint = <<"Compile BT7083Old again, and give its constructor another name">>,
    ?assertError(
        #{
            error := #beamtalk_error{
                kind = instantiation_error,
                class = Class,
                selector = Selector,
                hint = {beamtalk_string, Hint}
            }
        },
        Send()
    ).

%% The ways a send reaches a constructor: by the class's name, by its object, and as `self new`.
old_sends() ->
    [
        fun(Class, Selector, Args) ->
            fun() -> beamtalk_object_class:class_send(Class, Selector, Args) end
        end,
        fun(Class, Selector, Args) ->
            fun() ->
                beamtalk_message_dispatch:send(beamtalk_class_object:new(Class), Selector, Args)
            end
        end,
        fun(Class, _Selector, Args) ->
            fun() ->
                {ok, Module} = beamtalk_class_metadata:lookup_module(Class),
                beamtalk_class_instantiation:class_self_new(Class, Module, Args)
            end
        end
    ].

%% `BT7083Old`, a `Value` whose own `Selector` calls `super Selector`, and a child without one,
%% as the compiler wrote them before `Value` sealed the constructors.
with_old_module(Selector, Fun) ->
    beamtalk_test_module:with_module(bt7083_old, old_source(Selector), fun() ->
        beamtalk_test_module:with_module(bt7083_child, child_source(), fun() ->
            Old = beamtalk_test_class:start('BT7083Old', old_info(Selector)),
            Child = beamtalk_test_class:start(
                'BT7083Child', constructor_info('BT7083Old', bt7083_child, #{}, #{})
            ),
            beamtalk_test_class:with_class([Child, Old], fun() -> Fun(old_sends()) end)
        end)
    end).

old_info(new) ->
    constructor_info('Value', bt7083_old, #{new => #{arity => 0}}, #{
        defines_user_class_new0 => true
    });
old_info('new:') ->
    constructor_info('Value', bt7083_old, #{'new:' => #{arity => 1}}, #{
        defines_user_class_new1 => true
    }).

constructor_info(Super, Module, ClassMethods, Facts) ->
    Meta = #{
        superclass => Super,
        method_info => #{},
        class_method_info => ClassMethods,
        field_info => #{},
        defines_user_class_new0 => false,
        defines_user_class_new1 => false
    },
    #{superclass => Super, module => Module, meta => maps:merge(Meta, Facts)}.

old_source(new) ->
    "-module(bt7083_old).\n"
    "-export([new/0, new/1, class_new/1]).\n"
    "new() -> class_new({'$beamtalk_class', 'BT7083Old'}).\n"
    "new(Init) -> maps:merge(new(), Init).\n"
    "class_new(Self) ->\n"
    "    beamtalk_class_dispatch:class_super_dispatch('BT7083Old', new, [], Self).\n";
old_source('new:') ->
    "-module(bt7083_old).\n"
    "-export([new/0, 'class_new:'/2]).\n"
    "new() -> #{'$beamtalk_class' => 'BT7083Old', x => 0}.\n"
    "'class_new:'(Self, Init) ->\n"
    "    beamtalk_class_dispatch:class_super_dispatch('BT7083Old', 'new:', [Init], Self).\n".

child_source() ->
    "-module(bt7083_child).\n"
    "-export([new/0, new/1]).\n"
    "new() -> (bt7083_old:new())#{'$beamtalk_class' => 'BT7083Child', y => 1}.\n"
    "new(Init) -> maps:merge(new(), Init).\n".

%% No class may define `hash`, whether or not an ancestor seals one: a
%% `ProtoObject` chain never reaches `Object`, and an ancestor may not be loaded.
builder_refuses_hash() ->
    Method = fun(_Self) -> 1 end,
    with_chain(fun() ->
        [
            assert_hash_refused(builder(Super, Methods, ClassMethods))
         || Super <- [?MID, 'ProtoObject', 'BT6774NotLoaded'],
            {Methods, ClassMethods} <- [{#{hash => Method}, #{}}, {#{}, #{hash => Method}}]
        ]
    end).

assert_hash_refused(State) ->
    {error, #beamtalk_error{
        kind = instantiation_error, hint = {beamtalk_string, Hint}, details = Details
    }} =
        beamtalk_class_builder:register(State),
    ?assertEqual(#{class => ?SUB, selector => hash}, Details),
    ?assertNotEqual(nomatch, binary:match(Hint, <<"cacheKey">>)),
    ?assertNot(beamtalk_class_registry:class_exists(?SUB)).

%% BT-6845: the list is the fixture that `actor_reference_selectors_drift.rs`
%% checks against what the compiler inlines.
builder_refuses_what_the_compiler_answers() ->
    #{
        <<"answered">> := Answered,
        <<"not_answered">> := NotAnswered,
        <<"answered_for_instances">> := ForInstances
    } =
        beamtalk_test_corpus:load_json_fixture([
            "runtime",
            "apps",
            "beamtalk_runtime",
            "test",
            "fixtures",
            "actor_reference_selectors_conformance.json"
        ]),
    Listed = [binary_to_atom(Name) || #{<<"selector">> := Name} <- Answered ++ NotAnswered],
    ?assertEqual(lists:sort(Listed), lists:sort(beamtalk_sealed_methods:compiler_answered())),
    InstanceOnly = [binary_to_atom(Name) || Name <- ForInstances],
    ?assertEqual([], beamtalk_sealed_methods:compiler_answered(class) -- Listed),
    ?assertEqual(InstanceOnly, beamtalk_sealed_methods:compiler_answered(instance) -- Listed),
    [
        begin
            Method = #{Selector => fun(_Self, _) -> 1 end},
            ?assertMatch(
                {error, #beamtalk_error{
                    kind = instantiation_error, details = #{class := ?SUB, selector := Selector}
                }},
                beamtalk_class_builder:register(builder('ProtoObject', Method, #{}))
            )
        end
     || Selector <- InstanceOnly
    ],
    [
        ?assertMatch(
            {error, #beamtalk_error{
                kind = instantiation_error, details = #{class := ?SUB, selector := Selector}
            }},
            beamtalk_class_builder:register(builder('ProtoObject', Methods, ClassMethods))
        )
     || Selector <- Listed,
        %% The builder checks the parameter count first.
        Method <- [
            case beamtalk_class_builder:selector_arity(Selector) of
                0 -> fun(_Self) -> 1 end;
                1 -> fun(_Self, _) -> 1 end;
                2 -> fun(_Self, _, _) -> 1 end
            end
        ],
        {Methods, ClassMethods} <- [{#{Selector => Method}, #{}}, {#{}, #{Selector => Method}}]
    ].

builder_accepts_what_is_not_sealed() ->
    with_chain(fun() ->
        %% `make` is sealed on the class side only, `foo` on the instance side only.
        {ok, Class} = beamtalk_class_builder:register(
            builder(?MID, #{bar => fun(_Self) -> 2 end, make => fun(_Self) -> 2 end}, #{
                foo => fun(_ClassSelf) -> 2 end
            })
        ),
        beamtalk_test_class:stop(Class)
    end).

%% A reload that seals `foo` runs after `register/1` was called and before the
%% registration has the lock.
builder_checks_under_the_registration_lock() ->
    Base = beamtalk_test_class:start(?BASE, base_info(#{foo => method(false)}, #{})),
    beamtalk_test_class:with_class([Base], fun() ->
        beamtalk_workspace_callback:install(?MODULE),
        try
            State = builder(?BASE, #{foo => fun(_Self) -> 2 end}, #{}),
            assert_refused(foo, ?BASE, State#{builderPid => self()})
        after
            beamtalk_workspace_callback:uninstall()
        end
    end).

with_free_class_edit_lock([?SUB], Register, _StartedAt) ->
    reload(#{foo => method(true)}),
    Register().

a_compiled_class_still_loads() ->
    with_chain(fun() ->
        State = builder(?BASE, #{foo => #{arity => 0}}, #{}),
        {ok, Class} = beamtalk_class_builder:register(State#{moduleName => ?SUB}),
        beamtalk_test_class:stop(Class)
    end).

%% A module built before they were refused defines them on both sides.
a_compiled_class_with_answered_selectors_still_loads() ->
    with_chain(fun() ->
        Method = #{arity => 0},
        State = builder(?BASE, #{hash => Method, isNil => Method}, #{
            hash => Method, isNil => Method
        }),
        {ok, Class} = beamtalk_class_builder:register(State#{moduleName => ?SUB}),
        beamtalk_test_class:stop(Class)
    end).

a_reload_that_seals_warns() ->
    with_reloadable(fun() ->
        reload(#{foo => method(true), bar => method(false)}),
        ?assertEqual(
            {ok, {?BASE, foo, instance, [?SUB]}},
            next_warning()
        ),
        %% The override is untouched.
        ?assertMatch(
            {ok, #{info := #{arity := 0}}},
            beamtalk_class_metadata:lookup_method_record(?SUB, instance, foo)
        )
    end).

a_reload_that_seals_nothing_new_is_quiet() ->
    with_reloadable(fun() ->
        %% Sealed, but not overridden.
        reload(#{foo => method(false), bar => method(true)}),
        reload(#{foo => method(true), bar => method(true)}),
        ?assertMatch({ok, {?BASE, foo, instance, [?SUB]}}, next_warning()),
        %% Sealed before this reload too. The marker shows nothing came before it.
        reload(#{foo => method(true), bar => method(true)}),
        ?LOG_WARNING("marker", #{overridden_in => marker}),
        ?assertEqual({ok, marker}, next_warning())
    end).

%% BT-6934: when the compiled `Class` replaces its stub at boot, `Metaclass` is
%% still a stub, and every start logged a warning about it.
a_bootstrap_stub_is_not_named() ->
    with_reloadable(beamtalk_metaclass_bt, fun() ->
        reload(#{foo => method(true), bar => method(false)}),
        ?LOG_WARNING("marker", #{overridden_in => marker}),
        ?assertEqual({ok, marker}, next_warning())
    end).

with_reloadable(Fun) ->
    with_reloadable(?SUB, Fun).

with_reloadable(SubModule, Fun) ->
    Base = beamtalk_test_class:start(
        ?BASE, base_info(#{foo => method(false), bar => method(false)}, #{})
    ),
    SubInfo = (sub_info(?BASE, #{foo => method(false)}))#{module => SubModule},
    Sub = beamtalk_test_class:start(?SUB, SubInfo),
    beamtalk_test_class:with_class([Sub, Base], fun() ->
        beamtalk_test_log:with_capture(all, Fun)
    end).

reload(InstanceMethods) ->
    {ok, _} = beamtalk_object_class:update_class(?BASE, base_info(InstanceMethods, #{})).

%% The next captured warning about overridden sealed methods.
next_warning() ->
    IsOurs = fun
        (#{level := warning, meta := #{overridden_in := _}}) -> true;
        (_) -> false
    end,
    case beamtalk_test_log:await(IsOurs, 1000) of
        {ok, #{meta := #{overridden_in := marker}}} ->
            {ok, marker};
        {ok, #{meta := #{class := C, selector := S, side := Side, overridden_in := Subs}}} ->
            {ok, {C, S, Side, Subs}};
        timeout ->
            timeout
    end.
