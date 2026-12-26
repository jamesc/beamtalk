%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_plain_constructor_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
BT-5986: the per-class "plain constructor" verdict behind a compiled
`self new` / `self new:` (`beamtalk_class_instantiation:class_self_new/3`).

Each case warms the fast path, changes the class, and checks the verdict (and
so the path taken) changes with it. The fixture's `new/0` counts its calls in
the process dictionary: each path calls it once per object (the slow path used
to call it a second time to work out constructibility, which BT-6237 moved to
the `new:` error branch), so the count proves no throwaway instance is built and
`plain_constructor/2` says which path ran.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

-define(CLASS, 'PlainCtorFx').
-define(COUNTER, plain_ctor_new_calls).

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok.

cleanup(_) ->
    ok.

plain_constructor_test_() ->
    {setup, fun setup/0, fun cleanup/1, [
        {"fast path taken, then a runtime-installed constructor forces the slow path",
            fun runtime_fun_flips_verdict/0},
        {"hot reload that changes new/0 is seen; one that drops new/0 falls to the generic path",
            fun hot_reload_is_seen/0},
        {"removing the class raises the structured metadata error", fun removal_raises/0},
        {"an ancestor's user class new flips the verdict", fun ancestor_user_new_flips_verdict/0},
        {"init-argument errors keep their structured shape on both paths",
            fun init_arg_errors_unchanged/0},
        {"abstract module-less class still raises instantiation_error", fun abstract_unchanged/0},
        {"a class with no metadata row is not cached", fun unregistered_not_cached/0}
    ]}.

%%====================================================================
%% Cases
%%====================================================================

runtime_fun_flips_verdict() ->
    with_class(fun() ->
        ?assertEqual({plain, ?CLASS}, beamtalk_class_instantiation:plain_constructor(?CLASS, new)),
        ?assertEqual(1, new_calls(fun() -> self_new([]) end)),
        ?assertEqual(1, new_calls(fun() -> self_new([]) end)),
        ok = beamtalk_test_class_row:install_class_fun(?CLASS, new, fun(_Self) -> installed end),
        ?assertEqual(slow, beamtalk_class_instantiation:plain_constructor(?CLASS, new)),
        %% `self new` runs the constructor that `PlainCtorFx new` runs, and builds nothing itself.
        ?assertEqual(0, new_calls(fun() -> self_new([]) end)),
        ?assertEqual(installed, self_new([])),
        %% `new:` is another method.
        ?assertEqual(
            {plain, ?CLASS}, beamtalk_class_instantiation:plain_constructor(?CLASS, 'new:')
        ),
        removed = beamtalk_object_class:remove_class_method(?CLASS, new),
        ?assertEqual({plain, ?CLASS}, beamtalk_class_instantiation:plain_constructor(?CLASS, new)),
        ?assertEqual(1, new_calls(fun() -> self_new([]) end))
    end).

hot_reload_is_seen() ->
    with_class(fun() ->
        ?assertMatch(#{a := 1}, self_new([])),
        ?assertMatch(#{a := 1}, self_new([])),
        %% Reload with a different default.
        load_fixture(#{a => 2}, true),
        ?assertMatch(#{a := 2}, self_new([])),
        ?assertMatch(#{a := 2}, self_new([])),
        %% Reload without new/0: the export probe sends it to the generic path,
        %% which builds a tagged map from the class's declared defaults.
        load_fixture(#{a => 3}, false),
        ?assertMatch(#{a := 1, '$beamtalk_class' := ?CLASS}, self_new([])),
        %% And back.
        load_fixture(#{a => 4}, true),
        ?assertMatch(#{a := 4}, self_new([]))
    end).

removal_raises() ->
    ok = register_class(?CLASS, 'Object'),
    load_fixture(#{a => 1}, true),
    ?assertMatch(#{a := 1}, self_new([])),
    ?assertMatch(#{a := 1}, self_new([])),
    beamtalk_test_class:stop(?CLASS),
    ?assertEqual(slow, beamtalk_class_instantiation:plain_constructor(?CLASS, new)),
    ?assertError(
        #{error := #beamtalk_error{kind = internal_error}},
        beamtalk_class_instantiation:resolve_module_or_raise(?CLASS, new)
    ),
    purge_fixture().

ancestor_user_new_flips_verdict() ->
    Parent = 'PlainCtorFxParent',
    ok = register_class(Parent, 'Object'),
    try
        with_class(Parent, fun() ->
            ?assertEqual(
                {plain, ?CLASS}, beamtalk_class_instantiation:plain_constructor(?CLASS, new)
            ),
            ok = beamtalk_test_class_row:put_facts(Parent, #{
                selectors => [new], defines_user_class_new0 => true
            }),
            ?assertEqual(slow, beamtalk_class_instantiation:plain_constructor(?CLASS, new)),
            ok = beamtalk_test_class_row:put_facts(Parent, #{defines_user_class_new0 => false}),
            ?assertEqual(
                {plain, ?CLASS}, beamtalk_class_instantiation:plain_constructor(?CLASS, new)
            )
        end)
    after
        beamtalk_test_class:stop(Parent)
    end.

init_arg_errors_unchanged() ->
    with_class(fun() ->
        Bad = #{nope => 1},
        Check = fun(New) ->
            ?assertError(
                #{error := #beamtalk_error{kind = unknown_field, class = ?CLASS}},
                New([Bad])
            ),
            %% Several undeclared keys: the error names the alphabetically first.
            ?assertError(
                #{error := #beamtalk_error{kind = unknown_field, details = #{key := alpha}}},
                New([#{zeta => 1, alpha => 2, a => 3}])
            ),
            ?assertError(
                #{error := #beamtalk_error{kind = type_error}}, New([not_a_map])
            ),
            ?assertMatch(#{a := 9}, New([#{a => 9}]))
        end,
        Check(fun self_new/1),
        ?assertEqual(
            {plain, ?CLASS}, beamtalk_class_instantiation:plain_constructor(?CLASS, 'new:')
        ),
        Check(fun self_new/1),
        %% The same errors when `Value`'s own `new:` builds the instance.
        Check(fun(Args) -> beamtalk_class_instantiation:basic_new(?CLASS, Args) end),
        %% And from a send, which takes the slow path once `new:` cannot be called directly.
        ok = beamtalk_test_class_row:install_class_fun(?CLASS, new, fun(_Self) -> installed end),
        ?assertEqual(
            error, beamtalk_class_dispatch:lookup_direct_constructor(?CLASS, 'new:', [#{}])
        ),
        Check(fun(Args) -> beamtalk_class_dispatch:class_send(?CLASS, 'new:', Args) end)
    end).

abstract_unchanged() ->
    Name = 'PlainCtorFxAbstract',
    {ok, Name} = beamtalk_class_builder:register(#{
        className => Name,
        superclassRef => 'Object',
        fieldSpecs => #{},
        methodSpecs => #{},
        modifiers => [abstract]
    }),
    try
        Check = fun() ->
            ?assertError(
                #{error := #beamtalk_error{kind = instantiation_error}},
                beamtalk_class_instantiation:class_self_new(Name, Name, [])
            )
        end,
        Check(),
        Check()
    after
        beamtalk_test_class:stop(Name)
    end.

unregistered_not_cached() ->
    Name = 'PlainCtorFxLater',
    ?assertEqual(slow, beamtalk_class_instantiation:plain_constructor(Name, new)),
    ok = register_class(Name, 'Object'),
    try
        ?assertEqual({plain, Name}, beamtalk_class_instantiation:plain_constructor(Name, new))
    after
        beamtalk_test_class:stop(Name)
    end.

%%====================================================================
%% Helpers
%%====================================================================

with_class(Fun) ->
    with_class(?CLASS, Fun, 'Object').

with_class(Parent, Fun) ->
    with_class(?CLASS, Fun, Parent).

with_class(Class, Fun, Parent) ->
    ok = register_class(Class, Parent),
    load_fixture(#{a => 1}, true),
    try
        Fun()
    after
        beamtalk_test_class:stop(Class),
        purge_fixture()
    end.

register_class(Class, Parent) ->
    beamtalk_test_class:stop(Class),
    {ok, Class} = beamtalk_class_builder:register(#{
        className => Class,
        superclassRef => Parent,
        fieldSpecs => #{a => 1},
        methodSpecs => #{}
    }),
    ok.

self_new(Args) ->
    Module = beamtalk_class_instantiation:resolve_module_or_raise(?CLASS, new),
    beamtalk_class_instantiation:class_self_new(?CLASS, Module, Args).

new_calls(Fun) ->
    put(?COUNTER, 0),
    _ = Fun(),
    erase(?COUNTER).

%% A compiled-shaped value class: `new/0` (counted), `new/1` validating the
%% init map through the shared `check_init_args/5`, like generated code.
load_fixture(Defaults, WithNew) ->
    Forms = [
        {attribute, 1, module, ?CLASS},
        {attribute, 1, export, fixture_exports(WithNew)}
        | fixture_funs(Defaults, WithNew)
    ],
    {ok, ?CLASS, Bin} = compile:forms(Forms, [return_errors]),
    code:purge(?CLASS),
    {module, ?CLASS} = code:load_binary(?CLASS, "plain_ctor_fx.beam", Bin),
    %% A reload goes through the class's own publish in generated code; here the
    %% metadata write that does the invalidation is the one a reload makes.
    ok = beamtalk_class_derived_cache:invalidate().

fixture_exports(true) -> [{new, 0}, {new, 1}];
fixture_exports(false) -> [{unused, 0}].

fixture_funs(_Defaults, false) ->
    parse_forms("unused() -> ok.\n");
fixture_funs(Defaults, true) ->
    parse_forms(fixture_src(Defaults)).

fixture_src(Defaults) ->
    lists:flatten(
        io_lib:format(
            "new() -> put(~p, case get(~p) of undefined -> 1; N -> N + 1 end), ~w.\n"
            "new(M) -> Checked = beamtalk_class_instantiation:check_init_args"
            "(~w, 'new:', ~w, M, []), maps:merge(~w, Checked).\n",
            [?COUNTER, ?COUNTER, Defaults, ?CLASS, Defaults, Defaults]
        )
    ).

parse_forms(Src) ->
    {ok, Toks, _} = erl_scan:string(Src),
    lists:map(
        fun(Ts) ->
            {ok, F} = erl_parse:parse_form(Ts),
            F
        end,
        split_forms(Toks)
    ).

split_forms(Toks) ->
    split_forms(Toks, [], []).
split_forms([], [], Acc) ->
    lists:reverse(Acc);
split_forms([{dot, _} = D | Rest], Cur, Acc) ->
    split_forms(Rest, [], [lists:reverse([D | Cur]) | Acc]);
split_forms([T | Rest], Cur, Acc) ->
    split_forms(Rest, [T | Cur], Acc).

purge_fixture() ->
    code:purge(?CLASS),
    code:delete(?CLASS),
    code:purge(?CLASS),
    ok.
