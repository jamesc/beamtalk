%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_declared_new_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
BT-6058: `beamtalk_class_instantiation:class_self_new_declared/3` and
`new_declared/4`, the call a compiled `self new: #{#a => ..}` (and a
sub-subclass keyword constructor) makes when every init key is an atom literal.

The fixture module counts its `new_unchecked/1` and validating `new/1` calls in
the process dictionary, so a case can say which path ran: the fast path calls
`new_unchecked/1` once and never `new/1`.

Each case warms the fast path, changes the class, and checks that the stale
call site falls back to the checked path and raises the error the checked path
raises (same message, same first bad key).
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

-define(CLASS, 'DeclaredNewFx').
-define(UNCHECKED, declared_new_unchecked_calls).
-define(CHECKED, declared_new_checked_calls).

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok.

cleanup(_) ->
    ok.

declared_new_test_() ->
    {setup, fun setup/0, fun cleanup/1, [
        {"fast path taken: new_unchecked/1 runs, the validating new/1 does not",
            fun fast_path_taken/0},
        {"a redefinition that removes a field makes a stale caller fall back and raise",
            fun redefinition_removing_field_falls_back/0},
        {"a redefinition that adds the field makes the verdict fast again",
            fun redefinition_adding_field_is_fast/0},
        {"undeclared keys raise the checked path's error, first key alphabetically",
            fun undeclared_keys_same_error/0},
        {"dynamic keys (a map that is not a literal) still go through the check",
            fun dynamic_keys_checked/0},
        {"a module without new_unchecked/1 (stale code) takes the checked path",
            fun module_without_unchecked_falls_back/0},
        {"the keyword-constructor entry takes the fast path and falls back the same way",
            fun new_declared_fast_and_fallback/0},
        {"a class with an ancestor's user class new is never fast", fun slow_class_never_fast/0}
    ]}.

%%====================================================================
%% Cases
%%====================================================================

fast_path_taken() ->
    with_class(#{a => 1, b => 2}, fun() ->
        ?assertEqual({fast, ?CLASS}, beamtalk_class_instantiation:declared_fast(?CLASS, [a, b])),
        {Result, Unchecked, Checked} = counted(fun() -> declared([a], #{a => 7}) end),
        ?assertMatch(#{a := 7, b := 2}, Result),
        ?assertEqual({1, 0}, {Unchecked, Checked}),
        %% Warm: the same.
        {_, Unchecked2, Checked2} = counted(fun() -> declared([a, b], #{a => 1, b => 3}) end),
        ?assertEqual({1, 0}, {Unchecked2, Checked2})
    end).

redefinition_removing_field_falls_back() ->
    with_class(#{a => 1, b => 2}, fun() ->
        Keys = [a, b],
        Args = #{a => 1, b => 9},
        %% Warm the fast path with both fields declared.
        ?assertMatch(#{b := 9}, declared(Keys, Args)),
        ?assertMatch(#{b := 9}, declared(Keys, Args)),
        ?assertEqual({fast, ?CLASS}, beamtalk_class_instantiation:declared_fast(?CLASS, Keys)),
        %% Redefine the class without `b`. The caller (its literal keys) is stale.
        Expected = redefine_without_b(Args),
        ?assertEqual(slow, beamtalk_class_instantiation:declared_fast(?CLASS, Keys)),
        {Err, Unchecked, _Checked} = counted(fun() ->
            catch_error(fun() -> declared(Keys, Args) end)
        end),
        ?assertEqual(0, Unchecked),
        ?assertEqual(Expected, Err),
        ?assertMatch(
            #{
                error := #beamtalk_error{
                    kind = unknown_field, class = ?CLASS, details = #{key := b}
                }
            },
            Err
        ),
        %% A call whose keys are still declared stays correct on the new class.
        ?assertMatch(#{a := 5}, declared([a], #{a => 5}))
    end).

redefinition_adding_field_is_fast() ->
    with_class(#{a => 1}, fun() ->
        ?assertEqual(slow, beamtalk_class_instantiation:declared_fast(?CLASS, [a, b])),
        ?assertMatch(
            #{error := #beamtalk_error{kind = unknown_field}},
            catch_error(fun() -> declared([a, b], #{a => 1, b => 2}) end)
        ),
        redefine(#{a => 1, b => 2}),
        ?assertEqual({fast, ?CLASS}, beamtalk_class_instantiation:declared_fast(?CLASS, [a, b])),
        ?assertMatch(#{a := 1, b := 3}, declared([a, b], #{a => 1, b => 3}))
    end).

undeclared_keys_same_error() ->
    with_class(#{a => 1}, fun() ->
        Args = #{zeta => 1, alpha => 2, a => 3},
        Fast = catch_error(fun() -> declared([zeta, alpha, a], Args) end),
        Checked = catch_error(fun() -> self_new(Args) end),
        ?assertEqual(Checked, Fast),
        ?assertMatch(
            #{error := #beamtalk_error{kind = unknown_field, details = #{key := alpha}}}, Fast
        ),
        %% Twice: the `slow` verdict is cached and still raises.
        ?assertEqual(Checked, catch_error(fun() -> declared([zeta, alpha, a], Args) end))
    end).

dynamic_keys_checked() ->
    with_class(#{a => 1}, fun() ->
        %% A site whose map is not a literal compiles to `class_self_new/3`,
        %% which keeps validating every call: the validating new/1 runs.
        {_, Unchecked, Checked} = counted(fun() -> self_new(#{a => 4}) end),
        ?assertEqual({0, 1}, {Unchecked, Checked}),
        ?assertMatch(
            #{error := #beamtalk_error{kind = unknown_field, details = #{key := nope}}},
            catch_error(fun() -> self_new(#{nope => 1}) end)
        )
    end).

module_without_unchecked_falls_back() ->
    with_class(#{a => 1}, fun() ->
        ?assertMatch(#{a := 2}, declared([a], #{a => 2})),
        %% Reload the module without `new_unchecked/1`, as an older build of the
        %% class would have it; the class metadata (so the verdict) is unchanged.
        load_fixture(#{a => 1}, without_unchecked),
        ?assertEqual({fast, ?CLASS}, beamtalk_class_instantiation:declared_fast(?CLASS, [a])),
        {Result, Unchecked, Checked} = counted(fun() -> declared([a], #{a => 3}) end),
        ?assertMatch(#{a := 3}, Result),
        ?assertEqual({0, 1}, {Unchecked, Checked})
    end).

new_declared_fast_and_fallback() ->
    with_class(#{a => 1, b => 2}, fun() ->
        {Result, Unchecked, Checked} = counted(fun() ->
            beamtalk_class_instantiation:new_declared(?CLASS, ?CLASS, [a, b], #{a => 5, b => 6})
        end),
        ?assertMatch(#{a := 5, b := 6}, Result),
        ?assertEqual({1, 0}, {Unchecked, Checked}),
        Args = #{a => 1, b => 9},
        redefine_without_b(Args),
        ?assertMatch(
            #{error := #beamtalk_error{kind = unknown_field, details = #{key := b}}},
            catch_error(fun() ->
                beamtalk_class_instantiation:new_declared(?CLASS, ?CLASS, [a, b], Args)
            end)
        )
    end).

slow_class_never_fast() ->
    Parent = 'DeclaredNewFxParent',
    ParentPid = register_class(Parent, 'Object', #{a => 1}),
    try
        with_class(Parent, #{a => 1}, fun() ->
            ?assertEqual({fast, ?CLASS}, beamtalk_class_instantiation:declared_fast(?CLASS, [a])),
            ok = beamtalk_class_metadata:put_defines_user_class_new0(Parent, true),
            ?assertEqual(slow, beamtalk_class_instantiation:declared_fast(?CLASS, [a])),
            ok = beamtalk_class_metadata:put_defines_user_class_new0(Parent, false),
            ?assertEqual({fast, ?CLASS}, beamtalk_class_instantiation:declared_fast(?CLASS, [a]))
        end)
    after
        gen_server:stop(ParentPid, normal, 5000)
    end.

%%====================================================================
%% Helpers
%%====================================================================

declared(Keys, Map) ->
    beamtalk_class_instantiation:class_self_new_declared(?CLASS, Keys, Map).

self_new(Map) ->
    Module = beamtalk_class_instantiation:resolve_module_or_raise(?CLASS, 'new:'),
    beamtalk_class_instantiation:class_self_new(?CLASS, Module, [Map]).

%% The structured error a call raises, without the wrapper's per-raise
%% fields (stacktrace), so two raises of the same error compare equal.
catch_error(Fun) ->
    try
        Fun(),
        no_error
    catch
        error:#{error := Error} -> #{error => Error};
        error:Other -> Other
    end.

counted(Fun) ->
    put(?UNCHECKED, 0),
    put(?CHECKED, 0),
    Result = Fun(),
    {Result, erase(?UNCHECKED), erase(?CHECKED)}.

with_class(Defaults, Fun) ->
    with_class('Object', Defaults, Fun).

with_class(Parent, Defaults, Fun) ->
    Pid = register_class(?CLASS, Parent, Defaults),
    load_fixture(Defaults, with_unchecked),
    try
        Fun()
    after
        stop_class(?CLASS),
        _ = Pid,
        purge_fixture()
    end.

register_class(Class, Parent, Defaults) ->
    stop_class(Class),
    {ok, Pid} = beamtalk_class_builder:register(#{
        className => Class,
        superclassRef => Parent,
        fieldSpecs => Defaults,
        methodSpecs => #{}
    }),
    Pid.

stop_class(Class) ->
    case beamtalk_class_registry:whereis_class(Class) of
        undefined -> ok;
        Existing -> gen_server:stop(Existing, normal, 5000)
    end.

%% Redefine the class (fields and compiled module together, as a reload does).
redefine(Defaults) ->
    _ = register_class(?CLASS, 'Object', Defaults),
    load_fixture(Defaults, with_unchecked).

%% Redefine without `b`; the error the checked path raises for `Args` on the new
%% definition is what a stale caller must raise too.
redefine_without_b(Args) ->
    redefine(#{a => 1}),
    catch_error(fun() -> self_new(Args) end).

%% A compiled-shaped value class: `new/0`, a validating `new/1` through the
%% shared `check_init_args/5` (counted), and `new_unchecked/1` (counted).
load_fixture(Defaults, Shape) ->
    Forms = [
        {attribute, 1, module, ?CLASS},
        {attribute, 1, export, fixture_exports(Shape)}
        | parse_forms(fixture_src(Defaults, Shape))
    ],
    {ok, ?CLASS, Bin} = compile:forms(Forms, [return_errors]),
    code:purge(?CLASS),
    {module, ?CLASS} = code:load_binary(?CLASS, "declared_new_fx.beam", Bin),
    ok = beamtalk_class_derived_cache:invalidate().

fixture_exports(with_unchecked) -> [{new, 0}, {new, 1}, {new_unchecked, 1}];
fixture_exports(without_unchecked) -> [{new, 0}, {new, 1}].

fixture_src(Defaults, Shape) ->
    New = lists:flatten(
        io_lib:format(
            "new() -> ~w.\n"
            "new(M) -> bump(~w), Checked = beamtalk_class_instantiation:check_init_args"
            "(~w, 'new:', ~w, M, []), maps:merge(~w, Checked).\n"
            "bump(K) -> put(K, case get(K) of undefined -> 1; N -> N + 1 end), ok.\n",
            [Defaults, ?CHECKED, ?CLASS, Defaults, Defaults]
        )
    ),
    Unchecked =
        case Shape of
            with_unchecked ->
                lists:flatten(
                    io_lib:format(
                        "new_unchecked(M) -> bump(~w), maps:merge(~w, M).\n",
                        [?UNCHECKED, Defaults]
                    )
                );
            without_unchecked ->
                ""
        end,
    New ++ Unchecked.

parse_forms(Src) ->
    {ok, Toks, _} = erl_scan:string(Src),
    lists:map(
        fun(Ts) ->
            {ok, F} = erl_parse:parse_form(Ts),
            F
        end,
        split_forms(Toks, [], [])
    ).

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
