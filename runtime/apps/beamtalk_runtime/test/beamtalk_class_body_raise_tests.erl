%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_body_raise_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
What the body of a method throws or exits with is reported as that, whatever the term is, and
never as an answer of the dispatch itself (BT-6959): "no such method", "no such class", a
timeout or a dead process. A class-side `doesNotUnderstand:args:` is not asked about it either.

Every route a class send can take is checked: in the caller, not yet settled by the memo, a
constructor in the class's constructor owner, and a metaclass send.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

%% Every bare atom that some part of the class-send path answers for itself.
-define(ATOMS, [not_found, no_method, gone, class_not_found, timeout, noproc, undef]).

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    ok.

body_raise_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {atom_to_list(Raise) ++ " " ++ atom_to_list(Atom) ++ Suffix, fun() ->
            on_every_route(Raise, Atom, Extra)
        end}
     || Raise <- [throw, exit],
        Atom <- ?ATOMS,
        {Suffix, Extra} <- [{"", #{}}, {", with doesNotUnderstand:args:", dnu()}]
    ]}.

missing_method_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"a missing class method is not understood on every route", fun() ->
            with_class(#{}, fun(Name) ->
                [
                    ?assertBtError(does_not_understand, Name, Selector, Send(Name, Selector, Args))
                 || {Selector, Args} <- [{nope, []} | constructors()], Send <- sends()
                ],
                ?assertEqual(
                    no_method,
                    beamtalk_class_dispatch_caller:run_method(Name, nope, [], default)
                )
            end)
        end},
        {"and goes to a class-side doesNotUnderstand:args:", fun() ->
            with_class(dnu(), fun(Name) ->
                [
                    ?assertEqual({dnu, Selector}, class_send(Name, Selector, Args))
                 || {Selector, Args} <- [{nope, []} | constructors()]
                ]
            end)
        end}
    ]}.

instance_side_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"instance side: throw " ++ atom_to_list(Atom), fun() ->
            {ok, Name} = beamtalk_class_builder:register(#{
                className => 'BtBodyRaiseInstance',
                superclassRef => 'Object',
                fieldSpecs => #{},
                methodSpecs => #{
                    fail => fun(_Self) -> throw(Atom) end,
                    'doesNotUnderstand:args:' => fun(_Self, Selector, _) -> {dnu, Selector} end
                }
            }),
            beamtalk_test_class:with_class(Name, fun() ->
                Instance = class_send(Name, new, []),
                assert_raised(throw, Atom, fun() ->
                    {error, Error} = beamtalk_dispatch:lookup(fail, [], Instance, #{}, Name),
                    beamtalk_exception_handler:reraise(Error)
                end)
            end)
        end}
     || Atom <- ?ATOMS
    ]}.

%%% ----------------------------------------------------------------------------

on_every_route(Raise, Atom, Extra) ->
    Methods = maps:from_list([
        {Selector, raising(Raise, Atom, length(Args))}
     || {Selector, Args} <- [{fail, []}, {new, []}, {'new:', [#{}]} | constructors()]
    ]),
    with_class(maps:merge(Methods, Extra), fun(Name) ->
        [
            assert_raised(Raise, Atom, fun() -> Send(Name, Selector, Args) end)
         || {Selector, Args} <- [{fail, []}, {new, []}, {'new:', [#{}]} | constructors()],
            Send <- sends()
        ],
        ?assertMatch(
            {error, _}, beamtalk_class_dispatch_caller:run_method(Name, fail, [], default)
        )
    end).

raising(Raise, Atom, 0) -> fun(_Self) -> erlang:Raise(Atom) end;
raising(Raise, Atom, 1) -> fun(_Self, _Arg) -> erlang:Raise(Atom) end.

%% The error carries the term itself, and its class says how it was raised.
assert_raised(Raise, Atom, Send) ->
    try Send() of
        Value -> ?assertEqual({raised, Raise, Atom}, Value)
    catch
        error:#{?BT_CLASS_TAG_KEY := Tag, error := #beamtalk_error{details = Details}} ->
            ?assertMatch(#{reason := Atom}, Details),
            ?assertEqual(maps:get(Raise, #{throw => 'ThrowError', exit => 'ExitError'}), Tag)
    end.

constructors() ->
    [{startLink, []}, {'startLink:', [1]}].

sends() ->
    [fun class_send/3, fun beamtalk_class_dispatch:metaclass_object_send/3].

class_send(Name, Selector, Args) ->
    beamtalk_class_dispatch:class_send(Name, Selector, Args).

dnu() ->
    #{'doesNotUnderstand:args:' => fun(_Self, Selector, _Args) -> {dnu, Selector} end}.

with_class(ClassMethods, Fun) ->
    {ok, Name} = beamtalk_class_builder:register(#{
        className => 'BtBodyRaise',
        superclassRef => 'Object',
        fieldSpecs => #{},
        methodSpecs => #{},
        classMethods => ClassMethods
    }),
    beamtalk_test_class:with_class(Name, fun() -> Fun(Name) end).
