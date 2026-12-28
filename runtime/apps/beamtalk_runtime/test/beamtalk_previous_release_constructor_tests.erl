%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_previous_release_constructor_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
A class module that 0.11 compiled loads, and its constructors run in the caller (ADR 0167 §4).

0.11 wrote into the meta which class methods it had not proven safe to run in the caller
(`process_bound_class_selectors`) and which constructors a send could call itself
(`direct_constructors`). The runtime reads neither, and a module compiled now has none.
""".

-include_lib("eunit/include/eunit.hrl").

-define(MODULE_0_11, bt7201_previous_release).
-define(CLASS, 'BT7201PreviousRelease').
-define(CONSTRUCTORS, [{new, []}, {'new:', [1]}, {startLink, []}, {'startLink:', [1]}]).

constructors_test_() ->
    {setup,
        fun() ->
            {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
            ok = beamtalk_test_boot:boot_real_stdlib('Integer')
        end,
        fun(_) -> ok end, [
            {"loaded for the first time", fun() -> with_previous_release(fun run_here/0) end},
            {"loaded over the class compiled now, and replaced by it", fun reload/0}
        ]}.

%% Every way that a send reaches a class. Each constructor answers the process it ran in.
run_here() ->
    Class = beamtalk_class_object:new(?CLASS),
    [
        ?assertEqual({Selector, self()}, {Selector, Send(Selector, Args)})
     || {Selector, Args} <- ?CONSTRUCTORS,
        Send <- [
            fun(S, A) -> beamtalk_class_dispatch:class_send(?CLASS, S, A) end,
            fun(S, A) -> beamtalk_message_dispatch:send(Class, S, A) end
        ]
    ].

reload() ->
    with_previous_release(fun() ->
        [
            begin
                {?MODULE_0_11, Bin} = beamtalk_test_module:compile(source(Facts)),
                ok = beamtalk_test_module:load_binary(?MODULE_0_11, Bin),
                run_here()
            end
         || Facts <- [#{}, previous_facts(), #{}]
        ]
    end).

with_previous_release(Fun) ->
    beamtalk_test_module:with_module(?MODULE_0_11, source(previous_facts()), fun() ->
        beamtalk_test_class:with_class(?CLASS, Fun)
    end).

previous_facts() ->
    #{
        process_bound_class_selectors => [Selector || {Selector, _} <- ?CONSTRUCTORS],
        direct_constructors => []
    }.

%% A module shaped like a compiled one: `-on_load` registers the class.
source(Facts) ->
    Meta = Facts#{
        superclass => 'Object',
        module_abi => beamtalk_module_abi:abi(),
        fields => [],
        method_info => #{},
        class_method_info => #{S => #{arity => length(A)} || {S, A} <- ?CONSTRUCTORS},
        defines_user_class_new0 => true,
        defines_user_class_new1 => true
    },
    Info = #{
        superclass => 'Object',
        module => ?MODULE_0_11,
        instance_methods => #{},
        class_methods => #{},
        meta => Meta
    },
    lists:flatten([
        io_lib:format("-module(~p).\n-on_load(register_class/0).\n", [?MODULE_0_11]),
        "-export([new/0, class_new/1, 'class_new:'/2, class_startLink/1, 'class_startLink:'/2,\n"
        "    register_class/0]).\n",
        io_lib:format("new() -> class_new({'$beamtalk_class', ~p}).\n", [?CLASS]),
        "class_new(_Self) -> self().\n"
        "'class_new:'(_Self, _) -> self().\n"
        "class_startLink(_Self) -> self().\n"
        "'class_startLink:'(_Self, _) -> self().\n",
        io_lib:format(
            "register_class() ->\n"
            "    {ok, _} = beamtalk_class_registrar:register(~p, ~p),\n"
            "    ok.\n",
            [?CLASS, Info]
        )
    ]).
