%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_stdlib_calls_tests).

%%% **DDD Context:** Code Generation Context

-moduledoc """
Every call from one compiled stdlib module to another, or to itself through its
module name, is of a function that module exports (BT-7074).

Core Erlang does not check a remote call, so a generated call of a method by a
name the method's function does not have compiles, and is `undef` when it runs.
""".

-include_lib("eunit/include/eunit.hrl").

calls_between_stdlib_modules_resolve_test() ->
    Dir = filename:dirname(code:which('bt@stdlib@integer')),
    Modules = [
        begin
            {ok, {Module, [{imports, Imports}, {exports, Exports}]}} =
                beam_lib:chunks(Beam, [imports, exports]),
            {Module, Imports, Exports}
        end
     || Beam <- filelib:wildcard(filename:join(Dir, "bt@stdlib@*.beam"))
    ],
    Exports = #{Module => Exported || {Module, _, Exported} <- Modules},
    Calls = [
        {Caller, Call}
     || {Caller, Imports, _} <- Modules,
        {Module, _, _} = Call <- Imports,
        is_map_key(Module, Exports)
    ],
    ?assertNotEqual([], Calls),
    ?assertEqual(
        [],
        [
            {Caller, Call}
         || {Caller, {Module, Function, Arity} = Call} <- Calls,
            not lists:member({Function, Arity}, maps:get(Module, Exports))
        ]
    ).
