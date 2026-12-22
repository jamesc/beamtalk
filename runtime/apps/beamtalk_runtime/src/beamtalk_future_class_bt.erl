%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_future_class_bt).

%%% **DDD Context:** Object System Context

-moduledoc """
Minimal `Future` class stub (BT-5973).

A future handle (`{beamtalk_future, Pid}`, FFI-only since BT-5909) reports its
class as `Future`: `beamtalk_primitive:class_of/1` answers `'Future'`, so
`f class` needs a registered class object to resolve to. `Future` is a
runtime-only built-in (no `stdlib/src/*.bt` source; see
`RUNTIME_ONLY_BUILTIN_CLASSES`), so this hand-coded stub registers it during
bootstrap, the same way as `beamtalk_class_builder_bt`.

The stub has no instance methods of its own: a future handle dispatches
through the primitive path (`beamtalk_primitive:module_for_value/1`), and the
class only has to exist so reflection (`class`, `isKindOf:`, `printString` of
the class) works. No send ever awaits a future.

A send to the handle answers as a `Future` (`dispatch/3`, chosen by
`beamtalk_primitive:module_for_value/1`): the `Object` protocol, printed as
`#Future<...>`, and not the `Tuple` protocol of its term shape (BT-6887).
""".

-include("beamtalk.hrl").

-export([dispatch/3, dispatch/4, has_method/1, register_class/0]).

-doc "A send to a future handle: `Object`'s methods, printed as a `Future`.".
-spec dispatch(atom(), list(), {beamtalk_future, pid()}) -> term().
dispatch(printString, [], Self) ->
    beamtalk_primitive:string_from_binary(beamtalk_primitive:print_string(Self));
dispatch(Selector, Args, Self) ->
    ObjectModule = beamtalk_primitive:class_name_to_module('Object'),
    ObjectModule:dispatch(Selector, Args, Self).

-doc "No instance methods of the class itself (`Object`'s are inherited).".
-spec dispatch(atom(), list(), term(), map()) ->
    {reply, term(), map()} | {error, #beamtalk_error{}, map()}.
dispatch(Selector, _Args, _Self, State) ->
    beamtalk_bootstrap_stub:dnu('Future', Selector, State).

-doc "No instance methods.".
-spec has_method(atom()) -> boolean().
has_method(_) -> false.

-doc """
Register the sealed `Future` class (superclass `Object`) during bootstrap.
""".
-spec register_class() -> ok.
register_class() ->
    ClassInfo = #{
        name => 'Future',
        superclass => 'Object',
        module => beamtalk_future_class_bt,
        fields => [],
        is_sealed => true,
        class_methods => #{},
        instance_methods => #{}
    },
    beamtalk_bootstrap_stub:register('Future', ClassInfo, #{
        module => ?MODULE,
        registered_msg => "Registered Future (BT-5973 stub)",
        refresh_on_conflict => true
    }).
