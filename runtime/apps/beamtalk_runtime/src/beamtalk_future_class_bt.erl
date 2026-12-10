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

Known, accepted gap: dispatch still routes the handle to `bt@stdlib@tuple`
(`module_for_value/1`), so `future size` and `future respondsTo: #size` succeed
while `Future canUnderstand: #size` is false. The handle is FFI-only, so the
divergence is limited to code that built one through FFI.
""".

-include("beamtalk.hrl").

-export([dispatch/4, has_method/1, register_class/0]).

-doc "No instance methods: every selector is `does_not_understand`.".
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
