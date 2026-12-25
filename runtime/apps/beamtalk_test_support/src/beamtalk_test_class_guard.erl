%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_class_guard).

%%% **DDD Context:** Runtime Context (test support)

-moduledoc "Takes the guards of a test's own classes away, which nothing does in a running system.".

-export([forget/1]).

-doc """
The classes have no guard, as before any code relied on them. Only for classes that no compiled module
of the node relies on: its call of the guard would be undefined.
""".
-spec forget([atom()]) -> ok.
forget(Classes) ->
    lists:foreach(
        fun(Class) ->
            Guard = beamtalk_class_guard:name(Class),
            _ = code:purge(Guard),
            _ = code:delete(Guard),
            _ = code:purge(Guard),
            none = beamtalk_class_guard:has_changed(Class)
        end,
        Classes
    ).
