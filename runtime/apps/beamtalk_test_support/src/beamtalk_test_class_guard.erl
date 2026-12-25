%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_class_guard).

%%% **DDD Context:** Runtime Context (test support)

-moduledoc "Puts the first version of `beamtalk_class_guard` back, which nothing does in a running system.".

-export([put_first_version_back/0]).

-doc """
Make `beamtalk_class_guard:changed/0` answer `false` again. Afterwards the test calls
`beamtalk_class_guard_swap:note_change/1`: another class that moved in this node still needs it.
""".
-spec put_first_version_back() -> ok.
put_first_version_back() ->
    case beamtalk_class_guard:changed() of
        false ->
            ok;
        true ->
            _ = persistent_term:erase(beamtalk_class_guard_swap),
            true = code:soft_purge(beamtalk_class_guard),
            {module, _} = code:load_file(beamtalk_class_guard),
            true = code:soft_purge(beamtalk_class_guard),
            false = beamtalk_class_guard:changed(),
            ok
    end.
