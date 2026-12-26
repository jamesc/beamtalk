%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_heritage_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
What `beamtalk_class_heritage` answers before the runtime has started (BT-7228).
""".

-include_lib("eunit/include/eunit.hrl").

%% A node where the runtime never started has no table of what each class was compiled for. Then
%% no class is stale, and asking must not crash.
stale_without_the_runtime_test_() ->
    {setup,
        fun() ->
            {ok, Peer, _Node} = peer:start_link(#{
                connection => standard_io, args => ["-pa" | code:get_path()]
            }),
            Peer
        end,
        fun peer:stop/1, fun(Peer) ->
            [
                %% White-box: the runtime never started on this peer, so the table must be missing.
                ?_assertEqual(
                    undefined, peer:call(Peer, ets, whereis, [beamtalk_class_compiled_for])
                ),
                ?_assertEqual([], peer:call(Peer, beamtalk_class_heritage, stale, []))
            ]
        end}.
