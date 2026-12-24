%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_wire_tests).

%%% **DDD Context:** REPL Session Context

-include_lib("eunit/include/eunit.hrl").

%% BT-6921: a Beamtalk String is its text, as a value and as a map key.
tagged_string_is_its_text_test() ->
    ?assertEqual(
        #{<<"k">> => [<<"v">>]},
        beamtalk_repl_wire:project(#{{beamtalk_string, <<"k">>} => [{beamtalk_string, <<"v">>}]})
    ).
