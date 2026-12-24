%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_superclass_chain_tests).

%%% **DDD Context:** Object System Context

-include_lib("eunit/include/eunit.hrl").

%% The compiler asserts the same cases in `patterns::known_class`.
chain_matches_shared_fixture_test() ->
    Cases = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "superclass_chain_conformance.json"
    ]),
    ?assert(length(Cases) > 0),
    lists:foreach(
        fun(
            #{
                <<"class">> := C,
                <<"superclasses">> := Supers,
                <<"key">> := Key,
                <<"chain">> := Chain
            }
        ) ->
            Atom = fun(B) -> binary_to_atom(B, utf8) end,
            ?assertEqual(
                list_to_tuple(lists:map(Atom, Key)), beamtalk_superclass_chain:key(Atom(C))
            ),
            Expected =
                case Chain of
                    null -> undefined;
                    _ -> Atom(Chain)
                end,
            ?assertEqual(Expected, beamtalk_superclass_chain:encode(lists:map(Atom, Supers)))
        end,
        Cases
    ).
