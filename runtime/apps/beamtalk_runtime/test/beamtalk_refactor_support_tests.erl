%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_refactor_support_tests).

-moduledoc """
EUnit tests for beamtalk_refactor_support's class-name rule (BT-5728).
""".

-include_lib("eunit/include/eunit.hrl").

%% `renameTo:` checks its new name without the compiler port, so the Erlang
%% rule is pinned to the compiler's `is_valid_class_name` by
%% `class_name_conformance.json` (crates/beamtalk-core/src/source_analysis/mod.rs
%% reads the same file). Edit the JSON only: both sides pick it up.
class_name_conformance_test_() ->
    Cases = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "class_name_conformance.json"
    ]),
    ?assert(length(Cases) > 10),
    [
        {unicode:characters_to_list(Name), fun() ->
            ?assertEqual(Valid, beamtalk_refactor_support:is_valid_class_name(Name))
        end}
     || #{<<"name">> := Name, <<"valid">> := Valid} <- Cases
    ].

%% An atom is checked by its text.
class_name_atom_test() ->
    ?assert(beamtalk_refactor_support:is_valid_class_name('Point')),
    ?assertNot(beamtalk_refactor_support:is_valid_class_name('Point Bad')).
