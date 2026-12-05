%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_selector_refactor_tests).

-moduledoc """
EUnit tests for beamtalk_selector_refactor's new-selector rule (BT-5803).
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% `renameSelector:to:` checks its new selector without the compiler port, so
%% the Erlang rule is pinned to the compiler's `validate_rename_selector` by
%% `rename_selector_conformance.json` (crates/beamtalk-core/src/method_source_walker.rs
%% reads the same file). Edit the JSON only: both sides pick it up.
rename_selector_conformance_test_() ->
    Cases = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "rename_selector_conformance.json"
    ]),
    ?assert(length(Cases) > 10),
    [
        {unicode:characters_to_list(Selector), fun() ->
            ?assertEqual(Valid, beamtalk_selector_refactor:is_valid_rename_selector(Selector))
        end}
     || #{<<"selector">> := Selector, <<"valid">> := Valid} <- Cases
    ].

%% An atom is checked by its text.
rename_selector_atom_test() ->
    ?assert(beamtalk_selector_refactor:is_valid_rename_selector('at:put:')),
    ?assertNot(beamtalk_selector_refactor:is_valid_rename_selector('bump bar')).

%% A refused selector is an `invalid_argument` naming the class and the
%% message sent; a valid one passes. No compiler is needed for either.
ensure_valid_new_selector_test() ->
    ?assertEqual(ok, beamtalk_selector_refactor:ensure_valid_new_selector('Foo', 'at:put:')),
    ?assertBtError(
        invalid_argument,
        'Foo',
        'renameSelector:to:',
        beamtalk_selector_refactor:ensure_valid_new_selector('Foo', <<"a:b">>)
    ).
