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

%% With no compiler loaded (`beamtalk_compiler` undefined), the definition
%% site cannot be resolved, so `renameSelector:to:` is refused as the
%% no-workspace case, before anything changes: degrading would rename the
%% self/super sends but not the definition (BT-5728, BT-5803).
definition_selector_sites_without_compiler_is_no_workspace_test() ->
    ok = meck:new(beamtalk_class_refactor, [passthrough, no_link]),
    ok = meck:new(beamtalk_compiler, [non_strict, no_link]),
    try
        meck:expect(beamtalk_class_refactor, current_class_source, fun(_) ->
            <<"Object subclass: Foo\n  bar => 1\n">>
        end),
        meck:expect(beamtalk_compiler, find_definition_selector_spans, fun(_, _, _, _, _) ->
            erlang:error(undef)
        end),
        ?assertError(
            #{error := #beamtalk_error{kind = no_workspace}},
            beamtalk_selector_refactor:definition_selector_sites(
                <<"Object">>, instance, <<"bar">>, <<"baz">>
            )
        )
    after
        meck:unload(beamtalk_compiler),
        meck:unload(beamtalk_class_refactor)
    end.
