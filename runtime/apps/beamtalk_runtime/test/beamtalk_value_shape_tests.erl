%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Hot Reload Context

-module(beamtalk_value_shape_tests).

-moduledoc """
EUnit tests for beamtalk_value_shape (BT-6773).

An instance older than a field is a stdlib `Value` with the field's key removed:
`RetryPolicy` has only fields with defaults, `NodeDown` (typed) one without.
Reloads of real classes are in
`tests/repl-protocol/cases/value_field_reload.btscript`.
""".
-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include("beamtalk_sentinel_tags.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

value_shape_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {atom_to_list(Name), Test}
     || {Name, Test} <- [
            {missing_field_answers_the_default, fun missing_field_answers_the_default/0},
            {missing_required_field_raises, fun missing_required_field_raises/0},
            {complete_adds_and_keeps_fields, fun complete_adds_and_keeps_fields/0},
            {complete_raises_only_for_a_field_asked_for,
                fun complete_raises_only_for_a_field_asked_for/0},
            {undeclared_field_raises, fun undeclared_field_raises/0},
            {method_of_another_shape_raises, fun method_of_another_shape_raises/0},
            {complete_holds_every_field_asked_for, fun complete_holds_every_field_asked_for/0},
            {class_not_loaded_raises, fun class_not_loaded_raises/0},
            {view_of_other_terms_is_current, fun view_of_other_terms_is_current/0},
            {view_lists_unset_fields, fun view_lists_unset_fields/0},
            {pattern_key_raises_as_map_get, fun pattern_key_raises_as_map_get/0},
            {current_never_raises, fun current_never_raises/0}
        ]
    ]}.

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    beamtalk_test_boot:boot_real_stdlib('Integer').

policy() -> 'bt@stdlib@retry_policy':new().
old_policy() -> maps:remove(initialInterval, policy()).

node_down() -> 'bt@stdlib@node_down':new().
old_node_down() -> maps:without([node, reason], node_down()).

missing_field_answers_the_default() ->
    ?assertEqual(1000, beamtalk_value_shape:missing_field(initialInterval, old_policy())),
    ?assertEqual(1000, 'bt@stdlib@retry_policy':'__method_initialInterval'(old_policy())).

missing_required_field_raises() ->
    ?assertBtError(
        shape_migration_failed,
        'NodeDown',
        node,
        beamtalk_value_shape:missing_field(node, old_node_down())
    ).

%% The copy is the method's `self`, and may be answered and stored, so it keeps
%% what the instance held.
complete_adds_and_keeps_fields() ->
    Old = (old_policy())#{removed => 1},
    ?assertEqual((policy())#{removed => 1}, beamtalk_value_shape:complete(Old, [initialInterval])).

complete_raises_only_for_a_field_asked_for() ->
    ?assertMatch(
        #{reason := unknown}, beamtalk_value_shape:complete(old_node_down(), [reason])
    ),
    ?assertBtError(
        shape_migration_failed,
        'NodeDown',
        node,
        beamtalk_value_shape:complete(old_node_down(), [reason, node])
    ).

undeclared_field_raises() ->
    ?assertBtError(
        shape_migration_failed,
        'RetryPolicy',
        removed,
        beamtalk_value_shape:missing_field(removed, policy())
    ),
    ?assertBtError(
        shape_migration_failed,
        'RetryPolicy',
        removed,
        beamtalk_value_shape:complete(policy(), [removed])
    ).

%% A method whose head asks for a field that the instance's loaded class does not
%% declare, as code of an older version still running after a reload does. The
%% method calls itself with the completed instance, so this must raise, not loop.
method_of_another_shape_raises() ->
    ?assertBtError(
        shape_migration_failed,
        'NodeDown',
        'bt@stdlib@retry_policy':'__method_retriesExhausted:'(node_down(), 1)
    ).

%% The retry ends because `complete/2` never answers without a field asked for.
complete_holds_every_field_asked_for() ->
    Fields = maps:keys(maps:without(beamtalk_tagged_map:internal_fields(), policy())),
    [
        ?assertEqual(
            policy(), beamtalk_value_shape:complete(maps:without(Gone, policy()), Asked)
        )
     || Gone <- [[F] || F <- Fields] ++ [Fields], Asked <- [Gone, Fields]
    ].

class_not_loaded_raises() ->
    ?assertBtError(
        class_not_found,
        'NoSuchValueShapeClass',
        x,
        beamtalk_value_shape:missing_field(x, #{'$beamtalk_class' => 'NoSuchValueShapeClass'})
    ).

view_of_other_terms_is_current() ->
    [
        ?assertEqual(current, beamtalk_value_shape:view(Term))
     || Term <- [
            #{},
            #{x => 1},
            #{'$beamtalk_class' => 'NoSuchValueShapeClass', x => 1},
            policy(),
            'bt@stdlib@set':new(),
            %% An actor's state: migrated, and may lack an unassigned `late` field.
            (old_policy())#{?BT_CLASS_MOD_KEY => 'bt@stdlib@retry_policy'}
        ]
    ].

view_lists_unset_fields() ->
    ?assertEqual(
        #{fields => #{reason => unknown}, unset => [node]},
        beamtalk_value_shape:view(old_node_down())
    ),
    ?assertEqual([node, reason], beamtalk_value_shape:current_fields(old_node_down())),
    ?assertEqual(current, beamtalk_value_shape:current_fields(node_down())).

pattern_key_raises_as_map_get() ->
    ?assertEqual(1000, beamtalk_value_shape:pattern_key(initialInterval, old_policy())),
    ?assertError({badkey, k}, beamtalk_value_shape:pattern_key(k, #{})),
    ?assertError({badkey, k}, beamtalk_value_shape:pattern_key(k, old_policy())),
    ?assertError({badmap, 1}, beamtalk_value_shape:pattern_key(k, 1)),
    ?assertBtError(
        shape_migration_failed,
        'NodeDown',
        node,
        beamtalk_value_shape:pattern_key(node, old_node_down())
    ).

current_never_raises() ->
    ?assertEqual(policy(), beamtalk_value_shape:current(old_policy())),
    ?assertNot(is_map_key(node, beamtalk_value_shape:current(old_node_down()))).
