%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_meta_type_tests).

-moduledoc "Unit tests for beamtalk_meta_type.".

-include_lib("eunit/include/eunit.hrl").

%% The terms are the ones codegen emits: `meta_type_repr_matches_shared_fixture`
%% (crates/beamtalk-codegen/src/core_erlang/class_meta/tests.rs) asserts the
%% same file in the other direction.
to_binary_matches_shared_fixture_test_() ->
    Cases = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "meta_type_conformance.json"
    ]),
    ?assert(length(Cases) > 0),
    [
        {binary_to_list(Text), ?_assertEqual(Text, beamtalk_meta_type:to_binary(parse(Term)))}
     || #{<<"text">> := Text, <<"term">> := Term} <- Cases
    ].

parse(Text) ->
    {ok, Tokens, _} = erl_scan:string(binary_to_list(Text) ++ "."),
    {ok, Term} = erl_parse:parse_term(Tokens),
    Term.

to_binary_untyped_is_dynamic_test() ->
    ?assertEqual(<<"Dynamic">>, beamtalk_meta_type:to_binary(none)).

%% A module compiled before BT-6772: the whole type is one atom.
to_binary_flat_atom_of_an_older_module_test() ->
    ?assertEqual(<<"List(Integer)">>, beamtalk_meta_type:to_binary('List(Integer)')),
    ?assertEqual(<<"Symbol \\ #a">>, beamtalk_meta_type:to_binary('Symbol \\ #a')).

%% Reloading a class an older compiler built, with its fields unchanged, is not
%% a shape change: both encodings give one field shape.
older_and_newer_field_types_give_one_shape_test() ->
    Kinds = #{items => eager},
    Shape = beamtalk_class_metadata:normalize_field_shape(#{items => 'List(Integer) | Nil'}, Kinds),
    ?assertEqual(#{<<"items">> => {<<"List(Integer) | Nil">>, <<"eager">>}}, Shape),
    ?assertEqual(
        Shape,
        beamtalk_class_metadata:normalize_field_shape(
            #{items => {union, [{generic, 'List', ['Integer']}, 'Nil']}}, Kinds
        )
    ).

to_binary_unknown_shape_does_not_raise_test() ->
    ?assertEqual(<<"{future,'A'}">>, beamtalk_meta_type:to_binary({future, 'A'})).

%% `member_classes/1` answers the same for the flat atom and the structured term.
member_classes_test_() ->
    [
        ?_assertEqual(Expected, beamtalk_meta_type:member_classes(Type))
     || {Expected, Type} <- [
            {['Integer'], 'Integer'},
            {['List'], 'List(Port)'},
            {['List'], {generic, 'List', ['Port']}},
            {['List', 'Nil'], 'List(Port) | Nil'},
            {['List', 'Nil'], {union, [{generic, 'List', ['Port']}, 'Nil']}},
            {['Dictionary', 'Port'], 'Dictionary(Symbol, Integer | Nil) | Port'},
            {['Integer', 'String'], {intersection, 'Integer', 'String'}},
            {['Symbol'], {difference, 'Symbol', {singleton, a}}},
            %% The flat atoms of the two forms above, and a grouped operand.
            {['Integer', 'String'], 'Integer & String'},
            {['Symbol'], 'Symbol \\ #a'},
            {['Integer', 'String', 'Port'], '(Integer | String) & Port'},
            {['Integer', 'Port'], '(Integer \\ Nil) | Port'}
        ]
    ].

%% `mentions/2`, for the flat atom and the structured term.
mentions_test_() ->
    Alias = 'StageMode',
    [
        ?_assertEqual(Expected, beamtalk_meta_type:mentions(Type, Alias))
     || {Expected, Type} <- [
            {true, Alias},
            {true, {union, [Alias, {singleton, service}]}},
            {true, {generic, 'List', [{generic, 'Tree', [Alias]}]}},
            {true, {intersection, 'Symbol', Alias}},
            {true, {difference, 'Symbol', Alias}},
            {true, 'List(StageMode) | Nil'},
            {false, none},
            {false, 'StageModeKind'},
            {false, {singleton, Alias}},
            {false, {type_param, Alias, 0}},
            {false, 'Symbol \\ #StageMode'},
            {false, {future, Alias}}
        ]
    ].

member_classes_creates_no_atom_test() ->
    Type = {union, ['Integer', 'Nil', {singleton, metaTypeMemberClassProbe}]},
    ?assertEqual(['Integer', 'Nil'], beamtalk_meta_type:member_classes(Type)),
    Text = beamtalk_meta_type:to_binary(Type),
    ?assertEqual(error, beamtalk_text:to_existing_atom(Text)).
