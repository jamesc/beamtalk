%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_docs_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Unit tests for beamtalk_repl_docs module

Tests runtime-embedded documentation formatting and error handling.
Uses pure formatting functions for unit tests, and running runtime
for integration tests.
""".
-include_lib("eunit/include/eunit.hrl").

%%====================================================================
%% safe_to_existing_atom tests
%%====================================================================

safe_to_existing_atom_known_atom_test() ->
    %% 'ok' is always a known atom
    ?assertEqual({ok, ok}, beamtalk_repl_docs:safe_to_existing_atom(<<"ok">>)).

safe_to_existing_atom_empty_binary_test() ->
    ?assertEqual({error, badarg}, beamtalk_repl_docs:safe_to_existing_atom(<<>>)).

safe_to_existing_atom_unknown_atom_test() ->
    %% Random string unlikely to be an existing atom
    ?assertEqual(
        {error, badarg},
        beamtalk_repl_docs:safe_to_existing_atom(<<"xyzzy_not_an_atom_29384756">>)
    ).

safe_to_existing_atom_plus_operator_test() ->
    %% '+' should be a known atom (used in Erlang)
    ?assertEqual({ok, '+'}, beamtalk_repl_docs:safe_to_existing_atom(<<"+">>)).

safe_to_existing_atom_non_binary_test() ->
    %% Mirrors beamtalk_repl_server_tests:safe_to_existing_atom_non_binary_test/0
    %% beamtalk_repl_errors:safe_to_existing_atom/1 widens the
    %% accepted domain to any term, not just binaries.
    ?assertEqual({error, badarg}, beamtalk_repl_docs:safe_to_existing_atom(123)).

%%====================================================================
%% format_superclass tests
%%====================================================================

format_superclass_none_test() ->
    ?assertEqual([], beamtalk_repl_docs:format_superclass(none)).

format_superclass_with_class_test() ->
    Result = iolist_to_binary(beamtalk_repl_docs:format_superclass('Object')),
    ?assertEqual(<<" < Object">>, Result).

%%====================================================================
%% format_modifiers tests
%%====================================================================

format_modifiers_none_test() ->
    ?assertEqual(
        <<>>,
        beamtalk_repl_docs:format_modifiers(
            #{is_sealed => false, is_abstract => false}
        )
    ).

format_modifiers_sealed_test() ->
    ?assertEqual(
        <<"\n[sealed]">>,
        beamtalk_repl_docs:format_modifiers(
            #{is_sealed => true, is_abstract => false}
        )
    ).

format_modifiers_abstract_test() ->
    ?assertEqual(
        <<"\n[abstract]">>,
        beamtalk_repl_docs:format_modifiers(
            #{is_sealed => false, is_abstract => true}
        )
    ).

format_modifiers_sealed_and_abstract_test() ->
    ?assertEqual(
        <<"\n[sealed] [abstract]">>,
        beamtalk_repl_docs:format_modifiers(
            #{is_sealed => true, is_abstract => true}
        )
    ).

%% ADR 0071 Phase 5: internal visibility annotation
format_modifiers_internal_test() ->
    ?assertEqual(
        <<"\n[internal]">>,
        beamtalk_repl_docs:format_modifiers(
            #{is_sealed => false, is_abstract => false, is_internal => true}
        )
    ).

format_modifiers_internal_and_sealed_test() ->
    ?assertEqual(
        <<"\n[internal] [sealed]">>,
        beamtalk_repl_docs:format_modifiers(
            #{is_sealed => true, is_abstract => false, is_internal => true}
        )
    ).

format_modifiers_internal_and_abstract_test() ->
    ?assertEqual(
        <<"\n[internal] [abstract]">>,
        beamtalk_repl_docs:format_modifiers(
            #{is_sealed => false, is_abstract => true, is_internal => true}
        )
    ).

%% ADR 0071 Phase 5: internal method in format_method_output
format_method_output_internal_method_test() ->
    Result = beamtalk_repl_docs:format_method_output(
        'HttpClient',
        <<"buildHeaders:">>,
        'HttpClient',
        {<<"buildHeaders: request">>, <<"Builds HTTP headers.">>, false, true}
    ),
    ?assert(binary:match(Result, <<"== HttpClient >> buildHeaders: ==">>) =/= nomatch),
    ?assert(binary:match(Result, <<"[internal]">>) =/= nomatch),
    ?assertEqual(nomatch, binary:match(Result, <<"[sealed]">>)).

format_method_output_internal_and_sealed_method_test() ->
    Result = beamtalk_repl_docs:format_method_output(
        'HttpClient',
        <<"coreImpl:">>,
        'HttpClient',
        {<<"coreImpl: data">>, none, true, true}
    ),
    ?assert(binary:match(Result, <<"[internal]">>) =/= nomatch),
    ?assert(binary:match(Result, <<"[sealed]">>) =/= nomatch).

%% ADR 0071 Phase 5: format_method_line tests
format_method_line_plain_test() ->
    Result = beamtalk_repl_docs:format_method_line({foo, <<"foo">>, none, false, false}),
    ?assertEqual(<<"  foo">>, Result).

format_method_line_sealed_test() ->
    Result = beamtalk_repl_docs:format_method_line({foo, <<"foo">>, none, true, false}),
    ?assertEqual(<<"  foo [sealed]">>, Result).

format_method_line_internal_test() ->
    Result = beamtalk_repl_docs:format_method_line({foo, <<"foo">>, none, false, true}),
    ?assertEqual(<<"  foo [internal]">>, Result).

format_method_line_internal_and_sealed_test() ->
    Result = beamtalk_repl_docs:format_method_line({foo, <<"foo">>, none, true, true}),
    ?assertEqual(<<"  foo [internal] [sealed]">>, Result).

%%====================================================================
%% format_package_provenance tests
%%====================================================================

format_package_provenance_unknown_class_test() ->
    %% Unknown class returns empty binary
    ?assertEqual(<<>>, beamtalk_repl_docs:format_package_provenance('XyzzyNotAClass123')).

format_package_provenance_known_class_test() ->
    %% A stdlib class should return a package provenance line
    Result = beamtalk_repl_docs:format_package_provenance('Object'),
    case Result of
        <<>> ->
            %% If the runtime is not fully initialized, package_name may return nil
            ok;
        _ ->
            ?assertMatch(<<"\nPackage: ", _/binary>>, Result)
    end.

%%====================================================================
%% group_by_class tests
%%====================================================================

group_by_class_empty_test() ->
    ?assertEqual([], beamtalk_repl_docs:group_by_class([])).

group_by_class_single_class_test() ->
    Input = [{foo, 'Object'}, {bar, 'Object'}],
    Expected = [{'Object', [bar, foo]}],
    ?assertEqual(Expected, beamtalk_repl_docs:group_by_class(Input)).

group_by_class_multiple_classes_test() ->
    Input = [{foo, 'Object'}, {bar, 'Number'}, {baz, 'Object'}],
    Result = beamtalk_repl_docs:group_by_class(Input),
    ?assertEqual([{'Number', [bar]}, {'Object', [baz, foo]}], Result).

group_by_class_sorted_output_test() ->
    Input = [{z, 'B'}, {a, 'A'}, {m, 'B'}],
    Result = beamtalk_repl_docs:group_by_class(Input),
    %% Classes sorted alphabetically, selectors sorted within each class
    ?assertEqual([{'A', [a]}, {'B', [m, z]}], Result).

%%====================================================================
%% extract_see_also tests
%%====================================================================

extract_see_also_none_test() ->
    ?assertEqual([], beamtalk_repl_docs:extract_see_also(none)).

extract_see_also_no_tags_test() ->
    ?assertEqual([], beamtalk_repl_docs:extract_see_also(<<"Just a plain doc string.">>)).

extract_see_also_single_tag_test() ->
    Result = beamtalk_repl_docs:extract_see_also(<<"Some doc.\n@see Object">>),
    ?assertEqual([{'Object', <<>>}], Result).

extract_see_also_with_description_test() ->
    Result = beamtalk_repl_docs:extract_see_also(<<"@see Object (the base class)">>),
    ?assertEqual([{'Object', <<"the base class">>}], Result).

extract_see_also_multiple_tags_test() ->
    Doc = <<"Docs here.\n@see Value (immutable)\n@see Actor (concurrent)">>,
    Result = beamtalk_repl_docs:extract_see_also(Doc),
    ?assertEqual([{'Value', <<"immutable">>}, {'Actor', <<"concurrent">>}], Result).

%%====================================================================
%% alternative_classes tests
%%====================================================================

alternative_classes_object_test() ->
    Result = beamtalk_repl_docs:alternative_classes('Object'),
    ?assert(length(Result) > 0),
    Names = [N || {N, _} <- Result],
    ?assert(lists:member('Value', Names)),
    ?assert(lists:member('Actor', Names)).

alternative_classes_unknown_test() ->
    ?assertEqual([], beamtalk_repl_docs:alternative_classes('SomeRandomClass')).

%%====================================================================
%% format_see_also tests
%%====================================================================

format_see_also_empty_test() ->
    ?assertEqual(<<>>, beamtalk_repl_docs:format_see_also([])).

format_see_also_single_no_desc_test() ->
    Result = beamtalk_repl_docs:format_see_also([{'Object', <<>>}]),
    ?assert(binary:match(Result, <<"See also:">>) =/= nomatch),
    ?assert(binary:match(Result, <<"Object">>) =/= nomatch).

format_see_also_with_desc_test() ->
    Result = beamtalk_repl_docs:format_see_also([{'Value', <<"immutable data">>}]),
    ?assert(binary:match(Result, <<"See also:">>) =/= nomatch),
    %% Should contain the ASCII separator (no non-ASCII in binary literals)
    ?assert(binary:match(Result, <<" - ">>) =/= nomatch),
    ?assert(binary:match(Result, <<"immutable data">>) =/= nomatch).

%%====================================================================
%% build_see_also tests
%%====================================================================

build_see_also_deduplicates_test() ->
    %% Object has both alternatives and potentially @see tags — should deduplicate
    Result = beamtalk_repl_docs:build_see_also('Object', none, <<"@see Value (from doc)">>),
    Names = [N || {N, _} <- Result],
    %% Value should appear only once
    ?assertEqual(1, length([N || N <- Names, N =:= 'Value'])),
    %% @see tag description takes priority (first wins)
    {_, Desc} = lists:keyfind('Value', 1, Result),
    ?assertEqual(<<"from doc">>, Desc).

build_see_also_no_sources_test() ->
    %% Random class with no doc, no superclass, no alternatives
    Result = beamtalk_repl_docs:build_see_also('SomeRandomClass', none, none),
    ?assertEqual([], Result).

%%====================================================================
%% format_class_output tests (pure formatting, no runtime needed)
%%====================================================================

format_class_output_minimal_test() ->
    %% Class with no docs, no methods
    Result = beamtalk_repl_docs:format_class_output(
        'Empty',
        none,
        #{is_sealed => false, is_abstract => false},
        none,
        [],
        [],
        []
    ),
    ?assert(binary:match(Result, <<"== Empty ==">>) =/= nomatch),
    ?assert(binary:match(Result, <<":help">>) =/= nomatch),
    ?assertEqual(nomatch, binary:match(Result, <<"[sealed]">>)),
    ?assertEqual(nomatch, binary:match(Result, <<"[abstract]">>)).

format_class_output_with_superclass_test() ->
    Result = beamtalk_repl_docs:format_class_output(
        'Counter',
        'Actor',
        #{is_sealed => false, is_abstract => false},
        none,
        [],
        [],
        []
    ),
    ?assert(binary:match(Result, <<"== Counter < Actor ==">>) =/= nomatch).

format_class_output_with_module_doc_test() ->
    Result = beamtalk_repl_docs:format_class_output(
        'Integer',
        'Number',
        #{is_sealed => false, is_abstract => false},
        <<"Whole number arithmetic.">>,
        [],
        [],
        []
    ),
    ?assert(binary:match(Result, <<"== Integer < Number ==">>) =/= nomatch),
    ?assert(binary:match(Result, <<"Whole number arithmetic.">>) =/= nomatch).

format_class_output_with_own_methods_test() ->
    OwnDocs = [
        {'+', <<"+ other">>, <<"Add two numbers.">>, false, false},
        {'-', <<"- other">>, none, false, false}
    ],
    Result = beamtalk_repl_docs:format_class_output(
        'Integer',
        'Number',
        #{is_sealed => false, is_abstract => false},
        none,
        OwnDocs,
        [],
        []
    ),
    ?assert(binary:match(Result, <<"Instance methods:">>) =/= nomatch),
    ?assert(binary:match(Result, <<"+ other">>) =/= nomatch),
    ?assert(binary:match(Result, <<"- other">>) =/= nomatch).

format_class_output_with_inherited_methods_test() ->
    InheritedGrouped = [{'Object', [class, respondsTo]}],
    Result = beamtalk_repl_docs:format_class_output(
        'Integer',
        'Number',
        #{is_sealed => false, is_abstract => false},
        none,
        [],
        InheritedGrouped,
        []
    ),
    ?assert(binary:match(Result, <<"Inherited from Object (2 methods)">>) =/= nomatch),
    ?assert(binary:match(Result, <<"class, respondsTo">>) =/= nomatch).

format_class_output_inherited_truncation_test() ->
    %% More than 5 inherited methods should show "... (N more)"
    InheritedGrouped = [{'Object', [a, b, c, d, e, f, g]}],
    Result = beamtalk_repl_docs:format_class_output(
        'MyClass',
        none,
        #{is_sealed => false, is_abstract => false},
        none,
        [],
        InheritedGrouped,
        []
    ),
    ?assert(binary:match(Result, <<"7 methods">>) =/= nomatch),
    ?assert(binary:match(Result, <<"4 more)">>) =/= nomatch).

format_class_output_inherited_five_or_fewer_test() ->
    %% Exactly 5 methods should show all, no truncation
    InheritedGrouped = [{'Object', [a, b, c, d, e]}],
    Result = beamtalk_repl_docs:format_class_output(
        'MyClass',
        none,
        #{is_sealed => false, is_abstract => false},
        none,
        [],
        InheritedGrouped,
        []
    ),
    ?assert(binary:match(Result, <<"5 methods">>) =/= nomatch),
    ?assert(binary:match(Result, <<"a, b, c, d, e">>) =/= nomatch),
    ?assertEqual(nomatch, binary:match(Result, <<"more)">>)).

format_class_output_sealed_class_test() ->
    Result = beamtalk_repl_docs:format_class_output(
        'Integer',
        'Number',
        #{is_sealed => true, is_abstract => false},
        none,
        [],
        [],
        []
    ),
    ?assert(binary:match(Result, <<"[sealed]">>) =/= nomatch),
    ?assertEqual(nomatch, binary:match(Result, <<"[abstract]">>)).

format_class_output_abstract_class_test() ->
    Result = beamtalk_repl_docs:format_class_output(
        'ProtoObject',
        none,
        #{is_sealed => false, is_abstract => true},
        none,
        [],
        [],
        []
    ),
    ?assert(binary:match(Result, <<"[abstract]">>) =/= nomatch),
    ?assertEqual(nomatch, binary:match(Result, <<"[sealed]">>)).

format_class_output_sealed_method_test() ->
    OwnDocs = [
        {'+', <<"+ other">>, none, true, false},
        {'-', <<"- other">>, none, false, false}
    ],
    Result = beamtalk_repl_docs:format_class_output(
        'Integer',
        'Number',
        #{is_sealed => false, is_abstract => false},
        none,
        OwnDocs,
        [],
        []
    ),
    ?assert(binary:match(Result, <<"+ other [sealed]">>) =/= nomatch),
    %% Non-sealed method should not have [sealed]
    ?assertEqual(nomatch, binary:match(Result, <<"- other [sealed]">>)).

format_class_output_with_see_also_test() ->
    SeeAlso = [{'Value', <<"immutable data">>}, {'Actor', <<"concurrent processes">>}],
    Result = beamtalk_repl_docs:format_class_output(
        'Object',
        none,
        #{is_sealed => false, is_abstract => false},
        none,
        [],
        [],
        SeeAlso
    ),
    ?assert(binary:match(Result, <<"See also:">>) =/= nomatch),
    ?assert(binary:match(Result, <<"Value">>) =/= nomatch),
    ?assert(binary:match(Result, <<"Actor">>) =/= nomatch),
    ?assert(binary:match(Result, <<"immutable data">>) =/= nomatch).

format_class_output_no_see_also_test() ->
    Result = beamtalk_repl_docs:format_class_output(
        'MyClass',
        none,
        #{is_sealed => false, is_abstract => false},
        none,
        [],
        [],
        []
    ),
    ?assertEqual(nomatch, binary:match(Result, <<"See also:">>)).

%%====================================================================
%% format_method_output tests (pure formatting)
%%====================================================================

format_method_output_own_method_test() ->
    Result = beamtalk_repl_docs:format_method_output(
        'Integer',
        <<"+">>,
        'Integer',
        {<<"+ other: Integer -> Integer">>, <<"Adds numbers.">>, false, false}
    ),
    ?assert(binary:match(Result, <<"== Integer >> + ==">>) =/= nomatch),
    ?assert(binary:match(Result, <<"+ other: Integer -> Integer">>) =/= nomatch),
    ?assert(binary:match(Result, <<"Adds numbers.">>) =/= nomatch),
    %% Should NOT show "inherited from" since defining class == queried class
    ?assertEqual(nomatch, binary:match(Result, <<"inherited">>)),
    %% Should NOT show [sealed] for non-sealed method
    ?assertEqual(nomatch, binary:match(Result, <<"[sealed]">>)).

format_method_output_inherited_method_test() ->
    Result = beamtalk_repl_docs:format_method_output(
        'Integer', <<"class">>, 'Object', {<<"class">>, <<"Returns the class.">>, false, false}
    ),
    ?assert(binary:match(Result, <<"== Integer >> class ==">>) =/= nomatch),
    ?assert(binary:match(Result, <<"(inherited from Object)">>) =/= nomatch),
    ?assert(binary:match(Result, <<"Returns the class.">>) =/= nomatch).

format_method_output_no_doc_test() ->
    Result = beamtalk_repl_docs:format_method_output(
        'Counter', <<"increment">>, 'Counter', {<<"increment">>, none, false, false}
    ),
    ?assert(binary:match(Result, <<"== Counter >> increment ==">>) =/= nomatch),
    ?assert(binary:match(Result, <<"increment">>) =/= nomatch).

format_method_output_sealed_method_test() ->
    Result = beamtalk_repl_docs:format_method_output(
        'Integer',
        <<"+">>,
        'Integer',
        {<<"+ other: Integer -> Integer">>, <<"Adds numbers.">>, true, false}
    ),
    ?assert(binary:match(Result, <<"== Integer >> + ==">>) =/= nomatch),
    ?assert(binary:match(Result, <<"[sealed]">>) =/= nomatch),
    ?assert(binary:match(Result, <<"+ other: Integer -> Integer">>) =/= nomatch).

format_method_output_signature_with_types_test() ->
    Result = beamtalk_repl_docs:format_method_output(
        'List', <<"collect:">>, 'List', {<<"collect: block: Block -> List">>, none, false, false}
    ),
    ?assert(binary:match(Result, <<"== List >> collect: ==">>) =/= nomatch),
    ?assert(binary:match(Result, <<"collect: block: Block -> List">>) =/= nomatch).

format_method_output_unary_with_return_type_test() ->
    Result = beamtalk_repl_docs:format_method_output(
        'List', <<"size">>, 'List', {<<"size -> Integer">>, none, false, false}
    ),
    ?assert(binary:match(Result, <<"== List >> size ==">>) =/= nomatch),
    ?assert(binary:match(Result, <<"size -> Integer">>) =/= nomatch).

%%====================================================================
%% Class method signature in format_method_output
%%====================================================================

format_method_output_class_method_with_signature_test() ->
    %% Class methods should display their typed signature (not bare selector)
    Result = beamtalk_repl_docs:format_method_output(
        'MyWidget',
        <<"create:">>,
        'MyWidget',
        {<<"create: name: String -> MyWidget">>, none, false, false}
    ),
    ?assert(binary:match(Result, <<"== MyWidget >> create: ==">>) =/= nomatch),
    ?assert(binary:match(Result, <<"create: name: String -> MyWidget">>) =/= nomatch).

%%====================================================================
%% Metaclass documentation tests
%%====================================================================

format_metaclass_docs_test() ->
    Result = beamtalk_repl_docs:format_metaclass_docs(),
    ?assert(is_binary(Result)),
    ?assert(binary:match(Result, <<"== Metaclass ==">>) =/= nomatch),
    ?assert(binary:match(Result, <<"terminal sentinel">>) =/= nomatch),
    ?assert(binary:match(Result, <<"new">>) =/= nomatch),
    ?assert(binary:match(Result, <<"spawn">>) =/= nomatch),
    ?assert(binary:match(Result, <<"spawnWith:">>) =/= nomatch).

format_class_docs_metaclass_test() ->
    ?assertMatch({ok, _}, beamtalk_repl_docs:format_class_docs('Metaclass')),
    {ok, Result} = beamtalk_repl_docs:format_class_docs('Metaclass'),
    ?assert(binary:match(Result, <<"== Metaclass ==">>) =/= nomatch).

format_metaclass_method_doc_known_test() ->
    {ok, Result} = beamtalk_repl_docs:format_metaclass_method_doc(<<"spawn">>),
    ?assert(binary:match(Result, <<"== Metaclass >> spawn ==">>) =/= nomatch),
    ?assert(binary:match(Result, <<"actor">>) =/= nomatch).

format_metaclass_method_doc_new_test() ->
    {ok, Result} = beamtalk_repl_docs:format_metaclass_method_doc(<<"new">>),
    ?assert(binary:match(Result, <<"== Metaclass >> new ==">>) =/= nomatch),
    ?assert(binary:match(Result, <<"new instance">>) =/= nomatch).

format_metaclass_method_doc_unknown_test() ->
    ?assertMatch(
        {error, {method_not_found, 'Metaclass', <<"unknownMethod">>}},
        beamtalk_repl_docs:format_metaclass_method_doc(<<"unknownMethod">>)
    ).

format_method_doc_metaclass_test() ->
    ?assertMatch({ok, _}, beamtalk_repl_docs:format_method_doc('Metaclass', <<"spawn">>)),
    {ok, Result} = beamtalk_repl_docs:format_method_doc('Metaclass', <<"spawn">>),
    ?assert(binary:match(Result, <<"== Metaclass >> spawn ==">>) =/= nomatch).

format_method_doc_metaclass_unknown_test() ->
    ?assertMatch(
        {error, {method_not_found, 'Metaclass', <<"unknownMethod">>}},
        beamtalk_repl_docs:format_method_doc('Metaclass', <<"unknownMethod">>)
    ).

%%====================================================================
%% Integration tests (require running runtime with bootstrap)
%%====================================================================

%% Boots the real runtime + stdlib via the shared `beamtalk_test_boot`
%% fixture (extracted so `beamtalk_repl_ops_browse_tests`'s real-stdlib
%% delegate-callers regression test doesn't carry a second copy of this same
%% boot/wait sequence; moved into `beamtalk_test_support` once
%% `beamtalk_stdlib`'s EUnit suite needed the same boot sequence too),
%% blocking until `Integer` is registered.
integration_setup() ->
    beamtalk_test_boot:boot_real_stdlib('Integer').

format_class_docs_integer_test_() ->
    {setup, fun integration_setup/0, fun(_) -> ok end, [
        {"format_class_docs returns docs for Integer", fun() ->
            {ok, Result} = beamtalk_repl_docs:format_class_docs('Integer'),
            ?assert(is_binary(Result)),
            ?assert(binary:match(Result, <<"== Integer">>) =/= nomatch),
            ?assert(binary:match(Result, <<"Instance methods:">>) =/= nomatch),
            ?assert(binary:match(Result, <<":help">>) =/= nomatch)
        end},
        {"format_class_docs returns error for unknown class", fun() ->
            ?assertMatch(
                {error, {class_not_found, 'NoSuchClass12345'}},
                beamtalk_repl_docs:format_class_docs('NoSuchClass12345')
            )
        end}
    ]}.

%% BT-6261: the class row holds `none`, `nil`, a raw binary or a tagged String;
%% none of them may crash `format_class_docs/1`.
format_class_docs_doc_shapes_test_() ->
    {setup, fun integration_setup/0, fun(_) -> ok end, [
        {"nil doc leaves the description out", fun() ->
            with_class_doc('Integer', nil, fun() ->
                {ok, Result} = beamtalk_repl_docs:format_class_docs('Integer'),
                ?assert(binary:match(Result, <<"== Integer">>) =/= nomatch),
                ?assert(binary:match(Result, <<"Instance methods:">>) =/= nomatch),
                ?assertEqual(nomatch, binary:match(Result, <<"BT6261 marker">>))
            end)
        end},
        {"none doc leaves the description out", fun() ->
            with_class_doc('Integer', none, fun() ->
                ?assertMatch({ok, _}, beamtalk_repl_docs:format_class_docs('Integer'))
            end)
        end},
        {"tagged doc is shown as its text", fun() ->
            with_class_doc('Integer', {beamtalk_string, <<"BT6261 marker tagged">>}, fun() ->
                {ok, Result} = beamtalk_repl_docs:format_class_docs('Integer'),
                ?assert(binary:match(Result, <<"BT6261 marker tagged">>) =/= nomatch)
            end)
        end},
        {"binary doc is shown as its text", fun() ->
            with_class_doc('Integer', <<"BT6261 marker binary">>, fun() ->
                {ok, Result} = beamtalk_repl_docs:format_class_docs('Integer'),
                ?assert(binary:match(Result, <<"BT6261 marker binary">>) =/= nomatch)
            end)
        end}
    ]}.

%% Run `Fun` with `Class`'s published doc replaced, then put the original back.
with_class_doc(Class, Doc, Fun) ->
    Pid = beamtalk_runtime_api:ensure_class(Class),
    Original = beamtalk_runtime_api:class_doc(Pid),
    beamtalk_test_class_row:put_class_doc(Class, Doc),
    try
        Fun()
    after
        beamtalk_test_class_row:put_class_doc(Class, Original)
    end.

format_method_doc_known_test_() ->
    {setup, fun integration_setup/0, fun(_) -> ok end, [
        {"format_method_doc returns docs for Integer +", fun() ->
            {ok, Result} = beamtalk_repl_docs:format_method_doc('Integer', <<"+">>),
            ?assert(is_binary(Result)),
            ?assert(binary:match(Result, <<"== Integer >> + ==">>) =/= nomatch)
        end},
        {"format_method_doc returns error for unknown class", fun() ->
            ?assertMatch(
                {error, {class_not_found, 'NoSuchClass12345'}},
                beamtalk_repl_docs:format_method_doc('NoSuchClass12345', <<"foo">>)
            )
        end},
        {"format_method_doc returns error for unknown method", fun() ->
            ?assertMatch(
                {error, {method_not_found, 'Integer', <<"xyzzy_not_a_method">>}},
                beamtalk_repl_docs:format_method_doc('Integer', <<"xyzzy_not_a_method">>)
            )
        end},
        {"format_method_doc returns error for allMethods (not an instance method)", fun() ->
            %% allMethods is a class-side method; :h Integer allMethods should DNU
            ?assertMatch(
                {error, {method_not_found, 'Integer', <<"allMethods">>}},
                beamtalk_repl_docs:format_method_doc('Integer', <<"allMethods">>)
            )
        end},
        {"format_method_doc returns error for name (not an instance method)", fun() ->
            %% name is a class-side method; :h Integer name should DNU
            ?assertMatch(
                {error, {method_not_found, 'Integer', <<"name">>}},
                beamtalk_repl_docs:format_method_doc('Integer', <<"name">>)
            )
        end},
        {"format_method_doc returns error for reload (not an instance method)", fun() ->
            %% reload is a class-side method (Behaviour); :h Integer reload should DNU
            ?assertMatch(
                {error, {method_not_found, 'Integer', <<"reload">>}},
                beamtalk_repl_docs:format_method_doc('Integer', <<"reload">>)
            )
        end}
    ]}.

%% `method_doc_signature_resolved/3` is the reusable extraction the
%% System Browser's `browse-method-source` calls for a synthetic method — it must
%% return the SAME curated `{Doc, Signature}` that `:help` renders (so the browser
%% and `:help` never disagree), and `{null, null}` when the method cannot be
%% resolved.
method_doc_signature_resolved_test_() ->
    {setup, fun integration_setup/0, fun(_) -> ok end, [
        {"returns the real curated doc + signature for a documented class method", fun() ->
            Pid = beamtalk_class_registry:whereis_class('System'),
            {Doc, Sig} = beamtalk_repl_docs:method_doc_signature_resolved(
                Pid, true, 'getEnv:'
            ),
            ?assert(is_binary(Sig)),
            ?assert(is_binary(Doc)),
            %% The exact doc text `:help System getEnv:` shows — reused verbatim,
            %% not re-synthesized, so the browser pane matches `:help`.
            ?assert(binary:match(Doc, <<"environment variable">>) =/= nomatch)
        end},
        {"resolves an instance method's signature (Integer +)", fun() ->
            Pid = beamtalk_class_registry:whereis_class('Integer'),
            {_Doc, Sig} = beamtalk_repl_docs:method_doc_signature_resolved(Pid, false, '+'),
            ?assert(is_binary(Sig))
        end},
        {"an unresolvable method yields {null, null}", fun() ->
            Pid = beamtalk_class_registry:whereis_class('Integer'),
            ?assertEqual(
                {null, null},
                beamtalk_repl_docs:method_doc_signature_resolved(
                    Pid, false, 'xyzzy_not_a_method'
                )
            )
        end}
    ]}.

format_method_doc_class_side_test_() ->
    {setup, fun integration_setup/0, fun(_) -> ok end, [
        %% Class method doc comments should be displayed by :help
        {"format_method_doc_class_side shows doc text for System getEnv:", fun() ->
            {ok, Result} = beamtalk_repl_docs:format_method_doc_class_side(
                'System', <<"getEnv:">>
            ),
            ?assert(is_binary(Result)),
            ?assert(binary:match(Result, <<"getEnv:">>) =/= nomatch),
            %% The doc comment should be present (not just signature)
            ?assert(binary:match(Result, <<"environment variable">>) =/= nomatch)
        end},
        {"format_method_doc_class_side resolves allMethods on Integer", fun() ->
            {ok, Result} = beamtalk_repl_docs:format_method_doc_class_side(
                'Integer', <<"allMethods">>
            ),
            ?assert(is_binary(Result)),
            ?assert(binary:match(Result, <<"allMethods">>) =/= nomatch)
        end},
        {"format_method_doc_class_side resolves name on Integer", fun() ->
            {ok, Result} = beamtalk_repl_docs:format_method_doc_class_side('Integer', <<"name">>),
            ?assert(is_binary(Result)),
            ?assert(binary:match(Result, <<"name">>) =/= nomatch)
        end},
        {"format_method_doc_class_side returns error for unknown class", fun() ->
            ?assertMatch(
                {error, {class_not_found, 'NoSuchClass12345'}},
                beamtalk_repl_docs:format_method_doc_class_side('NoSuchClass12345', <<"foo">>)
            )
        end},
        {"format_method_doc_class_side resolves reload on Integer", fun() ->
            {ok, Result} = beamtalk_repl_docs:format_method_doc_class_side(
                'Integer', <<"reload">>
            ),
            ?assert(is_binary(Result)),
            ?assert(binary:match(Result, <<"reload">>) =/= nomatch)
        end},
        {"format_method_doc_class_side returns error for unknown method", fun() ->
            ?assertMatch(
                {error, {method_not_found, 'Integer', <<"xyzzy_not_a_class_method">>}},
                beamtalk_repl_docs:format_method_doc_class_side(
                    'Integer', <<"xyzzy_not_a_class_method">>
                )
            )
        end}
    ]}.

%% Value-type synthetic accessors (auto slot getters, `with*:` copy-
%% setters, keyword constructor) are emitted by codegen with no AST
%% MethodDefinition, so their CompiledMethod `__doc__` / `__signature__` used to
%% be nil and `:help` / the System Browser showed only the bare selector. Codegen
%% now injects a compiler-derived doc + signature for each. ChangeEntry's
%% `withSeq:` (auto copy-setter for the `seq :: Integer` slot) and `clean` (auto
%% getter for `clean :: Boolean`) are representative stdlib value accessors.
value_synthetic_accessor_docs_test_() ->
    {setup, fun integration_setup/0, fun(_) -> ok end, [
        {"ChangeEntry withSeq: CompiledMethod carries synthetic __doc__/__signature__", fun() ->
            beamtalk_test_boot:wait_for_class('ChangeEntry', 50),
            ClassPid = beamtalk_class_registry:whereis_class('ChangeEntry'),
            ?assert(is_pid(ClassPid)),
            Method = beamtalk_object_class_read:compiled_method_safe(
                ClassPid, instance, 'withSeq:'
            ),
            ?assert(is_map(Method)),
            Sig = maps:get('__signature__', Method, nil),
            Doc = maps:get('__doc__', Method, nil),
            ?assert(is_binary(Sig)),
            ?assert(is_binary(Doc)),
            ?assertEqual(<<"withSeq: aValue -> ChangeEntry">>, Sig),
            ?assertNotEqual(
                nomatch, binary:match(Doc, <<"Compiler-derived copy-setter">>)
            )
        end},
        {"format_method_doc surfaces the synthetic doc + signature for withSeq:", fun() ->
            beamtalk_test_boot:wait_for_class('ChangeEntry', 50),
            {ok, Result} = beamtalk_repl_docs:format_method_doc(
                'ChangeEntry', <<"withSeq:">>
            ),
            ?assert(is_binary(Result)),
            ?assertNotEqual(
                nomatch, binary:match(Result, <<"withSeq: aValue -> ChangeEntry">>)
            ),
            ?assertNotEqual(
                nomatch, binary:match(Result, <<"Compiler-derived copy-setter">>)
            )
        end},
        {"auto getter (clean) carries a synthetic signature from its slot type", fun() ->
            beamtalk_test_boot:wait_for_class('ChangeEntry', 50),
            ClassPid = beamtalk_class_registry:whereis_class('ChangeEntry'),
            Method = beamtalk_object_class_read:compiled_method_safe(ClassPid, instance, clean),
            ?assert(is_map(Method)),
            ?assertEqual(
                <<"clean -> Boolean">>, maps:get('__signature__', Method, nil)
            )
        end}
    ]}.

%%====================================================================
%% A class that is removed while its documentation is read (BT-6714)
%%====================================================================

-define(GONE_CLASS, 'BT6714DocsGone').

%% The walks read the class by name, and a name with no row raises `class_not_found`. The class
%% is removed right before the first read of its row by name (`Reader`): the answer is the
%% documented one for a class that is not there, not the raise.
class_removed_while_docs_are_read_test_() ->
    Gone = {error, {class_not_found, ?GONE_CLASS}},
    {setup, fun integration_setup/0, fun(_) -> ok end, [
        {Title, fun() -> ?assertEqual(Expected, with_removal_before(Reader, Arity, Read)) end}
     || {Title, Reader, Arity, Read, Expected} <- [
            {"format_class_docs/1", local_instance_method_infos_safe, 1,
                fun(_Pid) -> beamtalk_repl_docs:format_class_docs(?GONE_CLASS) end, Gone},
            {"format_method_doc/2", compiled_method_safe, 3,
                fun(_Pid) -> beamtalk_repl_docs:format_method_doc(?GONE_CLASS, <<"alpha">>) end,
                Gone},
            {"format_method_doc_class_side/2", local_class_method_selectors_safe, 1,
                fun(_Pid) ->
                    beamtalk_repl_docs:format_method_doc_class_side(?GONE_CLASS, <<"make">>)
                end,
                Gone},
            {"method_doc_signature_resolved/3", compiled_method_safe, 3,
                fun(Pid) -> beamtalk_repl_docs:method_doc_signature_resolved(Pid, false, alpha) end,
                {null, null}},
            {"method_doc_signature_resolved/3 by name", compiled_method_safe, 3,
                fun(_Pid) ->
                    beamtalk_repl_docs:method_doc_signature_resolved(?GONE_CLASS, false, alpha)
                end,
                {null, null}}
        ]
    ]}.

%% `Read(Pid)` for a class of its own, which is removed right before the first call of
%% `beamtalk_object_class_read:Reader/Arity` with the class's name.
with_removal_before(Reader, Arity, Read) ->
    {ok, Pid} = beamtalk_class_registrar:register(?GONE_CLASS, #{
        superclass => 'Object',
        instance_methods => #{alpha => #{arity => 0}},
        class_methods => #{make => #{block => fun(_ClassSelf) -> made end, arity => 1}}
    }),
    Test = self(),
    Remove = fun(Class) ->
        case Class =:= ?GONE_CLASS andalso self() =:= Test andalso put(?GONE_CLASS, true) of
            undefined ->
                beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(?GONE_CLASS);
            _ ->
                ok
        end
    end,
    Mocked =
        case Arity of
            1 ->
                fun(Class) ->
                    Remove(Class),
                    meck:passthrough([Class])
                end;
            3 ->
                fun(Class, Side, Selector) ->
                    Remove(Class),
                    meck:passthrough([Class, Side, Selector])
                end
        end,
    ok = meck:new(beamtalk_object_class_read, [passthrough, no_link]),
    try
        ok = meck:expect(beamtalk_object_class_read, Reader, Mocked),
        Answer = Read(Pid),
        ?assertEqual(undefined, beamtalk_class_registry:ensure_class(?GONE_CLASS)),
        Answer
    after
        meck:unload(beamtalk_object_class_read),
        erase(?GONE_CLASS)
    end.
