%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_error_tests).

-moduledoc """
EUnit tests for beamtalk_error module.

Tests error construction, field access, and formatted message generation.
""".
-include_lib("eunit/include/eunit.hrl").
-include("beamtalk_removed_names.hrl").
-include("beamtalk.hrl").

%%% Test: Create basic error with new/2
new_creates_error_with_kind_and_class_test() ->
    Error = beamtalk_error:new(does_not_understand, 'Integer'),
    ?assertEqual(does_not_understand, Error#beamtalk_error.kind),
    ?assertEqual('Integer', Error#beamtalk_error.class),
    ?assertEqual(undefined, Error#beamtalk_error.selector),
    ?assertEqual(undefined, Error#beamtalk_error.hint),
    ?assertEqual(#{}, Error#beamtalk_error.details).

%%% Test: Create error with new/3
new3_creates_error_with_selector_test() ->
    Error = beamtalk_error:new(does_not_understand, 'Integer', 'foo'),
    ?assertEqual(does_not_understand, Error#beamtalk_error.kind),
    ?assertEqual('Integer', Error#beamtalk_error.class),
    ?assertEqual('foo', Error#beamtalk_error.selector),
    ?assertEqual(undefined, Error#beamtalk_error.hint),
    ?assertEqual(
        {beamtalk_string, <<"Integer has no `foo`.">>}, Error#beamtalk_error.message
    ).

%%% Test: Create error with new/4
new4_creates_error_with_selector_and_hint_test() ->
    Hint = <<"Check spelling">>,
    Error = beamtalk_error:new(does_not_understand, 'Integer', 'foo', Hint),
    ?assertEqual(does_not_understand, Error#beamtalk_error.kind),
    ?assertEqual('Integer', Error#beamtalk_error.class),
    ?assertEqual('foo', Error#beamtalk_error.selector),
    ?assertEqual({beamtalk_string, Hint}, Error#beamtalk_error.hint),
    ?assertEqual(
        {beamtalk_string, <<"Integer has no `foo`.">>}, Error#beamtalk_error.message
    ).

%%% Test: with_selector/2 adds selector and updates message
with_selector_adds_selector_test() ->
    Error0 = beamtalk_error:new(does_not_understand, 'Integer'),
    Error = beamtalk_error:with_selector(Error0, 'foo'),
    ?assertEqual('foo', Error#beamtalk_error.selector),
    ?assertMatch(
        {beamtalk_string, <<"Integer has no `foo`.">>}, Error#beamtalk_error.message
    ).

%%% Test: with_hint/2 adds hint
with_hint_adds_hint_test() ->
    Hint = <<"Check spelling">>,
    Error0 = beamtalk_error:new(does_not_understand, 'Integer'),
    Error = beamtalk_error:with_hint(Error0, Hint),
    ?assertEqual({beamtalk_string, Hint}, Error#beamtalk_error.hint).

%%% Test: with_hint/2 with undefined is a no-op
with_hint_undefined_is_noop_test() ->
    Error0 = beamtalk_error:new(does_not_understand, 'Integer'),
    Error = beamtalk_error:with_hint(Error0, undefined),
    ?assertEqual(undefined, Error#beamtalk_error.hint).

%%% Test: with_hint/2 with atom converts to binary
with_hint_atom_converts_to_binary_test() ->
    Error0 = beamtalk_error:new(does_not_understand, 'Integer'),
    Error = beamtalk_error:with_hint(Error0, function_clause),
    ?assertEqual({beamtalk_string, <<"function_clause">>}, Error#beamtalk_error.hint).

%%% Test: with_hint/2 with tuple formats as binary
with_hint_tuple_formats_as_binary_test() ->
    Error0 = beamtalk_error:new(instantiation_error, 'Counter'),
    Error = beamtalk_error:with_hint(Error0, {error, function_clause}),
    ?assertMatch({beamtalk_string, _}, Error#beamtalk_error.hint),
    ?assertEqual({beamtalk_string, <<"{error,function_clause}">>}, Error#beamtalk_error.hint).

%%% Test: format/1 works with non-binary hints
format_with_tuple_hint_test() ->
    Error0 = beamtalk_error:new(instantiation_error, 'Counter'),
    Error1 = beamtalk_error:with_selector(Error0, 'spawnWith:'),
    Error = beamtalk_error:with_hint(Error1, {error, function_clause}),
    Formatted = beamtalk_error:format(Error),
    ?assert(is_binary(Formatted)),
    ?assertEqual(
        <<"Cannot call 'spawnWith:' on Counter\nHint: {error,function_clause}">>,
        Formatted
    ).

%%% Test: with_details/2 adds details map
with_details_adds_details_test() ->
    Details = #{arity => 2, expected => 1},
    Error0 = beamtalk_error:new(arity_mismatch, 'Counter'),
    Error = beamtalk_error:with_details(Error0, Details),
    ?assertEqual(Details, Error#beamtalk_error.details).

%%% Test: format/1 returns message when no hint
format_without_hint_test() ->
    Error0 = beamtalk_error:new(does_not_understand, 'Integer'),
    Error = beamtalk_error:with_selector(Error0, 'foo'),
    Formatted = beamtalk_error:format(Error),
    ?assert(is_binary(Formatted)),
    ?assertEqual(<<"Integer has no `foo`.">>, Formatted).

%%% Test: format/1 includes hint when present and always returns binary (not iolist)
format_with_hint_test() ->
    Error0 = beamtalk_error:new(does_not_understand, 'Integer'),
    Error1 = beamtalk_error:with_selector(Error0, 'foo'),
    Error = beamtalk_error:with_hint(
        Error1, <<"Check spelling or use 'respondsTo:' to verify method exists">>
    ),
    Formatted = beamtalk_error:format(Error),
    ?assert(is_binary(Formatted)),
    Expected =
        <<"Integer has no `foo`.">>,
    ?assertEqual(Expected, Formatted).

%%% Test: Pipeline style error construction
pipeline_construction_test() ->
    Error0 = beamtalk_error:new(does_not_understand, 'Counter'),
    Error1 = beamtalk_error:with_selector(Error0, 'foo'),
    Error2 = beamtalk_error:with_hint(Error1, <<"Did you mean 'getValue'?">>),
    Error = beamtalk_error:with_details(Error2, #{arity => 0}),

    ?assertEqual(does_not_understand, Error#beamtalk_error.kind),
    ?assertEqual('Counter', Error#beamtalk_error.class),
    ?assertEqual('foo', Error#beamtalk_error.selector),
    ?assertEqual({beamtalk_string, <<"Did you mean 'getValue'?">>}, Error#beamtalk_error.hint),
    ?assertEqual(#{arity => 0}, Error#beamtalk_error.details).

%%% Test: does_not_understand message generation
does_not_understand_message_test() ->
    Error1 = beamtalk_error:new(does_not_understand, 'Integer'),
    ?assertEqual(
        {beamtalk_string, <<"Integer does not understand message">>}, Error1#beamtalk_error.message
    ),

    Error2 = beamtalk_error:with_selector(Error1, 'foo'),
    ?assertEqual(
        {beamtalk_string, <<"Integer has no `foo`.">>}, Error2#beamtalk_error.message
    ).

%%% Test: immutable_value message generation
immutable_value_message_test() ->
    Error1 = beamtalk_error:new(immutable_value, 'Integer'),
    ?assertEqual(
        {beamtalk_string, <<"Cannot mutate Integer (immutable value)">>},
        Error1#beamtalk_error.message
    ),

    Error2 = beamtalk_error:with_selector(Error1, 'fieldAt:put:'),
    ?assertEqual(
        {beamtalk_string, <<"Cannot call 'fieldAt:put:' on Integer (immutable value)">>},
        Error2#beamtalk_error.message
    ).

%%% Test: arity_mismatch message generation
arity_mismatch_message_test() ->
    Error1 = beamtalk_error:new(arity_mismatch, 'Counter'),
    ?assertEqual(
        {beamtalk_string, <<"Wrong number of arguments to Counter method">>},
        Error1#beamtalk_error.message
    ),

    Error2 = beamtalk_error:with_selector(Error1, 'at:'),
    ?assertEqual(
        {beamtalk_string, <<"Wrong number of arguments to 'at:' on Counter">>},
        Error2#beamtalk_error.message
    ).

%%% Test: type_error message generation
type_error_message_test() ->
    Error1 = beamtalk_error:new(type_error, 'String'),
    ?assertEqual({beamtalk_string, <<"Type error in String">>}, Error1#beamtalk_error.message),

    Error2 = beamtalk_error:with_selector(Error1, '+'),
    ?assertEqual(
        {beamtalk_string, <<"Type error in '+' on String">>}, Error2#beamtalk_error.message
    ).

%%% Test: does_not_understand with hint (from design doc example)
does_not_understand_with_hint_test() ->
    Error0 = beamtalk_error:new(does_not_understand, 'Integer'),
    Error1 = beamtalk_error:with_selector(Error0, 'foo'),
    Error2 = beamtalk_error:with_hint(
        Error1, <<"Check spelling or use 'respondsTo:' to verify method exists">>
    ),
    Error = beamtalk_error:with_details(Error2, #{arity => 0}),

    ?assertEqual(does_not_understand, Error#beamtalk_error.kind),
    ?assertEqual('Integer', Error#beamtalk_error.class),
    ?assertEqual('foo', Error#beamtalk_error.selector),
    ?assertEqual(
        {beamtalk_string, <<"Integer has no `foo`.">>}, Error#beamtalk_error.message
    ),
    ?assertEqual(
        {beamtalk_string, <<"Check spelling or use 'respondsTo:' to verify method exists">>},
        Error#beamtalk_error.hint
    ),
    ?assertEqual(#{arity => 0}, Error#beamtalk_error.details),

    Formatted = iolist_to_binary(beamtalk_error:format(Error)),
    Expected =
        <<"Integer has no `foo`.">>,
    ?assertEqual(Expected, Formatted).

%%% Tests for new error kinds

class_not_found_message_test() ->
    Error = beamtalk_error:new(class_not_found, 'Counter'),
    ?assertEqual(
        {beamtalk_string, <<"No class is called `Counter`.">>}, Error#beamtalk_error.message
    ),
    ErrorWithSel = beamtalk_error:with_selector(Error, increment),
    ?assertEqual(
        {beamtalk_string, <<"No class is called `Counter`.">>},
        ErrorWithSel#beamtalk_error.message
    ).

no_superclass_message_test() ->
    Error = beamtalk_error:new(no_superclass, 'ProtoObject'),
    ?assertEqual(
        {beamtalk_string, <<"ProtoObject has no superclass">>}, Error#beamtalk_error.message
    ),
    ErrorWithSel = beamtalk_error:with_selector(Error, someMethod),
    ?assertEqual(
        {beamtalk_string,
            <<"ProtoObject has no superclass (cannot resolve 'someMethod' via super)">>},
        ErrorWithSel#beamtalk_error.message
    ).

class_already_exists_message_test() ->
    Error = beamtalk_error:new(class_already_exists, 'Counter'),
    ?assertEqual(
        {beamtalk_string, <<"Class 'Counter' already exists">>}, Error#beamtalk_error.message
    ).

internal_error_message_test() ->
    Error = beamtalk_error:new(internal_error, 'Runtime'),
    ?assertEqual({beamtalk_string, <<"Internal error in Runtime">>}, Error#beamtalk_error.message),
    ErrorWithSel = beamtalk_error:with_selector(Error, dispatch),
    ?assertEqual(
        {beamtalk_string, <<"Internal error in 'dispatch' on Runtime">>},
        ErrorWithSel#beamtalk_error.message
    ).

dispatch_error_message_test() ->
    Error = beamtalk_error:new(dispatch_error, 'Counter'),
    ?assertEqual({beamtalk_string, <<"Dispatch error for Counter">>}, Error#beamtalk_error.message),
    ErrorWithSel = beamtalk_error:with_selector(Error, increment),
    ?assertEqual(
        {beamtalk_string, <<"Dispatch error for 'increment' on Counter">>},
        ErrorWithSel#beamtalk_error.message
    ).

callback_failed_message_test() ->
    Error = beamtalk_error:new(callback_failed, 'Actor'),
    ?assertEqual({beamtalk_string, <<"Callback failed for Actor">>}, Error#beamtalk_error.message),
    ErrorWithSel = beamtalk_error:with_selector(Error, 'on_actor_spawned'),
    ?assertEqual(
        {beamtalk_string, <<"Callback 'on_actor_spawned' failed for Actor">>},
        ErrorWithSel#beamtalk_error.message
    ).

%%% Test: raise/1 wraps and throws as Exception tagged map (ADR 0015)
raise_wraps_and_throws_test() ->
    Error = beamtalk_error:new(does_not_understand, 'Integer'),
    Error1 = beamtalk_error:with_selector(Error, 'foo'),
    try
        beamtalk_error:raise(Error1)
    catch
        error:Caught ->
            ?assertMatch(#{'$beamtalk_class' := _, error := _}, Caught),
            #{'$beamtalk_class' := _, error := Inner} = Caught,
            ?assertEqual(does_not_understand, Inner#beamtalk_error.kind),
            ?assertEqual('Integer', Inner#beamtalk_error.class),
            ?assertEqual('foo', Inner#beamtalk_error.selector)
    end.

%%% Test: raise/1 produces correct exception class based on error kind
raise_produces_exception_class_test() ->
    Error = beamtalk_error:new(type_error, 'String'),
    try
        beamtalk_error:raise(Error)
    catch
        error:#{'$beamtalk_class' := Class} ->
            ?assertEqual('TypeError', Class)
    end.

%%% Test: raise_type_error/3 constructs and raises a type_error
raise_type_error_raises_wrapped_type_error_test() ->
    try
        beamtalk_error:raise_type_error('Binary', as_string, {expected, binary})
    catch
        error:#{'$beamtalk_class' := 'TypeError', error := Inner} ->
            ?assertEqual(type_error, Inner#beamtalk_error.kind),
            ?assertEqual('Binary', Inner#beamtalk_error.class),
            ?assertEqual(as_string, Inner#beamtalk_error.selector),
            ?assertEqual({beamtalk_string, <<"{expected,binary}">>}, Inner#beamtalk_error.hint)
    end.

%%% Tests: raise_type_error/4 and raise_type_error_message/3 (BT-4686)

caught_error(Fun) ->
    try
        Fun(),
        no_error
    catch
        error:#{'$beamtalk_class' := 'TypeError', error := Inner} -> Inner
    end.

raise_type_error_4_attaches_details_test() ->
    Inner = caught_error(fun() ->
        beamtalk_error:raise_type_error('Ets', 'at:', <<"bad">>, #{type => foo})
    end),
    ?assertEqual(type_error, Inner#beamtalk_error.kind),
    ?assertEqual('Ets', Inner#beamtalk_error.class),
    ?assertEqual('at:', Inner#beamtalk_error.selector),
    ?assertEqual({beamtalk_string, <<"bad">>}, Inner#beamtalk_error.hint),
    ?assertEqual(#{type => foo}, Inner#beamtalk_error.details).

raise_type_error_4_matches_inline_build_test() ->
    Built = beamtalk_error:with_details(
        beamtalk_error:with_hint(
            beamtalk_error:with_selector(beamtalk_error:new(type_error, 'Block'), fork), <<"h">>
        ),
        #{got => 1}
    ),
    Inline = beamtalk_error:with_message(Built, <<"`fork` got 1. h.">>),
    ?assertEqual(
        Inline,
        caught_error(fun() ->
            beamtalk_error:raise_type_error('Block', fork, <<"h">>, #{got => 1})
        end)
    ).

raise_type_error_message_overrides_message_without_hint_test() ->
    Inline = beamtalk_error:with_message(
        beamtalk_error:with_selector(beamtalk_error:new(type_error, 'Beamtalk'), 'x:'), <<"m">>
    ),
    Inner = caught_error(fun() ->
        beamtalk_error:raise_type_error_message('Beamtalk', 'x:', <<"m">>)
    end),
    ?assertEqual(Inline, Inner),
    ?assertEqual(undefined, Inner#beamtalk_error.hint).

%%% Tests: format_safe/1

format_safe_with_beamtalk_error_test() ->
    Error = beamtalk_error:new(class_not_found, 'HTTPClient'),
    Result = beamtalk_error:format_safe(Error),
    ?assert(is_binary(Result)),
    ?assertNotEqual(nomatch, binary:match(Result, <<"HTTPClient">>)).

format_safe_with_non_error_term_test() ->
    Result = beamtalk_error:format_safe(some_atom),
    ?assert(is_binary(Result)),
    ?assertNotEqual(nomatch, binary:match(Result, <<"some_atom">>)).

format_safe_with_tuple_test() ->
    Result = beamtalk_error:format_safe({badmatch, 42}),
    ?assert(is_binary(Result)),
    ?assertNotEqual(nomatch, binary:match(Result, <<"badmatch">>)).

%%% Tests: format_safe/2

format_safe_2_extracts_error_from_stacktrace_test() ->
    BtError = beamtalk_error:new(does_not_understand, 'UndefinedObject', config),
    %% Simulate a stacktrace-like tuple that embeds a beamtalk_error
    FakeStack =
        {12345,
            [{error, #{error => BtError, '$beamtalk_class' => 'RuntimeError'}, {67890, true, []}}],
            []},
    Result = beamtalk_error:format_safe({error, function_clause}, FakeStack),
    ?assert(is_binary(Result)),
    %% Should extract the DNU message, not just "{error,function_clause}"
    ?assertNotEqual(nomatch, binary:match(Result, <<"nil has no `config`">>)).

format_safe_2_uses_reason_when_it_is_beamtalk_error_test() ->
    BtError = beamtalk_error:new(class_not_found, 'MyClass'),
    Result = beamtalk_error:format_safe(BtError, []),
    ?assert(is_binary(Result)),
    ?assertNotEqual(nomatch, binary:match(Result, <<"MyClass">>)).

format_safe_2_falls_back_when_no_beamtalk_error_test() ->
    Result = beamtalk_error:format_safe({error, badarg}, {some, tuple}),
    ?assert(is_binary(Result)),
    ?assertNotEqual(nomatch, binary:match(Result, <<"badarg">>)).

%%% Tests: extract_beamtalk_error/2

extract_beamtalk_error_finds_record_test() ->
    Error = beamtalk_error:new(runtime_error, 'TestClass'),
    ?assertEqual(Error, beamtalk_error:extract_beamtalk_error(Error, 3)).

extract_beamtalk_error_finds_in_map_test() ->
    Error = beamtalk_error:new(runtime_error, 'TestClass'),
    Map = #{error => Error, '$beamtalk_class' => 'RuntimeError'},
    ?assertEqual(Error, beamtalk_error:extract_beamtalk_error(Map, 3)).

extract_beamtalk_error_finds_in_nested_tuple_test() ->
    Error = beamtalk_error:new(does_not_understand, 'Foo', bar),
    Nested = {12345, [{error, #{error => Error}, {67890, true, []}}], []},
    ?assertEqual(Error, beamtalk_error:extract_beamtalk_error(Nested, 5)).

extract_beamtalk_error_returns_undefined_test() ->
    ?assertEqual(undefined, beamtalk_error:extract_beamtalk_error({1, 2, 3}, 3)).

extract_beamtalk_error_respects_depth_limit_test() ->
    Error = beamtalk_error:new(runtime_error, 'Deep'),
    %% Error nested 3 levels deep, but depth limit is 1
    Nested = {a, {b, Error}},
    ?assertEqual(undefined, beamtalk_error:extract_beamtalk_error(Nested, 1)).

%%% Tests: format_reason/2

format_reason_with_beamtalk_error_record_test() ->
    Error = beamtalk_error:new(actor_dead, 'Counter'),
    Result = beamtalk_error:format_reason(error, Error),
    ?assert(is_binary(Result)),
    ?assertEqual(<<"This Counter has ended. (Counter:actor_dead)">>, Result).

format_reason_with_exception_tagged_map_test() ->
    Error = beamtalk_error:new(does_not_understand, 'String'),
    Error1 = beamtalk_error:with_selector(Error, 'push:'),
    Wrapped = #{'$beamtalk_class' => 'NoSuchMethodError', error => Error1},
    Result = beamtalk_error:format_reason(error, Wrapped),
    ?assert(is_binary(Result)),
    ?assertEqual(<<"String has no `push:`. (String:does_not_understand)">>, Result).

format_reason_with_arbitrary_term_test() ->
    Result = beamtalk_error:format_reason(error, {badmatch, 42}),
    ?assert(is_binary(Result)),
    ?assertEqual(<<"error:{badmatch,42}">>, Result).

%%% Tests: with_message/2 (atom and fallback clauses)

with_message_atom_converts_to_binary_test() ->
    Error0 = beamtalk_error:new(user_error, 'Widget'),
    Error = beamtalk_error:with_message(Error0, no_such_method),
    ?assertEqual({beamtalk_string, <<"no_such_method">>}, Error#beamtalk_error.message).

with_message_tuple_formats_as_binary_test() ->
    Error0 = beamtalk_error:new(user_error, 'Widget'),
    Error = beamtalk_error:with_message(Error0, {badarg, 99}),
    ?assertEqual({beamtalk_string, <<"{badarg,99}">>}, Error#beamtalk_error.message).

%%% Tests: generate_message/3 — missing error kinds

%% Chore: `chars_to_binary/1` is the shared encoder for formatted error text.
chars_to_binary_encodes_utf8_test() ->
    ?assertEqual(
        unicode:characters_to_binary("x_\x{3bb}:"),
        beamtalk_error:chars_to_binary(io_lib:format("~ts", [list_to_atom("x_\x{3bb}:")]))
    ),
    ?assertEqual(<<"plain">>, beamtalk_error:chars_to_binary(["pl", <<"ain">>])).

%% Plain `~p` printed UTF-8 bytes as latin1 chars, which `chars_to_binary/1`
%% then encoded a second time ("cafÃ©"). The swept sites use `~tp`.
utf8_text_in_term_is_not_double_encoded_test() ->
    E = beamtalk_error:with_message(
        beamtalk_error:new(type_error, 'Foo'), {x, <<"caf", 195, 169>>}
    ),
    {beamtalk_string, Msg} = E#beamtalk_error.message,
    ?assertEqual(<<"{x,<<\"caf", 195, 169, "\"/utf8>>}">>, Msg).

%% Chore: hints and `format/1` reasons holding codepoints above 255 don't badarg.
unicode_hint_and_reason_test() ->
    %% A name no other test mints: atoms are VM-global, and the proxy tests
    %% rely on `x_\x{3bb}` not existing yet.
    Atom = list_to_atom("bt_unicode_hint_\x{3bb}"),
    E0 = beamtalk_error:new(type_error, 'Foo'),
    E1 = beamtalk_error:with_hint(E0, {missing, Atom}),
    ?assertMatch({beamtalk_string, B} when is_binary(B), E1#beamtalk_error.hint),
    E2 = E0#beamtalk_error{details = #{signal_reason => Atom}},
    ?assert(is_binary(beamtalk_error:format(E2))).

%% BT-4230: the `Reason:` line renders nested Beamtalk values Beamtalk-style.
reason_line(Reason) ->
    E = (beamtalk_error:new(type_error, 'Foo'))#beamtalk_error{
        message = <<"boom">>, details = #{signal_reason => Reason}
    },
    Out = beamtalk_error:format(E),
    [_, Line] = binary:split(Out, <<"\nReason: ">>),
    Line.

reason_nested_string_test() ->
    ?assertEqual(
        <<"{#io, \"disk full\"}">>,
        reason_line({io, {beamtalk_string, <<"disk full">>}})
    ).

reason_symbol_test() ->
    ?assertEqual(<<"#econnreset">>, reason_line(econnreset)),
    ?assertEqual(<<"#(#a, nil, true, 3)">>, reason_line([a, nil, true, 3])).

%% BT-6247: a reason symbol prints as its source literal, quoted when the bare
%% spelling would not read back, the same as `Symbol printString`.
reason_symbol_quoted_test() ->
    ?assertEqual(<<"#'foo bar'">>, reason_line('foo bar')),
    ?assertEqual(<<"#'w1@localhost'">>, reason_line('w1@localhost')),
    ?assertEqual(<<"#'it''s'">>, reason_line('it\'s')),
    ?assertEqual(<<"#at:put:">>, reason_line('at:put:')),
    ?assertEqual(<<"#(#'foo bar', #+)">>, reason_line(['foo bar', '+'])).

reason_exception_as_reason_test() ->
    Inner = (beamtalk_error:new(type_error, 'Foo'))#beamtalk_error{message = <<"inner">>},
    Wrapped = #{
        '$beamtalk_class' => 'Error',
        error => Inner,
        stacktrace => [{lists, seq, 2, [{file, "lists.erl"}, {line, 1}]}]
    },
    ?assertEqual(<<"inner">>, reason_line(Wrapped)).

reason_large_is_bounded_test() ->
    Big = [{beamtalk_string, binary:copy(<<"x">>, 500)} || _ <- lists:seq(1, 10000)],
    Line = reason_line(Big),
    ?assert(byte_size(Line) =< 2048 + 3),
    ?assertEqual(<<"...">>, binary:part(Line, byte_size(Line), -3)),
    Deep = lists:foldl(fun(_, Acc) -> {Acc} end, leaf, lists:seq(1, 1000)),
    ?assert(byte_size(reason_line(Deep)) =< 2048 + 3).

%% Shared subterms expand exponentially; the walker's node budget bounds the
%% work, not just the output.
reason_shared_subterm_expansion_is_bounded_test() ->
    L1 = lists:duplicate(50, [x]),
    L6 = lists:foldl(fun(_, Acc) -> lists:duplicate(50, Acc) end, L1, lists:seq(1, 5)),
    Line = reason_line(L6),
    ?assert(byte_size(Line) =< 2048 + 3),
    Wide = list_to_tuple(lists:seq(1, 100000)),
    ?assert(byte_size(reason_line(Wide)) =< 2048 + 3).

%% Invalid UTF-8 inside a reason string never raises from the formatter.
reason_invalid_utf8_does_not_raise_test() ->
    ?assert(is_binary(reason_line({beamtalk_string, <<255, 254, 253>>}))),
    ?assert(is_binary(reason_line({io, <<255, 254>>}))),
    %% improper list / map fallbacks are bounded by chars_limit
    Shared = lists:foldl(fun(_, Acc) -> lists:duplicate(50, Acc) end, [x], lists:seq(1, 5)),
    ?assert(byte_size(reason_line([Shared | tail])) =< 2048 + 3),
    ?assert(byte_size(reason_line(#{k => Shared})) =< 2048 + 3).

%% A huge binary is cut before rendering; a multibyte char at the cut stays valid.
reason_huge_binary_is_cut_test() ->
    Big = <<"a", (binary:copy(<<"\x{3bb}"/utf8>>, 100000))/binary>>,
    Line = reason_line({beamtalk_string, Big}),
    ?assert(byte_size(Line) =< 2048 + 8),
    ?assert(is_binary(unicode:characters_to_binary(Line))),
    ?assertEqual(<<"...">>, binary:part(Line, byte_size(Line), -3)),
    ?assert(byte_size(reason_line(binary:copy(<<"y">>, 1000000))) =< 2048 + 8).

%% BT-4241: selectors with codepoints above 255 render as UTF-8, not badarg.
generate_message_unicode_selector_test() ->
    Sel = list_to_atom("x_\x{3bb}:"),
    ?assertEqual(
        unicode:characters_to_binary("Foo has no `x_\x{3bb}:`."),
        beamtalk_error:generate_message(does_not_understand, 'Foo', Sel)
    ),
    ?assertEqual(
        unicode:characters_to_binary("Foo has no `x_\x{3bb}:`."),
        beamtalk_error:generate_message(
            does_not_understand, 'Foo', unicode:characters_to_binary("x_\x{3bb}:")
        )
    ),
    ?assertEqual(
        unicode:characters_to_binary("Type error in 'x_\x{3bb}:' on Foo"),
        beamtalk_error:generate_message(type_error, 'Foo', Sel)
    ).

actor_dead_message_test() ->
    Error1 = beamtalk_error:new(actor_dead, 'Counter'),
    ?assertEqual(
        {beamtalk_string, <<"This Counter has ended.">>}, Error1#beamtalk_error.message
    ),

    Error2 = beamtalk_error:with_selector(Error1, 'increment'),
    ?assertEqual(
        {beamtalk_string, <<"This Counter has ended.">>},
        Error2#beamtalk_error.message
    ).

file_not_found_message_test() ->
    Error1 = beamtalk_error:new(file_not_found, 'File'),
    ?assertEqual({beamtalk_string, <<"File: file not found">>}, Error1#beamtalk_error.message),

    Error2 = beamtalk_error:with_selector(Error1, 'open'),
    ?assertEqual(
        {beamtalk_string, <<"File 'open': file not found">>}, Error2#beamtalk_error.message
    ).

permission_denied_message_test() ->
    Error1 = beamtalk_error:new(permission_denied, 'File'),
    ?assertEqual({beamtalk_string, <<"File: permission denied">>}, Error1#beamtalk_error.message),

    Error2 = beamtalk_error:with_selector(Error1, 'write'),
    ?assertEqual(
        {beamtalk_string, <<"File 'write': permission denied">>}, Error2#beamtalk_error.message
    ).

io_error_message_test() ->
    Error1 = beamtalk_error:new(io_error, 'FileHandle'),
    ?assertEqual({beamtalk_string, <<"FileHandle: I/O error">>}, Error1#beamtalk_error.message),

    Error2 = beamtalk_error:with_selector(Error1, 'read'),
    ?assertEqual(
        {beamtalk_string, <<"FileHandle 'read': I/O error">>}, Error2#beamtalk_error.message
    ).

user_error_message_test() ->
    Error1 = beamtalk_error:new(user_error, 'Widget'),
    ?assertEqual({beamtalk_string, <<"Error">>}, Error1#beamtalk_error.message),

    Error2 = beamtalk_error:with_selector(Error1, badarg),
    ?assertEqual({beamtalk_string, <<"badarg">>}, Error2#beamtalk_error.message).

stdlib_shadowing_message_test() ->
    Error1 = beamtalk_error:new(stdlib_shadowing, 'Object'),
    ?assertEqual(
        {beamtalk_string, <<"Cannot redefine stdlib class 'Object'">>},
        Error1#beamtalk_error.message
    ),

    Error2 = beamtalk_error:with_selector(Error1, 'redefine'),
    ?assertEqual(
        {beamtalk_string, <<"Cannot redefine stdlib class 'Object' (via 'redefine')">>},
        Error2#beamtalk_error.message
    ).

uninitialized_state_error_message_test() ->
    Error1 = beamtalk_error:new(uninitialized_state_error, 'Counter'),
    ?assertEqual(
        {beamtalk_string, <<"UninitializedStateError in Counter">>}, Error1#beamtalk_error.message
    ),

    Error2 = beamtalk_error:with_selector(Error1, 'getValue'),
    ?assertEqual(
        {beamtalk_string, <<"UninitializedStateError in 'getValue' on Counter">>},
        Error2#beamtalk_error.message
    ).

class_already_exists_with_selector_message_test() ->
    Error = beamtalk_error:new(class_already_exists, 'Counter'),
    ErrorWithSel = beamtalk_error:with_selector(Error, 'load'),
    ?assertEqual(
        {beamtalk_string, <<"Class 'Counter' already exists (via 'load')">>},
        ErrorWithSel#beamtalk_error.message
    ).

generate_message_catchall_with_selector_test() ->
    Error = beamtalk_error:new(custom_kind, 'Widget'),
    ErrorWithSel = beamtalk_error:with_selector(Error, 'doSomething'),
    ?assertEqual(
        {beamtalk_string, <<"custom_kind error in 'doSomething' on Widget">>},
        ErrorWithSel#beamtalk_error.message
    ).

%%% Test: unknown_field message generation (BT-4030)
unknown_field_message_test() ->
    Error1 = beamtalk_error:new(unknown_field, 'Conf'),
    ?assertEqual({beamtalk_string, <<"Unknown field for Conf">>}, Error1#beamtalk_error.message),

    Error2 = beamtalk_error:with_selector(Error1, 'new:'),
    ?assertEqual(
        {beamtalk_string, <<"'new:': unknown field for Conf">>}, Error2#beamtalk_error.message
    ).

%% BT-6936: a named or a remote spawn answers its own refusal and the actor's stop reason both
%% as `{error, _}`.
tag_start_failure_test() ->
    Error = beamtalk_error:new(argument_error, 'Counter'),
    Rejection = beamtalk_error:as_config_rejection(Error),
    ?assertEqual(
        {error, {start_failed, Error}}, beamtalk_error:tag_start_failure({error, Error})
    ),
    lists:foreach(
        fun(Result) -> ?assertEqual(Result, beamtalk_error:tag_start_failure(Result)) end,
        [{error, Rejection}, {error, {Error, []}}, {error, noproc}, {ok, self()}]
    ),
    #beamtalk_error{kind = Kind, hint = Hint} =
        beamtalk_actor_ffi:generic_spawn_error('Counter', spawnAs, {start_failed, Error}),
    ?assertEqual(instantiation_error, Kind),
    ?assertEqual(
        <<"spawn failed: ", (beamtalk_error:format_safe(Error))/binary>>,
        beamtalk_primitive:string_to_binary(Hint)
    ).

%%% Test: is_unknown_field/1 predicate (BT-4030)
is_unknown_field_test() ->
    ?assert(beamtalk_error:is_unknown_field(beamtalk_error:new(unknown_field, 'Conf'))),
    ?assertNot(
        beamtalk_error:is_unknown_field(beamtalk_error:new(type_error, 'Conf', 'new:'))
    ),
    %% Total on non-errors (extract_beamtalk_error/2's undefined passes through).
    ?assertNot(beamtalk_error:is_unknown_field(undefined)),
    ?assertNot(beamtalk_error:is_unknown_field({error, timeout})).

%% BT-4208: only a raw `does_not_understand` record reads as a lookup miss;
%% any other record, and any already-wrapped exception map (an invoked
%% method that raised, even with a DNU of its own), is a real error.
is_does_not_understand_test() ->
    Dnu = beamtalk_error:new(does_not_understand, 'Integer'),
    User = beamtalk_error:new(user_error, 'Counter'),
    ?assert(beamtalk_error:is_does_not_understand(Dnu)),
    ?assertNot(beamtalk_error:is_does_not_understand(User)),
    ?assertNot(
        beamtalk_error:is_does_not_understand(beamtalk_exception_handler:wrap(User))
    ),
    ?assertNot(
        beamtalk_error:is_does_not_understand(beamtalk_exception_handler:wrap(Dnu))
    ),
    %% BT-4593: total over any other term.
    ?assertNot(beamtalk_error:is_does_not_understand(badarith)),
    ?assertNot(beamtalk_error:is_does_not_understand({some, tuple})).

%%% BT-5973: `await`, `awaitForever` and `await:` are a
%%% `does_not_understand` whose hint names `Parallel` and the receiver's class.
await_dnu_hint_test_() ->
    [
        {atom_to_list(Selector), fun() ->
            Error = beamtalk_error:does_not_understand('Integer', Selector),
            Formatted = beamtalk_error:format(Error),
            SelBin = atom_to_binary(Selector, utf8),
            Expected = <<
                "'",
                SelBin/binary,
                "' is not a message (BT-5909); this receiver is Integer."
            >>,
            ?assertNotEqual(nomatch, binary:match(Formatted, Expected)),
            ?assertNotEqual(nomatch, binary:match(Formatted, <<"Actor sends are synchronous">>)),
            ?assertNotEqual(
                nomatch, binary:match(Formatted, <<"use Parallel">>)
            )
        end}
     || Selector <- [await, awaitForever, 'await:']
    ].

%%% BT-6919: a receiver without `++` says how to make text of it; a raw binary,
%%% often text read from Erlang, says how to convert it.
concat_dnu_hint_test_() ->
    [
        {atom_to_list(Class), fun() ->
            Formatted = beamtalk_error:format(beamtalk_error:does_not_understand(Class, '++')),
            ?assertNotEqual(nomatch, binary:match(Formatted, Expected))
        end}
     || {Class, Expected} <- [
            {'Binary', <<"convert it first with 'asString'">>},
            {'Integer', <<"send it 'displayString' or use string interpolation">>},
            {'Symbol', <<"send it 'displayString' or use string interpolation">>},
            {'UndefinedObject', <<"send it 'displayString' or use string interpolation">>}
        ]
    ].

%%% BT-7096: a method or class that a release removed says so, and what to do.
%%% The table is generated from the compiler's (`beamtalk_removed_names.hrl`).
removed_method_hint_test_() ->
    [
        ?_assertEqual(
            <<"Float has no `isNaN`.\nHint: ",
                (maps:get({'Float', isNaN}, ?BT_REMOVED_METHODS))/binary>>,
            beamtalk_error:format(beamtalk_error:does_not_understand('Float', isNaN))
        ),
        %% The same name on another class is not the removed method.
        ?_assertEqual(
            nomatch,
            binary:match(
                beamtalk_error:format(beamtalk_error:does_not_understand('Integer', isNaN)),
                <<"was removed">>
            )
        )
    ].

removed_class_hint_test() ->
    #{'Future' := Hint} = ?BT_REMOVED_CLASSES,
    Format = fun() ->
        beamtalk_error:format(beamtalk_class_dispatch:no_class_error('Future', new))
    end,
    ?assertEqual(
        <<"No class is called `Future`.\nHint: ", Hint/binary>>, Format()
    ),
    %% A class of that name of the user's own, whose module was refused at load.
    Refused = beamtalk_error:new(abi_mismatch, 'Future', undefined, <<"rebuild it">>),
    beamtalk_class_registry:record_pending_load_error('Future', Refused),
    try
        Text = Format(),
        {error, Named} = beamtalk_native_api:class_named('Future'),
        [
            begin
                ?assertNotEqual(nomatch, binary:match(T, <<"rebuild it">>)),
                ?assertEqual(nomatch, binary:match(T, Hint))
            end
         || T <- [Text, beamtalk_error:format(Named)]
        ]
    after
        beamtalk_class_registry:drain_pending_load_errors_by_names(['Future'])
    end.

%%% BT-7096: any String method sent to a Binary, not only `++`.
string_method_on_a_binary_hint_test_() ->
    Format = fun(Selector) ->
        beamtalk_error:format(beamtalk_error:does_not_understand('Binary', Selector))
    end,
    [
        ?_assertNotEqual(nomatch, binary:match(Format(uppercase), ?BT_BINARY_IS_NOT_A_STRING)),
        ?_assertEqual(nomatch, binary:match(Format(noSuchMethod), <<"asString">>))
    ].

%%% BT-5973: other selectors keep the shared `respondsTo:` hint. It says nothing about
%%% this mistake, so it is not shown (BT-7377).
non_await_dnu_hint_unchanged_test() ->
    #beamtalk_error{hint = {beamtalk_string, Hint}} =
        Error = beamtalk_error:does_not_understand('Integer', foo),
    ?assertEqual(<<"Check spelling or use 'respondsTo:' to verify method exists">>, Hint),
    ?assertEqual(<<"Integer has no `foo`.">>, beamtalk_error:format(Error)).

%%% ---------------------------------------------------------------------------
%%% raise_arg_type/6 (ADR 0160 decisions 4 and 5)
%%% ---------------------------------------------------------------------------

%% A sample value of the class named in the fixture's `actual` column. `actual` is
%% `beamtalk_primitive:class_of/1`, so `nil` is `UndefinedObject` (the compile-time
%% diagnostics render it `Nil`; ADR 0160 decision 4 leaves that cleanup separate).
arg_type_sample(<<"String">>) -> {beamtalk_string, <<"x">>};
arg_type_sample(<<"Integer">>) -> 1;
arg_type_sample(<<"Float">>) -> 1.5;
arg_type_sample(<<"Symbol">>) -> foo;
arg_type_sample(<<"UndefinedObject">>) -> nil.

raised_arg_type(Class, Selector, N, Param, Expected, Value) ->
    try
        beamtalk_error:raise_arg_type(Class, Selector, N, Param, Expected, Value),
        no_error_raised
    catch
        error:Wrapped -> beamtalk_error:extract_beamtalk_error(Wrapped, 3)
    end.

%% The message text is the fixture's, the one the Rust compile-time formatter
%% (`argument_type_message`) is also pinned to.
raise_arg_type_matches_the_conformance_fixture_test() ->
    Rows = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "arg_type_error_conformance.json"
    ]),
    ?assert(length(Rows) >= 6),
    lists:foreach(
        fun(
            #{
                <<"class">> := Class,
                <<"selector">> := Selector,
                <<"argument">> := N,
                <<"expected">> := Expected,
                <<"actual">> := Actual,
                <<"message">> := Message
            }
        ) ->
            Value = arg_type_sample(Actual),
            ?assertEqual(binary_to_atom(Actual), beamtalk_primitive:class_of(Value)),
            Error = raised_arg_type(
                binary_to_atom(Class),
                binary_to_atom(Selector),
                N,
                param,
                binary_to_atom(Expected),
                Value
            ),
            ?assertEqual({beamtalk_string, Message}, Error#beamtalk_error.message)
        end,
        Rows
    ).

raise_arg_type_has_the_type_error_shape_test() ->
    Error = raised_arg_type('List', 'at:', 1, index, 'Integer', {beamtalk_string, <<"x">>}),
    ?assertEqual(type_error, Error#beamtalk_error.kind),
    ?assertEqual('List', Error#beamtalk_error.class),
    ?assertEqual('at:', Error#beamtalk_error.selector),
    %% No hint: a fixed template would only repeat the message.
    ?assertEqual(undefined, Error#beamtalk_error.hint),
    ?assertEqual(
        {beamtalk_string, <<"Argument 1 of 'at:' on List expects Integer, got String">>},
        Error#beamtalk_error.message
    ),
    %% Class names only: the raw argument value is not stored.
    ?assertEqual(
        #{argument => 1, parameter => index, expected => 'Integer', actual => 'String'},
        Error#beamtalk_error.details
    ).

raise_arg_type_names_the_class_side_as_class_test() ->
    Error = raised_arg_type('List class', 'new:', 1, size, 'Integer', foo),
    ?assertEqual('List class', Error#beamtalk_error.class),
    ?assertEqual(
        {beamtalk_string, <<"Argument 1 of 'new:' on List class expects Integer, got Symbol">>},
        Error#beamtalk_error.message
    ).

raise_arg_type_does_not_store_the_raw_value_test() ->
    Secret = {beamtalk_string, <<"s3cret-token">>},
    Error = raised_arg_type('List', 'at:', 1, index, 'Integer', Secret),
    ?assertEqual(
        nomatch,
        binary:match(
            iolist_to_binary(io_lib:format("~p", [Error#beamtalk_error.details])), <<"s3cret">>
        )
    ),
    %% The text carries the class name of the value, not the value.
    {beamtalk_string, Text} = Error#beamtalk_error.message,
    ?assertEqual(nomatch, binary:match(Text, <<"s3cret">>)).

raise_arg_type_formats_the_one_wording_for_every_surface_test() ->
    Error = raised_arg_type('List', 'at:', 1, index, 'Integer', {beamtalk_string, <<"x">>}),
    Formatted = beamtalk_error:format(Error),
    ?assertNotEqual(
        nomatch,
        binary:match(Formatted, <<"Argument 1 of 'at:' on List expects Integer, got String">>)
    ).

%%% ---------------------------------------------------------------------------
%%% raise_subclass_responsibility/4 (BT-6635)
%%% ---------------------------------------------------------------------------

raised_subclass_responsibility(Receiver, Declaring, ClassSide, Selector) ->
    try
        beamtalk_error:raise_subclass_responsibility(Receiver, Declaring, ClassSide, Selector),
        no_error_raised
    catch
        error:Wrapped -> beamtalk_error:extract_beamtalk_error(Wrapped, 3)
    end.

%% An instance-side abstract method names itself and the receiver's class.
raise_subclass_responsibility_instance_side_test() ->
    Error = raised_subclass_responsibility(42, 'Number', false, '+'),
    ?assertEqual(user_error, Error#beamtalk_error.kind),
    ?assertEqual('Integer', Error#beamtalk_error.class),
    ?assertEqual('+', Error#beamtalk_error.selector),
    ?assertEqual(
        {beamtalk_string, <<"`+` is abstract in Number: Integer must define it">>},
        Error#beamtalk_error.message
    ).

%% A class-side one names the declaring metaclass and the receiving class object.
raise_subclass_responsibility_class_side_test() ->
    MyBag = {?BT_CLASS_OBJECT_TAG, 'MyBag'},
    Error = raised_subclass_responsibility(MyBag, 'Collection', true, 'withAll:'),
    ?assertEqual('MyBag class', Error#beamtalk_error.class),
    ?assertEqual('withAll:', Error#beamtalk_error.selector),
    ?assertEqual(
        {beamtalk_string,
            <<"`withAll:` is abstract in Collection class: MyBag class must define it">>},
        Error#beamtalk_error.message
    ).

%% Marking the receiver's class abstract is suggested only when it is not the
%% class that declares the method.
raise_subclass_responsibility_hint_for_a_subclass_test() ->
    MyBag = {?BT_CLASS_OBJECT_TAG, 'MyBag'},
    Error = raised_subclass_responsibility(MyBag, 'Collection', true, 'withAll:'),
    ?assertEqual(
        {beamtalk_string,
            <<"Define the method in the receiver's class, or mark that class `abstract`">>},
        Error#beamtalk_error.hint
    ).

raise_subclass_responsibility_hint_for_the_declaring_class_test() ->
    Collection = {?BT_CLASS_OBJECT_TAG, 'Collection'},
    ClassSide = raised_subclass_responsibility(Collection, 'Collection', true, 'withAll:'),
    InstanceSide = raised_subclass_responsibility(42, 'Integer', false, '+'),
    [
        ?assertEqual(
            {beamtalk_string, <<"Send the message to a subclass that defines the method">>},
            Error#beamtalk_error.hint
        )
     || Error <- [ClassSide, InstanceSide]
    ].

%%% BT-6835: with_start_cause/2

%% Only `Exception>>reason` answers the original error: message, hint and details
%% are those of the error without it.
with_start_cause_adds_only_the_reason_test() ->
    Error = beamtalk_error:with_details(
        beamtalk_error:new(instantiation_error, 'Counter', spawn, <<"spawn failed: boom">>),
        #{reason => {boom, []}}
    ),
    Wrapped = beamtalk_exception_handler:wrap(Error),
    WithCause = beamtalk_exception_handler:wrap(beamtalk_error:with_start_cause(Error, boom)),
    ?assertEqual(boom, beamtalk_exception_handler:dispatch(reason, [], WithCause)),
    [
        ?assertEqual(
            beamtalk_exception_handler:dispatch(Selector, [], Wrapped),
            beamtalk_exception_handler:dispatch(Selector, [], WithCause)
        )
     || Selector <- [message, hint, details, kind, printString]
    ].

%%% BT-7056: errors compiled code raises through one call, texts included.

raise_late_unassigned_names_the_field_test() ->
    #{error := Error} = raised(fun() ->
        beamtalk_error:raise_late_unassigned('CodexClient', 'sendLine:', proc, <<"Subprocess">>)
    end),
    ?assertMatch(
        #beamtalk_error{
            kind = uninitialized_state_error, class = 'CodexClient', selector = 'sendLine:'
        },
        Error
    ),
    ?assertEqual(
        {beamtalk_string,
            <<"CodexClient field 'proc' (:: Subprocess) is declared `late` and has not been assigned yet">>},
        Error#beamtalk_error.hint
    ).

raise_pattern_mismatch_carries_the_value_test_() ->
    [
        ?_assertMatch(
            #{
                error := #beamtalk_error{
                    kind = pattern_mismatch,
                    class = 'Object',
                    selector = Selector,
                    hint = {beamtalk_string, Hint},
                    details = #{value := {1, 2}}
                }
            },
            raised(fun() -> beamtalk_error:raise_pattern_mismatch(Selector, {1, 2}) end)
        )
     || {Selector, Hint} <- [
            {'match:', <<"no match: arm matches the value">>},
            {destructure, <<"value does not match the destructuring pattern">>}
        ]
    ].

raised(Fun) ->
    ?assertError(_, Fun()),
    try
        Fun()
    catch
        error:Wrapped -> Wrapped
    end.

%% BT-7377: what is shown of a slow actor and of a block with the wrong number of arguments.
%% The general hint stays in the record only.
slow_actor_and_block_arity_test_() ->
    Pid = pid_to_list(self()),
    Identity = list_to_binary(string:trim(Pid, both, "<>")),
    Shown = fun beamtalk_error:format/1,
    [
        ?_assertEqual(
            <<"This Account did not answer `slow` in time (", Identity/binary,
                "). It may be busy, or waiting for another actor.">>,
            Shown(beamtalk_error:actor_timeout('Account', slow, self()))
        ),
        ?_assertEqual(
            <<"This actor did not answer `slow` in time. It may be busy, or waiting for another actor.">>,
            Shown(beamtalk_error:actor_timeout(slow))
        ),
        ?_assertMatch(
            #beamtalk_error{kind = timeout, class = unknown, hint = {beamtalk_string, _}},
            beamtalk_error:actor_timeout('Account', slow, self())
        )
        | [
            ?_assertEqual(Text, Shown(beamtalk_error:block_arity(Expected, Actual)))
         || {Expected, Actual, Text} <- [
                {0, 1, <<"This block takes no arguments, but got 1.">>},
                {1, 0, <<"This block takes 1 argument, but got none.">>},
                {1, 2, <<"This block takes 1 argument, but got 2.">>},
                {2, 1, <<"This block takes 2 arguments, but got 1.">>}
            ]
        ]
    ].

%% A start that failed with `signal:reason:` still tells the reason.
start_reason_hint_keeps_the_reason_test() ->
    Error = beamtalk_error:with_details(
        beamtalk_error:with_message(beamtalk_error:new(user_error, 'Error'), <<"cannot bind">>),
        #{signal_reason => eaddrinuse}
    ),
    Shown = beamtalk_error:format(Error),
    ?assertMatch({_, _}, binary:match(Shown, <<"\nReason: ">>)),
    ?assertEqual(Shown, beamtalk_error:start_reason_hint(Error)).

class_does_not_understand_says_its_side_test() ->
    #beamtalk_error{details = Details} =
        beamtalk_error:class_does_not_understand('Counter', craete),
    ?assertMatch(#{side := class}, Details).

%% BT-7407: a rejected value is named, before the hint, which isn't said twice.
a_type_error_says_what_came_test_() ->
    Shown = fun(Hint, Got) ->
        Error = caught_error(fun() ->
            beamtalk_error:raise_type_error('File', 'readAll:', Hint, #{got => Got})
        end),
        %% The field keeps the hint, for a program that reads it.
        ?assertEqual(Hint =:= undefined, Error#beamtalk_error.hint =:= undefined),
        beamtalk_error:format(Error)
    end,
    Path = <<"Path must be a String">>,
    [
        ?_assertEqual(
            <<"`readAll:` got ", Words/binary, ". Path must be a String.">>, Shown(Path, Got)
        )
     || {Words, Got} <- [
            {<<"a List">>, [1]},
            {<<"an empty List">>, []},
            {<<"-3">>, -3},
            {<<"an Integer">>, 1 bsl 70},
            {<<"nil">>, nil},
            {<<"true">>, true},
            {<<"a Symbol">>, x},
            {<<"a Float">>, 1.5},
            {<<"a String">>, {beamtalk_string, <<"secret">>}},
            {<<"a Block without arguments">>, fun() -> ok end},
            {<<"a Block with 1 argument">>, fun(_) -> ok end},
            {<<"a Block with 2 arguments">>, fun(_, _) -> ok end}
        ]
    ] ++
        [
            ?_assertEqual(<<"`readAll:` got nil.">>, Shown(undefined, nil)),
            ?_assertEqual(<<"`readAll:` got nil. Try 1.">>, Shown(<<"Try 1.">>, nil))
        ].

%% A secret that was passed by mistake does not travel in the exception.
a_type_error_keeps_only_the_class_of_a_value_test_() ->
    Kept = fun(Selector, Got) ->
        Error = caught_error(fun() ->
            beamtalk_error:raise_type_error('File', Selector, <<"h">>, #{got => Got, at => 2})
        end),
        Error#beamtalk_error.details
    end,
    [
        [
            ?_assertEqual(#{got => 'Dictionary', at => 2}, Kept(S, #{token => <<"s3cret">>})),
            ?_assertEqual(#{got => 'Binary', at => 2}, Kept(S, <<"s3cret">>)),
            ?_assertEqual(#{got => -1, at => 2}, Kept(S, -1))
        ]
     || S <- ['readAll:', undefined]
    ].

%% The class of such an error can be the one that raised it.
only_a_class_that_the_message_names_is_missed_test() ->
    Finds = fun(_) -> [<<"TestRunners">>] end,
    Shown = fun(Message) ->
        Error = beamtalk_error:new(class_not_found, 'TestRunner'),
        beamtalk_error:format_with_near(beamtalk_error:with_message(Error, Message), Finds)
    end,
    ?assertEqual({<<"No file has the class X">>, none}, Shown(<<"No file has the class X">>)),
    ?assertMatch(
        {_, #{near := [<<"TestRunners">>]}}, Shown(<<"No class is called `TestRunner`.">>)
    ).
