%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** REPL Session Context

-module(beamtalk_repl_json_tests).

-moduledoc """
EUnit tests for beamtalk_repl_json.

Tests JSON formatting for REPL protocol responses: format_error,
term_to_json, format_error_message, parse_json.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%% ============================================================================
%%% parse_json tests
%%% ============================================================================

parse_json_valid_test() ->
    {ok, Map} = beamtalk_repl_json:parse_json(<<"{\"key\":\"value\"}">>),
    ?assertEqual(<<"value">>, maps:get(<<"key">>, Map)).

parse_json_invalid_test() ->
    ?assertEqual({error, not_json}, beamtalk_repl_json:parse_json(<<"not json">>)).

parse_json_empty_object_test() ->
    {ok, Map} = beamtalk_repl_json:parse_json(<<"{}">>),
    ?assertEqual(#{}, Map).

%%% ============================================================================
%%% format_error tests
%%% ============================================================================

format_error_beamtalk_error_test() ->
    Error = beamtalk_error:new(does_not_understand, 'Integer'),
    Result = beamtalk_repl_json:format_error(Error),
    {ok, Decoded} = beamtalk_repl_json:parse_json(Result),
    ?assertEqual(<<"error">>, maps:get(<<"type">>, Decoded)),
    ?assert(is_binary(maps:get(<<"message">>, Decoded))).

format_error_empty_expression_test() ->
    Result = beamtalk_repl_json:format_error(empty_expression),
    {ok, Decoded} = beamtalk_repl_json:parse_json(Result),
    ?assertEqual(<<"Empty expression">>, maps:get(<<"message">>, Decoded)).

format_error_timeout_test() ->
    Result = beamtalk_repl_json:format_error(timeout),
    {ok, Decoded} = beamtalk_repl_json:parse_json(Result),
    ?assertEqual(<<"Request timed out">>, maps:get(<<"message">>, Decoded)).

format_error_compile_error_binary_test() ->
    Result = beamtalk_repl_json:format_error({compile_error, <<"syntax error">>}),
    {ok, Decoded} = beamtalk_repl_json:parse_json(Result),
    ?assertEqual(<<"syntax error">>, maps:get(<<"message">>, Decoded)).

format_error_compile_error_list_test() ->
    Result = beamtalk_repl_json:format_error({compile_error, "syntax error"}),
    {ok, Decoded} = beamtalk_repl_json:parse_json(Result),
    ?assertEqual(<<"syntax error">>, maps:get(<<"message">>, Decoded)).

format_error_undefined_variable_test() ->
    Result = beamtalk_repl_json:format_error({undefined_variable, <<"x">>}),
    {ok, Decoded} = beamtalk_repl_json:parse_json(Result),
    ?assertMatch(<<"Undefined variable: ", _/binary>>, maps:get(<<"message">>, Decoded)).

format_error_file_not_found_test() ->
    Result = beamtalk_repl_json:format_error({file_not_found, <<"/foo/bar.bt">>}),
    {ok, Decoded} = beamtalk_repl_json:parse_json(Result),
    ?assertMatch(<<"File not found: ", _/binary>>, maps:get(<<"message">>, Decoded)).

format_error_unknown_op_test() ->
    Result = beamtalk_repl_json:format_error({unknown_op, <<"badop">>}),
    {ok, Decoded} = beamtalk_repl_json:parse_json(Result),
    ?assertMatch(<<"Unknown operation: ", _/binary>>, maps:get(<<"message">>, Decoded)).

format_error_fallback_test() ->
    Result = beamtalk_repl_json:format_error(some_unknown_thing),
    {ok, Decoded} = beamtalk_repl_json:parse_json(Result),
    ?assertEqual(<<"error">>, maps:get(<<"type">>, Decoded)),
    ?assert(is_binary(maps:get(<<"message">>, Decoded))).

%%% ============================================================================
%%% term_to_json tests
%%% ============================================================================

term_to_json_integer_test() ->
    ?assertEqual(42, beamtalk_repl_json:term_to_json(42)).

term_to_json_bignum_test() ->
    %% BT-6190: above 2^53 the wire carries the exact decimal string.
    ?assertEqual(
        <<"100000000000000000000">>, beamtalk_repl_json:term_to_json(100000000000000000000)
    ),
    ?assertEqual(
        <<"-100000000000000000000">>, beamtalk_repl_json:term_to_json(-100000000000000000000)
    ),
    ?assertEqual(<<"1267650600228229401496703205376">>, beamtalk_repl_json:term_to_json(1 bsl 100)),
    ?assertEqual(
        <<"100000000000000000001">>, beamtalk_repl_json:term_to_json(100000000000000000000 + 1)
    ),
    ?assertEqual(<<"9007199254740993">>, beamtalk_repl_json:term_to_json(9007199254740993)),
    ?assertEqual(
        [<<"100000000000000000000">>, 1],
        beamtalk_repl_json:term_to_json([100000000000000000000, 1])
    ).

term_to_json_safe_integer_stays_number_test() ->
    ?assertEqual(9007199254740992, beamtalk_repl_json:term_to_json(9007199254740992)),
    ?assertEqual(-9007199254740992, beamtalk_repl_json:term_to_json(-9007199254740992)),
    ?assertEqual(0, beamtalk_repl_json:term_to_json(0)).

term_to_json_float_test() ->
    %% Floats are converted to binary strings to preserve decimal point.
    ?assertEqual(<<"3.14">>, beamtalk_repl_json:term_to_json(3.14)).

term_to_json_whole_float_test() ->
    %% Whole-number floats preserve ".0".
    ?assertEqual(<<"6.0">>, beamtalk_repl_json:term_to_json(6.0)).

term_to_json_negative_float_test() ->
    ?assertEqual(<<"-2.5">>, beamtalk_repl_json:term_to_json(-2.5)).

%% ADR 0141: an unaligned Bitstring renders in Erlang notation, on one line
%% however long (not the multi-line `~p` fallback).
term_to_json_bitstring_test() ->
    ?assertEqual(<<"<<2:3>>">>, beamtalk_repl_json:term_to_json(<<2:3>>)),
    Long = beamtalk_repl_json:term_to_json(<<0:(8 * 100), 1:1>>),
    ?assertEqual(nomatch, binary:match(Long, <<"\n">>)).

term_to_json_boolean_test() ->
    ?assertEqual(true, beamtalk_repl_json:term_to_json(true)),
    ?assertEqual(false, beamtalk_repl_json:term_to_json(false)).

term_to_json_atom_test() ->
    ?assertEqual(<<"nil">>, beamtalk_repl_json:term_to_json(nil)),
    ?assertEqual(<<"#ok">>, beamtalk_repl_json:term_to_json(ok)).

term_to_json_binary_test() ->
    %% BT-4167: Strings display quoted (ADR 0138 spelling).
    ?assertEqual(<<"\"hello\"">>, beamtalk_repl_json:term_to_json(<<"hello">>)).

term_to_json_binary_escapes_test() ->
    %% BT-4167: quoted Strings escape per the shared ADR 0138 mapping
    %% ("" doubling, \{, \\, \r, \n, \t, \0) — same spelling as
    %% String printString and Rust unparse_literal_display.
    ?assertEqual(
        <<"\"say \"\"hi\"\"\"">>,
        beamtalk_repl_json:term_to_json(<<"say \"hi\"">>)
    ),
    ?assertEqual(
        <<"\"a\\{b\"">>,
        beamtalk_repl_json:term_to_json(<<"a{b">>)
    ),
    ?assertEqual(
        <<"\"a\\\\b\"">>,
        beamtalk_repl_json:term_to_json(<<"a\\b">>)
    ),
    ?assertEqual(
        <<"\"a\\nb\"">>,
        beamtalk_repl_json:term_to_json(<<"a\nb">>)
    ).

term_to_json_binary_non_utf8_test() ->
    %% BT-4167: Binaries (non-UTF-8) display as <<AB CD>> hex, distinct
    %% from quoted Strings — same spelling as Binary printString.
    %% Empty binary is valid UTF-8, so it prints as quoted empty.
    ?assertEqual(<<"\"\"">>, beamtalk_repl_json:term_to_json(<<>>)),
    ?assertEqual(<<"<<FF 00>>">>, beamtalk_repl_json:term_to_json(<<255, 0>>)).

term_to_json_list_elements_print_as_top_level_test() ->
    %% BT-6224: list elements print as they do at top level (Strings quoted),
    %% so the printed List pastes back as a literal. The element is a JSON
    %% string holding the quoted text; the encoder adds its own quoting.
    ?assertEqual(
        [<<"\"a\"">>, <<"\"b\"">>], beamtalk_repl_json:term_to_json([<<"a">>, <<"b">>])
    ),
    ?assertEqual(
        [[<<"\"a\"">>], [<<"\"b\"">>]],
        beamtalk_repl_json:term_to_json([[<<"a">>], [<<"b">>]])
    ),
    ?assertEqual(
        [<<"<<FF 00>>">>], beamtalk_repl_json:term_to_json([<<255, 0>>])
    ).

term_to_json_list_symbol_elements_keep_marker_test() ->
    %% BT-6224: a Symbol element prints `#foo`, a class-name-like String stays
    %% quoted, so the two no longer collide.
    ?assertEqual(
        [<<"#foo">>, <<"#bar">>], beamtalk_repl_json:term_to_json([foo, bar])
    ),
    ?assertEqual(
        [<<"#foo">>, <<"\"foo\"">>, true, <<"nil">>],
        beamtalk_repl_json:term_to_json([foo, <<"foo">>, true, nil])
    ).

term_to_json_list_of_small_integers_is_a_list_test() ->
    %% BT-6223: a List of printable-range Integers is a List, never text.
    ?assertEqual([72, 105], beamtalk_repl_json:term_to_json([72, 105])),
    ?assertEqual([104, 105], beamtalk_repl_json:term_to_json([104, 105])),
    ?assertEqual([10], beamtalk_repl_json:term_to_json([10])),
    ?assertEqual([], beamtalk_repl_json:term_to_json([])),
    ?assertEqual([[72, 105], [10]], beamtalk_repl_json:term_to_json([[72, 105], [10]])).

element_to_json_tagged_string_test() ->
    %% Tagged String elements render quoted (BT-6224); invalid UTF-8 is
    %% contained like at top level.
    ?assertEqual(
        <<"\"a\"">>, beamtalk_repl_json:element_to_json({beamtalk_string, <<"a">>})
    ),
    ?assertEqual(
        [<<"\"a\"">>, <<"\"b\"">>],
        beamtalk_repl_json:term_to_json([{beamtalk_string, <<"a">>}, {beamtalk_string, <<"b">>}])
    ),
    Bad = beamtalk_repl_json:element_to_json({beamtalk_string, <<255, 0>>}),
    ?assertEqual(Bad, unicode:characters_to_binary(Bad)).

term_to_json_character_tag_test() ->
    %% BT-4167: tagged Character results display as $X, distinct from Integers.
    ?assertEqual(<<"$A">>, beamtalk_repl_json:term_to_json({beamtalk_character, 65})),
    ?assertEqual(<<"$a">>, beamtalk_repl_json:term_to_json({beamtalk_character, 97})).

term_to_json_character_tag_invalid_test() ->
    %% BT-4167: invalid scalars fall back to Integer display, never crash.
    ?assertEqual(
        <<"55296">>, beamtalk_repl_json:term_to_json({beamtalk_character, 16#D800})
    ),
    ?assertEqual(
        <<"-1">>, beamtalk_repl_json:term_to_json({beamtalk_character, -1})
    ),
    ?assertEqual(
        <<"1114112">>, beamtalk_repl_json:term_to_json({beamtalk_character, 16#110000})
    ).

term_to_json_empty_list_test() ->
    ?assertEqual([], beamtalk_repl_json:term_to_json([])).

term_to_json_number_list_test() ->
    ?assertEqual([1, 2, 3], beamtalk_repl_json:term_to_json([1, 2, 3])).

term_to_json_string_test() ->
    %% BT-6223: an Erlang list is a Beamtalk List, never text; only a binary
    %% is a String. A printable-range List of Integers stays a List.
    ?assertEqual([104, 101, 108, 108, 111], beamtalk_repl_json:term_to_json("hello")),
    ?assertEqual(<<"\"hello\"">>, beamtalk_repl_json:term_to_json(<<"hello">>)).

term_to_json_pid_alive_test() ->
    Pid = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    Result = beamtalk_repl_json:term_to_json(Pid),
    ?assert(is_binary(Result)),
    Pid ! stop.

term_to_json_pid_dead_test() ->
    Pid = spawn(fun() -> ok end),
    MRef = monitor(process, Pid),
    ?awaitMessage({'DOWN', MRef, process, Pid, _}),
    Result = beamtalk_repl_json:term_to_json(Pid),
    ?assertMatch(<<"#Dead<", _/binary>>, Result).

%%% ADR 0094 / Critical Risk #3: actor & supervisor kind-headed labels.

term_to_json_dead_actor_fallback_test() ->
    %% A dead actor instance must render via the tuple-derived fallback —
    %% Actor(ClassName, pid) — without hanging or crashing the REPL formatter.
    Pid = spawn(fun() -> ok end),
    MRef = monitor(process, Pid),
    ?awaitMessage({'DOWN', MRef, process, Pid, _}),
    Obj = {beamtalk_object, 'WedgedCounter', bt@wedged, Pid},
    Result = beamtalk_repl_json:term_to_json(Obj),
    ?assertMatch(<<"Actor(WedgedCounter, ", _/binary>>, Result),
    ?assert(binary:match(Result, <<"#Actor<">>) =:= nomatch).

term_to_json_unresponsive_actor_fallback_test() ->
    %% A live but unresponsive actor (never replies to gen_server:call) must
    %% degrade to the tuple-derived label after the short timeout, not hang.
    Pid = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    Obj = {beamtalk_object, 'WedgedCounter', bt@wedged, Pid},
    Result = beamtalk_repl_json:term_to_json(Obj),
    ?assertMatch(<<"Actor(WedgedCounter, ", _/binary>>, Result),
    Pid ! stop.

%% BT-5649: the printString reply rule shared by the actor and value-object
%% paths. A tagged String is unwrapped (the actor path used to drop it and show
%% Actor(Class, pid)); a bare binary is kept but made JSON-safe; anything else
%% is `error`, so the caller falls back.
print_string_reply_text_tagged_string_test() ->
    ?assertEqual(
        {ok, <<"Ticker#1">>},
        beamtalk_repl_json:print_string_reply_text({beamtalk_string, <<"Ticker#1">>})
    ).

print_string_reply_text_bare_utf8_binary_test() ->
    ?assertEqual({ok, <<"plain">>}, beamtalk_repl_json:print_string_reply_text(<<"plain">>)).

print_string_reply_text_non_utf8_is_json_safe_test() ->
    {ok, Text} = beamtalk_repl_json:print_string_reply_text({beamtalk_string, <<255, 254>>}),
    ?assertNotEqual(<<255, 254>>, Text),
    ?assert(is_binary(iolist_to_binary(json:encode(Text)))),
    {ok, Text2} = beamtalk_repl_json:print_string_reply_text(<<255, 254>>),
    ?assert(is_binary(iolist_to_binary(json:encode(Text2)))).

print_string_reply_text_non_text_is_error_test() ->
    ?assertEqual(error, beamtalk_repl_json:print_string_reply_text(42)),
    ?assertEqual(error, beamtalk_repl_json:print_string_reply_text(nil)),
    ?assertEqual(error, beamtalk_repl_json:print_string_reply_text({beamtalk_string, 42})).

term_to_json_supervisor_label_test() ->
    %% A supervisor tuple renders Supervisor(ClassName, pid) directly (no
    %% gen_server round-trip) — see ADR 0094.
    Pid = self(),
    Sup = {beamtalk_supervisor, 'MySup', some_module, Pid},
    Result = beamtalk_repl_json:term_to_json(Sup),
    ?assertMatch(<<"Supervisor(MySup, ", _/binary>>, Result),
    ?assert(binary:match(Result, <<"#Supervisor<">>) =:= nomatch).

term_to_json_function_test() ->
    F = fun(X) -> X end,
    Result = beamtalk_repl_json:term_to_json(F),
    ?assertEqual(<<"Block/1">>, Result).

term_to_json_function_arity0_test() ->
    F = fun() -> ok end,
    Result = beamtalk_repl_json:term_to_json(F),
    ?assertEqual(<<"Block/0">>, Result).

term_to_json_beamtalk_error_test() ->
    Error = beamtalk_error:new(does_not_understand, 'Integer'),
    Result = beamtalk_repl_json:term_to_json(Error),
    ?assertEqual(<<"Integer does not understand message">>, Result).

%%% ============================================================================
%%% format_error_message tests
%%% ============================================================================

format_error_message_beamtalk_error_test() ->
    Error = beamtalk_error:new(does_not_understand, 'Integer'),
    Result = beamtalk_repl_json:format_error_message(Error),
    ?assertEqual(<<"Integer does not understand message">>, Result).

format_error_message_runtime_error_test() ->
    Error = beamtalk_error:new(type_error, 'String'),
    Wrapped = #{'$beamtalk_class' => 'RuntimeError', error => Error},
    Result = beamtalk_repl_json:format_error_message(Wrapped),
    ?assert(is_binary(Result)),
    ?assertMatch(<<"RuntimeError: ", _/binary>>, Result).

format_error_message_empty_expression_test() ->
    ?assertEqual(<<"Empty expression">>, beamtalk_repl_json:format_error_message(empty_expression)).

format_error_message_timeout_test() ->
    ?assertEqual(<<"Request timed out">>, beamtalk_repl_json:format_error_message(timeout)).

format_error_message_undefined_variable_test() ->
    Result = beamtalk_repl_json:format_error_message({undefined_variable, x}),
    ?assertEqual(<<"Undefined variable: x">>, Result).

format_error_message_invalid_request_test() ->
    Result = beamtalk_repl_json:format_error_message({invalid_request, <<"bad">>}),
    ?assertEqual(<<"Invalid request: bad">>, Result).

format_error_message_parse_error_test() ->
    Result = beamtalk_repl_json:format_error_message({parse_error, <<"unexpected token">>}),
    ?assertEqual(<<"Parse error: unexpected token">>, Result).

format_error_message_eval_error_test() ->
    Result = beamtalk_repl_json:format_error_message({eval_error, error, badarg}),
    ?assertMatch(<<"Evaluation error: ", _/binary>>, Result).

format_error_message_eval_error_with_beamtalk_error_test() ->
    Error = beamtalk_error:new(type_error, 'Integer'),
    Result = beamtalk_repl_json:format_error_message({eval_error, error, Error}),
    ?assertEqual(<<"Type error in Integer">>, Result).

format_error_message_eval_error_with_runtime_error_test() ->
    Error = beamtalk_error:new(type_error, 'Integer'),
    Wrapped = #{'$beamtalk_class' => 'RuntimeError', error => Error},
    Result = beamtalk_repl_json:format_error_message({eval_error, error, Wrapped}),
    ?assertMatch(<<"RuntimeError: ", _/binary>>, Result).

format_error_message_load_error_test() ->
    Result = beamtalk_repl_json:format_error_message({load_error, badfile}),
    ?assertMatch(<<"Failed to load bytecode: ", _/binary>>, Result).

format_error_message_read_error_test() ->
    Result = beamtalk_repl_json:format_error_message({read_error, enoent}),
    ?assertMatch(<<"Failed to read file: ", _/binary>>, Result).

format_error_message_module_not_found_test() ->
    Result = beamtalk_repl_json:format_error_message({module_not_found, <<"counter">>}),
    ?assertEqual(<<"Module not loaded: counter">>, Result).

format_error_message_actors_exist_singular_test() ->
    Result = beamtalk_repl_json:format_error_message({actors_exist, counter, 1}),
    ?assert(binary:match(Result, <<"1 actor">>) =/= nomatch).

format_error_message_actors_exist_plural_test() ->
    Result = beamtalk_repl_json:format_error_message({actors_exist, counter, 3}),
    ?assert(binary:match(Result, <<"3 actors">>) =/= nomatch).

format_error_message_class_not_found_test() ->
    Result = beamtalk_repl_json:format_error_message({class_not_found, 'Foo'}),
    ?assertMatch(<<"Unknown class: ", _/binary>>, Result).

format_error_message_method_not_found_test() ->
    Result = beamtalk_repl_json:format_error_message(
        {method_not_found, 'Counter', <<"increment">>}
    ),
    ?assert(binary:match(Result, <<"does not understand">>) =/= nomatch).

format_error_message_session_creation_failed_test() ->
    Result = beamtalk_repl_json:format_error_message({session_creation_failed, timeout}),
    ?assertMatch(<<"Failed to create session: ", _/binary>>, Result).

format_error_message_missing_module_name_test() ->
    Result = beamtalk_repl_json:format_error_message({missing_module_name, reload}),
    ?assert(binary:match(Result, <<":reload">>) =/= nomatch).

format_error_message_inspect_failed_test() ->
    Result = beamtalk_repl_json:format_error_message({inspect_failed, "<0.100.0>"}),
    ?assertMatch(<<"Failed to inspect actor: ", _/binary>>, Result).

format_error_message_actor_not_alive_test() ->
    Result = beamtalk_repl_json:format_error_message({actor_not_alive, "<0.100.0>"}),
    ?assertMatch(<<"Actor is not alive: ", _/binary>>, Result).

format_error_message_no_source_file_test() ->
    Result = beamtalk_repl_json:format_error_message({no_source_file, "counter"}),
    ?assertMatch(<<"No source file recorded for module: ", _/binary>>, Result).

format_error_message_module_not_loaded_test() ->
    Result = beamtalk_repl_json:format_error_message({module_not_loaded, <<"counter">>}),
    ?assertMatch(<<"Module not loaded: ", _/binary>>, Result).

format_error_message_invalid_module_name_test() ->
    Result = beamtalk_repl_json:format_error_message({invalid_module_name, <<"123bad">>}),
    ?assertMatch(<<"Invalid module name: ", _/binary>>, Result).

%%% format_error additional tests

format_error_compile_error_test() ->
    Response = beamtalk_repl_json:format_error({compile_error, <<"Syntax error">>}),
    Decoded = json:decode(Response),
    ?assertEqual(<<"Syntax error">>, maps:get(<<"message">>, Decoded)).

format_error_eval_error_test() ->
    Response = beamtalk_repl_json:format_error({eval_error, error, badarg}),
    Decoded = json:decode(Response),
    Message = maps:get(<<"message">>, Decoded),
    ?assert(binary:match(Message, <<"Evaluation error">>) =/= nomatch).

format_error_load_error_test() ->
    Response = beamtalk_repl_json:format_error({load_error, badfile}),
    Decoded = json:decode(Response),
    Message = maps:get(<<"message">>, Decoded),
    ?assert(binary:match(Message, <<"Failed to load bytecode">>) =/= nomatch).

format_error_read_error_test() ->
    Response = beamtalk_repl_json:format_error({read_error, eacces}),
    Decoded = json:decode(Response),
    Message = maps:get(<<"message">>, Decoded),
    ?assert(binary:match(Message, <<"Failed to read file">>) =/= nomatch).

format_error_generic_tuple_test() ->
    Response = beamtalk_repl_json:format_error({unknown_error_type, "details"}),
    Decoded = json:decode(Response),
    ?assertEqual(<<"error">>, maps:get(<<"type">>, Decoded)),
    Message = maps:get(<<"message">>, Decoded),
    ?assertEqual(<<"{unknown_error_type,\"details\"}">>, Message).

format_error_generic_atom_test() ->
    Response = beamtalk_repl_json:format_error(some_unknown_error),
    Decoded = json:decode(Response),
    Message = maps:get(<<"message">>, Decoded),
    %% Generic errors are formatted with ~p, so should contain the atom name
    ?assertEqual(<<"some_unknown_error">>, Message).

%% format_error with #beamtalk_error{} record (with selector)
format_error_beamtalk_error_with_selector_test() ->
    Error = beamtalk_error:new(does_not_understand, 'Counter'),
    ErrorWithSelector = beamtalk_error:with_selector(Error, super),
    Response = beamtalk_repl_json:format_error(ErrorWithSelector),
    Decoded = json:decode(Response),
    ?assertEqual(<<"error">>, maps:get(<<"type">>, Decoded)),
    Message = maps:get(<<"message">>, Decoded),
    ?assert(binary:match(Message, <<"Counter">>) =/= nomatch),
    ?assert(binary:match(Message, <<"does not understand">>) =/= nomatch),
    ?assert(binary:match(Message, <<"'super'">>) =/= nomatch).

format_error_beamtalk_error_with_hint_test() ->
    Error0 = beamtalk_error:new(does_not_understand, 'Integer'),
    Error1 = beamtalk_error:with_selector(Error0, foo),
    Error = beamtalk_error:with_hint(Error1, <<"Check spelling">>),
    Response = beamtalk_repl_json:format_error(Error),
    Decoded = json:decode(Response),
    Message = maps:get(<<"message">>, Decoded),
    ?assert(binary:match(Message, <<"Integer">>) =/= nomatch),
    ?assert(binary:match(Message, <<"Hint:">>) =/= nomatch),
    ?assert(binary:match(Message, <<"Check spelling">>) =/= nomatch).

%%% term_to_json additional tests

term_to_json_known_atom_test() ->
    ?assertEqual(<<"#hello">>, beamtalk_repl_json:term_to_json(hello)).

term_to_json_invalid_utf8_binary_test() ->
    Result = beamtalk_repl_json:term_to_json(<<255, 254>>),
    ?assert(is_binary(Result)),
    ?assertNotEqual(<<255, 254>>, Result).

term_to_json_unicode_codepoint_list_is_a_list_test() ->
    %% BT-6223: codepoints are Integers; a List of them is not a String.
    ?assertEqual([99, 97, 102, 16#00E9], beamtalk_repl_json:term_to_json("caf" ++ [16#00E9])).

term_to_json_nested_list_test() ->
    Result = beamtalk_repl_json:term_to_json([<<"a">>, 1, true]),
    %% BT-6224: List elements print as at top level (Strings quoted).
    ?assertEqual([<<"\"a\"">>, 1, true], Result).

term_to_json_map_with_atom_keys_test() ->
    %% Maps are pre-formatted as Beamtalk syntax strings
    Result = beamtalk_repl_json:term_to_json(#{name => <<"test">>, count => 5}),
    ?assert(is_binary(Result)),
    ?assert(binary:match(Result, <<"#count => 5">>) =/= nomatch),
    ?assert(binary:match(Result, <<"#name => \"test\"">>) =/= nomatch).

term_to_json_map_with_binary_keys_test() ->
    Result = beamtalk_repl_json:term_to_json(#{<<"key">> => <<"val">>}),
    ?assertEqual(<<"#{\"key\" => \"val\"}">>, Result).

term_to_json_map_with_list_keys_test() ->
    %% List keys are printed using print_string format
    Result = beamtalk_repl_json:term_to_json(#{"stringkey" => 42}),
    ?assert(is_binary(Result)),
    ?assert(binary:match(Result, <<"42">>) =/= nomatch).

term_to_json_map_with_non_printable_list_key_test() ->
    Result = beamtalk_repl_json:term_to_json(#{[1, 2, 3] => <<"val">>}),
    ?assertEqual(<<"#{#(1, 2, 3) => \"val\"}">>, Result).

term_to_json_map_with_integer_key_test() ->
    Result = beamtalk_repl_json:term_to_json(#{99 => <<"val">>}),
    ?assertEqual(<<"#{99 => \"val\"}">>, Result).

term_to_json_dead_pid_test() ->
    Pid = spawn(fun() -> ok end),
    Ref = erlang:monitor(process, Pid),
    ?awaitMessage({'DOWN', Ref, process, Pid, _}, 1000),
    ?assertNot(is_process_alive(Pid)),
    Result = beamtalk_repl_json:term_to_json(Pid),
    ?assert(binary:match(Result, <<"#Dead<">>) =/= nomatch).

term_to_json_alive_pid_test() ->
    Parent = self(),
    Pid = spawn(fun() ->
        receive
            stop -> Parent ! done
        end
    end),
    Result = beamtalk_repl_json:term_to_json(Pid),
    ?assert(binary:match(Result, <<"#Actor<">>) =/= nomatch),
    Pid ! stop,
    ?awaitMessage(done).

term_to_json_function_arity_0_test() ->
    Result = beamtalk_repl_json:term_to_json(fun() -> ok end),
    ?assertEqual(<<"Block/0">>, Result).

term_to_json_function_arity_2_test() ->
    Result = beamtalk_repl_json:term_to_json(fun(A, B) -> {A, B} end),
    ?assertEqual(<<"Block/2">>, Result).

term_to_json_beamtalk_object_tuple_test() ->
    Pid = spawn(fun() ->
        receive
            _ -> ok
        end
    end),
    %% ADR 0094: actor instances render kind-headed Actor(ClassName, pid).
    %% The pid is unresponsive (not a gen_server), so the formatter degrades to
    %% the tuple-derived fallback after the short timeout.
    Result = beamtalk_repl_json:term_to_json({beamtalk_object, 'Counter', counter, Pid}),
    ?assertMatch(<<"Actor(Counter, ", _/binary>>, Result),
    ?assert(binary:match(Result, <<"#Actor<">>) =:= nomatch),
    exit(Pid, kill).

term_to_json_beamtalk_object_registered_proxy_test() ->
    %% ADR 0079: name-resolving proxies carry `{registered, Name}`
    %% in the identity slot instead of a pid. The formatter must not call
    %% `pid_to_list/1` on the tuple (which would crash and tear down the
    %% REPL WebSocket). Instead, render the name so the proxy is
    %% operator-legible in REPL output.
    %% ADR 0094: rendered kind-headed as Actor(ClassName, registered, Name).
    Result = beamtalk_repl_json:term_to_json(
        {beamtalk_object, 'Counter', counter, {registered, my_counter}}
    ),
    ?assertEqual(<<"Actor(Counter, registered, my_counter)">>, Result).

term_to_json_supervisor_tuple_test() ->
    %% ADR 0094: Supervisor instances render kind-headed as
    %% Supervisor(ClassName, pid) / DynamicSupervisor(ClassName, pid).
    Pid = spawn(fun() ->
        receive
            _ -> ok
        end
    end),
    Result = beamtalk_repl_json:term_to_json({beamtalk_supervisor, 'WebApp', bt_webapp, Pid}),
    ?assertMatch(<<"Supervisor(WebApp, ", _/binary>>, Result),
    ?assert(binary:match(Result, <<"#Supervisor<">>) =:= nomatch),
    exit(Pid, kill).

term_to_json_future_timeout_test() ->
    Pid = spawn(fun() ->
        receive
            _ -> ok
        end
    end),
    Result = beamtalk_repl_json:term_to_json({future_timeout, Pid}),
    ?assert(binary:match(Result, <<"#Future<timeout,">>) =/= nomatch),
    exit(Pid, kill).

term_to_json_tagged_future_timeout_test() ->
    %% Tagged future variant of future_timeout
    Pid = spawn(fun() ->
        receive
            _ -> ok
        end
    end),
    Result = beamtalk_repl_json:term_to_json({future_timeout, {beamtalk_future, Pid}}),
    ?assert(binary:match(Result, <<"#Future<timeout,">>) =/= nomatch),
    exit(Pid, kill).

term_to_json_future_rejected_test() ->
    Result = beamtalk_repl_json:term_to_json({future_rejected, some_reason}),
    ?assert(binary:match(Result, <<"#Future<rejected:">>) =/= nomatch).

term_to_json_generic_tuple_test() ->
    Result = beamtalk_repl_json:term_to_json({a, b, c}),
    %% Tuples formatted with symbol notation for atoms
    ?assertEqual(<<"{#a, #b, #c}">>, Result).

term_to_json_fallback_reference_test() ->
    Ref = make_ref(),
    Result = beamtalk_repl_json:term_to_json(Ref),
    ?assert(is_binary(Result)).

%%% format_error_message additional tests

format_error_message_module_not_found_v2_test() ->
    Msg = beamtalk_repl_json:format_error_message({module_not_found, <<"counter">>}),
    ?assert(binary:match(Msg, <<"Module not loaded">>) =/= nomatch).

format_error_message_invalid_module_name_v2_test() ->
    Msg = beamtalk_repl_json:format_error_message({invalid_module_name, <<"123bad">>}),
    ?assert(binary:match(Msg, <<"Invalid module name">>) =/= nomatch).

format_error_message_actors_exist_singular_v2_test() ->
    Msg = beamtalk_repl_json:format_error_message({actors_exist, counter, 1}),
    ?assert(binary:match(Msg, <<"1 actor still running">>) =/= nomatch),
    ?assert(binary:match(Msg, <<":kill">>) =/= nomatch).

format_error_message_actors_exist_plural_v2_test() ->
    Msg = beamtalk_repl_json:format_error_message({actors_exist, counter, 3}),
    ?assert(binary:match(Msg, <<"3 actors still running">>) =/= nomatch).

format_error_message_unknown_op_test() ->
    Msg = beamtalk_repl_json:format_error_message({unknown_op, <<"badop">>}),
    ?assert(binary:match(Msg, <<"Unknown operation">>) =/= nomatch),
    ?assert(binary:match(Msg, <<"badop">>) =/= nomatch).

format_error_message_inspect_failed_v2_test() ->
    Msg = beamtalk_repl_json:format_error_message({inspect_failed, "<0.1.0>"}),
    ?assert(binary:match(Msg, <<"Failed to inspect actor">>) =/= nomatch).

format_error_message_actor_not_alive_v2_test() ->
    Msg = beamtalk_repl_json:format_error_message({actor_not_alive, "<0.1.0>"}),
    ?assert(binary:match(Msg, <<"Actor is not alive">>) =/= nomatch).

format_error_message_reload_module_not_loaded_test() ->
    Msg = beamtalk_repl_json:format_error_message({module_not_loaded, "counter"}),
    ?assert(binary:match(Msg, <<"Module not loaded">>) =/= nomatch).

format_error_message_no_source_file_v2_test() ->
    Msg = beamtalk_repl_json:format_error_message({no_source_file, "Counter"}),
    ?assert(binary:match(Msg, <<"No source file recorded">>) =/= nomatch).

format_error_message_missing_module_name_v2_test() ->
    Msg = beamtalk_repl_json:format_error_message({missing_module_name, reload}),
    ?assert(binary:match(Msg, <<"Usage">>) =/= nomatch).

format_error_message_session_creation_failed_v2_test() ->
    Msg = beamtalk_repl_json:format_error_message({session_creation_failed, max_children}),
    ?assert(binary:match(Msg, <<"Failed to create session">>) =/= nomatch).

format_error_message_invalid_request_v2_test() ->
    Msg = beamtalk_repl_json:format_error_message({invalid_request, bad_format}),
    ?assert(binary:match(Msg, <<"Invalid request">>) =/= nomatch).

format_error_message_parse_error_v2_test() ->
    Msg = beamtalk_repl_json:format_error_message({parse_error, syntax}),
    ?assert(binary:match(Msg, <<"Parse error">>) =/= nomatch).

format_error_message_compile_error_structured_diagnostics_test() ->
    %% structured diagnostic maps extract first message
    Msg = beamtalk_repl_json:format_error_message(
        {compile_error, [#{message => <<"Unused variable `x`">>, line => 3}]}
    ),
    ?assertEqual(<<"Unused variable `x`">>, Msg).

format_error_message_compile_error_list_test() ->
    Msg = beamtalk_repl_json:format_error_message({compile_error, "something wrong"}),
    ?assertEqual(<<"something wrong">>, Msg).

format_error_message_fallback_test() ->
    Msg = beamtalk_repl_json:format_error_message({completely_unknown, stuff}),
    ?assert(is_binary(Msg)),
    ?assert(byte_size(Msg) > 0).

%%% ============================================================================
%%% Regression tests: format_error_message/1 derives from
%%% beamtalk_repl_errors:ensure_structured_error/1 (one canonical table)
%%% ============================================================================

%% Previously {registration_error, ...} was handled by ensure_structured_error/1
%% but absent from format_error_message/1's separate table, so it fell through
%% to a raw `~p` dump instead of the structured message.
format_error_message_registration_error_tuple_test() ->
    Msg = beamtalk_repl_json:format_error_message(
        {registration_error, {'Counter', already_registered}}
    ),
    ?assertNotEqual(nomatch, binary:match(Msg, <<"Class registration failed for Counter">>)),
    %% A raw `~p` fallthrough would render as a bare `{registration_error, {...}}`
    %% tuple — assert the structured prose replaced it, not just co-exists with it.
    ?assertEqual(nomatch, binary:match(Msg, <<"{registration_error">>)).

format_error_message_registration_error_reason_only_test() ->
    Msg = beamtalk_repl_json:format_error_message({registration_error, bad_module}),
    ?assertEqual(<<"Class registration failed: bad_module">>, Msg).

%% The structured (ensure_structured_error/1) path always extracted a `hint`
%% from a compile_error diagnostic map; format_error_message/1 used to drop it
%% via its own separate clause. Assert the hint now survives end-to-end.
format_error_message_compile_error_hint_propagation_test() ->
    Msg = beamtalk_repl_json:format_error_message(
        {compile_error, [
            #{
                message => <<"Unused variable `x`">>,
                line => 3,
                hint => <<"Prefix with _ to ignore">>
            }
        ]}
    ),
    ?assertNotEqual(nomatch, binary:match(Msg, <<"Unused variable `x`">>)),
    ?assertNotEqual(nomatch, binary:match(Msg, <<"Hint: Prefix with _ to ignore">>)).

%% DNU rendered by beamtalk_error:generate_message/3 only — the selector is
%% quoted, matching the canonical wording (previously this hand-rolled copy
%% left it unquoted).
format_error_message_method_not_found_quoted_selector_test() ->
    Msg = beamtalk_repl_json:format_error_message(
        {method_not_found, 'Counter', <<"increment">>}
    ),
    ?assertEqual(
        <<"Counter does not understand 'increment'\nHint: Use :help Counter to see available methods.">>,
        Msg
    ).

%% the two eval_error prose variants ("Evaluation error: Class:Reason")
%% previously drifted between ensure_structured_error/1 (dropped Class) and
%% format_error_message/1 (kept it). Assert both entry points now agree.
format_error_message_eval_error_generic_matches_ensure_structured_error_test() ->
    ViaJson = beamtalk_repl_json:format_error_message({eval_error, error, badarg}),
    ViaErrors = beamtalk_error:format(
        beamtalk_repl_errors:ensure_structured_error({eval_error, error, badarg})
    ),
    ?assertEqual(ViaErrors, ViaJson),
    ?assertMatch(<<"Evaluation error: error:badarg">>, ViaJson).

%% eval_error with #beamtalk_error{} formatting

format_error_message_eval_error_beamtalk_error_test() ->
    Error = beamtalk_error:with_selector(
        beamtalk_error:new(does_not_understand, 'Integer'), nonExistentMethod
    ),
    Msg = beamtalk_repl_json:format_error_message({eval_error, error, Error}),
    ?assertEqual(<<"Integer does not understand 'nonExistentMethod'">>, Msg).

format_error_message_eval_error_beamtalk_error_with_hint_test() ->
    Error0 = beamtalk_error:new(instantiation_error, 'Actor'),
    Error1 = beamtalk_error:with_selector(Error0, new),
    Error = beamtalk_error:with_hint(Error1, <<"Use spawn instead">>),
    Msg = beamtalk_repl_json:format_error_message({eval_error, error, Error}),
    ?assert(binary:match(Msg, <<"Actor">>) =/= nomatch),
    ?assert(binary:match(Msg, <<"Hint: Use spawn instead">>) =/= nomatch).

%%% term_to_json unicode error paths

term_to_json_list_with_bad_unicode_test() ->
    %% A list with high codepoints that fail characters_to_binary
    %% This should fall back to io_lib:format
    Result = beamtalk_repl_json:term_to_json([16#FFFF, 16#FFFE]),
    ?assert(is_list(Result) orelse is_binary(Result)).

%%% term_to_json with class object display

term_to_json_beamtalk_class_object_test() ->
    %% A class object has Class that is a class name
    %% We need beamtalk_object_class to be accessible; test the tuple pattern
    Pid = spawn(fun() ->
        receive
            _ -> ok
        end
    end),
    Result = beamtalk_repl_json:term_to_json({beamtalk_object, 'TestClassName', some_module, Pid}),
    %% Should either be a class display name or Actor(...) format (ADR 0094)
    ?assert(is_binary(Result)),
    exit(Pid, kill).

%%% format_error_message with list and complex names

format_error_message_with_list_name_test() ->
    Msg = beamtalk_repl_json:format_error_message({file_not_found, "test/file.bt"}),
    ?assert(binary:match(Msg, <<"File not found">>) =/= nomatch),
    ?assert(binary:match(Msg, <<"test/file.bt">>) =/= nomatch).

format_error_message_with_complex_reason_test() ->
    %% Triggers format_name fallback with non-atom/binary/list
    Msg = beamtalk_repl_json:format_error_message({read_error, {posix, enoent}}),
    ?assert(binary:match(Msg, <<"Failed to read file">>) =/= nomatch).

%%% format_error_message additional coverage

format_error_message_unknown_actor_test() ->
    Msg = beamtalk_repl_json:format_error_message({unknown_actor, "<0.99.0>"}),
    ?assert(is_binary(Msg)),
    ?assert(byte_size(Msg) > 0).

format_error_message_invalid_pid_test() ->
    Msg = beamtalk_repl_json:format_error_message({invalid_pid, "not-a-pid"}),
    ?assert(is_binary(Msg)),
    ?assert(byte_size(Msg) > 0).

format_error_message_class_not_found_binary_test() ->
    Msg = beamtalk_repl_json:format_error_message({class_not_found, <<"Foo">>}),
    ?assert(binary:match(Msg, <<"Unknown class">>) =/= nomatch).

format_error_message_class_not_found_with_hint_test() ->
    %% Ensure the atom exists first
    _ = 'NonExistentClass',
    Msg = beamtalk_repl_json:format_error_message({class_not_found, 'NonExistentClass'}),
    ?assert(binary:match(Msg, <<"Unknown class">>) =/= nomatch),
    ?assert(binary:match(Msg, <<"Workspace classes">>) =/= nomatch).

format_error_message_method_not_found_v2_test() ->
    Msg = beamtalk_repl_json:format_error_message({method_not_found, 'Integer', <<"+:">>}),
    ?assert(binary:match(Msg, <<"Integer">>) =/= nomatch),
    ?assert(binary:match(Msg, <<"does not understand">>) =/= nomatch).

format_error_message_wrapped_exception_test() ->
    Error = beamtalk_error:new(does_not_understand, 'Counter'),
    ErrorWithSel = beamtalk_error:with_selector(Error, badMethod),
    Wrapped = #{'$beamtalk_class' => 'Exception', error => ErrorWithSel},
    Msg = beamtalk_repl_json:format_error_message(Wrapped),
    ?assert(binary:match(Msg, <<"Exception">>) =/= nomatch),
    ?assert(binary:match(Msg, <<"Counter">>) =/= nomatch).

format_error_message_eval_error_wrapped_exception_test() ->
    Error = beamtalk_error:new(type_error, 'String'),
    Wrapped = #{'$beamtalk_class' => 'TypeError', error => Error},
    Msg = beamtalk_repl_json:format_error_message({eval_error, error, Wrapped}),
    ?assert(binary:match(Msg, <<"TypeError">>) =/= nomatch).

%%% term_to_json additional tests

term_to_json_future_pending_test() ->
    %% Futures are now tagged tuples {beamtalk_future, Pid}
    Future = beamtalk_future:new(),
    {beamtalk_future, FuturePid} = Future,
    ok = beamtalk_test_wait:sync(FuturePid),
    Result = beamtalk_repl_json:term_to_json(Future),
    ?assertEqual(<<"#Future<pending>">>, Result),
    beamtalk_future:resolve(Future, ok).

term_to_json_nested_map_test() ->
    %% Nested maps are pre-formatted as Beamtalk syntax
    Result = beamtalk_repl_json:term_to_json(#{a => #{b => #{c => 42}}}),
    ?assertEqual(<<"#{#a => #{#b => #{#c => 42}}}">>, Result).

term_to_json_empty_map_test() ->
    ?assertEqual(<<"#{}">>, beamtalk_repl_json:term_to_json(#{})).

term_to_json_map_with_mixed_keys_test() ->
    %% Mixed keys are formatted as Beamtalk syntax
    Result = beamtalk_repl_json:term_to_json(#{atom_key => 1, <<"bin_key">> => 2}),
    ?assert(is_binary(Result)),
    ?assert(binary:match(Result, <<"#atom_key => 1">>) =/= nomatch),
    ?assert(binary:match(Result, <<"\"bin_key\" => 2">>) =/= nomatch).

term_to_json_single_element_tuple_test() ->
    Result = beamtalk_repl_json:term_to_json({only}),
    %% Tuples formatted with symbol notation for atoms
    ?assertEqual(<<"{#only}">>, Result).

term_to_json_large_tuple_test() ->
    Result = beamtalk_repl_json:term_to_json({a, b, c, d, e}),
    %% Tuples formatted with symbol notation for atoms
    ?assertEqual(<<"{#a, #b, #c, #d, #e}">>, Result).

term_to_json_mixed_tuple_test() ->
    %% Tuple with mixed types: integer, atom, string
    Result = beamtalk_repl_json:term_to_json({ok, 42, <<"hello">>}),
    ?assertEqual(<<"{#ok, 42, \"hello\"}">>, Result).

term_to_json_empty_tuple_test() ->
    %% Empty tuple
    Result = beamtalk_repl_json:term_to_json({}),
    ?assertEqual(<<"{}">>, Result).

term_to_json_nested_list_with_maps_test() ->
    %% Maps in lists are pre-formatted as strings
    Result = beamtalk_repl_json:term_to_json([#{a => 1}, #{b => 2}]),
    ?assertEqual(2, length(Result)),
    [First, Second] = Result,
    ?assertEqual(<<"#{#a => 1}">>, First),
    ?assertEqual(<<"#{#b => 2}">>, Second).

term_to_json_list_with_pids_test() ->
    Parent = self(),
    Pid = spawn(fun() ->
        receive
            stop -> Parent ! done
        end
    end),
    Result = beamtalk_repl_json:term_to_json([Pid, 42]),
    ?assertEqual(2, length(Result)),
    [PidJson, NumJson] = Result,
    ?assert(binary:match(PidJson, <<"#Actor<">>) =/= nomatch),
    ?assertEqual(42, NumJson),
    Pid ! stop,
    ?awaitMessage(done).

term_to_json_reference_test() ->
    Ref = make_ref(),
    Result = beamtalk_repl_json:term_to_json(Ref),
    ?assert(is_binary(Result)),
    ?assert(byte_size(Result) > 0).

term_to_json_port_test() ->
    %% Create a port deterministically so the test doesn't depend on environment state
    %% Use cross-platform command: Windows cmd /c exit, Unix true
    Command =
        case os:type() of
            {win32, _} -> "cmd /c exit 0";
            _ -> "true"
        end,
    Port = open_port({spawn, Command}, []),
    Result = beamtalk_repl_json:term_to_json(Port),
    ?assert(is_binary(Result)),
    (try
        port_close(Port)
    catch
        _:_ -> ok
    end).

%%% format_error_message v2 additional edge cases

format_error_message_unknown_actor_v2_test() ->
    Msg = beamtalk_repl_json:format_error_message({unknown_actor, "<0.99.0>"}),
    ?assert(is_binary(Msg)),
    ?assert(byte_size(Msg) > 0).

format_error_message_invalid_pid_v2_test() ->
    Msg = beamtalk_repl_json:format_error_message({invalid_pid, "garbage"}),
    ?assert(is_binary(Msg)),
    ?assert(byte_size(Msg) > 0).

format_error_message_load_error_atom_test() ->
    Msg = beamtalk_repl_json:format_error_message({load_error, {bad_module, counter}}),
    ?assert(binary:match(Msg, <<"Failed to load bytecode">>) =/= nomatch).

format_error_message_read_error_enoent_test() ->
    Msg = beamtalk_repl_json:format_error_message({read_error, enoent}),
    ?assert(binary:match(Msg, <<"Failed to read file">>) =/= nomatch).

format_error_message_empty_expression_v2_test() ->
    Msg = beamtalk_repl_json:format_error_message(empty_expression),
    ?assertEqual(<<"Empty expression">>, Msg).

format_error_message_timeout_v2_test() ->
    Msg = beamtalk_repl_json:format_error_message(timeout),
    ?assertEqual(<<"Request timed out">>, Msg).

format_error_message_invalid_module_test() ->
    Msg = beamtalk_repl_json:format_error_message({invalid_module, missing}),
    %% Falls through to generic formatter
    ?assert(is_binary(Msg)),
    ?assert(byte_size(Msg) > 0).

%%% ============================================================================
%%% Catch-block coverage tests (BT-nightly-20260820)
%%% ============================================================================

%% format_error/1 catch branch (lines 88, 94-95).
%% A tagged-exception map whose `error` field is not a #beamtalk_error{} record
%% causes beamtalk_error:format/1 to throw function_clause inside
%% format_error_message/1.  The outer try/catch in format_error/1 produces a
%% fallback error response instead of crashing.
format_error_catch_test() ->
    Reason = #{'$beamtalk_class' => 'TestClass', error => not_a_beamtalk_error_record},
    Result = beamtalk_repl_json:format_error(Reason),
    {ok, Decoded} = beamtalk_repl_json:parse_json(Result),
    ?assertEqual(<<"error">>, maps:get(<<"type">>, Decoded)),
    ?assert(is_binary(maps:get(<<"message">>, Decoded))).

%%% ============================================================================
%%% encode_error/2, /4, /5 (lines 236, 241, 251)
%%% ============================================================================

encode_error_2_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(
        <<"{\"op\":\"eval\",\"id\":\"eid1\",\"session\":\"sess1\"}">>
    ),
    Result = beamtalk_repl_json:encode_error(some_error, Msg),
    {ok, Decoded} = beamtalk_repl_json:parse_json(Result),
    ?assert(is_binary(maps:get(<<"error">>, Decoded))),
    ?assertEqual([<<"done">>, <<"error">>], maps:get(<<"status">>, Decoded)).

encode_error_4_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(
        <<"{\"op\":\"eval\",\"id\":\"eid2\",\"session\":\"sess1\"}">>
    ),
    Result = beamtalk_repl_json:encode_error(some_error, Msg, <<"stdout">>, []),
    {ok, Decoded} = beamtalk_repl_json:parse_json(Result),
    ?assert(is_binary(maps:get(<<"error">>, Decoded))),
    ?assertEqual([<<"done">>, <<"error">>], maps:get(<<"status">>, Decoded)).

encode_error_5_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(
        <<"{\"op\":\"eval\",\"id\":\"eid3\",\"session\":\"sess1\"}">>
    ),
    Result = beamtalk_repl_json:encode_error(some_error, Msg, <<"stdout">>, [], #{
        <<"hint">> => <<"check syntax">>
    }),
    {ok, Decoded} = beamtalk_repl_json:parse_json(Result),
    ?assert(is_binary(maps:get(<<"error">>, Decoded))),
    ?assertEqual(<<"check syntax">>, maps:get(<<"hint">>, Decoded)).

%%% BT-5802: an error reply carries its `#beamtalk_error{}` kind as
%%% `error_kind`, whatever shape the reason arrives in, so a client can tell
%%% `selector_not_found` from other refusals without matching the text.

error_kind_of(Reason) ->
    {ok, Msg} = beamtalk_repl_protocol:decode(
        <<"{\"op\":\"remove-method\",\"id\":\"k1\",\"session\":\"s\"}">>
    ),
    {ok, Decoded} = beamtalk_repl_json:parse_json(beamtalk_repl_json:encode_error(Reason, Msg)),
    maps:get(<<"error_kind">>, Decoded, absent).

encode_error_carries_the_error_kind_test() ->
    Err = beamtalk_error:new(selector_not_found, 'Counter'),
    ?assertEqual(<<"selector_not_found">>, error_kind_of(Err)),
    %% A raised exception object and an eval error carry it too.
    ?assertEqual(
        <<"selector_not_found">>,
        error_kind_of(#{'$beamtalk_class' => 'RuntimeError', error => Err})
    ),
    ?assertEqual(
        <<"selector_not_found">>,
        error_kind_of({eval_error, error, #{'$beamtalk_class' => 'RuntimeError', error => Err}})
    ).

encode_error_kind_survives_the_other_encoders_test() ->
    {ok, Msg} = beamtalk_repl_protocol:decode(
        <<"{\"op\":\"eval\",\"id\":\"k2\",\"session\":\"s\"}">>
    ),
    Err = beamtalk_error:new(class_not_found, 'Counter'),
    {ok, D4} = beamtalk_repl_json:parse_json(
        beamtalk_repl_json:encode_error(Err, Msg, <<"out">>, [])
    ),
    ?assertEqual(<<"class_not_found">>, maps:get(<<"error_kind">>, D4)),
    {ok, D5} = beamtalk_repl_json:parse_json(
        beamtalk_repl_json:encode_error(Err, Msg, <<>>, [], #{<<"hint">> => <<"h">>})
    ),
    ?assertEqual(<<"class_not_found">>, maps:get(<<"error_kind">>, D5)),
    ?assertEqual(<<"h">>, maps:get(<<"hint">>, D5)).

%% A reason that is not structured is still reduced to one, so its reply names
%% a kind.
encode_error_kind_of_an_unstructured_reason_test() ->
    ?assert(is_binary(error_kind_of(some_error))).

%%% ============================================================================
%%% term_to_json_future_pid/1 completed path (line 383)
%%% ============================================================================

%% The `false` branch of is_process_alive/1 in term_to_json_future_pid/1 fires
%% when the underlying future process has already exited.  Monitor guarantees
%% the process is gone before the assertion.
term_to_json_future_completed_test() ->
    Pid = spawn(fun() -> ok end),
    MRef = erlang:monitor(process, Pid),
    ?awaitMessage({'DOWN', MRef, process, Pid, _}, 1000),
    Result = beamtalk_repl_json:term_to_json({beamtalk_future, Pid}),
    ?assertEqual(<<"#Future<completed>">>, Result).

%%% BT-4912: value_type/1 classifies the raw value, not its rendered text

value_type_scalars_test() ->
    ?assertEqual(<<"integer">>, beamtalk_repl_json:value_type(42)),
    ?assertEqual(<<"float">>, beamtalk_repl_json:value_type(3.14)),
    ?assertEqual(<<"boolean">>, beamtalk_repl_json:value_type(true)),
    ?assertEqual(<<"nil">>, beamtalk_repl_json:value_type(nil)),
    ?assertEqual(<<"symbol">>, beamtalk_repl_json:value_type(foo)),
    ?assertEqual(<<"character">>, beamtalk_repl_json:value_type({beamtalk_character, 65})).

value_type_string_test() ->
    ?assertEqual(<<"string">>, beamtalk_repl_json:value_type({beamtalk_string, <<"3.14">>})),
    ?assertEqual(<<"string">>, beamtalk_repl_json:value_type(<<"hi">>)).

value_type_list_test() ->
    ?assertEqual(<<"list">>, beamtalk_repl_json:value_type([])),
    ?assertEqual(<<"list">>, beamtalk_repl_json:value_type([1, 2, 3])),
    %% BT-6223: printable-range Integers are still a List.
    ?assertEqual(<<"list">>, beamtalk_repl_json:value_type([72, 105])).

value_type_block_test() ->
    ?assertEqual(<<"block">>, beamtalk_repl_json:value_type(fun(X) -> X end)).

value_type_future_test() ->
    ?assertEqual(<<"future">>, beamtalk_repl_json:value_type({future_rejected, boom})).

value_type_error_and_object_test() ->
    ?assertEqual(
        <<"error">>, beamtalk_repl_json:value_type(beamtalk_error:new(type_error, 'Integer'))
    ),
    %% A caught exception is the wrapper map, not the bare record.
    ?assertEqual(
        <<"error">>,
        beamtalk_repl_json:value_type(
            beamtalk_exception_handler:wrap(beamtalk_error:new(type_error, 'Integer'))
        )
    ),
    %% Non-UTF-8 Binaries render as hex: no tag.
    ?assertEqual(undefined, beamtalk_repl_json:value_type(<<255, 254>>)),
    %% Untagged shapes carry no tag: the client keeps its text heuristic.
    ?assertEqual(undefined, beamtalk_repl_json:value_type(#{a => 1})),
    ?assertEqual(undefined, beamtalk_repl_json:value_type({1, 2})).

%% The main BT-4912 case: a tagged value object (whose text comes from a user
%% `printString`, possibly `3.14`) is an `object`, never a `float`.
value_type_tagged_value_object_test() ->
    ?assertEqual(
        <<"object">>,
        beamtalk_repl_json:value_type(#{'$beamtalk_class' => 'Point', x => 1, y => 2})
    ).

%%% BT-5763: one print budget for a whole result, not 250 ms per actor.

wedged_actor() ->
    Pid = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    {Pid, {beamtalk_object, 'WedgedCounter', bt@wedged, Pid}}.

term_to_json_list_of_wedged_actors_shares_one_budget_test() ->
    %% 40 wedged actors used to cost 40 x 250 ms ~= 10 s; the whole result
    %% now shares a single budget and every actor degrades to its label.
    {Pids, Objs} = lists:unzip([wedged_actor() || _ <- lists:seq(1, 40)]),
    Start = erlang:monotonic_time(millisecond),
    Result = beamtalk_repl_json:term_to_json(Objs),
    Elapsed = erlang:monotonic_time(millisecond) - Start,
    ?assertEqual(40, length(Result)),
    [?assertMatch(<<"Actor(WedgedCounter, ", _/binary>>, R) || R <- Result],
    ?assert(Elapsed < 1500),
    %% The budget never leaks into the next result.
    %% White-box on purpose: pins the `'$beamtalk_actor_print_*'` process-dictionary keys that carry the per-call print budget; nothing public reads them.
    ?assertEqual(undefined, erlang:get('$beamtalk_actor_print_deadline')),
    [P ! stop || P <- Pids].

term_to_json_spent_budget_sends_no_further_messages_test() ->
    %% Once the budget is spent, later actors are labelled without being
    %% messaged at all.
    {Pids, Objs} = lists:unzip([wedged_actor() || _ <- lists:seq(1, 3)]),
    _ = beamtalk_repl_json:term_to_json(Objs),
    Queued = [element(2, erlang:process_info(P, message_queue_len)) || P <- Pids],
    ?assertEqual([1, 0, 0], Queued),
    [P ! stop || P <- Pids].

%%% BT-5906: a value object whose printString never returns must not wedge
%%% the caller; it degrades to the default label within the print budget.

looping_value_object_print_string_is_bounded_test_() ->
    {setup,
        fun() ->
            ok = meck:new(beamtalk_runtime_api, [passthrough, no_link]),
            ok = meck:expect(beamtalk_runtime_api, dispatch_lookup, fun
                ('printString', [], _Self, _State, Class) when
                    Class =:= 'Spinner'; Class =:= 'Holder'
                ->
                    notify_spinner_worker(),
                    spin();
                (Sel, Args, Self, State, Class) ->
                    meck:passthrough([Sel, Args, Self, State, Class])
            end),
            %% The fallback must never re-dispatch a tagged value's
            %% printString through print_string/1 (that would re-run the
            %% override unbounded in the caller).
            ok = meck:expect(beamtalk_runtime_api, print_string, fun
                (#{'$beamtalk_class' := _} = V) ->
                    exit({unbounded_redispatch, V});
                (#{loop := true}) ->
                    notify_spinner_worker(),
                    spin();
                (Other) ->
                    meck:passthrough([Other])
            end),
            ok = meck:new(beamtalk_object_printer, [passthrough, no_link]),
            %% A value whose structural render reaches a nested looping
            %% override (a field holding a collection of such values) loops
            %% in the fallback too.
            ok = meck:expect(beamtalk_object_printer, structural_from_state, fun
                (#{'$beamtalk_class' := 'Holder'}) ->
                    notify_spinner_worker(),
                    spin();
                (State) ->
                    meck:passthrough([State])
            end)
        end,
        fun(_) ->
            meck:unload(beamtalk_object_printer),
            meck:unload(beamtalk_runtime_api)
        end,
        fun(_) ->
            [
                {timeout, 10, fun() ->
                    true = register(spinner_collector, self()),
                    Spinner = #{'$beamtalk_class' => 'Spinner', n => 7},
                    Start = erlang:monotonic_time(millisecond),
                    Result = beamtalk_repl_json:term_to_json(Spinner),
                    ?assertEqual(<<"Spinner(n: 7)">>, Result),
                    ?assert(erlang:monotonic_time(millisecond) - Start < 1500),
                    %% Nested in a collection takes the same bounded path.
                    ?assertEqual([<<"Spinner(n: 7)">>], beamtalk_repl_json:term_to_json([Spinner])),
                    %% Both the override and its structural fallback loop:
                    %% the answer is the bare class name, still bounded.
                    Holder = #{'$beamtalk_class' => 'Holder', items => [Spinner]},
                    HStart = erlang:monotonic_time(millisecond),
                    ?assertEqual(<<"Holder">>, beamtalk_repl_json:term_to_json(Holder)),
                    ?assert(erlang:monotonic_time(millisecond) - HStart < 1500),
                    %% A tuple holding a looping value, and a plain map whose
                    %% own print loops: bounded, with a label that runs nothing.
                    ?assertEqual(
                        <<"{Spinner(n: 7)}">>, beamtalk_repl_json:term_to_json({Spinner})
                    ),
                    ?assertEqual(
                        <<"Dictionary">>,
                        beamtalk_repl_json:term_to_json(#{loop => true, v => Spinner})
                    ),
                    %% Many plain maps that each hold a looping value cost about
                    %% one budget in total, not one floor each.
                    Many = [#{loop => true, v => Spinner} || _ <- lists:seq(1, 200)],
                    MStart = erlang:monotonic_time(millisecond),
                    ManyOut = beamtalk_repl_json:term_to_json(Many),
                    ?assertEqual(200, length(ManyOut)),
                    ?assert(erlang:monotonic_time(millisecond) - MStart < 2000),
                    %% Every runaway worker is killed, not left spinning.
                    Workers = collect_spinner_workers([]),
                    true = unregister(spinner_collector),
                    ?assert(length(Workers) >= 6),
                    [?assertEqual(false, is_process_alive(W)) || W <- Workers],
                    %% White-box on purpose: pins the `'$beamtalk_actor_print_*'` process-dictionary keys that carry the per-call print budget; nothing public reads them.
                    ?assertEqual(undefined, erlang:get('$beamtalk_actor_print_deadline'))
                end},
                {timeout, 10, fun() ->
                    %% A caller that dies mid-render must not leak the worker.
                    true = register(spinner_collector, self()),
                    Spinner = #{'$beamtalk_class' => 'Spinner', n => 7},
                    {Caller, MRef} = spawn_monitor(fun() ->
                        beamtalk_repl_json:term_to_json(Spinner)
                    end),
                    Worker =
                        receive
                            {spinner_worker, W} -> W
                        after 2000 -> error(no_worker)
                        end,
                    exit(Caller, kill),
                    receive
                        {'DOWN', MRef, process, Caller, _} -> ok
                    end,
                    true = unregister(spinner_collector),
                    ?assertEqual(ok, wait_dead(Worker, 50))
                end}
            ]
        end}.

notify_spinner_worker() ->
    case whereis(spinner_collector) of
        undefined -> ok;
        Collector -> Collector ! {spinner_worker, self()}
    end.

%% Never returns, like `[true] whileTrue: [nil]`.
spin() ->
    spin().

collect_spinner_workers(Acc) ->
    receive
        {spinner_worker, W} -> collect_spinner_workers([W | Acc])
    after 0 -> Acc
    end.

wait_dead(_Pid, 0) ->
    still_alive;
wait_dead(Pid, N) ->
    case is_process_alive(Pid) of
        false ->
            ok;
        true ->
            %% sleep: the watchdog kills the worker asynchronously after the caller dies
            timer:sleep(100),
            wait_dead(Pid, N - 1)
    end.

%% BT-5906: a large plain Dictionary / tuple with no value object inside is
%% not bounded or truncated: it prints in full, as before.
large_plain_collections_print_in_full_test() ->
    Big = maps:from_list([{I, I} || I <- lists:seq(1, 60000)]),
    Expected = beamtalk_runtime_api:print_string(Big),
    ?assertEqual(Expected, beamtalk_repl_json:term_to_json(Big)),
    ?assertNotEqual(<<"Dictionary">>, beamtalk_repl_json:term_to_json(Big)),
    Result = beamtalk_repl_json:term_to_json({Big, [Big], 3}),
    ?assert(binary:match(Result, <<"Dictionary">>) =:= nomatch).

%% BT-5906: a large collection of ordinary (fast) value objects still prints in
%% full: each one's printString text, never the structural fallback label, even
%% though every value object renders in its own bounded worker. Covers a list,
%% a tuple, a plain Dictionary, and a list nested in a tuple.
%% The expected text is the stdlib `Set printString`, so the stdlib must be
%% booted: run alone (`eunit-isolation (alone)`) nothing else loads it (BT-5962).
large_collection_of_fast_value_objects_prints_in_full_test_() ->
    {setup, fun() -> ok = beamtalk_test_boot:boot_real_stdlib('Set') end, fun(_) -> ok end,
        {timeout, 60, fun() ->
            Sets = [beamtalk_set:from_list([I, I + 1]) || I <- lists:seq(1, 5000)],
            Expected = [beamtalk_runtime_api:print_string(S) || S <- Sets],
            ?assertEqual(Expected, beamtalk_repl_json:term_to_json(Sets)),
            ?assertEqual(
                iolist_to_binary([<<"{">>, lists:join(<<", ">>, Expected), <<"}">>]),
                beamtalk_repl_json:term_to_json(list_to_tuple(Sets))
            ),
            Dict = maps:from_list(lists:zip(lists:seq(1, 5000), Sets)),
            ?assertEqual(
                beamtalk_runtime_api:print_string(Dict), beamtalk_repl_json:term_to_json(Dict)
            ),
            ?assertEqual(
                iolist_to_binary([
                    <<"{">>, beamtalk_runtime_api:print_string(Sets), <<"}">>
                ]),
                beamtalk_repl_json:term_to_json({Sets})
            )
        end}}.

%% BT-5906: an answer that takes a few ms is credited back to the budget, but a
%% slow-but-finishing printString is not, so many of them stay bounded.
credit_is_capped_test() ->
    beamtalk_actor_print:with_budget(fun() ->
        %% White-box on purpose: pins the `'$beamtalk_actor_print_*'` process-dictionary keys that carry the per-call print budget; nothing public reads them.
        D0 = erlang:get('$beamtalk_actor_print_deadline'),
        ok = beamtalk_actor_print:credit(1000),
        %% White-box on purpose: pins the `'$beamtalk_actor_print_*'` process-dictionary keys that carry the per-call print budget; nothing public reads them.
        ?assertEqual(D0, erlang:get('$beamtalk_actor_print_deadline')),
        ok = beamtalk_actor_print:credit(10),
        %% White-box on purpose: pins the `'$beamtalk_actor_print_*'` process-dictionary keys that carry the per-call print budget; nothing public reads them.
        ?assertEqual(D0 + 10, erlang:get('$beamtalk_actor_print_deadline')),
        [ok = beamtalk_actor_print:credit(25) || _ <- lists:seq(1, 400)],
        %% White-box on purpose: pins the `'$beamtalk_actor_print_*'` process-dictionary keys that carry the per-call print budget; nothing public reads them.
        ?assertEqual(D0 + 5000, erlang:get('$beamtalk_actor_print_deadline'))
    end),
    %% White-box on purpose: pins the `'$beamtalk_actor_print_*'` process-dictionary keys that carry the per-call print budget; nothing public reads them.
    ?assertEqual(undefined, erlang:get('$beamtalk_actor_print_credit')),
    ?assertEqual(undefined, erlang:get('$beamtalk_actor_print_floor_used')).

%% BT-5906: once the budget is spent only the first render gets the floor; the
%% rest answer their label at once, so N looping values do not cost N floors.
bound_ms_floor_is_granted_once_test() ->
    beamtalk_actor_print:with_budget(fun() ->
        %% White-box on purpose: pins the `'$beamtalk_actor_print_*'` process-dictionary keys that carry the per-call print budget; nothing public reads them.
        erlang:put('$beamtalk_actor_print_deadline', erlang:monotonic_time(millisecond) - 1),
        ?assertEqual(50, beamtalk_actor_print:bound_ms(50)),
        ?assertEqual(0, beamtalk_actor_print:bound_ms(50)),
        ?assertEqual(0, beamtalk_actor_print:bound_ms(50))
    end),
    %% White-box on purpose: pins the `'$beamtalk_actor_print_*'` process-dictionary keys that carry the per-call print budget; nothing public reads them.
    ?assertEqual(undefined, erlang:get('$beamtalk_actor_print_floor_used')).

%% BT-5906: the test-oracle formatter (beamtalk_stdlib_test:format_result/1)
%% is not subject to the REPL's 250 ms budget: a value whose printString takes
%% ~400 ms (slow but terminating) formats in full there, while the REPL path
%% falls back to the structural label.
oracle_path_formats_slow_value_in_full_test_() ->
    {setup,
        fun() ->
            ok = meck:new(beamtalk_runtime_api, [passthrough, no_link]),
            ok = meck:expect(beamtalk_runtime_api, dispatch_lookup, fun
                ('printString', [], _Self, State, 'SlowPrint') ->
                    %% sleep: simulates a slow but terminating printString (~400 ms)
                    timer:sleep(400),
                    {reply, {beamtalk_string, <<"slow text">>}, State};
                (Sel, Args, Self, State, Class) ->
                    meck:passthrough([Sel, Args, Self, State, Class])
            end)
        end,
        fun(_) -> meck:unload(beamtalk_runtime_api) end, fun(_) ->
            [
                {timeout, 20, fun() ->
                    Slow = #{'$beamtalk_class' => 'SlowPrint', n => 7},
                    ?assertEqual(
                        <<"[\"slow text\",\"slow text\"]">>,
                        beamtalk_stdlib_test:format_result([Slow, Slow])
                    ),
                    %% The REPL path stays bounded.
                    ?assertEqual(<<"SlowPrint(n: 7)">>, beamtalk_repl_json:term_to_json(Slow))
                end}
            ]
        end}.
