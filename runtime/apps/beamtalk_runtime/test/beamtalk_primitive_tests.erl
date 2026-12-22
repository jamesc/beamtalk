%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_primitive_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
EUnit tests for beamtalk_primitive module.

Tests class_of/1, class_of_object/1, class_of_object_by_name/1, send/3,
responds_to/2, class_name_to_module/1, print_string/1, and display_string/1
for all primitive types, tagged maps, class objects, and edge cases.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

%%% ============================================================================
%%% class_of/1 tests
%%% ============================================================================

class_of_string_test() ->
    %% BT-4173: class_of/1 answers the construction type. A String is the
    %% tagged term; a bare binary is always Binary, whatever its bytes.
    ?assertEqual('String', beamtalk_primitive:class_of({beamtalk_string, <<>>})),
    ?assertEqual('String', beamtalk_primitive:class_of({beamtalk_string, <<"hello">>})),
    ?assertEqual(
        'String', beamtalk_primitive:class_of({beamtalk_string, <<"with spaces">>})
    ),
    ?assertEqual(
        'String', beamtalk_primitive:class_of({beamtalk_string, <<"Unicode: 你好"/utf8>>})
    ).

class_of_non_utf8_binary_is_binary_test() ->
    %% Bytes that can't be valid UTF-8 can't be a String either.
    ?assertEqual('Binary', beamtalk_primitive:class_of(<<255, 254, 253>>)),
    ?assertEqual('Binary', beamtalk_primitive:class_of(<<"prefix", 16#C3>>)),
    ?assertEqual('Binary', beamtalk_primitive:class_of(crypto:strong_rand_bytes(64))).

class_of_binary_test() ->
    %% BT-4173: bare binaries classify as Binary even when valid UTF-8 —
    %% no sniffing. (Non-UTF-8 binaries are covered above.)
    ?assertEqual('Binary', beamtalk_primitive:class_of(<<>>)),
    ?assertEqual('Binary', beamtalk_primitive:class_of(<<"hello">>)),
    ?assertEqual('Binary', beamtalk_primitive:class_of(<<"café"/utf8>>)).

is_utf8_test() ->
    ?assert(beamtalk_primitive:is_utf8(<<>>)),
    ?assert(beamtalk_primitive:is_utf8(<<"hello">>)),
    ?assert(beamtalk_primitive:is_utf8(<<"Unicode: 你好"/utf8>>)),
    ?assertNot(beamtalk_primitive:is_utf8(<<255, 254>>)),
    %% Truncated multi-byte sequence — incomplete, not valid.
    ?assertNot(beamtalk_primitive:is_utf8(<<16#E4, 16#BD>>)).

%%% ============================================================================
%%% BT-4173: construction-type dispatch — send/3 and responds_to/2 route by
%%% the receiver's representation (tagged String vs bare Binary), never by
%%% sniffing bytes. `byteSize` is deleted; `size` is byte-level on Binary
%%% and grapheme-level on String.
%%% ============================================================================

send_shared_selector_on_non_utf8_binary_test_() ->
    {foreach, fun() -> beamtalk_class_shadow_flags:mark_ready() end, fun(_) -> ok end, [
        fun() ->
            Bin = <<255, 254, 253, 0, 200>>,
            ?assertNot(beamtalk_primitive:is_utf8(Bin)),
            ?assertEqual('Binary', beamtalk_primitive:class_of(Bin)),
            ?assertEqual(255, beamtalk_primitive:send(Bin, 'byteAt:', [0])),
            ?assertEqual(5, beamtalk_primitive:send(Bin, size, [])),
            ?assertEqual([255, 254, 253, 0, 200], beamtalk_primitive:send(Bin, toBytes, []))
        end,
        fun() ->
            %% Valid UTF-8 bytes in a bare binary still route as Binary.
            Bin = <<"hello">>,
            ?assertEqual('Binary', beamtalk_primitive:class_of(Bin)),
            ?assertEqual(104, beamtalk_primitive:send(Bin, 'byteAt:', [0])),
            ?assertEqual(5, beamtalk_primitive:send(Bin, size, [])),
            %% The same bytes constructed as a String route as String.
            Str = {beamtalk_string, <<"hello">>},
            ?assertEqual('String', beamtalk_primitive:class_of(Str)),
            ?assertEqual(5, beamtalk_primitive:send(Str, size, [])),
            ?assertEqual(
                {beamtalk_string, <<"h">>}, beamtalk_primitive:send(Str, 'at:', [1])
            )
        end,
        fun() ->
            Bin = crypto:strong_rand_bytes(64),
            ?assert(beamtalk_primitive:responds_to(Bin, 'byteAt:')),
            ?assert(beamtalk_primitive:responds_to(Bin, size)),
            ?assert(beamtalk_primitive:responds_to(Bin, 'part:size:')),
            %% BT-4173: byteSize is deleted — neither class answers it.
            ?assertNot(beamtalk_primitive:responds_to(Bin, byteSize)),
            ?assertNot(
                beamtalk_primitive:responds_to({beamtalk_string, <<"hi">>}, byteSize)
            )
        end,
        fun() ->
            %% `size`/`at:` route by construction type: byte-level on a bare
            %% binary, grapheme-level on a tagged String.
            NonUtf8 = <<255, 254, 253, 0, 200>>,
            ?assertEqual(5, beamtalk_primitive:send(NonUtf8, size, [])),
            ?assertEqual(255, beamtalk_primitive:send(NonUtf8, 'at:', [1])),
            %% Valid-UTF-8 bytes in a bare binary are still byte-level.
            Utf8Bin = <<"café"/utf8>>,
            ?assertEqual(5, beamtalk_primitive:send(Utf8Bin, size, [])),
            %% First byte is `c` (99); é is the last char (bytes 195, 169).
            ?assertEqual(99, beamtalk_primitive:send(Utf8Bin, 'at:', [1])),
            ?assertEqual(195, beamtalk_primitive:send(Utf8Bin, 'at:', [4])),
            %% The same bytes as a String are grapheme-level.
            Utf8Str = {beamtalk_string, <<"café"/utf8>>},
            ?assertEqual(4, beamtalk_primitive:send(Utf8Str, size, [])),
            ?assertEqual(
                {beamtalk_string, <<"c"/utf8>>},
                beamtalk_primitive:send(Utf8Str, 'at:', [1])
            )
        end,
        fun() ->
            %% A String-only selector (not on Binary at all) must still DNU on
            %% invalid UTF-8 — never silently routed through the String module.
            NonUtf8 = <<255, 254, 253>>,
            ?assertBtError(
                does_not_understand,
                'Binary',
                uppercase,
                beamtalk_primitive:send(NonUtf8, uppercase, [])
            )
        end
    ]}.

%% `byteAt:` is one of the `is_string_binary_shared_selector/1` selectors:
%% `module_for_value/2` routes a Binary or String straight to
%% `'bt@stdlib@binary'`. A genuine Binary hits Binary's own `byteAt:` primitive
%% for bytes that are not valid UTF-8, and for valid UTF-8 (BT-4173: no
%% sniffing); a tagged String answers the same.
send_shared_selector_binary_and_string_test() ->
    NonUtf8 = <<255, 254, 253, 0, 200>>,
    ?assertEqual('Binary', beamtalk_primitive:class_of(NonUtf8)),
    ?assertEqual(255, beamtalk_primitive:send(NonUtf8, 'byteAt:', [0])),
    Utf8Bin = <<"hello">>,
    ?assertEqual('Binary', beamtalk_primitive:class_of(Utf8Bin)),
    ?assertEqual(104, beamtalk_primitive:send(Utf8Bin, 'byteAt:', [0])),
    Utf8Str = {beamtalk_string, <<"hello">>},
    ?assertEqual('String', beamtalk_primitive:class_of(Utf8Str)),
    ?assertEqual(104, beamtalk_primitive:send(Utf8Str, 'byteAt:', [0])).

class_of_supervisor_tuple_test() ->
    Pid = spawn(fun() -> ok end),
    ?assertEqual(
        'AppSupervisor',
        beamtalk_primitive:class_of({beamtalk_supervisor, 'AppSupervisor', bt_app_sup, Pid})
    ),
    ?assertEqual(
        'WorkerPool',
        beamtalk_primitive:class_of({beamtalk_supervisor, 'WorkerPool', bt_worker_pool, Pid})
    ).

class_of_pid_test() ->
    ?assertEqual('Pid', beamtalk_primitive:class_of(self())),
    Pid = spawn(fun() -> ok end),
    ?assertEqual('Pid', beamtalk_primitive:class_of(Pid)).

%% ADR 0141 (BT-4139): the class follows the bitstring's shape — byte-aligned
%% is a Binary, anything else a Bitstring.
class_of_bitstring_test() ->
    ?assertEqual('Bitstring', beamtalk_primitive:class_of(<<2:3>>)),
    ?assertEqual('Bitstring', beamtalk_primitive:class_of(<<234, 1:1>>)),
    ?assertEqual('Binary', beamtalk_primitive:class_of(<<1:1, 127:7>>)),
    ?assertEqual('Binary', beamtalk_primitive:class_of(<<>>)).

bitstring_print_string_test() ->
    ?assertEqual(<<"<<2:3>>">>, beamtalk_primitive:print_string(<<2:3>>)),
    ?assertEqual(<<"<<234,1:1>>">>, beamtalk_primitive:print_string(<<234, 1:1>>)),
    ?assertEqual(<<"<<2:3>>">>, beamtalk_primitive:display_string(<<2:3>>)),
    ?assertEqual(<<"#(<<2:3>>, 1)">>, beamtalk_primitive:print_string([<<2:3>>, 1])),
    %% One line however long (`~w`, not `~p`).
    Long = <<0:(8 * 100), 1:1>>,
    ?assertEqual(nomatch, binary:match(beamtalk_primitive:print_string(Long), <<"\n">>)).

class_of_beamtalk_object_test() ->
    %% Create a mock beamtalk_object record
    Obj = #beamtalk_object{
        class = 'Counter',
        class_mod = 'counter',
        pid = self()
    },
    ?assertEqual('Counter', beamtalk_primitive:class_of(Obj)).

class_of_unknown_test() ->
    %% Note: Most Erlang types have specific classes
    %% The 'Object' fallback is unlikely to be reached in practice
    %% since atoms are Symbols, so this is just a safety test
    ?assertEqual('Symbol', beamtalk_primitive:class_of(anything_else)).

%%% ============================================================================
%%% send/3 tests
%%% ============================================================================

send_to_integer_test() ->
    %% Integer dispatch
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    ?assertEqual(50, beamtalk_primitive:send(42, '+', [8])),
    %% BT-6604: a class object, not the bare class-name atom.
    ?assertMatch({?BT_CLASS_OBJECT_TAG, 'Integer', _}, beamtalk_primitive:send(42, 'class', [])).

send_to_string_test() ->
    ok = beamtalk_test_boot:boot_real_stdlib('String'),
    %% String dispatch (BT-4173: tagged receiver, tagged result)
    Str = {beamtalk_string, <<"hello">>},
    ?assertEqual(
        {beamtalk_string, <<"helloworld">>},
        beamtalk_primitive:send(Str, '++', [{beamtalk_string, <<"world">>}])
    ),
    ?assertMatch({?BT_CLASS_OBJECT_TAG, 'String', _}, beamtalk_primitive:send(Str, 'class', [])),
    %% A bare binary is Binary: `++` is String-only, so it DNU.
    ?assertBtError(
        does_not_understand, 'Binary', beamtalk_primitive:send(<<"hello">>, '++', [<<"world">>])
    ),
    ?assertMatch(
        {?BT_CLASS_OBJECT_TAG, 'Binary', _}, beamtalk_primitive:send(<<"hello">>, 'class', [])
    ).

send_to_float_test() ->
    ok = beamtalk_test_boot:boot_real_stdlib('Float'),
    %% Float dispatch
    Result = beamtalk_primitive:send(3.14, '+', [2.0]),
    ?assert(is_float(Result)),
    % Floating point tolerance
    ?assert(abs(Result - 5.14) < 0.0001),
    ?assertMatch({?BT_CLASS_OBJECT_TAG, 'Float', _}, beamtalk_primitive:send(3.14, 'class', [])).

%%% ============================================================================
%%% responds_to/2 tests
%%% ============================================================================

responds_to_beamtalk_object_test() ->
    %% ADR 0032 Phase 3: responds_to delegates to beamtalk_dispatch:responds_to/2
    %% which walks the full class hierarchy. Returns false for unknown class.
    Obj = #beamtalk_object{
        class = 'UnregisteredClass',
        class_mod = 'nonexistent_module',
        pid = self()
    },
    ?assertEqual(false, beamtalk_primitive:responds_to(Obj, 'increment')).

%% responds_to for actor instances delegates to beamtalk_dispatch:responds_to
%% which walks the full hierarchy, so inherited methods are detected correctly.
responds_to_actor_inherited_method_test_() ->
    {foreach, fun runtime_setup/0, fun noop_cleanup/1, [
        fun() ->
            %% Hard failure (not a skip) if the stdlib never registers Counter.
            ok = beamtalk_test_class:ensure_fixture_loaded('Counter', 'bt@counter'),
            case beamtalk_class_registry:whereis_class('Counter') of
                undefined ->
                    error({class_not_registered, 'Counter'});
                CounterPid ->
                    CounterObj = #beamtalk_object{
                        class = 'Counter',
                        class_mod = 'bt@counter',
                        pid = CounterPid
                    },
                    %% Local method — defined directly in Counter
                    ?assertEqual(true, beamtalk_primitive:responds_to(CounterObj, 'increment')),
                    %% Inherited method — defined in Object/ProtoObject, not Counter
                    ?assertEqual(true, beamtalk_primitive:responds_to(CounterObj, 'class')),
                    %% Non-existent method
                    ?assertEqual(false, beamtalk_primitive:responds_to(CounterObj, 'noSuchMethod'))
            end
        end
    ]}.

%% BT-4679: the former responds_to_{integer,string,boolean,nil,block,tuple,float,symbol,
%% list,reference}_test_ generators ({Label, Expected, Receiver, Selector} rows).
%% responds_to_port_test_ stays separate because it owns a socket.
responds_to_table_test_() ->
    Str = {beamtalk_string, <<"hello">>},
    Block = fun() -> ok end,
    Ref = make_ref(),
    %% Own fixture (differs from the shared per-test setup): kept as {setup, ...}.
    {setup, fun() -> beamtalk_class_shadow_flags:mark_ready() end, fun(_) -> ok end, [
        {Label, ?_assertEqual(Expected, beamtalk_primitive:responds_to(Receiver, Selector))}
     || {Label, Expected, Receiver, Selector} <- [
            {"Integer responds to +", true, 42, '+'},
            {"Integer responds to class", true, 42, 'class'},
            {"Integer does not respond to unknownMethod", false, 42, 'unknownMethod'},
            %% String class (BT-4173: tagged receiver)
            {"String responds to ++", true, Str, '++'},
            {"String responds to length", true, Str, 'length'},
            {"String responds to class", true, Str, 'class'},
            {"String does not respond to unknownMethod", false, Str, 'unknownMethod'},
            %% A bare binary answers Binary's selectors, not String-only ones.
            {"bare binary does not respond to ++", false, <<"hello">>, '++'},
            {"bare binary does not respond to length", false, <<"hello">>, 'length'},
            {"bare binary responds to size", true, <<"hello">>, size},
            {"bare binary responds to class", true, <<"hello">>, 'class'},
            {"true responds to not", true, true, 'not'},
            {"false responds to not", true, false, 'not'},
            {"true responds to ifTrue:", true, true, 'ifTrue:'},
            {"true does not respond to unknownMethod", false, true, 'unknownMethod'},
            {"nil responds to isNil", true, nil, 'isNil'},
            {"nil responds to ifNil:", true, nil, 'ifNil:'},
            {"nil does not respond to unknownMethod", false, nil, 'unknownMethod'},
            {"Block responds to value", true, Block, 'value'},
            {"Block responds to arity", true, Block, 'arity'},
            {"Block does not respond to unknownMethod", false, Block, 'unknownMethod'},
            {"Tuple responds to size", true, {a, b}, 'size'},
            {"Result tuple responds to isOk", true, {ok, 42}, 'isOk'},
            {"Tuple does not respond to unknownMethod", false, {a, b}, 'unknownMethod'},
            {"Float responds to +", true, 3.14, '+'},
            {"Float responds to class", true, 3.14, 'class'},
            {"Float does not respond to unknownMethod", false, 3.14, 'unknownMethod'},
            {"Symbol responds to class", true, hello, 'class'},
            {"Symbol responds to printString", true, hello, 'printString'},
            {"Symbol does not respond to nonexistent99", false, hello, 'nonexistent99'},
            {"List responds to size", true, [1, 2], 'size'},
            {"List does not respond to nonexistent99", false, [1, 2], 'nonexistent99'},
            {"Reference responds to class", true, Ref, 'class'},
            {"Reference does not respond to nonexistent99", false, Ref, 'nonexistent99'}
        ]
    ]}.

responds_to_other_primitives_test() ->
    %% Lists support size via bt@stdlib@list dispatch
    ?assertEqual(true, beamtalk_primitive:responds_to([], 'size')).

%%% ============================================================================
%%% List and Map dispatch routing
%%% ============================================================================

send_list_size_test() ->
    ?assertEqual(0, beamtalk_primitive:send([], 'size', [])),
    ?assertEqual(3, beamtalk_primitive:send([1, 2, 3], 'size', [])).

send_map_size_test() ->
    ?assertEqual(0, beamtalk_primitive:send(#{}, 'size', [])),
    ?assertEqual(2, beamtalk_primitive:send(#{a => 1, b => 2}, 'size', [])).

%%% ============================================================================
%%% Edge cases and special values
%%% ============================================================================

%%% ============================================================================
%%% Reflection methods (class, respondsTo)
%%% ============================================================================

%% BT-4806: the former reflection_class_{integer,string,boolean,nil,block,tuple}_test
%% functions. Each stdlib module answers `class` for its receiver directly via dispatch.
reflection_class_test_() ->
    [
        {Label,
            ?_test(begin
                %% BT-6604: a class object, which needs the class registered.
                ok = beamtalk_test_boot:boot_real_stdlib(Expected),
                ?assertMatch(
                    {?BT_CLASS_OBJECT_TAG, Expected, _}, Mod:dispatch('class', [], Receiver)
                )
            end)}
     || {Label, Mod, Receiver, Expected} <- [
            {"Integer 42", 'bt@stdlib@integer', 42, 'Integer'},
            {"Integer -100", 'bt@stdlib@integer', -100, 'Integer'},
            {"Integer 0", 'bt@stdlib@integer', 0, 'Integer'},
            {"String hello", 'bt@stdlib@string', {beamtalk_string, <<"hello">>}, 'String'},
            {"String empty", 'bt@stdlib@string', {beamtalk_string, <<>>}, 'String'},
            {"true", 'bt@stdlib@true', true, 'True'},
            {"false", 'bt@stdlib@false', false, 'False'},
            {"nil", 'bt@stdlib@undefined_object', nil, 'UndefinedObject'},
            {"Block", 'bt@stdlib@block', fun() -> ok end, 'Block'},
            {"Tuple", 'bt@stdlib@tuple', {a, b, c}, 'Tuple'}
        ]
    ].

%% BT-6665: the clause choice of `reflected_responds_to/3` and
%% `reflected_perform/4`. A class or metaclass object is answered as a direct
%% send is; anything else, a non-Symbol selector or non-list arguments go to the
%% module passed in (`lists`, so that reaching it is visible: it has no
%% `has_method/1` or `dispatch/3`).
reflected_fallback_test_() ->
    Class = {?BT_CLASS_OBJECT_TAG, 'Integer', self()},
    Meta = {?BT_METACLASS_OBJECT_TAG, 'Integer', self()},
    Responds = [
        {"class object, non-Symbol selector", Class, 42},
        {"metaclass object, non-Symbol selector", Meta, 42},
        {"other receiver", 42, abs}
    ],
    Performs = [
        {"class object, non-Symbol selector", Class, 42, []},
        {"class object, non-list arguments", Class, name, nil},
        {"metaclass object, non-Symbol selector", Meta, 42, []},
        {"metaclass object, non-list arguments", Meta, name, nil},
        {"other receiver", 42, abs, []}
    ],
    [
        {
            "respondsTo: " ++ Label,
            ?_assertError(
                undef, beamtalk_primitive:reflected_responds_to(Self, lists, Selector)
            )
        }
     || {Label, Self, Selector} <- Responds
    ] ++
        [
            {
                "perform: " ++ Label,
                ?_assertError(
                    undef, beamtalk_primitive:reflected_perform(Self, lists, Selector, Args)
                )
            }
         || {Label, Self, Selector, Args} <- Performs
        ].

%% A metaclass object is sent the selector itself, not the module passed in.
reflected_metaclass_test() ->
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    Class = beamtalk_primitive:class_of_object_by_name('Integer'),
    Meta = beamtalk_primitive:class_of_object(Class),
    ?assertEqual(Meta, beamtalk_primitive:reflected_perform(Meta, lists, class, [])),
    ?assert(beamtalk_primitive:reflected_responds_to(Meta, lists, class)).

%% BT-4806: the former reflection_responds_to_{integer,string,boolean,nil,block,tuple,float}_test_
%% generators. Each row is one `respondsTo:` question put directly to the receiver's stdlib
%% module: the four selectors every receiver answers, then two it does not.
reflection_responds_to_test_() ->
    Specs = [
        {"Integer", 'bt@stdlib@integer', 42, ['+', 'class', 'abs', 'respondsTo:'], [
            'unknownMethod', 'fooBar'
        ]},
        {"String", 'bt@stdlib@string', <<"hi">>, ['++', 'class', 'size', 'respondsTo:'], [
            'unknownMethod', '+'
        ]},
        {"true", 'bt@stdlib@true', true, ['not', 'class', 'ifTrue:', 'respondsTo:'], [
            'unknownMethod', '+'
        ]},
        {"nil", 'bt@stdlib@undefined_object', nil, ['isNil', 'class', 'ifNil:', 'respondsTo:'], [
            'unknownMethod', '+'
        ]},
        {"Block", 'bt@stdlib@block', fun() -> ok end, ['value', 'class', 'arity', 'respondsTo:'], [
            'unknownMethod', '+'
        ]},
        {"Tuple", 'bt@stdlib@tuple', {a, b, c}, ['size', 'class', 'at:', 'respondsTo:'], [
            'unknownMethod', '+'
        ]},
        {"Float", 'bt@stdlib@float', 3.14, ['+', 'class', 'abs', 'respondsTo:'], [
            'unknownMethod', 'fooBar'
        ]}
    ],
    %% Own fixture (differs from the shared per-test setup): kept as {setup, ...}.
    {setup, fun() -> beamtalk_class_shadow_flags:mark_ready() end, fun(_) -> ok end, [
        {
            lists:flatten(io_lib:format("~s ~s ~p", [Name, verb(Expected), Selector])),
            ?_assertEqual(Expected, Mod:dispatch('respondsTo:', [Selector], Receiver))
        }
     || {Name, Mod, Receiver, Yes, No} <- Specs,
        {Expected, Selector} <- [{true, S} || S <- Yes] ++ [{false, S} || S <- No]
    ]}.

verb(true) -> "responds to";
verb(false) -> "does not respond to".

%%% ============================================================================
%%% perform: dynamic message send tests
%%% ============================================================================

perform_on_integer_test() ->
    %% Test perform: on integer primitive
    %% 42 perform: #'+' withArgs: [8]  => 42 + 8  => 50
    Result = 'bt@stdlib@integer':dispatch('perform:withArguments:', ['+', [8]], 42),
    ?assertEqual(50, Result).

perform_on_string_test() ->
    %% Test perform: on string primitive
    %% "hello" perform: #'++' withArgs: [" world"]  => "hello" ++ " world"
    Result = 'bt@stdlib@string':dispatch(
        'perform:withArguments:',
        ['++', [{beamtalk_string, <<" world">>}]],
        {beamtalk_string, <<"hello">>}
    ),
    ?assertEqual({beamtalk_string, <<"hello world">>}, Result).

perform_on_boolean_test() ->
    %% Test perform: on boolean primitive
    %% true perform: #'ifTrue:ifFalse:' withArgs: [yes, no]  => yes
    YesBlock = fun() -> yes end,
    NoBlock = fun() -> no end,
    Result = 'bt@stdlib@true':dispatch(
        'perform:withArguments:', ['ifTrue:ifFalse:', [YesBlock, NoBlock]], true
    ),
    ?assertEqual(yes, Result).

perform_with_unary_message_on_integer_test() ->
    %% Test perform: with unary message (no args)
    %% -5 perform: #abs  => 5
    Result = 'bt@stdlib@integer':dispatch('perform:', ['abs'], -5),
    ?assertEqual(5, Result).

perform_withArgs_invalid_args_type_on_primitive_test() ->
    %% Test perform:withArguments: with non-list ArgList on primitive
    %% Generated dispatch calls hd/tl which raises badarg for non-list args
    ?assertError(
        badarg,
        'bt@stdlib@integer':dispatch('perform:withArguments:', ['+', 42], 10)
    ).

%%% ============================================================================
%%% Value Type Dispatch Tests
%%% ============================================================================

%% --- class_name_to_module/1 tests (ADR 0016: bt@ prefix) ---

class_name_to_module_simple_test() ->
    ?assertEqual('bt@point', beamtalk_primitive:class_name_to_module('Point')).

class_name_to_module_multi_word_test() ->
    ?assertEqual('bt@my_counter', beamtalk_primitive:class_name_to_module('MyCounter')).

class_name_to_module_three_words_test() ->
    ?assertEqual('bt@my_counter_actor', beamtalk_primitive:class_name_to_module('MyCounterActor')).

class_name_to_module_single_char_test() ->
    ?assertEqual('bt@x', beamtalk_primitive:class_name_to_module('X')).

class_name_to_module_acronym_test() ->
    %% Consecutive capitals are not separated (matches Rust to_module_name)
    ?assertEqual('bt@xmlparser', beamtalk_primitive:class_name_to_module('XMLParser')).

%% --- Value type send/3 routing ---

value_type_send_routes_to_class_module_test() ->
    %% Create a mock value type module dynamically
    MockModule = create_mock_value_type_module('bt@mock_vt', 'MockVT', [
        {'getX', x}
    ]),
    Self = #{'$beamtalk_class' => 'MockVT', x => 42},
    try
        Result = beamtalk_primitive:send(Self, 'getX', []),
        ?assertEqual(42, Result)
    after
        beamtalk_test_module:unload(MockModule)
    end.

value_type_send_falls_back_to_object_class_test() ->
    %% Value type instances support inherited 'class' method
    Self = #{'$beamtalk_class' => 'MockVTEmpty'},
    create_mock_value_type_module('bt@mock_vtempty', 'MockVTEmpty', []),
    try
        Result = beamtalk_primitive:send(Self, class, []),
        ?assertEqual('MockVTEmpty', Result)
    after
        beamtalk_test_module:unload('bt@mock_vtempty')
    end.

value_type_send_does_not_understand_test() ->
    %% Unknown method raises does_not_understand
    Self = #{'$beamtalk_class' => 'MockVTErr'},
    create_mock_value_type_module('bt@mock_vterr', 'MockVTErr', []),
    try
        ?assertBtError(
            does_not_understand,
            'MockVTErr',
            'nonexistent',
            beamtalk_primitive:send(Self, 'nonexistent', [])
        )
    after
        beamtalk_test_module:unload('bt@mock_vterr')
    end.

plain_map_still_routes_to_dictionary_test() ->
    %% Plain maps without $beamtalk_class still route to bt@stdlib@dictionary
    Self = #{a => 1, b => 2},
    Result = beamtalk_primitive:send(Self, 'size', []),
    ?assertEqual(2, Result).

%% Dictionary with user '__class__' key dispatches as Dictionary
dictionary_with_old_class_key_dispatches_as_dictionary_test() ->
    %% A user Dictionary with '__class__' (old tag) must route to bt@stdlib@dictionary,
    %% not to whatever class name the key contains
    Dict = #{'__class__' => 'Integer', value => 42},
    ?assertEqual(2, beamtalk_primitive:send(Dict, 'size', [])).

dictionary_with_old_class_key_responds_to_dictionary_methods_test() ->
    %% responds_to should check Dictionary methods, not the colliding class
    Dict = #{'__class__' => 'Integer', value => 42},
    ?assert(beamtalk_primitive:responds_to(Dict, 'size')),
    ?assert(beamtalk_primitive:responds_to(Dict, 'at:')),
    ?assertNot(beamtalk_primitive:responds_to(Dict, '+')).

%% --- Value type responds_to/2 ---

value_type_responds_to_class_method_test() ->
    %% Value type instances respond to class module methods
    %% Class 'MockVtRt' maps to module 'bt@mock_vt_rt' via class_name_to_module
    create_mock_value_type_module('bt@mock_vt_rt', 'MockVtRt', [
        {'getX', x}
    ]),
    Self = #{'$beamtalk_class' => 'MockVtRt', x => 0},
    try
        ?assert(beamtalk_primitive:responds_to(Self, 'getX')),
        ?assertNot(beamtalk_primitive:responds_to(Self, 'nonexistent'))
    after
        beamtalk_test_module:unload('bt@mock_vt_rt')
    end.

value_type_responds_to_object_methods_test() ->
    %% Value type instances respond to inherited Object methods
    Self = #{'$beamtalk_class' => 'MockVTObj'},
    create_mock_value_type_module('bt@mock_vtobj', 'MockVTObj', []),
    try
        ?assert(beamtalk_primitive:responds_to(Self, class)),
        ?assert(beamtalk_primitive:responds_to(Self, 'printString'))
    after
        beamtalk_test_module:unload('bt@mock_vtobj')
    end.

%%% ============================================================================
%%% fieldAt: / fieldAt:put: on value types
%%% ============================================================================

value_type_inst_var_at_put_raises_immutable_value_test() ->
    %% fieldAt:put: on a value type should raise immutable_value
    Self = #{'$beamtalk_class' => 'MockVtIvar', x => 42},
    create_mock_value_type_module('bt@mock_vt_ivar', 'MockVtIvar', []),
    try
        ?assertBtError(
            immutable_value,
            'MockVtIvar',
            'fieldAt:put:',
            beamtalk_primitive:send(Self, 'fieldAt:put:', [x, 99])
        )
    after
        beamtalk_test_module:unload('bt@mock_vt_ivar')
    end.

value_type_field_at_put_hint_matches_shared_fixture_test() ->
    %% BT-4273: the runtime pre-check's hint is the one the compiled paths
    %% (the `fieldAt:put:` intrinsic and every Value `dispatch/3` arm) emit.
    %% Both sides are pinned to the same shared fixture; the Rust half is
    %% `core_erlang::tests::value_immutable_slot_hint_conformance`.
    Fixture = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "value_immutable_slot_hint_conformance.json"
    ]),
    Expected = maps:get(<<"hint">>, Fixture),
    Self = #{'$beamtalk_class' => 'MockVtIvarHint', x => 42},
    create_mock_value_type_module('bt@mock_vt_ivar_hint', 'MockVtIvarHint', []),
    try
        ?assertBtErrorHint(
            immutable_value,
            _,
            _,
            {beamtalk_string, Expected},
            beamtalk_primitive:send(Self, 'fieldAt:put:', [x, 99])
        )
    after
        beamtalk_test_module:unload('bt@mock_vt_ivar_hint')
    end.

value_type_inst_var_at_reads_slot_test() ->
    %% fieldAt: on a user-defined value type reads from the underlying map.
    %% Value objects store their slots as map keys, so reflection is read-only.
    Self = #{'$beamtalk_class' => 'MockVtIvar2', x => 42},
    create_mock_value_type_module('bt@mock_vt_ivar2', 'MockVtIvar2', []),
    try
        ?assertEqual(42, beamtalk_primitive:send(Self, 'fieldAt:', [x])),
        %% Non-existent field returns nil (Smalltalk-80 semantics)
        ?assertEqual(nil, beamtalk_primitive:send(Self, 'fieldAt:', [nonexistent]))
    after
        beamtalk_test_module:unload('bt@mock_vt_ivar2')
    end.

%%% ============================================================================
%%% Test Helpers
%%% ============================================================================

-doc """
Create a mock value type module with field accessor methods.
FieldMethods: [{MethodName, FieldAtom}] - generates MethodName(Self) -> maps:get(Field, Self)
Pass [] for a module with no instance methods.
""".
create_mock_value_type_module(ModuleName, _ClassName, FieldMethods) ->
    ModuleForm = {attribute, 1, module, ModuleName},
    ExportForm = {attribute, 1, export, [{Name, 1} || {Name, _} <- FieldMethods]},
    FunForms = [maps_get_form(Name, Field) || {Name, Field} <- FieldMethods],
    AllForms = [ModuleForm, ExportForm | FunForms],
    ok = beamtalk_test_module:load(ModuleName, AllForms),
    ModuleName.

maps_get_form(Name, Field) ->
    {function, 1, Name, 1, [
        {clause, 1, [{var, 1, 'Self'}], [], [
            {call, 1, {remote, 1, {atom, 1, maps}, {atom, 1, get}}, [
                {atom, 1, Field}, {var, 1, 'Self'}
            ]}
        ]}
    ]}.

%%% ============================================================================
%%% print_string/1 Tests — Complex Types
%%% ============================================================================

print_string_float_test() ->
    Result = beamtalk_primitive:print_string(3.14),
    ?assertEqual(<<"3.14">>, Result).

print_string_non_utf8_binary_output_is_valid_utf8_test() ->
    %% The invariant that keeps json:encode/1 and the logger from blowing up.
    Cases = [
        <<255>>,
        <<255, 254, 253, 0, 200>>,
        <<"partially valid ", 16#C3>>,
        crypto:strong_rand_bytes(128)
    ],
    lists:foreach(
        fun(Bin) ->
            Printed = beamtalk_primitive:print_string(Bin),
            ?assert(beamtalk_primitive:is_utf8(Printed))
        end,
        Cases
    ).

print_string_beamtalk_error_test() ->
    Error = #beamtalk_error{
        kind = does_not_understand,
        class = 'Integer',
        selector = 'foo',
        message = <<"Integer does not understand 'foo'">>
    },
    Result = beamtalk_primitive:print_string(Error),
    ?assert(is_binary(Result)),
    ?assert(byte_size(Result) > 0).

print_string_plain_map_test_() ->
    {foreach, fun bootstrap_setup/0, fun noop_cleanup/1, [
        fun() ->
            %% Plain map (Dictionary) — should use beamtalk_map format
            Result = beamtalk_primitive:print_string(#{a => 1}),
            ?assert(is_binary(Result))
        end
    ]}.

%%% ============================================================================
%%% class_of_object/1 Tests
%%% ============================================================================

class_of_object_metaclass_sentinel_test() ->
    %% ADR 0036: 'Metaclass' atom is no longer a sentinel.
    %% class_of_object('Metaclass') treats it as a Symbol (atom), returning its class object.
    Result = beamtalk_primitive:class_of_object('Metaclass'),
    ?assertMatch({?BT_CLASS_OBJECT_TAG, 'Symbol', _}, Result).

class_of_object_primitive_test_() ->
    %% Own fixture (differs from the shared per-test setup): kept as {setup, ...}.
    {setup, fun bootstrap_setup/0, fun noop_cleanup/1, [
        {"class_of_object for integer returns class object", fun() ->
            Result = beamtalk_primitive:class_of_object(42),
            ?assertMatch({?BT_CLASS_OBJECT_TAG, 'Integer', _}, Result)
        end},
        {"class_of_object for string returns class object", fun() ->
            Result = beamtalk_primitive:class_of_object(<<"hello">>),
            ?assertMatch({?BT_CLASS_OBJECT_TAG, 'Binary', _}, Result)
        end},
        {"class_of_object for class object returns real metaclass object", fun() ->
            IntegerPid = beamtalk_class_registry:whereis_class('Integer'),
            %% Class objects have class field ending in " class"
            ClassObj = {?BT_CLASS_OBJECT_TAG, 'Integer', IntegerPid},
            Result = beamtalk_primitive:class_of_object(ClassObj),
            %% ADR 0036: Returns real metaclass object (not sentinel atom).
            ?assertEqual(
                beamtalk_class_object:new_meta('Integer', IntegerPid), Result
            )
        end}
    ]}.

%%% ============================================================================
%%% class_of_object_by_name/1 Tests
%%% ============================================================================

class_of_object_by_name_test_() ->
    %% Own fixture (differs from the shared per-test setup): kept as {setup, ...}.
    {setup, fun bootstrap_setup/0, fun noop_cleanup/1, [
        {"known class returns class object", fun() ->
            Result = beamtalk_primitive:class_of_object_by_name('Integer'),
            ?assertMatch({?BT_CLASS_OBJECT_TAG, 'Integer', _}, Result)
        end},
        {"unknown class returns atom", fun() ->
            Result = beamtalk_primitive:class_of_object_by_name('NonExistentClass'),
            ?assertEqual('NonExistentClass', Result)
        end},
        {"resolves module via beamtalk_class_metadata, matching the metadata row (BT-3052)",
            fun() ->
                %% class_of_object_by_name/1 resolves the module via
                %% beamtalk_object_class:module_name/1 (a gen_server:call to the class's
                %% own pid), which deadlocks when called from a process that class's pid
                %% is itself synchronously blocked waiting on (e.g. `self new class`
                %% inside a block ADR 0109 runs in a different class's process). The fix
                %% reads beamtalk_class_metadata's ETS-backed row instead — no message
                %% send, so no such cycle. Pin that the resolved module actually matches
                %% the metadata table's row, not just that a result comes back.
                {ok, ExpectedModule} = beamtalk_class_metadata:lookup_module('Integer'),
                ClassObj = beamtalk_primitive:class_of_object_by_name('Integer'),
                ?assertEqual(ExpectedModule, beamtalk_class_object:module(ClassObj))
            end},
        {"a live class process with no metadata row is no class (BT-3052, BT-6484)", fun() ->
            %% A registered class process without a row is what a first start looks like
            %% before `init/1` publishes it; a reader by name treats that class as missing
            %% (BT-6484, `beamtalk_class_metadata:is_acknowledged/1`). Delete 'Integer's
            %% live row to reach that state: the name answers unresolved (the bare atom,
            %% not cached), and never a gen_server call. Save and restore the row (in an
            %% after-clause, so it survives an assertion failure) since 'Integer' is a
            %% shared bootstrap class other tests in this suite depend on.
            %% The row is put back whole, owner included (a re-insert would make
            %% this test process the owner, and `Integer` would leave
            %% `all_classes/0`).
            Saved = beamtalk_test_class_row:snapshot_tables(),
            beamtalk_test_class_row:delete('Integer'),
            try
                ?assertEqual(not_found, beamtalk_class_metadata:lookup_module('Integer')),
                ?assert(is_pid(beamtalk_class_registry:whereis_class('Integer'))),
                ?assertEqual('Integer', beamtalk_primitive:class_of_object_by_name('Integer'))
            after
                beamtalk_test_class_row:restore_tables(Saved)
            end
        end},
        {"class object is cached: repeated calls are structurally equal (BT-4117)", fun() ->
            {_, Pid} = beamtalk_test_dynamic_class:register('Bt4117Cached'),
            try
                First = beamtalk_primitive:class_of_object_by_name('Bt4117Cached'),
                ?assertMatch({?BT_CLASS_OBJECT_TAG, 'Bt4117Cached', Pid}, First),
                lists:foreach(
                    fun(_) ->
                        ?assertEqual(
                            First, beamtalk_primitive:class_of_object_by_name('Bt4117Cached')
                        )
                    end,
                    lists:seq(1, 5)
                )
            after
                stop_named_class('Bt4117Cached')
            end
        end},
        {"redefinition is seen by the next call (BT-4117)", fun() ->
            {_, Pid} = beamtalk_test_dynamic_class:register('Bt4117Redefined'),
            try
                ?assertMatch(
                    {?BT_CLASS_OBJECT_TAG, 'Bt4117Redefined', Pid},
                    beamtalk_primitive:class_of_object_by_name('Bt4117Redefined')
                ),
                ok = beamtalk_test_class_row:merge_identity(
                    'Bt4117Redefined', 'bt@redefined@mod', [], 'Object', false
                ),
                Redefined = beamtalk_primitive:class_of_object_by_name('Bt4117Redefined'),
                ?assertEqual({?BT_CLASS_OBJECT_TAG, 'Bt4117Redefined', Pid}, Redefined),
                ?assertEqual('bt@redefined@mod', beamtalk_class_object:module(Redefined))
            after
                stop_named_class('Bt4117Redefined')
            end
        end},
        {"restart with a new pid is seen by the next call (BT-4117)", fun() ->
            {_, Pid1} = beamtalk_test_dynamic_class:register('Bt4117Restarted'),
            {?BT_CLASS_OBJECT_TAG, _, Pid1} =
                beamtalk_primitive:class_of_object_by_name('Bt4117Restarted'),
            ok = stop_named_class('Bt4117Restarted'),
            {_, Pid2} = beamtalk_test_dynamic_class:register('Bt4117Restarted'),
            try
                ?assertNotEqual(Pid1, Pid2),
                {?BT_CLASS_OBJECT_TAG, _, Pid2} =
                    beamtalk_primitive:class_of_object_by_name('Bt4117Restarted')
            after
                stop_named_class('Bt4117Restarted')
            end
        end},
        {"untrappable kill is repaired by the next call (BT-4117)", fun() ->
            {_, Pid} = beamtalk_test_dynamic_class:register('Bt4117Killed'),
            Stale = beamtalk_primitive:class_of_object_by_name('Bt4117Killed'),
            ?assertMatch({?BT_CLASS_OBJECT_TAG, 'Bt4117Killed', Pid}, Stale),
            %% Unwatch first: otherwise the class monitor would eagerly
            %% restart the class and the next call could answer the fresh
            %% object instead of the bare atom (both are correct; the atom
            %% pins the repair deterministically).
            ok = beamtalk_class_monitor:unwatch('Bt4117Killed'),
            MRef = monitor(process, Pid),
            exit(Pid, kill),
            ?awaitMessage({'DOWN', MRef, process, Pid, _}),
            try
                %% The cached object names a dead pid; it must not be
                %% served. Nothing revives the class (unwatched, and
                %% supervisor children are temporary), so the answer is
                %% the bare atom — exactly what the uncached code answers
                %% for an unregistered class.
                ?assertEqual(
                    'Bt4117Killed',
                    beamtalk_primitive:class_of_object_by_name('Bt4117Killed')
                )
            after
                %% No terminate/2 ran, so drop the rows it would have.
                ok = beamtalk_test_class_row:delete('Bt4117Killed'),
                _ =
                    (try
                        ok = beamtalk_class_registry:forget_class_pids(Pid, 'Bt4117Killed')
                    catch
                        _:_ -> ok
                    end),
                ok
            end
        end}
    ]}.

stop_named_class(Name) ->
    case beamtalk_class_registry:whereis_class(Name) of
        undefined ->
            ok;
        Pid ->
            beamtalk_test_proc:stop(Pid),
            ok
    end.

%%% ============================================================================
%%% camel_to_snake/1 Tests (via class_name_to_module)
%%% ============================================================================

class_name_to_module_test() ->
    ?assertEqual('bt@counter', beamtalk_primitive:class_name_to_module('Counter')),
    ?assertEqual('bt@my_class', beamtalk_primitive:class_name_to_module('MyClass')),
    %% Consecutive uppercase: only insert _ when transitioning from lowercase to uppercase
    ?assertEqual('bt@abc', beamtalk_primitive:class_name_to_module('ABC')),
    ?assertEqual('bt@htmlparser', beamtalk_primitive:class_name_to_module('HTMLParser')).

%%% ============================================================================
%%% display_string/1 Tests
%%%
%%% Key differences from print_string/1:
%%%   - Strings returned as-is (no surrounding quotes)
%%%   - Atoms rendered without '#' prefix
%%% ============================================================================

display_string_float_test() ->
    Result = beamtalk_primitive:display_string(3.14),
    ?assert(is_binary(Result)),
    ?assert(byte_size(Result) > 0).

%%% ============================================================================
%%% send/3 — Boolean dispatch
%%% ============================================================================

send_boolean_not_test_() ->
    {foreach, fun() -> beamtalk_class_shadow_flags:mark_ready() end, fun(_) -> ok end, [
        fun() ->
            ?assertEqual(false, beamtalk_primitive:send(true, 'not', [])),
            ?assertEqual(true, beamtalk_primitive:send(false, 'not', []))
        end,
        fun() ->
            Block = fun() -> yes end,
            ?assertEqual(yes, beamtalk_primitive:send(true, 'ifTrue:', [Block])),
            %% false ifTrue: [block] returns false (self), not nil
            ?assertEqual(false, beamtalk_primitive:send(false, 'ifTrue:', [Block]))
        end,
        fun() ->
            Block = fun() -> no end,
            %% true ifFalse: [block] returns true (self), not nil
            ?assertEqual(true, beamtalk_primitive:send(true, 'ifFalse:', [Block])),
            ?assertEqual(no, beamtalk_primitive:send(false, 'ifFalse:', [Block]))
        end,
        fun() ->
            TBlock = fun() -> yes end,
            FBlock = fun() -> no end,
            ?assertEqual(yes, beamtalk_primitive:send(true, 'ifTrue:ifFalse:', [TBlock, FBlock])),
            ?assertEqual(no, beamtalk_primitive:send(false, 'ifTrue:ifFalse:', [TBlock, FBlock]))
        end,
        fun() ->
            ?assertMatch(
                {?BT_CLASS_OBJECT_TAG, 'True', _}, beamtalk_primitive:send(true, 'class', [])
            ),
            ?assertMatch(
                {?BT_CLASS_OBJECT_TAG, 'False', _}, beamtalk_primitive:send(false, 'class', [])
            )
        end,
        %%% ============================================================================
        %%% send/3 — Nil dispatch
        %%% ============================================================================
        fun() ->
            ?assertEqual(true, beamtalk_primitive:send(nil, 'isNil', []))
        end,
        fun() ->
            Block = fun() -> found_nil end,
            ?assertEqual(found_nil, beamtalk_primitive:send(nil, 'ifNil:', [Block]))
        end,
        fun() ->
            ?assertMatch(
                {?BT_CLASS_OBJECT_TAG, 'UndefinedObject', _},
                beamtalk_primitive:send(nil, 'class', [])
            )
        end
    ]}.

%%% ============================================================================
%%% send/3 — Block dispatch
%%% ============================================================================

%% Note: 'value' and 'value:' use @intrinsic (blockValue/blockValue1) which requires
%% compiler-generated call sites; they cannot be called reflectively via send/3.
%% Use valueWithArguments: or test directly via the block module exports instead.

send_block_arity_test_() ->
    {foreach, fun() -> beamtalk_class_shadow_flags:mark_ready() end, fun(_) -> ok end, [
        fun() ->
            Block = fun(X, Y) -> X + Y end,
            ?assertEqual(7, beamtalk_primitive:send(Block, 'valueWithArguments:', [[3, 4]]))
        end,
        fun() ->
            ?assertEqual(0, beamtalk_primitive:send(fun() -> ok end, 'arity', [])),
            ?assertEqual(1, beamtalk_primitive:send(fun(_) -> ok end, 'arity', [])),
            ?assertEqual(2, beamtalk_primitive:send(fun(_, _) -> ok end, 'arity', []))
        end,
        fun() ->
            ?assertMatch(
                {?BT_CLASS_OBJECT_TAG, 'Block', _},
                beamtalk_primitive:send(fun() -> ok end, 'class', [])
            )
        end,
        %%% ============================================================================
        %%% send/3 — Symbol dispatch
        %%% ============================================================================
        fun() ->
            ?assertMatch(
                {?BT_CLASS_OBJECT_TAG, 'Symbol', _}, beamtalk_primitive:send(hello, 'class', [])
            ),
            ?assertMatch(
                {?BT_CLASS_OBJECT_TAG, 'Symbol', _}, beamtalk_primitive:send(ok, 'class', [])
            )
        end,
        fun() ->
            %% Symbol uses =:= (Erlang term equality), not =
            ?assertEqual(true, beamtalk_primitive:send(hello, '=:=', [hello])),
            ?assertEqual(false, beamtalk_primitive:send(hello, '=:=', [world]))
        end,
        fun() ->
            ?assertEqual(
                {beamtalk_string, <<"#hello">>},
                beamtalk_primitive:send(hello, 'printString', [])
            )
        end
    ]}.

%%% ============================================================================
%%% send/3 — Extended integer arithmetic
%%% ============================================================================

%%% ============================================================================
%%% send/3 — Extended float arithmetic
%%% ============================================================================

send_float_subtraction_test() ->
    Result = beamtalk_primitive:send(5.0, '-', [2.0]),
    ?assert(abs(Result - 3.0) < 0.0001).

send_float_multiplication_test() ->
    Result = beamtalk_primitive:send(2.5, '*', [4.0]),
    ?assert(abs(Result - 10.0) < 0.0001).

send_float_less_than_test() ->
    ?assertEqual(true, beamtalk_primitive:send(1.0, '<', [2.0])),
    ?assertEqual(false, beamtalk_primitive:send(2.0, '<', [1.0])).

send_float_abs_test() ->
    Result = beamtalk_primitive:send(-3.14, 'abs', []),
    ?assert(abs(Result - 3.14) < 0.0001).

%%% ============================================================================
%%% send/3 — Extended string operations
%%% ============================================================================

send_string_size_test() ->
    ?assertEqual(5, beamtalk_primitive:send(<<"hello">>, 'size', [])),
    ?assertEqual(0, beamtalk_primitive:send(<<>>, 'size', [])).

send_string_equality_test() ->
    %% String uses =:= (Erlang exact equality), not =
    ?assertEqual(true, beamtalk_primitive:send(<<"hello">>, '=:=', [<<"hello">>])),
    ?assertEqual(false, beamtalk_primitive:send(<<"hello">>, '=:=', [<<"world">>])).

%%% ============================================================================
%%% send/3 — does_not_understand error cases
%%% ============================================================================

send_dnu_unknown_method_on_integer_test() ->
    ?assertBtError(
        does_not_understand, 'Integer', 'fooBarBaz', beamtalk_primitive:send(42, 'fooBarBaz', [])
    ).

send_dnu_unknown_method_on_string_test() ->
    %% BT-4173: a bare binary DNU as Binary ...
    ?assertBtError(
        does_not_understand,
        'Binary',
        'nonExistentMethod',
        beamtalk_primitive:send(<<"hello">>, 'nonExistentMethod', [])
    ),
    %% ... while a tagged String DNU as String.
    ?assertBtError(
        does_not_understand,
        'String',
        'nonExistentMethod',
        beamtalk_primitive:send({beamtalk_string, <<"hello">>}, 'nonExistentMethod', [])
    ).

send_dnu_unknown_method_on_boolean_test_() ->
    {foreach, fun() -> beamtalk_class_shadow_flags:mark_ready() end, fun(_) -> ok end, [
        fun() ->
            ?assertBtError(
                does_not_understand,
                'True',
                'unknownBoolMethod',
                beamtalk_primitive:send(true, 'unknownBoolMethod', [])
            )
        end
    ]}.

send_dnu_unknown_method_on_float_test() ->
    ?assertBtError(
        does_not_understand, 'Float', 'fooBarBaz', beamtalk_primitive:send(3.14, 'fooBarBaz', [])
    ).

%%% ============================================================================
%%% A bare pid answers no Future protocol (BT-5909)
%%% ============================================================================

responds_to_pid_no_future_selectors_test() ->
    %% The Future protocol (`await`, `whenResolved:`, ...) is not answered on
    %% bare pids; `beamtalk_future` is an FFI-only library.
    Pid = self(),
    lists:foreach(
        fun(Selector) -> ?assertEqual(false, beamtalk_primitive:responds_to(Pid, Selector)) end,
        [await, awaitForever, 'await:', 'whenResolved:', 'whenRejected:']
    ).

send_pid_no_future_protocol_test() ->
    F = beamtalk_future:new(),
    {beamtalk_future, Pid} = F,
    beamtalk_future:resolve(F, 99),
    ?assertBtError(
        does_not_understand, 'Pid', await, beamtalk_primitive:send(Pid, await, [])
    ).

responds_to_pid_non_future_selectors_test() ->
    %% Non-future selectors on pid go through module dispatch
    Pid = self(),
    ?assertEqual(true, beamtalk_primitive:responds_to(Pid, 'class')),
    ?assertEqual(true, beamtalk_primitive:responds_to(Pid, 'printString')).

%%% ============================================================================
%%% Immutable value type — fieldAt:put: blocked
%%% Tests is_ivar_method/1 indirectly through value type dispatch.
%%% ============================================================================

value_type_field_at_read_allowed_test() ->
    %% fieldAt: is NOT blocked — read-only reflection is allowed
    Self = #{'$beamtalk_class' => 'MockVtFieldRead', x => 42},
    create_mock_value_type_module('bt@mock_vt_field_read', 'MockVtFieldRead', []),
    try
        ?assertEqual(42, beamtalk_primitive:send(Self, 'fieldAt:', [x]))
    after
        beamtalk_test_module:unload('bt@mock_vt_field_read')
    end.

%%% ============================================================================
%%% Tagged map dispatch routing — exercises module_for_value/1 indirectly
%%% ============================================================================

tagged_map_set_responds_to_test() ->
    Set = #{'$beamtalk_class' => 'Set', elements => [1, 2]},
    ?assertEqual(true, beamtalk_primitive:responds_to(Set, 'size')).

tagged_map_dictionary_dispatch_test() ->
    %% Plain map dispatches via bt@stdlib@dictionary
    ?assertEqual(2, beamtalk_primitive:send(#{a => 1, b => 2}, 'size', [])).

tagged_map_unknown_class_dnu_test() ->
    %% Unknown tagged map with unregistered class raises DNU
    Self = #{'$beamtalk_class' => 'CompletelyUnknownClass99'},
    ?assertBtError(
        does_not_understand,
        'CompletelyUnknownClass99',
        beamtalk_primitive:send(Self, 'noMethod', [])
    ).

%%% ============================================================================
%%% print_string/1 — Additional edge cases
%%% ============================================================================

%%% ============================================================================
%%% print_string/1 — ADR 0138 escape mapping (BT-4176)
%%% ============================================================================

print_string_nested_escapes_match_top_level_test() ->
    %% Nested values (inspector/`#()`/error output) render through the same
    %% binary clause, so their spellings match top-level `printString`.
    Value = <<"a\nb{c}d\\e">>,
    Escaped = beamtalk_primitive:print_string(Value),
    ?assertEqual(<<"\"a\\nb\\{c}d\\\\e\"">>, Escaped),
    ?assertEqual(
        <<"#(", Escaped/binary, ")">>,
        beamtalk_primitive:print_string([Value])
    ),
    ?assertEqual(
        <<"{", Escaped/binary, "}">>,
        beamtalk_primitive:print_string({Value})
    ),
    ?assertEqual(
        <<"#{#k => ", Escaped/binary, "}">>,
        beamtalk_primitive:print_string(#{k => Value})
    ).

escape_corpus_conformance_test() ->
    %% BT-4176: the Erlang leg of the ADR 0138 shared escape mapping —
    %% `print_string/1` must render every corpus value byte-identically to its
    %% `display` spelling. Neither side keeps a second copy of the table.
    {ok, Raw} = file:read_file(escape_corpus_path()),
    Cases = json:decode(Raw),
    %% Tripwire: the loop below must actually run.
    ?assert(length(Cases) > 0),
    lists:foreach(
        fun(#{<<"value">> := Value, <<"display">> := Display}) ->
            ?assertEqual(Display, beamtalk_primitive:print_string(Value))
        end,
        Cases
    ).

escape_corpus_path() ->
    BeamDir = filename:dirname(code:which(?MODULE)),
    find_ancestor_file(
        BeamDir, ["stdlib", "test", "fixtures", "string_escape_corpus.json"], 12
    ).

find_ancestor_file(_Dir, _RelPath, 0) ->
    error(escape_corpus_not_found);
find_ancestor_file(Dir, RelPath, N) ->
    Candidate = filename:join([Dir | RelPath]),
    case filelib:is_regular(Candidate) of
        true -> Candidate;
        false -> find_ancestor_file(filename:dirname(Dir), RelPath, N - 1)
    end.

print_string_port_uses_opaque_ops_test() ->
    {ok, Port} = gen_tcp:listen(0, []),
    try
        Result = beamtalk_primitive:print_string(Port),
        ?assert(is_binary(Result)),
        ?assertMatch(<<"#Port<", _/binary>>, Result)
    after
        gen_tcp:close(Port)
    end.

print_and_display_string_test_() ->
    {foreach, fun bootstrap_setup/0, fun noop_cleanup/1, [
        fun print_string_plain_map_empty/0,
        fun print_string_plain_map_sorted/0,
        fun print_string_beamtalk_object_instance/0,
        fun print_string_class_object/0,
        fun display_string_map_dispatch/0,
        fun display_string_beamtalk_object_instance/0,
        fun display_string_class_object/0
    ]}.

print_string_plain_map_empty() ->
    Result = beamtalk_primitive:print_string(#{}),
    ?assertEqual(<<"#{}">>, Result).

print_string_plain_map_sorted() ->
    %% Plain map keys are sorted in the output
    Result = beamtalk_primitive:print_string(#{b => 2, a => 1}),
    ?assert(is_binary(Result)),
    %% Result should contain both key-value pairs
    ?assertMatch(<<"#{", _/binary>>, Result).

print_string_beamtalk_object_instance() ->
    %% ADR 0094: a non-class beamtalk_object is a live actor instance and
    %% prints kind-headed as Actor(ClassName, pid).
    Obj = #beamtalk_object{
        class = 'UnknownNonClass999',
        class_mod = 'nonexistent_module',
        pid = self()
    },
    ?assertMatch(
        <<"Actor(UnknownNonClass999, ", _/binary>>, beamtalk_primitive:print_string(Obj)
    ).

print_string_class_object() ->
    %% Class object (registered class name) prints as the display name
    ok = beamtalk_test_wait:class('Integer'),
    case beamtalk_class_registry:whereis_class('Integer') of
        undefined ->
            error({class_not_registered, 'Integer'});
        _Pid ->
            Obj = {?BT_CLASS_OBJECT_TAG, 'Integer', _Pid},
            Result = beamtalk_primitive:print_string(Obj),
            ?assert(is_binary(Result)),
            ?assert(byte_size(Result) > 0)
    end.

%%% ============================================================================
%%% display_string/1 — Additional edge cases
%%% ============================================================================

display_string_map_dispatch() ->
    %% Plain map display uses beamtalk_tagged_map:format_for_display
    Result = beamtalk_primitive:display_string(#{a => 1}),
    ?assert(is_binary(Result)).

display_string_beamtalk_object_instance() ->
    %% ADR 0094: a non-class beamtalk_object is a live actor instance and
    %% displays kind-headed as Actor(ClassName, pid).
    Obj = #beamtalk_object{
        class = 'UnknownNonClass999',
        class_mod = 'nonexistent_module',
        pid = self()
    },
    ?assertMatch(
        <<"Actor(UnknownNonClass999, ", _/binary>>,
        beamtalk_primitive:display_string(Obj)
    ).

display_string_class_object() ->
    ok = beamtalk_test_wait:class('Integer'),
    case beamtalk_class_registry:whereis_class('Integer') of
        undefined ->
            error({class_not_registered, 'Integer'});
        _Pid ->
            Obj = {?BT_CLASS_OBJECT_TAG, 'Integer', _Pid},
            Result = beamtalk_primitive:display_string(Obj),
            ?assert(is_binary(Result)),
            ?assert(byte_size(Result) > 0)
    end.

display_string_tuple_fallback_test() ->
    %% Tuples go through the catch-all io_lib:format path
    Result = beamtalk_primitive:display_string({a, b, c}),
    ?assertEqual(<<"{a, b, c}">>, Result).

display_string_reference_fallback_test() ->
    Ref = make_ref(),
    Result = beamtalk_primitive:display_string(Ref),
    ?assertEqual(list_to_binary(ref_to_list(Ref)), Result).

%%% ============================================================================
%%% responds_to/2 — Additional primitive types
%%% ============================================================================

responds_to_map_plain_dictionary_test() ->
    %% Plain map responds to Dictionary methods
    ?assertEqual(true, beamtalk_primitive:responds_to(#{}, 'size')),
    ?assertEqual(true, beamtalk_primitive:responds_to(#{a => 1}, 'at:')),
    ?assertEqual(false, beamtalk_primitive:responds_to(#{}, 'nonexistentMethod99')).

responds_to_port_test_() ->
    {foreach, fun() -> beamtalk_class_shadow_flags:mark_ready() end, fun(_) -> ok end, [
        fun() ->
            {ok, Port} = gen_tcp:listen(0, []),
            try
                ?assertEqual(true, beamtalk_primitive:responds_to(Port, 'class')),
                ?assertEqual(false, beamtalk_primitive:responds_to(Port, 'nonexistent99'))
            after
                gen_tcp:close(Port)
            end
        end,
        %%% ============================================================================
        %%% responds_to/2 — Tuple dispatch (non-object)
        %%% ============================================================================
        fun() ->
            ?assertEqual(true, beamtalk_primitive:responds_to({a, b}, 'size')),
            ?assertEqual(false, beamtalk_primitive:responds_to({a, b}, 'nonexistent99'))
        end,
        %%% ============================================================================
        %%% send/3 — Tuple dispatch (non-object tuples)
        %%% ============================================================================
        fun() ->
            ?assertEqual(2, beamtalk_primitive:send({a, b}, 'size', [])),
            ?assertEqual(3, beamtalk_primitive:send({a, b, c}, 'size', []))
        end,
        fun() ->
            ?assertMatch(
                {?BT_CLASS_OBJECT_TAG, 'Tuple', _}, beamtalk_primitive:send({a, b}, 'class', [])
            )
        end,
        %%% ============================================================================
        %%% send/3 — Pid dispatch (non-future selectors)
        %%% ============================================================================
        fun() ->
            ?assertMatch(
                {?BT_CLASS_OBJECT_TAG, 'Pid', _}, beamtalk_primitive:send(self(), 'class', [])
            )
        end
    ]}.

%%% ============================================================================
%%% class_of_object/1 — Metaclass self-grounding (ADR 0036)
%%% ============================================================================

class_of_object_metaclass_self_grounding_test() ->
    %% A metaclass object's class is itself (idempotent)
    MetaObj = beamtalk_class_object:new_meta('Object', self()),
    Result = beamtalk_primitive:class_of_object(MetaObj),
    ?assertEqual(MetaObj, Result).

non_class_beamtalk_object_test_() ->
    {foreach, fun bootstrap_setup/0, fun noop_cleanup/1, [
        fun class_of_object_non_class_beamtalk_object/0,
        fun responds_to_beamtalk_object_unknown_tag/0
    ]}.

class_of_object_non_class_beamtalk_object() ->
    %% Non-class beamtalk_object returns via class_of_object_by_name
    Obj = #beamtalk_object{
        class = 'UnregisteredClassForTest',
        class_mod = 'nonexistent_module',
        pid = self()
    },
    Result = beamtalk_primitive:class_of_object(Obj),
    %% Unknown class returns the atom (no pid in registry)
    ?assertEqual('UnregisteredClassForTest', Result).

%%% ============================================================================
%%% class_name_from_tag — tested indirectly via responds_to on beamtalk_object
%%% ============================================================================

responds_to_beamtalk_object_unknown_tag() ->
    %% Unknown class tag causes class_name_from_tag to return undefined,
    %% which means responds_to returns false for everything.
    Obj = #beamtalk_object{
        class = 'NonExistentClassTag99',
        class_mod = 'nonexistent_module',
        pid = self()
    },
    ?assertEqual(false, beamtalk_primitive:responds_to(Obj, 'class')).

%%% ============================================================================
%%% camel_to_snake — Edge cases (tested via class_name_to_module)
%%% Uses class names that are NOT already loaded as stdlib modules.
%%% ============================================================================

camel_to_snake_single_lower_test() ->
    ?assertEqual('bt@a', beamtalk_primitive:class_name_to_module('A')).

camel_to_snake_all_caps_test() ->
    ?assertEqual('bt@http', beamtalk_primitive:class_name_to_module('HTTP')).

camel_to_snake_trailing_caps_test() ->
    ?assertEqual('bt@my_url', beamtalk_primitive:class_name_to_module('MyURL')).

camel_to_snake_multi_word_lowercase_transition_test() ->
    %% Underscore inserted on lowercase→uppercase transition
    ?assertEqual('bt@foo_bar_baz', beamtalk_primitive:class_name_to_module('FooBarBaz')).

%%% ============================================================================
%%% dispatch_via_module/3 — DNU for unsupported type
%%% ============================================================================

dispatch_via_module_dnu_test() ->
    %% Sending unknown message to primitive raises does_not_understand
    ?assertBtError(
        does_not_understand,
        'Integer',
        'totallyUnknownMethod99',
        beamtalk_primitive:send(42, 'totallyUnknownMethod99', [])
    ).

%%% ============================================================================
%%% send/3 — List dispatch
%%% ============================================================================

send_list_class_test_() ->
    {foreach, fun() -> beamtalk_class_shadow_flags:mark_ready() end, fun(_) -> ok end, [
        fun() ->
            ?assertMatch(
                {?BT_CLASS_OBJECT_TAG, 'List', _}, beamtalk_primitive:send([1, 2, 3], 'class', [])
            )
        end,
        fun() ->
            ?assertEqual(true, beamtalk_primitive:send([1, 2, 3], 'includes:', [2])),
            ?assertEqual(false, beamtalk_primitive:send([1, 2, 3], 'includes:', [99]))
        end
    ]}.

%%% ============================================================================
%%% print_string/1 — Float edge cases
%%% ============================================================================

%%% ============================================================================
%%% display_string/1 — Float edge cases
%%% ============================================================================

%%% ============================================================================
%%% send/3 — tuple fallback path (4-tuple with beamtalk_object tag
%%% but not matching #beamtalk_object{} record pattern)
%%% ============================================================================

send_non_record_beamtalk_object_tuple_test() ->
    %% A raw 4-tuple {beamtalk_object, Class, Mod, Pid} that wasn't constructed
    %% as a record still routes through the tuple-fallback clause which calls
    %% gen_server:call on element(4). Use test_counter to receive the call.
    {ok, Counter} = test_counter:start_link(7),
    try
        Tuple = {beamtalk_object, 'Counter', test_counter, Counter},
        ?assertEqual(7, beamtalk_primitive:send(Tuple, 'getValue', []))
    after
        gen_server:stop(Counter)
    end.

%%% ============================================================================
%%% dispatch_via_module — undefined module raises DNU
%%% ============================================================================

dispatch_via_module_undefined_test() ->
    %% A port value has no stdlib mapping in the BT test context when the port
    %% module isn't loaded. module_for_value/1 returns a module atom for ports,
    %% but we can exercise the undefined path by sending to a value whose
    %% module_for_value returns undefined. Use the catch-all branch via a
    %% map tagged with an unregistered class.
    %% A plain map tagged with 'CompiledMethod' would route to its module;
    %% instead send to a unmapped type: use an unmapped tagged map.
    %% module_for_value for is_map falls through to Other → undefined for
    %% an unknown tagged class. We simulate via tagged map with unknown class.
    Tagged = #{'$beamtalk_class' => 'CompletelyUnknownTaggedClass'},
    ?assertBtError(does_not_understand, beamtalk_primitive:send(Tagged, someSelector, [])).

responds_via_module_undefined_test() ->
    Tagged = #{'$beamtalk_class' => 'CompletelyUnknownTaggedClass'},
    ?assertNot(beamtalk_primitive:responds_to(Tagged, anySelector)).

%%% ============================================================================
%%% class_name_to_module fallback
%%% ============================================================================

class_name_to_module_unknown_class_test() ->
    %% For a class name whose static module doesn't exist and isn't in the
    %% registry, class_name_to_module/1 returns the static module atom.
    Mod = beamtalk_primitive:class_name_to_module('SomeUnknownTestClass'),
    ?assertEqual('bt@some_unknown_test_class', Mod).

%%% ============================================================================
%%% value_type_responds_to — module with no has_method/1 fallback
%%% ============================================================================

value_type_responds_to_via_exports_test_() ->
    {foreach, fun runtime_setup/0, fun noop_cleanup/1, [
        fun() ->
            %% For a tagged map type like Regex, responds_to should report
            %% true for selectors its module handles. This exercises the
            %% has_method/module_info fallback path.
            Tagged = #{'$beamtalk_class' => 'Regex'},
            %% Unknown selector should be false without crashing.
            ?assertNot(beamtalk_primitive:responds_to(Tagged, totallyFakeSelector))
        end
    ]}.

%% BT-4067: module_info/0,1 is the BEAM's predefined reflection function,
%% never a Beamtalk method — on the exports fallback (a class module with no
%% has_method/1 or dispatch/3) it is neither understood nor sent.
value_type_module_info_is_not_a_method_test_() ->
    Module = 'bt@mod_info_plain_value',
    {foreach,
        fun() ->
            {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
            beamtalk_test_boot:boot_real_stdlib('Integer'),
            Forms = beamtalk_test_erl_forms:parse_forms([
                "-module('bt@mod_info_plain_value').",
                "-export([size/1]).",
                "size(_Self) -> 3."
            ]),
            ok = beamtalk_test_module:load(Module, Forms),
            ok
        end,
        fun(_) ->
            beamtalk_test_module:unload(Module)
        end,
        [
            fun() ->
                Value = #{'$beamtalk_class' => 'ModInfoPlainValue'},
                ?assert(erlang:function_exported(Module, module_info, 1)),
                ?assert(beamtalk_primitive:responds_to(Value, size)),
                ?assertNot(beamtalk_primitive:responds_to(Value, module_info)),
                ?assertEqual(3, beamtalk_primitive:send(Value, size, [])),
                ?assertBtError(
                    does_not_understand,
                    _,
                    module_info,
                    beamtalk_primitive:send(Value, module_info, [])
                )
            end
        ]}.

%%% ============================================================================
%%% module_for_value — tagged map variants
%%%
%%% Each tagged-map class has its own clause in module_for_value/1; exercise
%%% them via responds_to which routes through module_for_value.
%%% ============================================================================

module_for_value_tagged_variants_test_() ->
    {foreach, fun runtime_setup/0, fun noop_cleanup/1, [
        fun() ->
            %% responds_to on each tagged map class returns false for a fake
            %% selector but exercises the module_for_value clause.
            Classes = [
                'Set',
                'Stream',
                'Random',
                'TestCase',
                'Regex',
                'DateTime',
                'Timer',
                'TestResult',
                'Package',
                'CompiledMethod',
                'Beamtalk',
                'Workspace'
            ],
            lists:foreach(
                fun(Class) ->
                    Tagged = #{'$beamtalk_class' => Class},
                    %% Should return a boolean, exercising the module clause
                    Result = beamtalk_primitive:responds_to(Tagged, zzzFakeSelector9999),
                    ?assert(is_boolean(Result))
                end,
                Classes
            )
        end
    ]}.

%%% ============================================================================
%%% print_string_map — Set / Array / Stream
%%% ============================================================================

%%% ============================================================================
%%% responds_to — beamtalk_object records with non-class tag
%%% ============================================================================

responds_to_beamtalk_object_non_class_test_() ->
    {foreach, fun runtime_ext_setup/0, fun noop_cleanup/1, [
        fun() ->
            %% A non-class beamtalk_object (instance-like) — route through
            %% class_name_from_tag → beamtalk_dispatch:responds_to.
            Obj = #beamtalk_object{class = 'Object', class_mod = bt@object, pid = self()},
            Result = beamtalk_primitive:responds_to(Obj, 'class'),
            ?assert(is_boolean(Result))
        end
    ]}.

%%% ============================================================================
%%% ADR 0094: process_label/1 — kind-headed positional labels
%%% ============================================================================

process_label_actor_pid_test() ->
    %% A live actor instance renders Actor(ClassName, X.Y.Z) directly from the
    %% tuple, with the pid in the inner X.Y.Z form (no #Pid< wrapper).
    Pid = self(),
    Obj = #beamtalk_object{class = 'Counter', class_mod = bt@counter, pid = Pid},
    Result = beamtalk_primitive:process_label(Obj),
    ?assertMatch(<<"Actor(Counter, ", _/binary>>, Result),
    ?assert(binary:match(Result, <<"#Pid<">>) =:= nomatch),
    %% Inner pid form equals erlang's stripped pid_to_list output.
    PidStr = erlang:pid_to_list(Pid),
    Inner = list_to_binary(lists:sublist(PidStr, 2, length(PidStr) - 2)),
    Expected = iolist_to_binary([<<"Actor(Counter, ">>, Inner, <<")">>]),
    ?assertEqual(Expected, Result).

process_label_actor_registered_proxy_test() ->
    %% ADR 0079 name-resolving proxy: identity slot is {registered, Name}.
    Obj = #beamtalk_object{
        class = 'Greeter', class_mod = bt@greeter, pid = {registered, my_greeter}
    },
    Result = beamtalk_primitive:process_label(Obj),
    ?assertEqual(<<"Actor(Greeter, registered, my_greeter)">>, Result).

process_label_supervisor_test() ->
    %% A supervisor tuple with a class that does not inherit DynamicSupervisor
    %% renders Supervisor(ClassName, X.Y.Z).
    Pid = self(),
    Sup = {beamtalk_supervisor, 'MySup', some_module, Pid},
    Result = beamtalk_primitive:process_label(Sup),
    ?assertMatch(<<"Supervisor(MySup, ", _/binary>>, Result),
    ?assert(binary:match(Result, <<"DynamicSupervisor">>) =:= nomatch).

%%% ============================================================================
%%% pid_label/1 — canonical liveness-probed pid label, shared by the
%%% REPL wire encoder (via beamtalk_runtime_api) and format_result/1.
%%% ============================================================================

pid_label_live_pid_test() ->
    Pid = self(),
    Result = beamtalk_primitive:pid_label(Pid),
    ?assertMatch(<<"#Actor<", _/binary>>, Result),
    ?assertEqual($>, binary:last(Result)),
    PidStr = erlang:pid_to_list(Pid),
    Inner = list_to_binary(lists:sublist(PidStr, 2, length(PidStr) - 2)),
    ?assertEqual(<<"#Actor<", Inner/binary, ">">>, Result).

pid_label_dead_pid_test() ->
    %% format_result/1 previously rendered every pid — dead or alive
    %% — as `#Actor<...>`. pid_label/1 is the shared fix: a dead pid must
    %% never be reported as a live actor.
    Pid = spawn(fun() -> ok end),
    %% Deterministically wait for the process to exit rather than a raw sleep.
    Ref = monitor(process, Pid),
    ?awaitMessage({'DOWN', Ref, process, Pid, _Reason}),
    Result = beamtalk_primitive:pid_label(Pid),
    ?assertMatch(<<"#Dead<", _/binary>>, Result),
    ?assertEqual($>, binary:last(Result)),
    PidStr = erlang:pid_to_list(Pid),
    Inner = list_to_binary(lists:sublist(PidStr, 2, length(PidStr) - 2)),
    ?assertEqual(<<"#Dead<", Inner/binary, ">">>, Result).

%%% ============================================================================
%%% Table-driven cases (BT-4679)
%%%
%%% Each row is one former `?assertEqual(Expected, f(Input))`. A failing row
%%% names itself through its label.
%%% ============================================================================

%% print_string/1: {Label, Expected, Input}.
print_string_table_test_() ->
    [
        {Label, ?_assertEqual(Expected, beamtalk_primitive:print_string(Input))}
     || {Label, Expected, Input} <- [
            {"integer 42", <<"42">>, 42},
            {"integer -7", <<"-7">>, -7},
            {"string", <<"\"hello\"">>, <<"hello">>},
            %% Raw bytes render as `Binary printString` hex, never inline.
            {"non-utf8 binary FF FE FD", <<"<<FF FE FD>>">>, <<255, 254, 253>>},
            {"non-utf8 binary 00 C8", <<"<<00 C8>>">>, <<0, 200>>},
            %% The real crash path: `string:length/1` raises `{badarg, RawBinary}`.
            {"non-utf8 nested in tuple", <<"{#badarg, <<FF FE>>}">>, {badarg, <<255, 254>>}},
            {"true", <<"true">>, true},
            {"false", <<"false">>, false},
            {"nil", <<"nil">>, nil},
            %% ADR 0036: 'Metaclass' is an ordinary atom, printed as a Symbol.
            {"metaclass atom", <<"#Metaclass">>, 'Metaclass'},
            {"symbol", <<"#hello">>, hello},
            {"list", <<"#(1, 2, 3)">>, [1, 2, 3]},
            {"empty list", <<"#()">>, []},
            {"tuple", <<"{1, \"two\", 3}">>, {1, <<"two">>, 3}},
            {"empty tuple", <<"{}">>, {}},
            %% Embedded double quotes are escaped as ""
            {"string with embedded quotes", <<"\"she said \"\"hi\"\"\"">>, <<"she said \"hi\"">>},
            {"empty string", <<"\"\"">>, <<>>},
            %% ADR 0138 escape mapping (BT-4176)
            {"escape backslash mid-string", <<"\"a\\\\b\"">>, <<"a\\b">>},
            {"escape lone backslash", <<"\"\\\\\"">>, <<"\\">>},
            %% `{` escapes (or the spelling re-parses as interpolation); bare `}` is safe.
            {"escape open brace", <<"\"a\\{b\"">>, <<"a{b">>},
            {"close brace is not escaped", <<"\"a}b\"">>, <<"a}b">>},
            {"escape brace pair", <<"\"\\{x}\"">>, <<"{x}">>},
            {"escape CR", <<"\"a\\rb\"">>, <<"a\rb">>},
            {"escape LF", <<"\"a\\nb\"">>, <<"a\nb">>},
            {"escape TAB", <<"\"a\\tb\"">>, <<"a\tb">>},
            {"escape NUL", <<"\"a\\0b\"">>, <<$a, 0, $b>>},
            {"escape CRLF", <<"\"\\r\\n\"">>, <<"\r\n">>},
            %% Backslash doubles before brace/quote escaping; `\0` takes no octal tail.
            {"combined backslash and brace", <<"\"\\\\\\{x}\"">>, <<"\\{x}">>},
            {"combined backslash and quote", <<"\"a\\\\\"\"b\"">>, <<"a\\\"b">>},
            {"combined controls, backslash, quote, brace", <<"\"\\r\\n\\t\\\\\"\"\\{}\"">>,
                <<"\r\n\t\\\"{}">>},
            {"NUL followed by digit", <<"\"\\01\"">>, <<0, $1>>},
            {"nested list", <<"#(#(1, 2), #(3))">>, [[1, 2], [3]]},
            {"list of strings", <<"#(\"a\", \"b\")">>, [<<"a">>, <<"b">>]},
            {"nested tuple", <<"{{1, 2}, {3, 4}}">>, {{1, 2}, {3, 4}}},
            {"empty set", <<"Set()">>, #{'$beamtalk_class' => 'Set', elements => []}},
            {"set with elements", <<"Set(1, 2, 3)">>, #{
                '$beamtalk_class' => 'Set', elements => [1, 2, 3]
            }},
            %% A Block reached via direct recursion (e.g. nested inside a collection)
            %% previously fell into the ~p catch-all as a raw `#Fun<...>`.
            {"block/0", <<"Block/0">>, fun() -> ok end},
            {"block/2", <<"Block/2">>, fun(_, _) -> ok end},
            {"float -2.5", <<"-2.5">>, -2.5},
            {"float 0.0", <<"0.0">>, 0.0}
        ]
    ].

%% display_string/1: {Label, Expected, Input}.
display_string_table_test_() ->
    [
        {Label, ?_assertEqual(Expected, beamtalk_primitive:display_string(Input))}
     || {Label, Expected, Input} <- [
            {"integer 42", <<"42">>, 42},
            {"integer -7", <<"-7">>, -7},
            {"integer 0", <<"0">>, 0},
            %% Strings are returned as-is, without surrounding quotes (unlike print_string)
            {"string without quotes", <<"hello">>, <<"hello">>},
            {"empty string", <<>>, <<>>},
            {"string with spaces", <<"with spaces">>, <<"with spaces">>},
            {"true", <<"true">>, true},
            {"false", <<"false">>, false},
            {"nil", <<"nil">>, nil},
            %% Atoms are rendered without '#' prefix (unlike print_string/1)
            {"atom hello", <<"hello">>, hello},
            {"atom ok", <<"ok">>, ok},
            {"atom error", <<"error">>, error},
            {"list", <<"#(1, 2, 3)">>, [1, 2, 3]},
            {"empty list", <<"#()">>, []},
            %% List elements use display_string (no quotes on strings)
            {"list of strings", <<"#(a, b)">>, [<<"a">>, <<"b">>]},
            {"tuple", <<"{1, two, 3}">>, {1, <<"two">>, 3}},
            %% Valid UTF-8 binary is returned as-is
            {"unicode string", <<"héllo"/utf8>>, <<"héllo"/utf8>>},
            {"float -2.5", <<"-2.5">>, -2.5},
            {"float 0.0", <<"0.0">>, 0.0},
            {"block/0", <<"Block/0">>, fun() -> ok end},
            {"block/1", <<"Block/1">>, fun(_) -> ok end}
        ]
    ].

%% BT-4806: the former print_string_{pid,reference,supervisor_tuple,pid_uses_opaque_ops,
%% reference_uses_opaque_ops,map_set,map_array}_test and display_string_{pid,reference,
%% supervisor_tuple}_test functions. Receivers whose rendering embeds a runtime-specific id are
%% checked by prefix (and, for a pid, the closing `>`): {Label, Function, Input, Prefix, Last}.
%% print_string_port_uses_opaque_ops_test stays separate because it owns a socket.
print_display_prefix_table_test_() ->
    Sup = {beamtalk_supervisor, 'MySup', mysup_mod, self()},
    [
        {Label, fun() ->
            Result = beamtalk_primitive:Fn(Input),
            ?assert(is_binary(Result)),
            ?assertEqual(Prefix, binary:part(Result, 0, byte_size(Prefix))),
            case Last of
                none -> ok;
                _ -> ?assertEqual(Last, binary:last(Result))
            end
        end}
     || {Label, Fn, Input, Prefix, Last} <- [
            %% Raw pids (the `Pid` class, pid.bt) render `#Pid<X.Y.Z>`: liveness-agnostic,
            %% distinct from pid_label/1's liveness-probed `#Actor<>`/`#Dead<>` rendering.
            {"print_string pid", print_string, self(), <<"#Pid<">>, $>},
            {"print_string pid uses opaque ops", print_string, self(), <<"#Pid<">>, none},
            {"print_string reference", print_string, make_ref(), <<"#Ref<">>, none},
            {"print_string reference uses opaque ops", print_string, make_ref(), <<"#Ref<">>, none},
            %% Without a dedicated clause a supervisor tuple nested in a collection fell into
            %% the generic is_tuple/1 clause and rendered as a raw Erlang tuple.
            {"print_string supervisor tuple", print_string, Sup, <<"Supervisor(MySup, ">>, none},
            {"print_string Set map", print_string,
                #{'$beamtalk_class' => 'Set', elements => [1, 2, 3]}, <<"Set(">>, none},
            {"print_string Array map", print_string,
                #{'$beamtalk_class' => 'Array', data => #{0 => 1, 1 => 2}}, <<"#[">>, none},
            %% display_string/1 had no is_pid/1 clause, so a raw pid rendered as the bare
            %% Erlang `<0.123.0>` instead of matching print_string/1's `#Pid<0.123.0>`.
            {"display_string pid", display_string, self(), <<"#Pid<">>, $>},
            {"display_string reference", display_string, make_ref(), <<"#Ref<">>, none},
            {"display_string supervisor tuple", display_string, Sup, <<"Supervisor(MySup, ">>, none}
        ]
    ].

%% send/3 on an Integer receiver: {Label, Expected, Receiver, Selector, Args}.
send_integer_table_test_() ->
    [
        {Label, ?_assertEqual(Expected, beamtalk_primitive:send(Receiver, Selector, Args))}
     || {Label, Expected, Receiver, Selector, Args} <- [
            {"42 - 8", 34, 42, '-', [8]},
            {"3 * 7", 21, 3, '*', [7]},
            {"3 < 5", true, 3, '<', [5]},
            {"5 < 3", false, 5, '<', [3]},
            {"5 > 3", true, 5, '>', [3]},
            {"3 > 5", false, 3, '>', [5]},
            {"3 <= 3", true, 3, '<=', [3]},
            {"2 <= 3", true, 2, '<=', [3]},
            {"4 <= 3", false, 4, '<=', [3]},
            {"3 >= 3", true, 3, '>=', [3]},
            {"4 >= 3", true, 4, '>=', [3]},
            {"2 >= 3", false, 2, '>=', [3]},
            %% Integer uses =:= (Erlang exact equality), not =
            {"42 =:= 42", true, 42, '=:=', [42]},
            {"42 =:= 43", false, 42, '=:=', [43]},
            {"-5 abs", 5, -5, 'abs', []},
            {"5 abs", 5, 5, 'abs', []},
            {"42 negated", -42, 42, 'negated', []},
            {"-42 negated", 42, -42, 'negated', []}
        ]
    ].

%% class_of/1: {Label, ExpectedClass, Input}.
class_of_table_test_() ->
    [
        {Label, ?_assertEqual(Expected, beamtalk_primitive:class_of(Input))}
     || {Label, Expected, Input} <- [
            {"integer 0", 'Integer', 0},
            {"integer 42", 'Integer', 42},
            {"integer -100", 'Integer', -100},
            {"big integer", 'Integer', 999999999999},
            {"float 0.0", 'Float', 0.0},
            {"float 3.14", 'Float', 3.14},
            {"float -2.5", 'Float', -2.5},
            {"float 1.0e10", 'Float', 1.0e10},
            {"true", 'True', true},
            {"false", 'False', false},
            {"nil", 'UndefinedObject', nil},
            {"block/0", 'Block', fun() -> ok end},
            {"block/1", 'Block', fun(X) -> X + 1 end},
            {"block/2", 'Block', fun(X, Y) -> X + Y end},
            {"symbol atom", 'Symbol', atom},
            {"symbol hello", 'Symbol', hello},
            {"symbol with underscores", 'Symbol', with_underscores},
            {"empty list", 'List', []},
            {"list of integers", 'List', [1, 2, 3]},
            {"list of atoms", 'List', [a, b, c]},
            {"list of lists", 'List', [[1], [2], [3]]},
            {"empty dictionary", 'Dictionary', #{}},
            {"dictionary one key", 'Dictionary', #{a => 1}},
            {"dictionary two keys", 'Dictionary', #{key => value, x => 42}},
            %% A user Dictionary that happens to have '__class__' key (old tag)
            %% must still be treated as Dictionary, not as a tagged map
            {"dictionary with old class key", 'Dictionary', #{
                '__class__' => 'Integer', value => 42
            }},
            %% Non-atom __class__ value was already handled, verify it still works
            {"dictionary with string class key", 'Dictionary', #{
                '__class__' => <<"Integer">>, value => 42
            }},
            {"empty tuple", 'Tuple', {}},
            {"tuple of two", 'Tuple', {1, 2}},
            {"tuple of three atoms", 'Tuple', {a, b, c}},
            {"non-object tuple", 'Tuple', {other_record, data}},
            %% Ensure true/false/nil are not treated as generic symbols
            {"special true", 'True', true},
            {"special false", 'False', false},
            {"special nil", 'UndefinedObject', nil},
            %% But other atoms are symbols
            {"special ok", 'Symbol', ok},
            {"special error", 'Symbol', error},
            %% BT-4173: an empty bare binary is Binary; only the tagged term is String.
            {"empty bare binary", 'Binary', <<>>},
            {"empty tagged string", 'String', {beamtalk_string, <<>>}},
            {"empty list (collections)", 'List', []},
            {"empty dictionary (collections)", 'Dictionary', #{}},
            {"empty tuple (collections)", 'Tuple', {}},
            {"nested lists", 'List', [[1, 2], [3, 4]]},
            {"nested dictionary", 'Dictionary', #{key => #{nested => value}}},
            {"nested tuples", 'Tuple', {{a, b}, {c, d}}}
        ]
    ].

%%% ============================================================================
%%% Fixtures
%%% ============================================================================

%% Registry, bootstrap classes and the real Integer class (class-object and
%% printing tests).
bootstrap_setup() ->
    beamtalk_test_boot:registry(),
    beamtalk_class_shadow_flags:mark_ready(),
    {ok, _} = beamtalk_bootstrap:start_link(),
    beamtalk_test_boot:boot_real_stdlib('Integer'),
    ok.

%% The runtime application and the real Integer class.
runtime_setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    beamtalk_test_boot:boot_real_stdlib('Integer'),
    ok.

%% As runtime_setup/0, plus authoritative shadow flags.
runtime_ext_setup() ->
    ok = runtime_setup(),
    beamtalk_class_shadow_flags:mark_ready(),
    ok.

noop_cleanup(_) ->
    ok.

%% --- ensure_utf8/1 directly ---

ensure_utf8_valid_test() ->
    ?assertEqual(<<"hello">>, beamtalk_primitive:ensure_utf8(<<"hello">>)).

ensure_utf8_valid_multibyte_test() ->
    Bin = <<"café"/utf8>>,
    ?assertEqual(Bin, beamtalk_primitive:ensure_utf8(Bin)).

ensure_utf8_invalid_bytes_test() ->
    Result = beamtalk_primitive:ensure_utf8(<<255, 254>>),
    ?assertEqual(<<"<<FF FE>>">>, Result),
    ?assertEqual(Result, beamtalk_primitive:print_string(<<255, 254>>)),
    ?assertMatch(<<_/binary>>, unicode:characters_to_binary(Result)).

ensure_utf8_incomplete_sequence_test() ->
    %% 2-byte sequence start but no continuation
    Result = beamtalk_primitive:ensure_utf8(<<16#C0>>),
    ?assertMatch(<<_/binary>>, unicode:characters_to_binary(Result)),
    ?assertNotEqual(<<16#C0>>, Result).

%% BT-5018: the result must itself be valid UTF-8 and survive `json:encode/1`;
%% a `~p` rendering printed bytes >= 128 as latin1 characters, so it did not.
ensure_utf8_result_is_always_valid_utf8_test() ->
    Samples = [
        <<"ok ", 255, 254, " tail">>,
        <<128>>,
        <<16#E2, 16#82>>,
        crypto:hash(sha256, <<"x">>),
        {beamtalk_string, <<"bad ", 200, 201>>}
    ],
    lists:foreach(
        fun(Sample) ->
            Result = beamtalk_primitive:ensure_utf8(Sample),
            ?assertEqual(Result, unicode:characters_to_binary(Result)),
            ?assert(is_binary(iolist_to_binary(json:encode(Result))))
        end,
        Samples
    ).

ensure_utf8_empty_binary_test() ->
    ?assertEqual(<<>>, beamtalk_primitive:ensure_utf8(<<>>)).

%%% BT-6181: power/2 backs `**` and `raisedTo:` for Integer and Float.

power_integer_exponent_test() ->
    ?assertEqual(1024, beamtalk_primitive:power(2, 10)),
    ?assertEqual(1, beamtalk_primitive:power(0, 0)),
    ?assert(is_integer(beamtalk_primitive:power(2, 10))).

power_integer_exact_for_large_results_test() ->
    ?assertEqual(12157665459056928801, beamtalk_primitive:power(3, 40)),
    ?assertEqual(1000, beamtalk_primitive:power(10, 3)),
    ?assertEqual(401, length(integer_to_list(beamtalk_primitive:power(10, 400)))).

power_huge_exponent_refused_test() ->
    ?assertBtError(type_error, beamtalk_primitive:power(2, 100000000000)),
    ?assertBtError(type_error, beamtalk_primitive:power(-3, 100000000000)),
    %% Bases that never grow are exact whatever the exponent.
    ?assertEqual(1, beamtalk_primitive:power(1, 100000000000)),
    ?assertEqual(0, beamtalk_primitive:power(0, 100000000000)),
    ?assertEqual(-1, beamtalk_primitive:power(-1, 100000000001)).

power_largest_allowed_result_builds_test() ->
    %% The cap sits under the VM bignum limit, so an allowed result is built,
    %% not a raw system_limit.
    R = beamtalk_primitive:power(2, 1999990),
    ?assert(is_integer(R)).

power_operand_outside_float_range_test() ->
    Huge = beamtalk_primitive:power(10, 400),
    ?assertBtError(type_error, beamtalk_primitive:power(Huge, -1)),
    ?assertBtError(type_error, beamtalk_primitive:power(Huge, 0.5)),
    ?assertBtError(type_error, beamtalk_primitive:power(2.0, Huge)).

power_bit_length_exact_at_the_cap_test() ->
    %% 2 has 2 bits, so Exp * 2 =< 4000000 builds and one more is refused.
    ?assert(is_integer(beamtalk_primitive:power(2, 2000000))),
    ?assertBtError(type_error, beamtalk_primitive:power(2, 2000001)).

power_large_base_size_check_is_linear_test() ->
    %% A 3M-bit base with exponent 1 must not stall in the size guard.
    Big = 1 bsl 3000000,
    ?assertEqual(Big, beamtalk_primitive:power(Big, 1)).

power_zero_negative_exponent_test() ->
    ?assertBtError(type_error, beamtalk_primitive:power(0, -1)),
    ?assertBtError(type_error, beamtalk_primitive:power(0.0, -1)).

power_float_never_truncated_test() ->
    ?assertEqual(6.25, beamtalk_primitive:power(2.5, 2)),
    ?assertEqual(2.5, beamtalk_primitive:power(6.25, 0.5)),
    ?assertEqual(1.0, beamtalk_primitive:power(0.0, 0)),
    ?assertEqual(math:sqrt(2), beamtalk_primitive:power(2, 0.5)),
    ?assertEqual(0.5, beamtalk_primitive:power(2, -1)).

power_negative_base_fractional_exponent_test() ->
    ?assertBtError(
        type_error,
        beamtalk_primitive:power(-8.0, 0.5)
    ),
    ?assertBtError(type_error, beamtalk_primitive:power(-8, 0.5)).

power_negative_base_integral_exponent_test() ->
    ?assertEqual(-8.0, beamtalk_primitive:power(-2.0, 3)),
    ?assertEqual(4, beamtalk_primitive:power(-2, 2)).

power_non_number_test() ->
    ?assertBtError(type_error, beamtalk_primitive:power(2, <<"a">>)).

%%% ============================================================================
%%% BT-6247: a Symbol that needs quoting prints as a source literal
%%% ============================================================================

print_string_quoted_symbol_test() ->
    ?assertEqual(<<"#'foo bar'">>, beamtalk_primitive:print_string('foo bar')),
    ?assertEqual(<<"#'it''s'">>, beamtalk_primitive:print_string('it\'s')),
    ?assertEqual(<<"#foo">>, beamtalk_primitive:print_string(foo)),
    ?assertEqual(<<"#at:put:">>, beamtalk_primitive:print_string('at:put:')).

%% The Rust lexer asserts the same file (`symbol_spelling_conformance` in
%% `beamtalk-core`'s lexer tests), so the quoting rule cannot drift from it.
print_string_symbol_matches_shared_fixture_test() ->
    Cases = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "symbol_spelling_conformance.json"
    ]),
    ?assert(length(Cases) > 0),
    lists:foreach(
        fun(#{<<"name">> := Name, <<"spelling">> := Spelling}) ->
            ?assertEqual(
                Spelling,
                beamtalk_primitive:print_string(binary_to_atom(Name, utf8))
            )
        end,
        Cases
    ).

%% BT-6887: a future handle's display text is its `printString`, not a tuple's.
display_string_future_test() ->
    Future = beamtalk_future:new(),
    ?assertEqual(
        beamtalk_primitive:print_string(Future), beamtalk_primitive:display_string(Future)
    ).
