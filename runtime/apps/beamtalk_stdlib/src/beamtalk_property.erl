%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_property).

%%% **DDD Context:** Runtime (BUnit property engine, ADR 0163)

-moduledoc """
The property engine of ADR 0163: a native engine with integrated shrinking
over a recorded choice sequence (decision 1), and per-case seeds (decision 3).

This module is the only owner of:

- **The PRNG.** SplitMix64 on an explicit 64-bit state (`splitmix64/1`), with
  rejection-sampled bounded draws (`bounded/2`). The engine uses neither `rand`
  nor the process dictionary, so an OTP release cannot shift a pull request's
  cases. `beamtalk_property_tests` pins the first values for fixed seeds.
- **The per-case seed derivation** (`case_seed/5`): the first 8 bytes,
  big-endian, of `sha256(<<"bt-prop-v1", Base:64, Class, 0, Selector, 0,
  K:32, I:32>>)`.
- **The choice sequence.** A source either draws fresh choices from the PRNG
  and records them, or replays a recorded sequence. A replay that reads past
  the end answers 0. A replayed choice at or above its bound makes the replay
  invalid (it does not fail), except where a generator clamps (`integer/0`'s
  magnitude, so a value can move to a smaller size class).
- **The interpreter** for generator descriptions (`generate/2`). A description
  is a plain term built by this module's constructors. User blocks (`map/2`,
  `bind/2`, `filter/2`) receive plain values and never see the source.
- **The shrinker** (`check/3` runs it on the first failure). It keeps an edit
  only if the sequence the edit consumes is smaller in shortlex order and the
  failure is the same failure: the same outcome kind, error kind and raising
  method (`signature/1`). Passes, repeated until a round makes no progress:
  delete then zero whole spans (largest first), delete blocks of 8/4/2/1
  choices, zero blocks, binary-search each choice towards 0, decrement a
  choice and delete the choices after it, sort blocks, lower equal choices
  together, reorder sibling spans into the smallest order, and switch a
  `one_of/1` to an earlier alternative while zeroing the choices it drew
  (BT-6469). It stops at the first of 20,000 evaluations, 10 s, or the
  property's deadline less a 1 s margin.
- **The replay token** (`encode_token/2`, `decode_token/1`):
  `Class>>selector#k=p1.<base64url of LEB128 varints>`.

Evaluation runs in the calling process by default (`evaluate/3`). With the
`case_limit_ms` option, `check/3` runs every evaluation, generation and
shrinking alike, in a fresh monitored worker killed when the evaluation ends,
with a per-case deadline (`evaluate_isolated/5`, BT-6452). The `ensure` option
is the per-case teardown, run in the calling process after the worker is gone.
""".

-export([
    %% PRNG and seeds
    splitmix64/1,
    bounded/2,
    case_seed/5,
    %% Arbitrary descriptions
    integer/0,
    integer_range/2,
    integerFrom/2,
    boolean/0,
    byte/0,
    float/0,
    constant/1,
    elements/1,
    one_of/1,
    oneOf/1,
    frequency/1,
    list_of/3,
    listOf/1,
    listOf/2,
    listOf/3,
    tuple/1,
    dictionaryOf/3,
    binary/0,
    binaryMaxSize/1,
    string/0,
    stringMaxSize/1,
    asciiString/0,
    asciiStringMaxSize/1,
    recursive/2,
    splitsOf/1,
    map/2,
    bind/2,
    filter/2,
    is_arbitrary/1,
    %% Choice source and interpreter
    fresh_source/1,
    replay_source/1,
    generate/2,
    source_choices/1,
    source_spans/1,
    %% Evaluation, properties, shrinking
    evaluate/3,
    evaluate/4,
    evaluate_isolated/4,
    after_case/2,
    assume/1,
    signature/1,
    check/3,
    default_max_shrink_ms/0,
    replay/3,
    shrink_choices/4,
    sample/3,
    shortlex_lt/2,
    %% Replay token
    encode_token/2,
    decode_token/1
]).

-export_type([
    arbitrary/0,
    choices/0,
    source/0,
    evaluation/0,
    outcome/0,
    failure/0,
    property_name/0
]).

-include_lib("beamtalk_runtime/include/beamtalk_sentinel_tags.hrl").

-define(M64, 16#FFFFFFFFFFFFFFFF).
-define(SEED_TAG, <<"bt-prop-v1">>).
-define(TOKEN_VERSION, <<"p1.">>).
%% The class name `sample/3` hashes into its case seeds. It is the name the
%% class had when the seeds were first documented (ADR 0163), kept so the same
%% `sample:seed:` still answers the same values after the rename to `Arbitrary`.
%% It is a derivation key, not a class reference: never "fix" it.
-define(SAMPLE_SEED_CLASS, <<"Generator">>).
%% A generation that consumes more choices than this is discarded (overrun).
-define(MAX_CHOICES, 20000).
%% The default `maxSize` of a collection, binary or string generator.
-define(DEFAULT_MAX_SIZE, 32).
%% `Arbitrary recursive:base:` expands at most this many levels.
-define(RECURSION_DEPTH, 4).
%% `Arbitrary splitsOf:` cuts a binary in at most this many places.
-define(MAX_SPLITS, 256).
%% A list draws this flag before each optional element: 0 stops, 1..4 continue.
-define(LIST_FLAG_BOUND, 5).
%% A filter draws afresh this many times, then discards the case.
-define(FILTER_ATTEMPTS, 3).
%% Shrinking stops at the first of these (decision 3, Shrinking's budget,
%% as amended by the phase 0 evidence: 20,000 evaluations).
-define(DEFAULT_MAX_EVALUATIONS, 20000).
-define(DEFAULT_MAX_SHRINK_MS, 10000).
-define(DEADLINE_MARGIN_MS, 1000).
%% The discard limit (decision 2): more than 10 discards per accepted case,
%% after at least 50 attempts.
-define(DISCARD_RATIO, 10).
-define(DISCARD_MIN_ATTEMPTS, 50).
%% Internal throw tag. Every throw carries the source at the point it was made,
%% so a raise or a discard during generation still knows the choices consumed.
-define(STOP, '$beamtalk_property_stop').
-define(ENSURE_FAILED, '$beamtalk_property_ensure_failed').
-define(ASSUME, '$beamtalk_property_assume').

-type choices() :: [non_neg_integer()].
-type span() :: {non_neg_integer(), non_neg_integer()}.

-opaque arbitrary() :: #{?BT_CLASS_TAG_KEY := 'Arbitrary', description := description()}.

-type description() ::
    {integer}
    | {integer_range, integer(), integer()}
    | {boolean}
    | {float}
    | {constant, term()}
    | {elements, [term(), ...]}
    | {one_of, [arbitrary(), ...]}
    | {frequency, [{pos_integer(), arbitrary()}, ...], pos_integer()}
    | {list_of, arbitrary(), non_neg_integer(), non_neg_integer()}
    | {tuple, [arbitrary()]}
    | {map, arbitrary(), fun((term()) -> term())}
    | {bind, arbitrary(), fun((term()) -> arbitrary())}
    | {filter, arbitrary(), fun((term()) -> term())}
    | {recursive, fun((arbitrary()) -> arbitrary()), arbitrary(), non_neg_integer()}.

-record(src, {
    mode :: {fresh, non_neg_integer()} | {replay, tuple()},
    pos = 0 :: non_neg_integer(),
    %% Choices consumed, most recent first.
    rec = [] :: choices(),
    spans = [] :: [span()],
    %% For each `one_of/1`, `frequency/1` and recursive level:
    %% {IndexPosition, End, Draws}, so the shrinker can switch the alternative
    %% and zero the choices it drew. `Draws` are the lower draws to try: `all`,
    %% or a `frequency/1`'s earlier pair offsets.
    alternatives = [] :: [alternative()]
}).
-opaque source() :: #src{}.

-type discard_reason() :: filter | assume | overrun | invalid_choice.
-type failure() :: #{
    kind := raised | false | timeout,
    error := term(),
    where := {module(), atom(), arity()} | undefined,
    class => error | exit | throw,
    reason => term(),
    stacktrace => list()
}.
-type outcome() :: pass | {discard, discard_reason()} | {fail, failure()}.
-type evaluation() :: #{
    outcome := outcome(),
    choices := choices(),
    spans := [span()],
    alternatives => [alternative()],
    value := term(),
    %% False when no value was made (a discard or a raise during generation).
    has_value := boolean(),
    %% The group leader of the case's processes, from `evaluate_isolated/4` only;
    %% `after_case/2` releases it.
    case_mark => pid()
}.
-type alternative() :: {non_neg_integer(), non_neg_integer(), all | [non_neg_integer()]}.
-type property_name() :: {Class :: binary(), Selector :: binary(), K :: pos_integer()}.

%%% ============================================================================
%%% PRNG and seeds
%%% ============================================================================

-doc """
One SplitMix64 step: answers the next 64-bit output and the next state.
The state is a plain unsigned 64-bit integer.
""".
-spec splitmix64(non_neg_integer()) -> {non_neg_integer(), non_neg_integer()}.
splitmix64(State0) ->
    State = (State0 + 16#9E3779B97F4A7C15) band ?M64,
    Z1 = ((State bxor (State bsr 30)) * 16#BF58476D1CE4E5B9) band ?M64,
    Z2 = ((Z1 bxor (Z1 bsr 27)) * 16#94D049BB133111EB) band ?M64,
    {Z2 bxor (Z2 bsr 31), State}.

-doc """
A uniform draw in `[0, N)` by rejection sampling. A bound above 2^64 draws as
many 64-bit words as it needs, big-endian; every bound up to 2^64 draws one
word per attempt.
""".
-spec bounded(pos_integer(), non_neg_integer()) -> {non_neg_integer(), non_neg_integer()}.
bounded(N, State0) when is_integer(N), N >= 1 ->
    Words = words_for(N, 1),
    Range = 1 bsl (64 * Words),
    Limit = Range - (Range rem N),
    {X, State1} = draw_words(Words, State0, 0),
    case X < Limit of
        true -> {X rem N, State1};
        false -> bounded(N, State1)
    end.

words_for(N, W) when N =< (1 bsl (64 * W)) -> W;
words_for(N, W) -> words_for(N, W + 1).

draw_words(0, State, Acc) ->
    {Acc, State};
draw_words(W, State0, Acc) ->
    {X, State1} = splitmix64(State0),
    draw_words(W - 1, State1, (Acc bsl 64) bor X).

-doc """
The 64-bit seed of case `I` of property `Class>>Selector#K` under base seed
`Base` (decision 3, Derivation).
""".
-spec case_seed(
    non_neg_integer(), binary() | atom(), binary() | atom(), pos_integer(), pos_integer()
) ->
    non_neg_integer().
case_seed(Base, Class, Selector, K, I) when
    is_integer(Base),
    Base >= 0,
    Base =< ?M64,
    is_integer(K),
    K >= 1,
    K < (1 bsl 32),
    is_integer(I),
    I >= 1,
    I < (1 bsl 32)
->
    ClassB = name_bin(Class),
    SelectorB = name_bin(Selector),
    <<Seed:64, _/binary>> = crypto:hash(
        sha256,
        <<?SEED_TAG/binary, Base:64, ClassB/binary, 0, SelectorB/binary, 0, K:32, I:32>>
    ),
    Seed.

name_bin(B) when is_binary(B) -> B;
name_bin(A) when is_atom(A) -> atom_to_binary(A, utf8).

%%% ============================================================================
%%% Arbitrary descriptions
%%% ============================================================================

-doc """
Wrap a generator description as the `Arbitrary` Value the stdlib sees: a
tagged map. The interpreter unwraps it (`gen1/2`); nothing else reads the
description, so a combinator holds its arguments as the `Arbitrary`s it was
given.
""".
-spec wrap(tuple()) -> arbitrary().
wrap(Description) ->
    #{?BT_CLASS_TAG_KEY => 'Arbitrary', description => Description}.

-doc "True for an `Arbitrary` value.".
-spec is_arbitrary(term()) -> boolean().
is_arbitrary(#{?BT_CLASS_TAG_KEY := 'Arbitrary', description := _}) -> true;
is_arbitrary(_) -> false.

%% --- Construction errors (`#beamtalk_error{}`, raised when the generator is
%% built, not at the first case; ADR 0163 decision 2, Misuse) ----------------

%% A wrong-typed argument of a class-side `Arbitrary` message.
expect_arbitrary(G, Selector, N, Param) ->
    case is_arbitrary(G) of
        true ->
            G;
        false ->
            beamtalk_error:raise_arg_type('Arbitrary class', Selector, N, Param, 'Arbitrary', G)
    end.

%% A List or a Tuple (not a String or another tagged tuple) as a list.
expect_sequence(Xs, _Selector, _N, _Param) when is_list(Xs) ->
    Xs;
expect_sequence(Xs, Selector, N, Param) when is_tuple(Xs) ->
    %% A tagged value (a String, an object reference, a supervisor) is a tuple
    %% on the BEAM but not a Tuple: only what `class_of/1` calls one is.
    case beamtalk_primitive:class_of(Xs) of
        'Tuple' -> tuple_to_list(Xs);
        _ -> expect_sequence_failed(Xs, Selector, N, Param)
    end;
expect_sequence(Xs, Selector, N, Param) ->
    expect_sequence_failed(Xs, Selector, N, Param).

-spec expect_sequence_failed(term(), atom(), pos_integer(), atom()) -> no_return().
expect_sequence_failed(Xs, Selector, N, Param) ->
    Expected =
        case Param of
            elements -> 'List';
            _ -> 'Tuple'
        end,
    beamtalk_error:raise_arg_type('Arbitrary class', Selector, N, Param, Expected, Xs).

%% The argument of a block-taking message is not a one-argument Block: say
%% how many arguments it takes when it is a Block of the wrong arity.
-spec expect_block(atom(), atom(), term()) -> no_return().
expect_block(Class, Selector, F) when is_function(F) ->
    {arity, Arity} = erlang:fun_info(F, arity),
    Error = beamtalk_error:with_message_fmt(
        beamtalk_error:new(type_error, Class, Selector),
        "Argument 1 of '~ts' on ~ts expects a Block taking 1 argument, got a Block taking ~B ~ts",
        [Selector, Class, Arity, plural_arguments(Arity)]
    ),
    beamtalk_error:raise(
        beamtalk_error:with_details(Error, #{
            argument => 1,
            parameter => block,
            expected => 'Block',
            actual => 'Block',
            expected_arity => 1,
            actual_arity => Arity
        })
    );
expect_block(Class, Selector, F) ->
    beamtalk_error:raise_arg_type(Class, Selector, 1, block, 'Block', F).

plural_arguments(1) -> "argument";
plural_arguments(_) -> "arguments".

%% A rejected value of the right type.
-spec invalid(atom(), io:format(), [term()], term()) -> no_return().
invalid(Selector, Fmt, Args, Value) ->
    Error = beamtalk_error:new_fmt(invalid_argument, 'Arbitrary', Selector, Fmt, Args),
    beamtalk_error:raise(beamtalk_error:with_details(Error, #{value => Value})).

%% A collection argument holding something of the wrong type.
-spec wrong_element(atom(), binary(), term()) -> no_return().
wrong_element(Selector, Expected, Value) ->
    beamtalk_error:raise(
        beamtalk_error:bad_value(
            'Arbitrary',
            Selector,
            "Expected ~ts, got ~ts",
            [Expected, beamtalk_primitive:class_of(Value)],
            Value
        )
    ).

expect_arbitraries(Gs, Selector, Param) ->
    lists:foreach(
        fun(G) ->
            is_arbitrary(G) orelse wrong_element(Selector, <<"an Arbitrary in ", Param/binary>>, G)
        end,
        Gs
    ).

expect_max_size(Max, _Selector) when is_integer(Max), Max >= 0 -> Max;
expect_max_size(Max, Selector) when is_integer(Max) ->
    invalid(Selector, "The maximum size must not be negative, got ~B", [Max], Max);
expect_max_size(Max, Selector) ->
    beamtalk_error:raise_arg_type('Arbitrary class', Selector, 1, maxSize, 'Integer', Max).

%% --- Numbers and booleans ---------------------------------------------------

-doc """
Any integer, mostly small. Choices: a size class `draw(16)` (below 12: up to
2^7; below 15: up to 2^16; else up to 2^64), then the magnitude, then the sign
(0 positive) when the magnitude is not 0. On a replay the magnitude is clamped
to its class, so lowering the class moves a value into the smaller class
instead of invalidating it. Simplest: 0.
""".
-spec integer() -> arbitrary().
integer() -> wrap({integer}).

-doc """
An integer in `Lo..Hi`. With `Lo >= 0` it draws the offset from `Lo`; with
`Hi =< 0`, the offset below `Hi`; otherwise the magnitude, then the sign when
both signs are in range. Simplest: 0 if in range, else the bound nearer 0.
An inverted range raises `invalid_argument`.
""".
-spec integer_range(integer(), integer()) -> arbitrary().
integer_range(Lo, Hi) when is_integer(Lo), is_integer(Hi), Lo =< Hi ->
    wrap({integer_range, Lo, Hi});
integer_range(Lo, Hi) when is_integer(Lo), is_integer(Hi) ->
    invalid('integerFrom:to:', "The range is empty: ~B is above ~B", [Lo, Hi], {Lo, Hi});
integer_range(Lo, _Hi) when not is_integer(Lo) ->
    beamtalk_error:raise_arg_type('Arbitrary class', 'integerFrom:to:', 1, lo, 'Integer', Lo);
integer_range(_Lo, Hi) ->
    beamtalk_error:raise_arg_type('Arbitrary class', 'integerFrom:to:', 2, hi, 'Integer', Hi).

-doc "`integer_range/2`, under the name of `Arbitrary integerFrom:to:`.".
-spec integerFrom(integer(), integer()) -> arbitrary().
integerFrom(Lo, Hi) -> integer_range(Lo, Hi).

-doc "`false` or `true`. Simplest: `false`.".
-spec boolean() -> arbitrary().
boolean() -> wrap({boolean}).

-doc "An integer in `0..255`. Simplest: 0.".
-spec byte() -> arbitrary().
byte() -> wrap({integer_range, 0, 255}).

-doc """
A finite float, plus `0.0` and `-0.0`. Choices: a kind `draw(2)`; then, for 0,
a whole number's magnitude (drawn as `integer/0` draws it, so it shrinks to
small whole numbers), or, for 1, a general float: an exponent class, the
exponent's magnitude (clamped to its class) and its sign (0 positive, only
when the magnitude is not 0), the mantissa's bit count `draw(53)` and the
mantissa's bits (clamped). The sign is the last choice, 0 positive. Small
exponents and short mantissas come first. Simplest: `0.0`.
""".
-spec float() -> arbitrary().
float() -> wrap({float}).

%% --- Choices ----------------------------------------------------------------

-doc "Always `V`, with no choice.".
-spec constant(term()) -> arbitrary().
constant(V) -> wrap({constant, V}).

-doc """
One of `Xs`, a List or a Tuple. Simplest: the first. An empty `Xs` raises
`invalid_argument`.
""".
-spec elements([term()] | tuple()) -> arbitrary().
elements(Xs0) ->
    case expect_sequence(Xs0, 'elements:', 1, elements) of
        [_ | _] = Xs -> wrap({elements, Xs});
        [] -> invalid('elements:', "There are no elements to choose from", [], Xs0)
    end.

-doc "`one_of/1`, under the name of `Arbitrary oneOf:`.".
-spec oneOf([arbitrary()] | tuple()) -> arbitrary().
oneOf(Gs) -> one_of(Gs).

-doc """
A value from one of `Gs`, a Tuple or List of `Arbitrary`s. Simplest: the first
generator's. An empty `Gs` raises `invalid_argument`.
""".
-spec one_of([arbitrary()] | tuple()) -> arbitrary().
one_of(Gs0) ->
    case expect_sequence(Gs0, 'oneOf:', 1, generators) of
        [_ | _] = Gs ->
            expect_arbitraries(Gs, 'oneOf:', <<"the generators">>),
            wrap({one_of, Gs});
        [] ->
            invalid('oneOf:', "There are no generators to choose from", [], Gs0)
    end.

-doc """
`{Weight, Arbitrary}` pairs, as a Tuple or List: a value from one generator,
chosen in proportion to its weight (a positive Integer). Simplest: the first
pair's generator's. An empty `Pairs` or a weight below 1 raises
`invalid_argument`; a pair that is not `{weight, Arbitrary}` raises `type_error`.
""".
-spec frequency([{pos_integer(), arbitrary()}] | tuple()) -> arbitrary().
frequency(Pairs0) ->
    case expect_sequence(Pairs0, 'frequency:', 1, pairs) of
        [] ->
            invalid('frequency:', "There are no generators to choose from", [], Pairs0);
        Pairs ->
            lists:foreach(fun check_pair/1, Pairs),
            wrap({frequency, Pairs, lists:sum([W || {W, _} <- Pairs])})
    end.

check_pair({W, G}) when is_integer(W), W > 0 ->
    is_arbitrary(G) orelse wrong_element('frequency:', <<"an Arbitrary in the pair">>, G),
    ok;
check_pair({W, _}) when is_integer(W) ->
    invalid('frequency:', "A weight must be positive, got ~B", [W], W);
check_pair(Pair) ->
    wrong_element('frequency:', <<"a {weight, generator} pair">>, Pair).

%% --- Collections ------------------------------------------------------------

-doc """
A list of `Min..Max` values of `G`. Before each element past `Min` a flag is
drawn, 0 stops; the element's span starts at its flag. Simplest: the shortest.
A negative size or `Min` above `Max` raises `invalid_argument`.
""".
-spec list_of(arbitrary(), non_neg_integer(), non_neg_integer()) -> arbitrary().
list_of(G, Min, Max) -> list_of(G, Min, Max, 'listOf:minSize:maxSize:').

%% The selector the user sent, for the error.
list_of(G, Min, Max, Selector) when is_integer(Min), is_integer(Max), 0 =< Min, Min =< Max ->
    wrap({list_of, expect_arbitrary(G, Selector, 1, element), Min, Max});
list_of(G, Min, Max, Selector) when is_integer(Min), is_integer(Max) ->
    _ = expect_arbitrary(G, Selector, 1, element),
    invalid(
        Selector,
        "The size range is empty or negative: minSize ~B, maxSize ~B",
        [Min, Max],
        {Min, Max}
    );
list_of(G, Min, _Max, Selector) when not is_integer(Min) ->
    _ = expect_arbitrary(G, Selector, 1, element),
    beamtalk_error:raise_arg_type('Arbitrary class', Selector, 2, minSize, 'Integer', Min);
list_of(G, _Min, Max, Selector) ->
    _ = expect_arbitrary(G, Selector, 1, element),
    beamtalk_error:raise_arg_type(
        'Arbitrary class',
        Selector,
        case Selector of
            'listOf:minSize:maxSize:' -> 3;
            _ -> 2
        end,
        maxSize,
        'Integer',
        Max
    ).

-doc "Up to 32 values of `G`.".
-spec listOf(arbitrary()) -> arbitrary().
listOf(G) -> list_of(G, 0, ?DEFAULT_MAX_SIZE, 'listOf:').

-doc "Up to `Max` values of `G`.".
-spec listOf(arbitrary(), non_neg_integer()) -> arbitrary().
listOf(G, Max) -> list_of(G, 0, Max, 'listOf:maxSize:').

-doc "`Min..Max` values of `G` (`list_of/3`).".
-spec listOf(arbitrary(), non_neg_integer(), non_neg_integer()) -> arbitrary().
listOf(G, Min, Max) -> list_of(G, Min, Max).

-doc "A tuple with one value per generator (a Tuple or List of `Arbitrary`s), in order.".
-spec tuple([arbitrary()] | tuple()) -> arbitrary().
tuple(Gs0) ->
    Gs = expect_sequence(Gs0, 'tuple:', 1, generators),
    expect_arbitraries(Gs, 'tuple:', <<"the generators">>),
    wrap({tuple, Gs}).

-doc """
A map of up to `Max` entries, keys from `K` and values from `V`. A repeated key
keeps its last value, so the map can be smaller than the list drawn. Simplest:
empty.
""".
-spec dictionaryOf(arbitrary(), arbitrary(), non_neg_integer()) -> arbitrary().
dictionaryOf(K, V, Max) ->
    _ = expect_arbitrary(K, 'dictionaryOf:to:maxSize:', 1, keys),
    _ = expect_arbitrary(V, 'dictionaryOf:to:maxSize:', 2, values),
    _ = expect_max_size(Max, 'dictionaryOf:to:maxSize:'),
    map(list_of(tuple([K, V]), 0, Max), fun maps:from_list/1).

%% --- Binary and text --------------------------------------------------------

-doc "A binary of up to 32 bytes. Simplest: empty.".
-spec binary() -> arbitrary().
binary() -> binaryMaxSize(?DEFAULT_MAX_SIZE).

-doc "A binary of up to `Max` bytes. Simplest: empty.".
-spec binaryMaxSize(non_neg_integer()) -> arbitrary().
binaryMaxSize(Max) ->
    map(list_of(byte(), 0, expect_max_size(Max, 'binaryMaxSize:')), fun erlang:list_to_binary/1).

-doc "A printable-ASCII String of up to 32 characters. Simplest: the empty String.".
-spec asciiString() -> arbitrary().
asciiString() -> asciiStringMaxSize(?DEFAULT_MAX_SIZE).

-doc "A printable-ASCII String of up to `Max` characters. Simplest: the empty String.".
-spec asciiStringMaxSize(non_neg_integer()) -> arbitrary().
asciiStringMaxSize(Max) ->
    map(
        list_of(elements(ascii_order()), 0, expect_max_size(Max, 'asciiStringMaxSize:')),
        fun to_string/1
    ).

-doc """
A valid UTF-8 String of up to 32 characters (code points), weighted to
printable ASCII with some multi-byte ones. Simplest: the empty String.
""".
-spec string() -> arbitrary().
string() -> stringMaxSize(?DEFAULT_MAX_SIZE).

-doc "Like `string/0`, with up to `Max` characters.".
-spec stringMaxSize(non_neg_integer()) -> arbitrary().
stringMaxSize(Max) ->
    map(list_of(text_char(), 0, expect_max_size(Max, 'stringMaxSize:')), fun to_string/1).

%% Printable ASCII, simplest first: letters, digits, space, punctuation.
ascii_order() ->
    lists:seq($a, $z) ++ lists:seq($A, $Z) ++ lists:seq($0, $9) ++ [$\s] ++
        "!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~".

text_char() ->
    frequency([
        {8, elements(ascii_order())},
        {1, integer_range(16#A0, 16#7FF)},
        {1, integer_range(16#800, 16#D7FF)},
        {1, integer_range(16#E000, 16#FFFD)},
        {1, integer_range(16#10000, 16#10FFFF)}
    ]).

to_string(CodePoints) ->
    {beamtalk_string, unicode:characters_to_binary(CodePoints)}.

%% --- Structure --------------------------------------------------------------

-doc """
A recursive structure. `F` is called with a generator for the structure one
level down and answers the generator for one level; at each level a draw of 0
takes `Base` instead. The depth is bounded by the engine (4 levels). Simplest:
`Base`'s.
""".
-spec recursive(fun((arbitrary()) -> arbitrary()), arbitrary()) -> arbitrary().
recursive(F, Base) when is_function(F, 1) ->
    wrap({recursive, F, expect_arbitrary(Base, 'recursive:base:', 2, base), ?RECURSION_DEPTH});
recursive(F, _Base) ->
    expect_block('Arbitrary class', 'recursive:base:', F).

-doc """
A List of non-empty Binaries (one piece for an argument of fewer than two
bytes) whose concatenation is `Bin`: cut points chosen from `1..size - 1`, at
most 256 of them. Simplest: one piece.
""".
-spec splitsOf(binary()) -> arbitrary().
splitsOf(Bin) when is_binary(Bin), byte_size(Bin) < 2 ->
    constant([Bin]);
splitsOf(Bin) when is_binary(Bin) ->
    Last = byte_size(Bin) - 1,
    map(
        list_of(integer_range(1, Last), 0, min(Last, ?MAX_SPLITS)),
        fun(Cuts) -> split_at(Bin, lists:usort(Cuts), 0, []) end
    );
splitsOf(Other) ->
    beamtalk_error:raise_arg_type('Arbitrary class', 'splitsOf:', 1, binary, 'Binary', Other).

split_at(Bin, [], Start, Acc) ->
    lists:reverse([binary:part(Bin, Start, byte_size(Bin) - Start) | Acc]);
split_at(Bin, [Cut | Cuts], Start, Acc) ->
    split_at(Bin, Cuts, Cut, [binary:part(Bin, Start, Cut - Start) | Acc]).

%% --- Combinators on an Arbitrary ---------------------------------------------

-doc "`F` applied to a value of `G`.".
-spec map(arbitrary(), fun((term()) -> term())) -> arbitrary().
map(G, F) when is_function(F, 1) ->
    wrap({map, G, F});
map(_G, F) ->
    expect_block('Arbitrary', 'map:', F).

-doc "A value of the generator `F` answers for a value of `G`.".
-spec bind(arbitrary(), fun((term()) -> arbitrary())) -> arbitrary().
bind(G, F) when is_function(F, 1) ->
    wrap({bind, G, F});
bind(_G, F) ->
    expect_block('Arbitrary', 'bind:', F).

-doc """
A value of `G` that `P` answers `true` for. Up to three attempts, each drawing
afresh; then the case is discarded (reason `filter`).
""".
-spec filter(arbitrary(), fun((term()) -> term())) -> arbitrary().
filter(G, P) when is_function(P, 1) ->
    wrap({filter, G, P});
filter(_G, P) ->
    expect_block('Arbitrary', 'filter:', P).

%%% ============================================================================
%%% Choice source and interpreter
%%% ============================================================================

-doc "A source that draws from the PRNG seeded with `Seed` and records.".
-spec fresh_source(non_neg_integer()) -> source().
fresh_source(Seed) when is_integer(Seed), Seed >= 0 -> #src{mode = {fresh, Seed band ?M64}}.

-doc "A source that replays `Choices`; past their end it answers 0.".
-spec replay_source(choices()) -> source().
replay_source(Choices) when is_list(Choices) -> #src{mode = {replay, list_to_tuple(Choices)}}.

-doc "The choices a source has consumed, in order.".
-spec source_choices(source()) -> choices().
source_choices(#src{rec = Rec}) -> lists:reverse(Rec).

-doc "The `{Start, End}` spans of the generator calls a source has served.".
-spec source_spans(source()) -> [span()].
source_spans(#src{spans = Spans}) -> Spans.

-doc """
Generate a value of `G` from `Source`. Answers `{ok, Value, Source1}`, or
`{discard, Reason, Source1}` when the choices cannot make a value. A raise in
a user block propagates, as an `{error, ...}`-shaped exception of its own.
""".
-spec generate(arbitrary(), source()) ->
    {ok, term(), source()} | {discard, discard_reason(), source()}.
generate(G, Source) ->
    case try_gen(G, Source) of
        {generated, V, Source1} -> {ok, V, Source1};
        {stopped, {discard, Reason}, Source1} -> {discard, Reason, Source1};
        {stopped, {raised, Class, Reason, Stack}, _Source1} -> erlang:raise(Class, Reason, Stack)
    end.

%% Generate, answering how generation stopped instead of throwing it.
try_gen(G, Source) ->
    try gen(G, Source) of
        {V, Source1} -> {generated, V, Source1}
    catch
        throw:{?STOP, Source1, Why} -> {stopped, Why, Source1}
    end.

draw(N, Src) -> draw(N, Src, strict).

draw(_N, #src{pos = Pos} = Src, _) when Pos >= ?MAX_CHOICES ->
    throw({?STOP, Src, {discard, overrun}});
draw(N, #src{mode = {fresh, S0}, pos = Pos, rec = Rec} = Src, _) ->
    {C, S1} = bounded(N, S0),
    {C, Src#src{mode = {fresh, S1}, pos = Pos + 1, rec = [C | Rec]}};
draw(N, #src{mode = {replay, T}, pos = Pos, rec = Rec} = Src, Policy) ->
    C =
        case Pos < tuple_size(T) of
            false ->
                0;
            true ->
                case {element(Pos + 1, T), Policy} of
                    {V, _} when V < N -> V;
                    {_, clamp} -> N - 1;
                    {_, strict} -> throw({?STOP, Src, {discard, invalid_choice}})
                end
        end,
    {C, Src#src{pos = Pos + 1, rec = [C | Rec]}}.

%% Generate under a span: record {Start, End} when the call drew any choice.
gen(G, #src{pos = Start} = Src0) ->
    {V, #src{pos = End, spans = Spans} = Src1} = gen1(G, Src0),
    case End > Start of
        true -> {V, Src1#src{spans = [{Start, End} | Spans]}};
        false -> {V, Src1}
    end.

gen1(#{?BT_CLASS_TAG_KEY := 'Arbitrary', description := Description}, Src) ->
    gen1(Description, Src);
gen1({integer}, Src0) ->
    {M, Src1} = magnitude(Src0),
    signed(M, true, true, Src1);
gen1({integer_range, Lo, Hi}, Src0) when Lo >= 0 ->
    {C, Src1} = draw(Hi - Lo + 1, Src0),
    {Lo + C, Src1};
gen1({integer_range, Lo, Hi}, Src0) when Hi =< 0 ->
    {C, Src1} = draw(Hi - Lo + 1, Src0),
    {Hi - C, Src1};
gen1({integer_range, Lo, Hi}, Src0) ->
    {M, Src1} = draw(max(-Lo, Hi) + 1, Src0),
    signed(M, M =< Hi, M =< -Lo, Src1);
gen1({float}, Src0) ->
    {Kind, Src1} = draw(2, Src0),
    {Abs, Src2} =
        case Kind of
            0 ->
                {M, SrcM} = magnitude(Src1),
                {float(M), SrcM};
            1 ->
                general_float(Src1)
        end,
    {Sign, Src3} = draw(2, Src2),
    {with_sign(Abs, Sign), Src3};
gen1({boolean}, Src0) ->
    {C, Src1} = draw(2, Src0),
    {C =:= 1, Src1};
gen1({constant, V}, Src) ->
    {V, Src};
gen1({elements, Xs}, Src0) ->
    {C, Src1} = draw(length(Xs), Src0),
    {lists:nth(C + 1, Xs), Src1};
gen1({one_of, Gs}, Src0) ->
    {C, Src1} = draw(length(Gs), Src0),
    gen_alternative(lists:nth(C + 1, Gs), all, Src0, Src1);
gen1({frequency, Pairs, Total}, Src0) ->
    %% The draw is a weighted offset, as large as the weights, so a switch must
    %% not try every lower draw: it tries only the start offset of each earlier
    %% pair (`earlier_starts/2`), at most one per pair.
    {C, Src1} = draw(Total, Src0),
    gen_alternative(pick_weighted(C, Pairs), earlier_starts(C, Pairs), Src0, Src1);
gen1({recursive, _F, Base, 0}, Src) ->
    gen(Base, Src);
gen1({recursive, F, Base, Depth}, Src0) ->
    {C, Src1} = draw(3, Src0),
    Chosen =
        case C of
            0 -> Base;
            _ -> call_generator(F, wrap({recursive, F, Base, Depth - 1}), 'recursive:base:', Src1)
        end,
    gen_alternative(Chosen, all, Src0, Src1);
gen1({list_of, G, Min, Max}, Src) ->
    gen_list(G, Min, Max, 0, [], Src);
gen1({tuple, Gs}, Src0) ->
    {Vs, Src1} = lists:mapfoldl(fun gen/2, Src0, Gs),
    {list_to_tuple(Vs), Src1};
gen1({map, G, F}, Src0) ->
    {V, Src1} = gen(G, Src0),
    {call_user(F, V, Src1), Src1};
gen1({bind, G, F}, Src0) ->
    {V, Src1} = gen(G, Src0),
    gen(call_generator(F, V, 'bind:', Src1), Src1);
gen1({filter, G, P}, Src) ->
    gen_filter(G, P, ?FILTER_ATTEMPTS, Src).

%% Generate the alternative `G` that the choice drawn at `Src0`'s position picked,
%% and record it for the switch pass as `{Index, End, Draws}`: the lower draws
%% worth trying are `all` of them, or only those listed.
gen_alternative(G, Draws, #src{pos = Index}, Src1) ->
    {V, #src{pos = End, alternatives = Alts} = Src2} = gen(G, Src1),
    {V, Src2#src{alternatives = [{Index, End, Draws} | Alts]}}.

%% A size class, then a magnitude within it (clamped on a replay).
magnitude(Src0) ->
    {Class, Src1} = draw(16, Src0),
    Bits =
        if
            Class < 12 -> 7;
            Class < 15 -> 16;
            true -> 64
        end,
    draw((1 bsl Bits) + 1, Src1, clamp).

%% An exponent class, the exponent's magnitude (clamped to its class) and sign
%% (0 positive, only when not 0), the mantissa's bit count and its bits
%% (clamped): small exponents and short mantissas first. The value is built
%% from its bits, so it is exact: (1 + Fraction / 2^Bits) * 2^Exp, with Exp in
%% -1022..1022 (always a normal, finite float).
general_float(Src0) ->
    {Class, Src1} = draw(16, Src0),
    ExpMax =
        if
            Class < 12 -> 8;
            Class < 15 -> 64;
            true -> 1022
        end,
    {ExpMagnitude, Src2} = draw(ExpMax + 1, Src1, clamp),
    {ExpSign, Src3} =
        case ExpMagnitude of
            0 -> {0, Src2};
            _ -> draw(2, Src2)
        end,
    {Bits, Src4} = draw(53, Src3),
    {Fraction, Src5} = draw(1 bsl Bits, Src4, clamp),
    Exp =
        case ExpSign of
            0 -> ExpMagnitude;
            1 -> -ExpMagnitude
        end,
    <<Float/float>> = <<0:1, (Exp + 1023):11, (Fraction bsl (52 - Bits)):52>>,
    {Float, Src5}.

%% The float with the sign bit of `Abs` set when `Sign` is 1 (so -0.0 exists).
with_sign(Abs, Sign) ->
    <<_:1, Rest:63>> = <<Abs/float>>,
    <<Float/float>> = <<Sign:1, Rest:63>>,
    Float.

%% The offsets at which the pairs before the one `C` falls in start.
earlier_starts(C, Pairs) -> earlier_starts(C, Pairs, 0).

earlier_starts(C, [{W, _} | Pairs], Start) when C >= Start + W ->
    [Start | earlier_starts(C, Pairs, Start + W)];
earlier_starts(_C, _Pairs, _Start) ->
    [].

pick_weighted(C, [{W, G} | _]) when C < W -> G;
pick_weighted(C, [{W, _} | Pairs]) -> pick_weighted(C - W, Pairs).

%% Magnitude, then sign (0 positive) when both signs are allowed.
signed(0, _PosOk, _NegOk, Src) ->
    {0, Src};
signed(M, true, true, Src0) ->
    {Sign, Src1} = draw(2, Src0),
    {
        case Sign of
            0 -> M;
            1 -> -M
        end,
        Src1
    };
signed(M, true, false, Src) ->
    {M, Src};
signed(M, false, true, Src) ->
    {-M, Src}.

gen_list(_G, _Min, Max, N, Acc, Src) when N >= Max ->
    {lists:reverse(Acc), Src};
gen_list(G, Min, Max, N, Acc, Src0) when N < Min ->
    {V, Src1} = gen(G, Src0),
    gen_list(G, Min, Max, N + 1, [V | Acc], Src1);
gen_list(G, Min, Max, N, Acc, #src{pos = Start} = Src0) ->
    case draw(?LIST_FLAG_BOUND, Src0) of
        {0, Src1} ->
            {lists:reverse(Acc), Src1};
        {_, Src1} ->
            {V, #src{pos = End, spans = Spans} = Src2} = gen(G, Src1),
            %% The element's span starts at its flag, so deleting the span
            %% deletes the element.
            Src3 = Src2#src{spans = [{Start, End} | Spans]},
            gen_list(G, Min, Max, N + 1, [V | Acc], Src3)
    end.

gen_filter(_G, _P, 0, Src) ->
    throw({?STOP, Src, {discard, filter}});
gen_filter(G, P, Attempts, Src0) ->
    {V, Src1} = gen(G, Src0),
    case call_user(P, V, Src1) of
        true ->
            {V, Src1};
        false ->
            gen_filter(G, P, Attempts - 1, Src1);
        Other ->
            stop_raising(
                Src1, beamtalk_condition:not_boolean('Arbitrary', 'filter:', Other)
            )
    end.

%% Call a block that must answer an Arbitrary (`bind:`, `recursive:base:`).
call_generator(F, V, Selector, Src) ->
    Result = call_user(F, V, Src),
    case is_arbitrary(Result) of
        true -> Result;
        false -> not_a_generator(Result, Selector, Src)
    end.

-spec not_a_generator(term(), atom(), term()) -> no_return().
not_a_generator(Other, Selector, Src) ->
    Error = beamtalk_error:bad_value(
        'Arbitrary',
        Selector,
        "The block must answer an Arbitrary, got ~ts",
        [beamtalk_primitive:class_of(Other)],
        Other
    ),
    stop_raising(Src, beamtalk_exception_handler:wrap(Error)).

%% End the case with `Exception`, as for an error of the user's own block.
-spec stop_raising(term(), map()) -> no_return().
stop_raising(Src, Exception) ->
    try
        error(Exception)
    catch
        Class:Reason:Stack -> throw({?STOP, Src, {raised, Class, Reason, Stack}})
    end.

call_user(F, V, Src) ->
    try
        F(V)
    catch
        throw:{?STOP, _, _} = Stop -> throw(Stop);
        Class:Reason:Stack -> throw({?STOP, Src, {raised, Class, Reason, Stack}})
    end.

%%% ============================================================================
%%% Evaluation
%%% ============================================================================

-doc """
Evaluate a property once, in the calling process: generate a value from
`Source`, then call `Check` on it. The outcome is `pass`, `{discard, Reason}`
(the choices make no value, or the check called `assume(false)`), or
`{fail, Failure}`: the check (or a user block in the generator) raised, or the
check answered `false`. Any other answer passes.

A caller that isolates evaluations passes its own function with this contract
as the `evaluate` option of `check/3`.
""".
-spec evaluate(arbitrary(), fun((term()) -> term()), source()) -> evaluation().
evaluate(G, Check, Source0) ->
    evaluate(G, Check, Source0, fun(_Generated) -> ok end).

-doc """
Like `evaluate/3`. `Generated` is called once with the evaluation so far (its
choices, spans and value, outcome `pass`) after the value is made and before
`Check` runs, so a caller that kills a hung check still knows the choices.
""".
-spec evaluate(arbitrary(), fun((term()) -> term()), source(), fun((evaluation()) -> term())) ->
    evaluation().
evaluate(G, Check, Source0, Generated) ->
    case try_gen(G, Source0) of
        {generated, Value, Source} ->
            Generated(evaluation(pass, Source, Value)),
            Outcome =
                try Check(Value) of
                    false -> {fail, #{kind => false, error => false, where => undefined}};
                    _ -> pass
                catch
                    throw:?ASSUME -> {discard, assume};
                    Class:Reason:Stack -> {fail, raised(Class, Reason, Stack)}
                end,
            evaluation(Outcome, Source, Value);
        {stopped, {discard, Reason}, Source} ->
            no_value(evaluation({discard, Reason}, Source, undefined));
        {stopped, {raised, Class, Reason, Stack}, Source} ->
            no_value(evaluation({fail, raised(Class, Reason, Stack)}, Source, undefined))
    end.

-doc """
Like `evaluate/3`, in a fresh worker process that is monitored and killed when
the evaluation ends, however it ends (BT-6452, ADR 0163 decision 2). A process
the case linked to the worker gets the exit signal, and so does the worker's
registered name and process dictionary. The call returns only once the worker is
gone.

The worker and all it starts carry a mark as their group leader
(`beamtalk_property_cleanup`), made for this one evaluation: it is `case_mark` in
the answer, and `after_case/2` releases it. The cases of a property share one
(`evaluate_isolated/5`), because a release scans all processes of the node.

An evaluation still running after `LimitMs` is killed and fails as `timeout`:
the failure's `kind` is `timeout`, with the limit in `limit_ms` and `phase` (`check`
or `generate`). A hang in the check keeps the choices generated before it, so the
failure has a replay token. A hang in generation has no choices (`phase` is
`generate`) and its token does not reproduce it.
A worker that dies without answering (an exit signal from a linked process)
fails as a raise of that exit.
""".
-spec evaluate_isolated(arbitrary(), fun((term()) -> term()), source(), pos_integer()) ->
    evaluation().
evaluate_isolated(G, Check, Source, LimitMs) ->
    Mark = beamtalk_property_cleanup:new_mark(),
    (evaluate_isolated(G, Check, Source, LimitMs, Mark))#{case_mark => Mark}.

%% Every process the case starts inherits the group leader `Mark`, which is how
%% they are known when it has ended (BT-6930).
-spec evaluate_isolated(
    arbitrary(), fun((term()) -> term()), source(), pos_integer(), Mark :: pid()
) -> evaluation().
evaluate_isolated(G, Check, Source0, LimitMs, Mark) when is_integer(LimitMs), LimitMs > 0 ->
    Parent = self(),
    Ref = make_ref(),
    Notify = fun(Partial) -> Parent ! {Ref, generated, Partial} end,
    Case = beamtalk_refactor_support:keep_save_mark(fun() ->
        evaluate(G, Check, Source0, Notify)
    end),
    {Worker, Mon} = spawn_monitor(fun() ->
        true = group_leader(Mark, self()),
        %% The watcher starts before any user code, so there is no gap in which
        %% a killed caller leaves the worker running (BT-5189): a test killed at
        %% its own deadline leaves no hung worker behind.
        Self = self(),
        _ = spawn(fun() -> beamtalk_test_case:kill_with_runner(Parent, Self) end),
        %% The limit counts from here: on a busy machine the worker can wait
        %% longer than that for its first turn, and has then hung nowhere.
        Parent ! {Ref, started},
        Parent ! {Ref, done, Case()},
        %% Wait to be killed rather than exit: a normal exit would not take the
        %% processes the case linked to the worker down with it.
        receive
            {Ref, never} -> ok
        end
    end),
    {Evaluation, State} = await_worker(Ref, Worker, Mon, not_started, LimitMs, undefined),
    case stop_worker(Ref, Worker, Mon, State) of
        %% A result sent as the limit expired beats a timeout (as in
        %% `beamtalk_test_case:run_test_method/5`).
        {late, Late} when State =:= timeout -> Late;
        _ -> Evaluation
    end.

await_worker(Ref, Worker, Mon, Deadline, LimitMs, Partial) ->
    Left =
        case Deadline of
            not_started -> infinity;
            _ -> max(0, Deadline - erlang:monotonic_time(millisecond))
        end,
    receive
        {Ref, started} ->
            Started = erlang:monotonic_time(millisecond),
            await_worker(Ref, Worker, Mon, Started + LimitMs, LimitMs, Partial);
        {Ref, generated, Generated} ->
            await_worker(Ref, Worker, Mon, Deadline, LimitMs, Generated);
        {Ref, done, Done} ->
            {Done, running};
        {'DOWN', Mon, process, Worker, Reason} ->
            %% The answer may have been sent just before the exit signal.
            receive
                {Ref, done, Done} -> {Done, down}
            after 0 ->
                {interrupted({fail, raised(exit, Reason, [])}, Partial), down}
            end
    after Left ->
        %% No `Generated` yet: the hang is in generation, and there are no choices.
        Phase =
            case Partial of
                undefined -> generate;
                _ -> check
            end,
        Failure = #{
            kind => timeout,
            error => timeout,
            where => undefined,
            limit_ms => LimitMs,
            phase => Phase
        },
        {interrupted({fail, Failure}, Partial), timeout}
    end.

%% An evaluation the worker did not finish: the choices it generated, if it got
%% that far, else none.
interrupted(Outcome, undefined) ->
    no_value(evaluation(Outcome, #src{mode = {replay, {}}}, undefined));
interrupted(Outcome, Partial) ->
    Partial#{outcome => Outcome}.

%% Kill the worker and wait for its DOWN, so that what it registered or linked
%% is gone before the next evaluation, then drop what it sent.
stop_worker(Ref, Worker, Mon, State) ->
    exit(Worker, kill),
    case State of
        down ->
            ok;
        _ ->
            receive
                {'DOWN', Mon, process, Worker, _} -> ok
            end
    end,
    Late =
        receive
            {Ref, done, Done} -> {late, Done}
        after 0 -> none
        end,
    flush(Ref),
    Late.

flush(Ref) ->
    receive
        {Ref, _, _} -> flush(Ref)
    after 0 -> ok
    end.

evaluation(Outcome, Source, Value) ->
    #{
        outcome => Outcome,
        choices => source_choices(Source),
        spans => source_spans(Source),
        alternatives => Source#src.alternatives,
        value => Value,
        has_value => true
    }.

%% The evaluation of a case that made no value (`value` is a placeholder, and a
%% generator may itself make the atom `undefined`, so `has_value` says which).
no_value(Evaluation) ->
    Evaluation#{has_value => false}.

-doc """
Inside a check: discard this case, not fail it, unless `Bool` is `true`.
Only `evaluate/3` (and a caller-supplied evaluator) catches the discard.
""".
-spec assume(term()) -> ok.
assume(true) -> ok;
assume(_) -> throw(?ASSUME).

raised(Class, Reason, Stack) ->
    #{
        kind => raised,
        error => error_kind(Class, Reason),
        where => raising_method(Stack),
        class => Class,
        reason => Reason,
        stacktrace => Stack
    }.

%% The `#beamtalk_error{}` kind, or the Erlang class and the reason's head.
error_kind(_Class, #{error := Error}) when is_tuple(Error), element(1, Error) =:= beamtalk_error ->
    element(2, Error);
error_kind(_Class, Error) when is_tuple(Error), element(1, Error) =:= beamtalk_error ->
    element(2, Error);
error_kind(Class, Reason) when is_tuple(Reason), tuple_size(Reason) > 0 ->
    {Class, element(1, Reason)};
error_kind(Class, Reason) when is_map(Reason) ->
    {Class, map};
error_kind(Class, Reason) ->
    {Class, Reason}.

%% The first frame outside the raising machinery: the method that raised. The
%% FFI proxy is machinery too: a stdlib method whose body calls its native
%% module (`assert:equals:`, say) raises through it.
raising_method(Stack) ->
    Frames = [
        {M, F, arity(A)}
     || {M, F, A, _} <- Stack,
        not lists:member(M, [
            erlang, beamtalk_error, beamtalk_exception_handler, beamtalk_erlang_proxy, ?MODULE
        ])
    ],
    case Frames of
        [Frame | _] -> Frame;
        [] -> undefined
    end.

arity(A) when is_integer(A) -> A;
arity(Args) when is_list(Args) -> length(Args).

-doc """
A failure's identity for the same-failure rule: the outcome kind, the error
kind and the raising method. A shrink is kept only if its signature is equal.
""".
-spec signature(failure()) -> {atom(), term(), term()}.
signature(#{kind := timeout, phase := Phase, where := Where}) ->
    %% A hang in the check must not shrink into a hang in generation.
    {timeout, Phase, Where};
signature(#{kind := Kind, error := Error, where := Where}) ->
    {Kind, Error, Where}.

%%% ============================================================================
%%% Properties
%%% ============================================================================

-doc "Shrinking's default time budget, in ms.".
-spec default_max_shrink_ms() -> pos_integer().
default_max_shrink_ms() -> ?DEFAULT_MAX_SHRINK_MS.

-doc """
Run a property: cases `1..` until `cases` cases pass, the first failure (then
shrunk), or the discard limit. Options (all optional):

- `name`: `{Class, Selector, K}` (default `{<<"Property">>, <<"check">>, 1}`)
- `base_seed`: the run's base seed (default 0)
- `cases`: the number of passing cases wanted (default 100)
- `spans`: run the span pass (default `true`)
- `max_evaluations`: shrinking's evaluation budget (default 20,000)
- `max_shrink_ms`: shrinking's time budget (default 10,000)
- `deadline`: a `erlang:monotonic_time(millisecond)` the property must end by;
  shrinking stops 1 s before it (`undefined`: no deadline)
- `evaluate`: a function with `evaluate/3`'s contract (default `evaluate/3`, or
  `evaluate_isolated/5` with `case_limit_ms`). Its evaluations carry
  `has_value` (default `true`): `false` when the case made no value
- `case_limit_ms`: run every evaluation in its own worker with this deadline
- `ensure`: a function (or `undefined`) called with the generated value after every evaluation
  (the original, every shrink evaluation; a case that was discarded or failed
  too), in the calling process, once the worker is gone. An evaluation that made
  no value is not torn down. If it raises, shrinking stops and the answer is
  `#{result => ensure_failed, ensure => #{class, reason, stacktrace, value}}`
- `on_event`: called with `{case_start, I}`, `{failed, I, Evaluation}` and
  `{shrunk, Steps, Evaluation}`

Answers a map with `result` (`passed`, `gave_up` or `failed`), `cases`
(passing cases), `attempts` and `discards` (per reason). A failure adds
`failing_case`, `original` and `shrunk` (evaluations), `token`, and `shrink`
(`evaluations`, `steps`, `stopped` (`fixpoint` or `limit`) and `ms`).
""".
-spec check(arbitrary(), fun((term()) -> term()), map()) -> map().
check(G, Check, Opts) ->
    with_mark(Opts, fun(Mark) -> check(G, Check, Opts, Mark) end).

%% One mark for all cases of a property that runs them in workers (BT-7468).
with_mark(#{evaluate := _}, Fun) ->
    Fun(none);
with_mark(#{case_limit_ms := _}, Fun) ->
    Mark = beamtalk_property_cleanup:new_mark(),
    try
        Fun(Mark)
    after
        beamtalk_property_cleanup:release(Mark)
    end;
with_mark(_Opts, Fun) ->
    Fun(none).

check(G, Check, Opts, Mark) ->
    Ctx = #{
        name => maps:get(name, Opts, {<<"Property">>, <<"check">>, 1}),
        gen => G,
        check => Check,
        base => maps:get(base_seed, Opts, 0),
        cases => maps:get(cases, Opts, 100),
        evaluate => with_after_case(evaluator(Opts, Mark), maps:get(ensure, Opts, undefined), Mark),
        on_event => maps:get(on_event, Opts, fun(_) -> ok end),
        opts => Opts
    },
    try
        run_cases(Ctx, 1, 0, #{})
    catch
        throw:{?ENSURE_FAILED, Ensure} -> #{result => ensure_failed, ensure => Ensure}
    end.

evaluator(#{evaluate := Eval}, _Mark) ->
    Eval;
evaluator(#{case_limit_ms := LimitMs}, Mark) ->
    fun(G, Check, Source) -> evaluate_isolated(G, Check, Source, LimitMs, Mark) end;
evaluator(_Opts, _Mark) ->
    fun evaluate/3.

with_after_case(Eval, Ensure, Mark) ->
    fun(G, Check, Source) ->
        Evaluation = Eval(G, Check, Source),
        try
            after_case(Evaluation, Ensure)
        catch
            Class:Reason:Stack ->
                throw(
                    {?ENSURE_FAILED, #{
                        class => Class,
                        reason => Reason,
                        stacktrace => Stack,
                        value => maps:get(value, Evaluation)
                    }}
                )
        after
            Mark =:= none orelse beamtalk_property_cleanup:stop_named(Mark)
        end,
        Evaluation
    end.

-doc """
The teardown of one case, once its worker is gone: run `Ensure` on the value the
case made, if it made one, then, if the case has a mark of its own, stop the named
actors it left behind (`beamtalk_property_cleanup`, BT-6930). `ensure:` runs first,
so that it still finds them. An exception of `Ensure` passes through, after the
actors are stopped.
""".
-spec after_case(evaluation(), fun((term()) -> term()) | undefined) -> ok.
after_case(Evaluation, Ensure) ->
    try
        case {Ensure, maps:get(has_value, Evaluation, true)} of
            {undefined, _} ->
                ok;
            {_, false} ->
                ok;
            {_, true} ->
                _ = Ensure(maps:get(value, Evaluation)),
                ok
        end
    after
        case Evaluation of
            #{case_mark := Mark} -> beamtalk_property_cleanup:release(Mark);
            _ -> ok
        end
    end.

run_cases(#{cases := Cases}, I, Passed, Discards) when Passed >= Cases ->
    summary(passed, I - 1, Passed, Discards);
run_cases(Ctx, I, Passed, Discards) ->
    case give_up(I - 1, Passed, Discards) of
        true ->
            summary(gave_up, I - 1, Passed, Discards);
        false ->
            #{gen := G, check := Check, base := Base, evaluate := Eval, on_event := OnEvent} = Ctx,
            {C, S, K} = maps:get(name, Ctx),
            OnEvent({case_start, I}),
            Evaluation = Eval(G, Check, fresh_source(case_seed(Base, C, S, K, I))),
            case maps:get(outcome, Evaluation) of
                pass ->
                    run_cases(Ctx, I + 1, Passed + 1, Discards);
                {discard, Reason} ->
                    Discards1 = maps:update_with(Reason, fun(N) -> N + 1 end, 1, Discards),
                    run_cases(Ctx, I + 1, Passed, Discards1);
                {fail, _} ->
                    OnEvent({failed, I, Evaluation}),
                    failed(Ctx, I, Passed, Discards, Evaluation)
            end
    end.

give_up(Attempts, Passed, Discards) ->
    Discarded = lists:sum(maps:values(Discards)),
    Attempts >= ?DISCARD_MIN_ATTEMPTS andalso Discarded > ?DISCARD_RATIO * Passed.

summary(Result, Attempts, Passed, Discards) ->
    #{result => Result, cases => Passed, attempts => Attempts, discards => Discards}.

failed(
    #{name := Name, gen := G, check := Check, evaluate := Eval, on_event := OnEvent, opts := Opts},
    I,
    Passed,
    Discards,
    Original
) ->
    Start = erlang:monotonic_time(millisecond),
    {Shrunk, Stats} = shrink(Original, shrinker_opts(G, Check, Eval, OnEvent, Opts, Start)),
    #{
        result => failed,
        failing_case => I,
        cases => Passed,
        attempts => I,
        discards => Discards,
        original => Original,
        shrunk => Shrunk,
        token => encode_token(Name, maps:get(choices, Shrunk)),
        shrink => Stats#{ms => erlang:monotonic_time(millisecond) - Start}
    }.

shrinker_opts(G, Check, Eval, OnEvent, Opts, Start) ->
    Limit0 = Start + maps:get(max_shrink_ms, Opts, ?DEFAULT_MAX_SHRINK_MS),
    Limit =
        case maps:get(deadline, Opts, undefined) of
            undefined -> Limit0;
            Deadline -> min(Limit0, Deadline - ?DEADLINE_MARGIN_MS)
        end,
    #{
        run => fun(Choices) -> Eval(G, Check, replay_source(Choices)) end,
        spans => maps:get(spans, Opts, true),
        max_evaluations => maps:get(max_evaluations, Opts, ?DEFAULT_MAX_EVALUATIONS),
        limit_ms => Limit,
        on_shrunk => fun(Steps, E) -> OnEvent({shrunk, Steps, E}) end
    }.

-doc "Evaluate the property once on a recorded choice sequence.".
-spec replay(arbitrary(), fun((term()) -> term()), choices()) -> evaluation().
replay(G, Check, Choices) ->
    evaluate(G, Check, replay_source(Choices)).

-doc """
`N` values of `G`, the same for the same `Seed`. Value `I` comes from the case
seed of `?SAMPLE_SEED_CLASS>>sample:seed:#1`, case `I`; a discarded draw moves on to the
next case, at most `10 * N + 50` cases in all.
""".
-spec sample(arbitrary(), non_neg_integer(), non_neg_integer()) -> [term()].
sample(G, N, Seed) when is_integer(N), N >= 0, is_integer(Seed), Seed >= 0, Seed =< ?M64 ->
    sample(G, N, Seed, 1, (?DISCARD_RATIO * N) + ?DISCARD_MIN_ATTEMPTS, []);
sample(_G, N, Seed) when is_integer(N), is_integer(Seed) ->
    Error = beamtalk_error:new_fmt(
        invalid_argument,
        'Arbitrary',
        'sample:seed:',
        "The count must not be negative and the seed must be in 0..2^64-1, got ~B and ~B",
        [N, Seed]
    ),
    beamtalk_error:raise(Error);
sample(_G, N, Seed) when is_integer(N) ->
    beamtalk_error:raise_arg_type('Arbitrary', 'sample:seed:', 2, seed, 'Integer', Seed);
sample(_G, N, _Seed) ->
    beamtalk_error:raise_arg_type('Arbitrary', 'sample:seed:', 1, count, 'Integer', N).

sample(_G, 0, _Seed, _I, _Left, Acc) ->
    lists:reverse(Acc);
sample(_G, _N, _Seed, _I, 0, _Acc) ->
    beamtalk_error:raise(
        beamtalk_error:new_fmt(
            invalid_argument,
            'Arbitrary',
            'sample:seed:',
            "The generator discarded too many draws: a filter: rejects too often",
            []
        )
    );
sample(G, N, Seed, I, Left, Acc) ->
    case generate(G, fresh_source(case_seed(Seed, ?SAMPLE_SEED_CLASS, <<"sample:seed:">>, 1, I))) of
        {ok, V, _} -> sample(G, N - 1, Seed, I + 1, Left - 1, [V | Acc]);
        {discard, _, _} -> sample(G, N, Seed, I + 1, Left - 1, Acc)
    end.

%%% ============================================================================
%%% Shrinker
%%% ============================================================================

-doc """
Shrink from a recorded choice sequence that fails, as `check/3` does after its
first failure, with the same shrinking options. Answers `{Shrunk, Stats}`.
Raises `badarg` if the sequence does not fail.
""".
-spec shrink_choices(arbitrary(), fun((term()) -> term()), choices(), map()) ->
    {evaluation(), map()}.
shrink_choices(G, Check, Choices, Opts) ->
    case replay(G, Check, Choices) of
        #{outcome := {fail, _}} = Original ->
            Start = erlang:monotonic_time(millisecond),
            Sh = shrinker_opts(G, Check, fun evaluate/3, fun(_) -> ok end, Opts, Start),
            shrink(Original, Sh);
        _ ->
            erlang:error(badarg)
    end.

-record(sh, {
    run :: fun((choices()) -> evaluation()),
    signature :: term(),
    best :: evaluation(),
    use_spans :: boolean(),
    max_evaluations :: non_neg_integer(),
    limit_ms :: integer(),
    on_shrunk :: fun((non_neg_integer(), evaluation()) -> term()),
    evaluations = 0 :: non_neg_integer(),
    steps = 0 :: non_neg_integer(),
    %% Candidates already evaluated: evaluation is deterministic, so a
    %% candidate is never run twice.
    seen = #{} :: #{choices() => true}
}).

shrink(#{outcome := {fail, Failure}} = Original, Opts) ->
    St0 = #sh{
        run = maps:get(run, Opts),
        signature = signature(Failure),
        best = Original,
        use_spans = maps:get(spans, Opts),
        max_evaluations = maps:get(max_evaluations, Opts),
        limit_ms = maps:get(limit_ms, Opts),
        on_shrunk = maps:get(on_shrunk, Opts)
    },
    St = shrink_loop(St0),
    Stopped =
        case exhausted(St) of
            true -> limit;
            false -> fixpoint
        end,
    {St#sh.best, #{evaluations => St#sh.evaluations, steps => St#sh.steps, stopped => Stopped}}.

shrink_loop(St0) ->
    Before = best(St0),
    Passes =
        [fun pass_spans/1 || St0#sh.use_spans] ++
            [
                fun pass_delete/1,
                fun pass_zero/1,
                fun pass_minimise/1,
                fun pass_decrement/1,
                fun pass_sort/1,
                fun pass_lower_equal/1
            ] ++
            [fun pass_reorder/1 || St0#sh.use_spans] ++
            [fun pass_switch/1],
    St = lists:foldl(
        fun(Pass, S) ->
            case exhausted(S) of
                true -> S;
                false -> Pass(S)
            end
        end,
        St0,
        Passes
    ),
    case best(St) =:= Before orelse exhausted(St) of
        true -> St;
        false -> shrink_loop(St)
    end.

best(#sh{best = #{choices := C}}) -> C.

exhausted(#sh{evaluations = E, max_evaluations = Max, limit_ms = Limit}) ->
    E >= Max orelse erlang:monotonic_time(millisecond) >= Limit.

-doc "Shortlex order: shorter first, then lexicographic.".
-spec shortlex_lt(choices(), choices()) -> boolean().
shortlex_lt(A, B) ->
    LA = length(A),
    LB = length(B),
    LA < LB orelse (LA =:= LB andalso A < B).

%% Try a candidate. Answers {Accepted, St1}.
try_candidate(Cand, St) ->
    case
        exhausted(St) orelse
            not shortlex_lt(Cand, best(St)) orelse
            maps:is_key(Cand, St#sh.seen)
    of
        true ->
            {false, St};
        false ->
            St1 = St#sh{evaluations = St#sh.evaluations + 1, seen = (St#sh.seen)#{Cand => true}},
            Evaluation = (St#sh.run)(Cand),
            case Evaluation of
                #{outcome := {fail, Failure}, choices := Consumed} ->
                    case
                        signature(Failure) =:= St#sh.signature andalso
                            shortlex_lt(Consumed, best(St1))
                    of
                        true ->
                            Steps = St1#sh.steps + 1,
                            (St1#sh.on_shrunk)(Steps, Evaluation),
                            {true, St1#sh{best = Evaluation, steps = Steps}};
                        false ->
                            {false, St1}
                    end;
                _ ->
                    {false, St1}
            end
    end.

try_candidate_(Cand, St) ->
    element(2, try_candidate(Cand, St)).

%% Each block pass walks positions from the end towards the start, so an
%% accepted edit leaves the positions still to visit in place.

%% Pass 1: delete a block of K choices.
pass_delete(St) ->
    block_pass([8, 4, 2, 1], fun(B, I, K) -> {ok, delete(B, I, K)} end, St).

%% Pass 2: set a block of K choices to zero.
pass_zero(St) ->
    block_pass(
        [8, 4, 2, 1],
        fun(B, I, K) ->
            case lists:all(fun(X) -> X =:= 0 end, lists:sublist(B, I + 1, K)) of
                true -> skip;
                false -> {ok, replace(B, I, lists:duplicate(K, 0))}
            end
        end,
        St
    ).

%% Pass 5: sort a block of K choices.
pass_sort(St) ->
    block_pass(
        [8, 4, 2],
        fun(B, I, K) ->
            Block = lists:sublist(B, I + 1, K),
            case lists:sort(Block) of
                Block -> skip;
                Sorted -> {ok, replace(B, I, Sorted)}
            end
        end,
        St
    ).

block_pass(Sizes, Edit, St) ->
    block_pass(Sizes, fun(K) -> K end, Edit, St).

%% For each size K, walk a window of `Width(K)` choices down the sequence and
%% try `Edit(B, I, K)` at each position.
block_pass(Sizes, Width, Edit, St0) ->
    lists:foldl(
        fun(K, St) ->
            W = Width(K),
            walk_down(
                W,
                fun(I, S) ->
                    B = best(S),
                    case I + W =< length(B) andalso Edit(B, I, K) of
                        {ok, Cand} -> try_candidate_(Cand, S);
                        _ -> S
                    end
                end,
                St
            )
        end,
        St0,
        Sizes
    ).

%% Visit the positions of a `Width`-choice window from the last towards 0, until
%% the budget is spent. An accepted edit may shorten the best sequence, so the
%% next position is never past its new end.
walk_down(Width, Visit, St) ->
    walk_down(length(best(St)) - Width, Width, Visit, St).

walk_down(I, _Width, _Visit, St) when I < 0 ->
    St;
walk_down(I, Width, Visit, St) ->
    St1 = Visit(I, St),
    case exhausted(St1) of
        true -> St1;
        false -> walk_down(min(I - 1, length(best(St1)) - Width), Width, Visit, St1)
    end.

%% Pass 3: minimise each choice by binary search towards 0 (0 first).
pass_minimise(St) ->
    walk_down(
        1,
        fun(I, S) ->
            B = best(S),
            case I < length(B) andalso lists:nth(I + 1, B) of
                V when is_integer(V), V > 0 ->
                    lower(
                        fun(B1, _Hi, To) -> set(B1, I, To) end,
                        fun(B1, Hi) -> I < length(B1) andalso lists:nth(I + 1, B1) =:= Hi end,
                        V,
                        S
                    );
                _ ->
                    S
            end
        end,
        St
    ).

%% Lower a value V of the best sequence towards 0: try 0, then a binary search.
%% `Cand(B, Hi, To)` moves the value, now `Hi` in `B`, to `To`; `Holds(B, Hi)`
%% says whether `B` still has it (an accepted edit elsewhere may have moved it).
lower(Cand, Holds, V, St) ->
    case try_candidate(Cand(best(St), V, 0), St) of
        {true, S} -> S;
        {false, S} -> bisect(Cand, Holds, 0, V, S)
    end.

%% Lo is not known to fail; Hi is the value now.
bisect(_Cand, _Holds, Lo, Hi, St) when Lo + 1 >= Hi ->
    St;
bisect(Cand, Holds, Lo, Hi, St) ->
    B = best(St),
    case Holds(B, Hi) of
        false ->
            St;
        true ->
            Mid = (Lo + Hi) div 2,
            case try_candidate(Cand(B, Hi, Mid), St) of
                {true, St1} -> bisect(Cand, Holds, Lo, Mid, St1);
                {false, St1} -> bisect(Cand, Holds, Mid, Hi, St1)
            end
    end.

%% Pass 4: decrement a choice and delete the K choices after it (the
%% "shorter list" move).
pass_decrement(St) ->
    block_pass(
        [8, 4, 2, 1],
        fun(_K) -> 1 end,
        fun(B, I, K) ->
            case lists:nth(I + 1, B) of
                V when V > 0 -> {ok, delete(set(B, I, V - 1), I + 1, K)};
                _ -> skip
            end
        end,
        St
    ).

%% The span pass: delete each whole span, largest first; then zero each.
%% After an accepted edit the spans are those of the new best sequence.
pass_spans(St0) ->
    St1 = span_edits(fun(S, E, B) -> delete(B, S, E - S) end, St0),
    span_edits(fun(S, E, B) -> replace(B, S, lists:duplicate(E - S, 0)) end, St1).

span_edits(Edit, St) ->
    #{spans := Spans, choices := B} = St#sh.best,
    Ordered = lists:usort(fun({S1, E1}, {S2, E2}) -> {E2 - S2, S1} =< {E1 - S1, S2} end, Spans),
    span_edits(Edit, [{S, E} || {S, E} <- Ordered, E =< length(B)], B, St).

span_edits(_Edit, [], _B, St) ->
    St;
span_edits(Edit, [{S, E} | Rest], B, St) ->
    case try_candidate(Edit(S, E, B), St) of
        {_, St1} ->
            case {exhausted(St1), best(St1) =:= B} of
                {true, _} -> St1;
                {false, true} -> span_edits(Edit, Rest, B, St1);
                {false, false} -> span_edits(Edit, St1)
            end
    end.

%% Lower equal choices together: for each non-zero value that occurs more than
%% once, move every occurrence to the same smaller value (0 first, then a
%% binary search), so a property that needs two equal values can still shrink.
pass_lower_equal(St) ->
    lower_equal(lists:reverse(repeated_values(best(St))), St).

repeated_values(B) ->
    Counts = lists:foldl(fun(V, M) -> maps:update_with(V, fun(N) -> N + 1 end, 1, M) end, #{}, B),
    lists:sort([V || V := N <- Counts, V > 0, N >= 2]).

lower_equal([], St) ->
    St;
lower_equal([V | Rest], St) ->
    St1 = lower(
        fun set_equal/3, fun(B, Hi) -> length([X || X <- B, X =:= Hi]) >= 2 end, V, St
    ),
    case exhausted(St1) of
        true -> St1;
        false -> lower_equal(Rest, St1)
    end.

set_equal(B, From, To) ->
    [
        case X of
            From -> To;
            _ -> X
        end
     || X <- B
    ].

%% Reorder sibling spans: spans with the same parent span that follow one
%% another (a list's elements, a tuple's components) are put in the order that
%% makes the sequence smallest; failing that, each pair is swapped. The edit
%% keeps the sequence's length, so only lexicographically smaller orders are
%% tried.
pass_reorder(St) ->
    reorder_groups(sibling_groups(St#sh.best), St).

reorder_groups([], St) ->
    St;
reorder_groups([Group | Rest], St) ->
    B = best(St),
    Segments = [lists:sublist(B, S + 1, E - S) || {S, E} <- Group],
    {S0, _} = hd(Group),
    {_, EN} = lists:last(Group),
    Splice = fun(Segs) -> lists:sublist(B, S0) ++ lists:append(Segs) ++ lists:nthtail(EN, B) end,
    %% The order whose concatenation is smallest: X before Y when X ++ Y is.
    Sorted = lists:sort(fun(X, Y) -> X ++ Y =< Y ++ X end, Segments),
    N = length(Segments),
    Swaps = [swap(Segments, I, J) || I <- lists:seq(1, N - 1), J <- lists:seq(I + 1, N)],
    Cands = [Cand || Segs <- [Sorted | Swaps], Cand <- [Splice(Segs)], Cand < B],
    case try_first(Cands, St) of
        {true, St1} ->
            %% The spans are those of the new best sequence: start again.
            case exhausted(St1) of
                true -> St1;
                false -> pass_reorder(St1)
            end;
        {false, St1} ->
            reorder_groups(Rest, St1)
    end.

try_first([], St) ->
    {false, St};
try_first([Cand | Rest], St) ->
    case try_candidate(Cand, St) of
        {true, St1} -> {true, St1};
        {false, St1} -> try_first(Rest, St1)
    end.

swap(L, I, J) ->
    {A, [X | Mid]} = lists:split(I - 1, L),
    {Mid1, [Y | Tail]} = lists:split(J - I - 1, Mid),
    A ++ [Y | Mid1] ++ [X | Tail].

%% Runs of two or more adjacent spans with the same parent (the smallest span
%% strictly containing them), largest run first.
sibling_groups(#{spans := Spans0, choices := B}) ->
    Spans = lists:usort([{S, E} || {S, E} <- Spans0, E =< length(B)]),
    ByParent = maps:groups_from_list(fun(Sp) -> parent(Sp, Spans) end, Spans),
    Runs = lists:append([
        adjacent_runs(lists:sort(Kids))
     || _ := Kids <- maps:iterator(ByParent, ordered)
    ]),
    lists:sort(fun(X, Y) -> length(X) >= length(Y) end, [R || R <- Runs, length(R) >= 2]).

parent({S, E} = Sp, Spans) ->
    Containing = [{E2 - S2, P} || {S2, E2} = P <- Spans, P =/= Sp, S2 =< S, E =< E2],
    case Containing of
        [] -> top;
        _ -> element(2, lists:min(Containing))
    end.

adjacent_runs([]) ->
    [];
adjacent_runs([First | Rest]) ->
    {Run, Left} = adjacent_run(Rest, [First]),
    [lists:reverse(Run) | adjacent_runs(Left)].

adjacent_run([{S, _} = Next | Rest], [{_, E} | _] = Run) when S =:= E ->
    adjacent_run(Rest, [Next | Run]);
adjacent_run(Rest, Run) ->
    {Run, Rest}.

%% Switch a `one_of/1` to an earlier alternative: lower its index and zero (or
%% delete) the choices the alternative drew. Lowering the index alone makes
%% the earlier alternative read the later one's choices.
pass_switch(St) ->
    #{choices := B} = Best = St#sh.best,
    Alts = lists:sort(
        fun({S1, E1, _}, {S2, E2, _}) -> {E1 - S1, S2} >= {E2 - S2, S1} end,
        [
            A
         || {I, E, _} = A <- maps:get(alternatives, Best, []),
            E =< length(B),
            lists:nth(I + 1, B) > 0
        ]
    ),
    switch(Alts, B, St).

switch([], _B, St) ->
    St;
switch([{I, E, Draws} | Rest], B, St) ->
    V = lists:nth(I + 1, B),
    Cands = lists:append([
        [replace(B, I, [W | lists:duplicate(E - I - 1, 0)]), delete(set(B, I, W), I + 1, E - I - 1)]
     || W <- draws_below(Draws, V)
    ]),
    case try_first(Cands, St) of
        {true, St1} ->
            case exhausted(St1) of
                true -> St1;
                false -> pass_switch(St1)
            end;
        {false, St1} ->
            switch(Rest, B, St1)
    end.

draws_below(all, V) -> lists:seq(0, V - 1);
draws_below(Draws, V) -> [W || W <- Draws, W < V].

delete(L, I, K) -> lists:sublist(L, I) ++ lists:nthtail(min(length(L), I + K), L).
replace(L, I, New) ->
    lists:sublist(L, I) ++ New ++ lists:nthtail(min(length(L), I + length(New)), L).
set(L, I, V) -> replace(L, I, [V]).

%%% ============================================================================
%%% Replay token
%%% ============================================================================

-doc """
The replay token of a choice sequence: `Class>>selector#k=p1.` followed by the
choices as unsigned LEB128 varints, base64url without padding.
""".
-spec encode_token(property_name(), choices()) -> binary().
encode_token({Class, Selector, K}, Choices) when is_integer(K), K >= 1 ->
    Varints = <<<<(varint(C))/binary>> || C <- Choices>>,
    KB = integer_to_binary(K),
    Payload = base64:encode(Varints, #{mode => urlsafe, padding => false}),
    iolist_to_binary([
        name_bin(Class), <<">>">>, name_bin(Selector), <<"#">>, KB, <<"=">>, ?TOKEN_VERSION, Payload
    ]).

-doc """
Parse a replay token. Answers `{ok, {Class, Selector, K}, Choices}` or
`{error, Reason}` with `Reason` one of `malformed`, `{unknown_version, V}` or
`bad_payload`.
""".
-spec decode_token(binary()) ->
    {ok, property_name(), choices()}
    | {error, malformed | bad_payload | {unknown_version, binary()}}.
decode_token(Token) when is_binary(Token) ->
    case string:split(Token, <<"=">>, trailing) of
        [Name, Versioned] ->
            case parse_name(Name) of
                {ok, PropName} -> decode_versioned(PropName, Versioned);
                error -> {error, malformed}
            end;
        _ ->
            {error, malformed}
    end;
decode_token(_) ->
    {error, malformed}.

decode_versioned(PropName, <<"p1.", Payload/binary>>) ->
    try base64:decode(Payload, #{mode => urlsafe, padding => false}) of
        Bytes ->
            case unvarints(Bytes, []) of
                {ok, Choices} -> {ok, PropName, Choices};
                error -> {error, bad_payload}
            end
    catch
        error:_ -> {error, bad_payload}
    end;
decode_versioned(_PropName, Versioned) ->
    [Version | _] = string:split(Versioned, <<".">>),
    {error, {unknown_version, Version}}.

parse_name(Name) ->
    case string:split(Name, <<"#">>, trailing) of
        [ClassSelector, KB] ->
            case {string:split(ClassSelector, <<">>">>), safe_int(KB)} of
                {[Class, Selector], K} when
                    Class =/= <<>>, Selector =/= <<>>, is_integer(K), K >= 1
                ->
                    {ok, {Class, Selector, K}};
                _ ->
                    error
            end;
        _ ->
            error
    end.

safe_int(B) ->
    try binary_to_integer(B) of
        I -> I
    catch
        error:badarg -> error
    end.

varint(N) when N < 128 -> <<N>>;
varint(N) -> <<(128 bor (N band 127)), (varint(N bsr 7))/binary>>.

unvarints(<<>>, Acc) ->
    {ok, lists:reverse(Acc)};
unvarints(Bytes, Acc) ->
    case unvarint(Bytes, 0, 0) of
        {ok, N, Rest} -> unvarints(Rest, [N | Acc]);
        error -> error
    end.

unvarint(<<1:1, Low:7, Rest/binary>>, Shift, Acc) ->
    unvarint(Rest, Shift + 7, Acc bor (Low bsl Shift));
unvarint(<<0:1, Low:7, Rest/binary>>, Shift, Acc) ->
    {ok, Acc bor (Low bsl Shift), Rest};
unvarint(<<>>, _Shift, _Acc) ->
    error.
