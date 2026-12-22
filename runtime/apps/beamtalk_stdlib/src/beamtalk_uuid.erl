%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_uuid).

%%% **DDD Context:** Object System Context

-moduledoc """
Uuid class implementation — RFC 9562 UUIDs via `crypto`/`erlang`.

Provides class-side generators (`v4`, `v7`), parsing (`fromString:`),
validation (`isValid:`), and instance methods for conversion and comparison.

Uuid objects are represented as tagged maps:
```
#{
  '\$beamtalk_class' => 'Uuid',
  bytes => <<...>> :: <<_:128>>   %% the raw 16-byte UUID, big-endian
}
```

`bytes` must stay the map's only payload key: the 16-byte binary is the
value's entire identity — two Uuids with the same `bytes` are structurally
equal maps, so the inherited `=`/`hash` from Value (raw Erlang term
comparison / `erlang:phash2`) already do the right thing. Adding any other
key (e.g. a memoized string) would silently break that — both `=` and `hash`
would then also compare/hash the extra field. No `=:=`/`=/=`/`/=` overrides
are defined (ADR 0002: those operators are hard-lowered by the compiler to
raw term comparison regardless of any class-level method, so an override
would be dead code).
""".

-include_lib("beamtalk_runtime/include/beamtalk_sentinel_tags.hrl").

%% Class methods
-export(['v4'/0, 'v7'/0, v7After/1, fromBinary/1, fromString/1, isValid/1]).

%% Instance methods
-export(['asString'/1, 'asBinary'/1, version/1, 'printString'/1]).
-export(['<'/2]).

-type t() :: #{?BT_CLASS_TAG_KEY := 'Uuid', bytes := <<_:128>>}.
-export_type([t/0]).

%% \z (not $) anchors strictly at the end of the subject — plain $ in PCRE
%% also matches immediately before a trailing "\n", which would wrongly let
%% "<uuid>\n" (e.g. read from a file/HTTP line) parse as valid.
-define(UUID_STRING_RE, <<
    "^([0-9a-fA-F]{8})-([0-9a-fA-F]{4})-([0-9a-fA-F]{4})-"
    "([0-9a-fA-F]{4})-([0-9a-fA-F]{12})\\z"
>>).

%% The 74 bits of `rand_a` and `rand_b`, and the 48-bit millisecond time.
-define(V7_COUNTER_LIMIT, (1 bsl 74)).
-define(V7_MAX_MS, ((1 bsl 48) - 1)).

%%% ============================================================================
%%% Class Methods — Constructors
%%% ============================================================================

-doc """
Generate a random (version 4) Uuid via `crypto:strong_rand_bytes/1`.

Sets the version nibble to 4 and the variant bits to `10` per RFC 9562;
every other bit is cryptographically random.
""".
-spec 'v4'() -> t().
'v4'() ->
    <<R1:48, _:4, R2:12, _:2, R3:62>> = crypto:strong_rand_bytes(16),
    make_uuid(<<R1:48, 4:4, R2:12, 2:2, R3:62>>).

-doc """
Generate a time-ordered (version 7) Uuid.

The high 48 bits are the current Unix time in milliseconds
(`erlang:system_time(millisecond)` — BEAM's time-corrected wall clock, matching
the convention used by `beamtalk_time`), followed by the version nibble (7),
12 random bits, the variant bits (`10`), then 62 more random bits — per
RFC 9562. There is no sub-millisecond counter (RFC 9562 §6.2 "Method 1" is not
used), so ordering is only guaranteed at millisecond granularity: Uuids from
different milliseconds sort chronologically, but Uuids generated within the
same millisecond sort in an unspecified (effectively random) relative order.
""".
-spec 'v7'() -> t().
'v7'() ->
    UnixTsMs = erlang:system_time(millisecond),
    <<RandA:12, RandB:62, _:54>> = crypto:strong_rand_bytes(16),
    make_uuid(<<UnixTsMs:48, 7:4, RandA:12, 2:2, RandB:62>>).

-doc """
A version 7 Uuid that sorts after `Previous` ("Monotonic Random", RFC 9562
§6.2). `rand_a` and `rand_b` together form a 74-bit counter. A later
millisecond starts it at a random value in its lower half; otherwise the time
of `Previous` is kept and the counter goes up by a random step, moving to the
next millisecond when it runs out.
""".
-spec v7After(t()) -> t().
v7After(#{?BT_CLASS_TAG_KEY := 'Uuid', bytes := <<Ms:48, 7:4, High:12, 2:2, Low:62>>}) ->
    case erlang:system_time(millisecond) of
        Now when Now > Ms ->
            make_v7(Now, random_counter());
        _ ->
            <<Random:32>> = crypto:strong_rand_bytes(4),
            case ((High bsl 62) bor Low) + Random + 1 of
                Count when Count < ?V7_COUNTER_LIMIT ->
                    make_v7(Ms, Count);
                _ when Ms < ?V7_MAX_MS ->
                    make_v7(Ms + 1, random_counter());
                _ ->
                    raise_v7_after(<<"No version 7 Uuid sorts after `previous`">>)
            end
    end;
v7After(#{?BT_CLASS_TAG_KEY := 'Uuid'}) ->
    raise_v7_after(<<"`previous` must be a version 7 Uuid (RFC 9562)">>);
v7After(Other) ->
    beamtalk_error:raise_arg_type('Uuid class', 'v7After:', 1, previous, 'Uuid', Other).

-doc "A Uuid from its 16 raw bytes; `Result error:` for any other size.".
-spec fromBinary(binary() | beamtalk_string:t()) -> beamtalk_result:t().
fromBinary(Arg) ->
    case beamtalk_text:unwrap_or_raise(Arg, 'Uuid class', 'fromBinary:', <<"Expected a Binary">>) of
        <<_:16/binary>> = Bytes ->
            beamtalk_result:from_tagged_tuple({ok, make_uuid(Bytes)});
        Bytes ->
            Error = beamtalk_error:new(
                invalid_argument,
                'Uuid',
                'fromBinary:',
                iolist_to_binary(
                    io_lib:format("A Uuid is 16 bytes, got ~b", [byte_size(Bytes)])
                )
            ),
            beamtalk_result:from_tagged_tuple({error, Error})
    end.

-doc """
Parse the canonical `8-4-4-4-12` hyphenated hex string form.

Accepts upper- or lower-case hex digits. Returns `Result ok: uuid` on
success, `Result error:` if `Str` isn't a syntactically valid Uuid string.
""".
-spec fromString(binary() | beamtalk_string:t()) -> beamtalk_result:t().
fromString(Arg) ->
    Str = beamtalk_text:unwrap_or_raise_arg(Arg, 'Uuid class', 'fromString:', 1, str),
    case parse_uuid_string(Str) of
        {ok, Bytes} ->
            beamtalk_result:from_tagged_tuple({ok, make_uuid(Bytes)});
        error ->
            Error = beamtalk_error:new(
                parse_error,
                'Uuid',
                'fromString:',
                <<
                    "Expected canonical UUID format: "
                    "xxxxxxxx-xxxx-xxxx-xxxx-xxxxxxxxxxxx (hex digits)"
                >>
            ),
            beamtalk_result:from_tagged_tuple({error, Error})
    end.

-doc """
True if `Str` is a syntactically valid canonical Uuid string.

Checks format only (hex digits and hyphen placement) — does not require the
version/variant bits to be one this class would generate.
""".
-spec isValid(binary() | beamtalk_string:t()) -> boolean().
isValid(Arg) ->
    Str = beamtalk_text:unwrap_or_raise_arg(Arg, 'Uuid class', 'isValid:', 1, str),
    case parse_uuid_string(Str) of
        {ok, _Bytes} -> true;
        error -> false
    end.

%%% ============================================================================
%%% Instance Methods — Conversion
%%% ============================================================================

-doc "Canonical lowercase hyphenated string form.".
-spec 'asString'(t()) -> beamtalk_string:t().
'asString'(#{?BT_CLASS_TAG_KEY := 'Uuid', bytes := Bytes}) ->
    Hex = binary:encode_hex(Bytes, lowercase),
    <<A:8/binary, B:4/binary, C:4/binary, D:4/binary, E:12/binary>> = Hex,
    beamtalk_primitive:string_from_binary(
        <<A/binary, $-, B/binary, $-, C/binary, $-, D/binary, $-, E/binary>>
    ).

-doc "Raw 16-byte binary representation.".
-spec 'asBinary'(t()) -> <<_:128>>.
'asBinary'(#{?BT_CLASS_TAG_KEY := 'Uuid', bytes := Bytes}) ->
    Bytes.

-doc "The RFC 9562 version nibble (bits 48-51 of the 16-byte value).".
-spec version(t()) -> 0..15.
version(#{?BT_CLASS_TAG_KEY := 'Uuid', bytes := <<_:48, Version:4, _:76>>}) ->
    Version.

-doc "Human-readable representation: Uuid(...).".
-spec 'printString'(t()) -> beamtalk_string:t().
'printString'(Self) ->
    {beamtalk_string, Inner} = 'asString'(Self),
    beamtalk_primitive:string_from_binary(iolist_to_binary([<<"Uuid(">>, Inner, <<")">>])).

%%% ============================================================================
%%% Instance Methods — Comparison
%%% ============================================================================
%%
%% Ordering compares the raw 16-byte binary directly — Erlang's `<`/`>` on
%% binaries is byte-wise, which is equivalent to comparing the embedded
%% millisecond timestamp (and then the random tail) for v7 Uuids.

-spec '<'(t(), t()) -> boolean().
'<'(#{?BT_CLASS_TAG_KEY := 'Uuid', bytes := A}, #{?BT_CLASS_TAG_KEY := 'Uuid', bytes := B}) ->
    A < B;
'<'(_, Other) ->
    beamtalk_error:raise_arg_type('Uuid', '<', 1, other, 'Uuid', Other).

%%% ============================================================================
%%% Internal Functions
%%% ============================================================================

-spec make_v7(non_neg_integer(), non_neg_integer()) -> t().
make_v7(Ms, Count) ->
    <<High:12, Low:62>> = <<Count:74>>,
    make_uuid(<<Ms:48, 7:4, High:12, 2:2, Low:62>>).

%% A counter with its top bit clear, which leaves room to count.
-spec random_counter() -> non_neg_integer().
random_counter() ->
    <<_:7, Count:73>> = crypto:strong_rand_bytes(10),
    Count.

-spec raise_v7_after(binary()) -> no_return().
raise_v7_after(Hint) ->
    beamtalk_error:raise(beamtalk_error:new(invalid_argument, 'Uuid', 'v7After:', Hint)).

-spec make_uuid(<<_:128>>) -> t().
make_uuid(Bytes) ->
    #{?BT_CLASS_TAG_KEY => 'Uuid', bytes => Bytes}.

-spec parse_uuid_string(binary()) -> {ok, <<_:128>>} | error.
parse_uuid_string(Str) ->
    case re:run(Str, ?UUID_STRING_RE, [{capture, all_but_first, binary}]) of
        {match, Groups} ->
            Hex = iolist_to_binary(Groups),
            {ok, binary:decode_hex(Hex)};
        nomatch ->
            error
    end.
