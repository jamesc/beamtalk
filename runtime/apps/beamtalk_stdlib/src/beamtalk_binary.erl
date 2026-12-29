%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_binary).

%%% **DDD Context:** Object System Context

-moduledoc """
Binary class implementation — serialization, byte operations, and
instance methods for binary data.

Binary provides class-side methods for serializing/deserializing Erlang
terms and working with byte-level binary data, plus instance methods for
iteration, slicing, and conversion (ADR 0086 Phase 1).

## Class Methods

| Selector        | Description                                      |
|-----------------|--------------------------------------------------|
| `serialize:`    | Term → binary (via `term_to_binary/1`)            |
| `deserialize:`  | Binary → term (via `binary_to_term/2`, safe mode) |
| `fromIolist:`   | Iolist → binary                                  |
| `fromBase64:`   | Standard base64 string → Result(Binary, Error)   |
| `fromBase64Url:` | URL-safe base64 string → Result(Binary, Error)  |
| `fromHex:`      | Hex string → Result(Binary, Error)               |

## Instance Methods

| Function              | Description                                    |
|-----------------------|------------------------------------------------|
| `do/2`                | Iterate over bytes, calling block per byte     |
| `at/2`                | 1-based byte access, returns Integer           |
| `byte_at/2`           | 0-based byte access, returns Integer           |
| `part/3`              | Zero-copy slice via binary:part/3              |
| `concat/2`            | Concatenate two binaries                       |
| `split/2`             | Split at every match of a byte separator       |
| `to_bytes/1`          | Binary → list of byte integers                 |
| `fromBytes/1`        | Byte list → binary                             |
| `as_string/1`         | Validate UTF-8, return Result ok:/error:        |
| `as_string_unchecked/1` | Return binary as-is (no validation)           |
| `asStringLossy/1`     | Decode UTF-8, U+FFFD for each invalid sequence  |
| `print_string/1`      | Printable representation                       |
| `deserializeWithUsed/1` | binary_to_term with byte count             |
| `asBase64:/1`         | Standard base64 encode                         |
| `asBase64Url:/1`      | URL-safe base64 encode                         |
| `asBase64UrlUnpadded:/1` | URL-safe base64 encode, no `=` padding      |
| `asHex:/1`            | Lowercase hex encode                           |
""".

%% Class methods
-export([
    serialize/1, deserialize/1, fromIolist/1, withAll/1, fromBase64/1, fromBase64Url/1, fromHex/1
]).
-export([fromBytes/1, deserializeWithUsed/1]).

%% Instance methods (ADR 0086 Phase 1)
-export([do/2, at/2, byte_at/2, part/3, concat/2]).
-export([to_bytes/1]).
-export([as_string/1, as_string_unchecked/1, asStringLossy/1, print_string/1]).

%% Shared UTF-8 validator for native text boundaries (BT-4171)
-export([check_utf8/1]).

%% Representation (BT-4170): a `Binary` is a bare BEAM `binary()`; a `String`
%% is the tagged term `{beamtalk_string, Bin}`. `String` subclasses `Binary`,
%% so Binary methods accept a `String` self (reached via `super` sends from
%% `String`): byte-level operations unwrap the tag and work on the bytes,
%% and `as_string/1` answers `ok` with the self it was handed (valid UTF-8
%% by construction). `String`-only strictness lives in `beamtalk_string`.
-type binary_or_string() :: binary() | {beamtalk_string, binary()}.
-export_type([binary_or_string/0]).

%% Instance methods — encoding
-export([asBase64/1, asBase64Url/1, asBase64UrlUnpadded/1, asHex/1]).

%% Instance methods — byte-level substring search (BT-4190)
-export([includes_substring/2, index_of/2]).

%% Instance methods — byte-level splitting (BT-6703)
-export([split/2]).

%% Instance methods — bit size, shared with Bitstring (ADR 0141, BT-4139)
-export([bitSize/1]).

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc "Serialize any term to a binary via `erlang:term_to_binary/1`.".
-spec serialize(term()) -> binary().
serialize(Term) ->
    erlang:term_to_binary(Term).

-doc """
Deserialize a binary back to the original term.

Uses safe mode (`[safe]`) to prevent atom table exhaustion from untrusted
input. Atoms not already in the atom table will cause an error.
""".
-spec deserialize(binary_or_string()) -> term().
deserialize(Arg) ->
    Bin = beamtalk_text:unwrap_or_raise(
        Arg, 'Binary', 'deserialize:', <<"Argument must be a Binary">>
    ),
    try
        beamtalk_set:upgrade(erlang:binary_to_term(Bin, [safe]))
    catch
        error:badarg ->
            beamtalk_error:raise_type_error(
                'Binary', 'deserialize:', <<"Binary data is invalid or contains unknown atoms">>
            )
    end.

-doc """
Convert an iolist to a flat binary.

BT-4170: `String` elements unwrap before assembly, alongside the raw
binaries, byte integers and nested iolists that were always accepted.
""".
-spec fromIolist(iolist()) -> binary().
fromIolist(Iolist) ->
    iolist_bytes(Iolist, 'fromIolist:').

-doc """
`Binary class>>withAll:`: an element list (iolist rules) or a Binary/String of
bytes. Any other argument is a `type_error` naming `withAll:`, the selector the
user called (ADR 0160), not the `fromIolist:` it shares its assembly with.
""".
-spec withAll(term()) -> binary().
withAll(Elements) when is_list(Elements); is_binary(Elements) ->
    iolist_bytes(Elements, 'withAll:');
withAll({beamtalk_string, Bin}) when is_binary(Bin) ->
    Bin;
withAll(Other) ->
    beamtalk_error:raise_arg_type('Binary class', 'withAll:', 1, elements, 'List | Binary', Other).

-doc """
Decode a standard (RFC 4648 §4) base64 string. Returns a Result: `Result ok:`
with the decoded Binary, or `Result error:` on malformed base64 (wrong
padding, invalid alphabet characters, etc.).
""".
-spec fromBase64(beamtalk_string:t()) -> beamtalk_result:t().
fromBase64({beamtalk_string, Str}) when is_binary(Str) ->
    try base64:decode(Str) of
        Decoded ->
            beamtalk_result:from_tagged_tuple({ok, Decoded})
    catch
        %% base64:decode/1 signals malformed input inconsistently across
        %% cases — badarg for a bad alphabet/padding, function_clause for
        %% some too-short inputs — so this stays a catch-all rather than
        %% naming a specific reason.
        error:_ ->
            beamtalk_result:from_tagged_tuple({error, base64_decode_error('fromBase64:')})
    end.

-doc """
Decode a URL-safe (RFC 4648 §5) base64 string (`-`/`_` in place of `+`/`/`).
Returns a Result, as `fromBase64:/1`.

Accepts both padded and unpadded input (`padding => false`) — the unpadded
form is the one commonly used in JWTs (RFC 7515 §2) and PKCE challenges.
""".
-spec fromBase64Url(beamtalk_string:t()) -> beamtalk_result:t().
fromBase64Url({beamtalk_string, Str}) when is_binary(Str) ->
    try base64:decode(Str, #{mode => urlsafe, padding => false}) of
        Decoded ->
            beamtalk_result:from_tagged_tuple({ok, Decoded})
    catch
        %% Malformed input raises badarg, function_clause, or even badarith
        %% depending on exactly how it's malformed (verified empirically —
        %% not documented) — a catch-all is the only robust option.
        error:_ ->
            beamtalk_result:from_tagged_tuple({error, base64_decode_error('fromBase64Url:')})
    end.

-doc """
Decode a hexadecimal string (upper- or lower-case digits accepted). Returns
a Result: `Result error:` on odd length or non-hex-digit characters.
""".
-spec fromHex(beamtalk_string:t()) -> beamtalk_result:t().
fromHex({beamtalk_string, Str}) when is_binary(Str) ->
    try binary:decode_hex(Str) of
        Decoded ->
            beamtalk_result:from_tagged_tuple({ok, Decoded})
    catch
        error:badarg ->
            Error = beamtalk_error:new(
                parse_error,
                'Binary',
                'fromHex:',
                <<"Expected a string of hexadecimal digits (even length, 0-9/a-f/A-F)">>
            ),
            beamtalk_result:from_tagged_tuple({error, Error})
    end.

%%% ============================================================================
%%% Instance Methods (ADR 0086 Phase 1)
%%% ============================================================================

-doc """
Iterate over bytes in binary, calling Fun with each byte (Integer 0-255).

BT-4173: byte-level — a `String` self (e.g. via `super do:` from
`String`, which overrides `do:` with grapheme iteration) iterates its
bytes, the Binary semantics the super-send asked for.

A block of another arity raises the ordinary `arity_mismatch` when it is
called, as for the other collections (BT-7068). The compiler doesn't check it
here: `Binary>>do:` declares a plain `Block`.
""".
-spec do(binary() | beamtalk_string:t(), fun((non_neg_integer()) -> any())) -> nil.
do(Arg, Fun) ->
    Bin = receiver_bytes(Arg, 'do:'),
    is_function(Fun) orelse
        beamtalk_error:raise_type_error(
            'Binary', 'do:', <<"Argument must be a 1-argument block">>, #{got => Fun}
        ),
    do_loop(Bin, 0, erlang:byte_size(Bin), beamtalk_collection:block_of_arity(Fun, 1)).

do_loop(_Bin, Pos, Size, _Fun) when Pos >= Size -> nil;
do_loop(Bin, Pos, Size, Fun) ->
    Byte = binary:at(Bin, Pos),
    Fun(Byte),
    do_loop(Bin, Pos + 1, Size, Fun).

-doc """
1-based byte access. Returns Integer 0-255.

Indexing an empty Binary raises `empty_collection`, matching
`beamtalk_list:at/2`, `beamtalk_string:at/2` and `beamtalk_array:at/2`. An
index below 1 is malformed whether or not the Binary is empty, so it stays
`index_out_of_bounds`.

BT-4173: byte-level — a `String` self (e.g. via `super at:`) answers
the byte at the index, the Binary semantics the super-send asked for.
""".
-spec at(binary() | beamtalk_string:t(), pos_integer()) -> non_neg_integer().
at(Arg, Index) ->
    Bin = receiver_bytes(Arg, 'at:'),
    Size = erlang:byte_size(Bin),
    if
        Size =:= 0 andalso Index >= 1 ->
            beamtalk_error:raise(
                beamtalk_error:new(
                    empty_collection,
                    'Binary',
                    'at:',
                    <<"Binary is empty; guard with `isEmpty` before indexing">>
                )
            );
        Index < 1 orelse Index > Size ->
            Msg = io_lib:format("Index ~B is out of bounds (1..~B)", [Index, Size]),
            beamtalk_error:raise(
                beamtalk_error:new(index_out_of_bounds, 'Binary', 'at:', iolist_to_binary(Msg))
            );
        true ->
            binary:at(Bin, Index - 1)
    end.

-doc """
0-based byte access (Erlang-compatible). Returns Integer 0-255.

BT-4170: inherited unchanged by `String`, so a tagged `String` receiver
unwraps here (a `String` is a `Binary` of its UTF-8 bytes).
""".
-spec byte_at(binary_or_string(), non_neg_integer()) -> non_neg_integer().
byte_at(Arg, Index) ->
    Bin = receiver_bytes(Arg, 'byteAt:'),
    Size = erlang:byte_size(Bin),
    if
        Index < 0 orelse Index >= Size ->
            Msg =
                case Size of
                    0 ->
                        io_lib:format("Index ~B is out of bounds (empty binary)", [Index]);
                    _ ->
                        io_lib:format("Index ~B is out of bounds (0..~B)", [Index, Size - 1])
                end,
            beamtalk_error:raise(
                beamtalk_error:new(
                    index_out_of_bounds, 'Binary', 'byteAt:', iolist_to_binary(Msg)
                )
            );
        true ->
            binary:at(Bin, Index)
    end.

-doc "Zero-copy slice via `binary:part/3`. Pos and Len are 0-based.".
-spec part(binary_or_string(), non_neg_integer(), non_neg_integer()) -> binary().
part(Arg, Pos, Len) ->
    Bin = receiver_bytes(Arg, 'part:size:'),
    try
        binary:part(Bin, Pos, Len)
    catch
        error:badarg ->
            beamtalk_error:raise(
                beamtalk_error:new(
                    index_out_of_bounds,
                    'Binary',
                    'part:size:',
                    beamtalk_error:chars_to_binary(
                        io_lib:format(
                            "part(~B, ~B) is out of bounds for binary of size ~B",
                            [Pos, Len, erlang:byte_size(Bin)]
                        )
                    )
                )
            )
    end.

-doc """
Concatenate two binaries.

BT-4170: either side may be a tagged `String` (`String` is a `Binary`
of its UTF-8 bytes); the result is always a bare `Binary`. ADR 0141: an
unaligned `Bitstring` argument is a `type_error` — `Binary>>concat:` is
typed `Binary -> Binary`, so answering a Bitstring would break every
byte-level send on its result; bits are joined from the Bitstring side.
""".
-spec concat(binary_or_string(), binary_or_string()) -> binary().
concat(A, B) ->
    BytesA = receiver_bytes(A, 'concat:'),
    BytesB = beamtalk_text:unwrap_or_raise(
        B,
        'Binary',
        'concat:',
        <<"Argument must be a Binary; join a Bitstring from the Bitstring side (Bitstring>>concat:)">>
    ),
    <<BytesA/binary, BytesB/binary>>.

-doc """
Split at every match of `Separator`, on bytes (`Binary>>split:`).

The pieces are bare Binaries. A match at either end, or two in a row, gives an
empty piece. An empty separator gives the receiver as the only piece, as
`String>>split:` does.
""".
-spec split(binary_or_string(), binary_or_string()) -> [binary()].
split(Arg, Separator) ->
    Bin = receiver_bytes(Arg, 'split:'),
    case argument_bytes(Separator, 'split:') of
        <<>> -> [Bin];
        Sep -> binary:split(Bin, Sep, [global])
    end.

-doc """
Bit count of a binary: 8 times its byte count (ADR 0141). A `String`
counts its UTF-8 bytes.
""".
-spec bitSize(binary_or_string()) -> non_neg_integer().
bitSize(Bin) ->
    bit_size(receiver_bytes(Bin, bitSize)).

-doc "Convert binary to list of byte integers.".
-spec to_bytes(binary_or_string()) -> [non_neg_integer()].
to_bytes(Bin) ->
    binary:bin_to_list(receiver_bytes(Bin, 'toBytes')).

-doc "Create binary from list of byte integers.".
-spec fromBytes([non_neg_integer()]) -> binary().
fromBytes(Bytes) when is_list(Bytes) ->
    try
        list_to_binary(Bytes)
    catch
        error:badarg ->
            beamtalk_error:raise_type_error(
                'Binary',
                'fromBytes:',
                <<"Argument must be a list of integers 0-255">>
            )
    end.

-doc """
Validate UTF-8 and return a real Result (BT-4169, BT-4170).

Success answers `Result ok:` with the tagged `String`; failure answers
`Result error:` with a structured `parse_error` (class `Binary`,
selector `asString`) whose message and `details` (`#{offset => N}`)
carry the byte offset of the invalid sequence — the same `parse_error`
kind the `fromBase64:`/`fromHex:` decoders use for malformed input.

`String` overrides `asString` with `self`; a tagged `String` still reaches
here through `super asString` — its bytes are valid UTF-8 by construction,
so it answers `ok` with itself.
""".
-spec as_string(binary() | beamtalk_string:t()) -> beamtalk_result:t().
as_string(Bin) when is_binary(Bin) ->
    case check_utf8(Bin) of
        {ok, Valid} ->
            beamtalk_result:from_tagged_tuple({
                ok, beamtalk_primitive:string_from_binary(Valid)
            });
        {error, Offset} ->
            beamtalk_result:from_tagged_tuple({error, invalid_utf8_error(Offset)})
    end;
as_string({beamtalk_string, _} = Str) ->
    beamtalk_result:from_tagged_tuple({ok, Str}).

-doc """
Return these bytes as a `String`, without UTF-8 validation.

BT-4170: a bare binary wraps unchecked (trust the source); a tagged
`String` is already the answer and passes through.
""".
-spec as_string_unchecked(binary_or_string()) -> beamtalk_string:t().
as_string_unchecked({beamtalk_string, _} = Str) ->
    Str;
as_string_unchecked(Bin) when is_binary(Bin) ->
    beamtalk_primitive:string_from_binary(Bin).

-doc """
Decode as UTF-8, replacing each maximal subpart of an ill-formed sequence
with U+FFFD (Unicode §3.9, the WHATWG decoder's rule). A `String` receiver
is decoded too: `asStringUnchecked` can put invalid bytes in one.
""".
-spec asStringLossy(binary_or_string()) -> beamtalk_string:t().
asStringLossy(Arg) ->
    Bin = receiver_bytes(Arg, 'asStringLossy'),
    beamtalk_primitive:string_from_binary(
        case check_utf8(Bin) of
            {ok, Valid} -> Valid;
            {error, _Offset} -> replace_invalid(Bin, <<>>)
        end
    ).

-doc "Encode as a standard (RFC 4648 §4) base64 string, with `=` padding.".
-spec asBase64(binary_or_string()) -> beamtalk_string:t().
asBase64(Arg) ->
    Bin = receiver_bytes(Arg, 'asBase64:'),
    %% base64 output is ASCII by construction — the wrap needs no validation.
    beamtalk_primitive:string_from_binary(base64:encode(Bin)).

-doc """
Encode as a URL-safe (RFC 4648 §5) base64 string, with `=` padding
(`-`/`_` in place of `+`/`/`).
""".
-spec asBase64Url(binary_or_string()) -> beamtalk_string:t().
asBase64Url(Arg) ->
    Bin = receiver_bytes(Arg, 'asBase64Url:'),
    beamtalk_primitive:string_from_binary(base64:encode(Bin, #{mode => urlsafe})).

-doc """
Encode as a URL-safe (RFC 4648 §5) base64 string with no `=` padding — the
form JWT (RFC 7515 §2) uses. `fromBase64Url/1` accepts it back.
""".
-spec asBase64UrlUnpadded(binary_or_string()) -> beamtalk_string:t().
asBase64UrlUnpadded(Arg) ->
    Bin = receiver_bytes(Arg, 'asBase64UrlUnpadded:'),
    beamtalk_primitive:string_from_binary(
        base64:encode(Bin, #{mode => urlsafe, padding => false})
    ).

-doc "True if Needle occurs as a byte sequence in Bin. Empty needle is found.".
-spec includes_substring(binary_or_string(), binary_or_string()) -> boolean().
includes_substring(Arg, NeedleArg) ->
    Bin = receiver_bytes(Arg, 'includesSubstring:'),
    Needle = argument_bytes(NeedleArg, 'includesSubstring:'),
    Needle =:= <<>> orelse binary:match(Bin, Needle) =/= nomatch.

-doc "1-based byte index of the first occurrence of Needle, or nil. Empty needle yields nil.".
-spec index_of(binary_or_string(), binary_or_string()) -> pos_integer() | nil.
index_of(Arg, NeedleArg) ->
    Bin = receiver_bytes(Arg, 'indexOf:'),
    Needle = argument_bytes(NeedleArg, 'indexOf:'),
    case Needle of
        <<>> ->
            nil;
        _ ->
            case binary:match(Bin, Needle) of
                nomatch -> nil;
                {Pos, _Len} -> Pos + 1
            end
    end.

-doc "Encode as a lowercase hexadecimal string.".
-spec asHex(binary_or_string()) -> beamtalk_string:t().
asHex(Arg) ->
    Bin = receiver_bytes(Arg, 'asHex:'),
    beamtalk_primitive:string_from_binary(binary:encode_hex(Bin, lowercase)).

-doc "Printable representation: hex for non-UTF-8, quoted for valid UTF-8.".
-spec print_string(binary() | beamtalk_string:t()) -> beamtalk_string:t().
print_string(Arg) ->
    %% BT-4173: a `String` self (e.g. via `super printString`) renders its
    %% bytes — the Binary rendering the super-send asked for.
    Bin = receiver_bytes(Arg, 'printString'),
    beamtalk_primitive:string_from_binary(
        case check_utf8(Bin) of
            {ok, _} ->
                %% ADR 0138 escape mapping lives in one place.
                beamtalk_primitive:print_string(Bin);
            {error, _} ->
                iolist_to_binary([<<"<<">>, bytes_to_hex(Bin), <<">>">>])
        end
    ).

-doc """
Deserialize binary using binary_to_term/2 with [safe, used].
Returns {Value, BytesConsumed}.
""".
-spec deserializeWithUsed(binary_or_string()) -> {term(), non_neg_integer()}.
deserializeWithUsed(Arg) ->
    Bin = receiver_bytes(Arg, 'deserializeWithUsed:'),
    try
        beamtalk_set:upgrade(erlang:binary_to_term(Bin, [safe, used]))
    catch
        error:badarg ->
            beamtalk_error:raise_type_error(
                'Binary',
                'deserializeWithUsed:',
                <<"Binary data is invalid or contains unknown atoms">>
            )
    end.

%%% ============================================================================
%%% Internal Helpers
%%% ============================================================================

%% Assemble an iolist (String elements unwrapped) into a flat binary; a malformed
%% iolist is a `type_error` naming `Selector`, the selector the user called.
-spec iolist_bytes(term(), atom()) -> binary().
iolist_bytes(Iolist, Selector) ->
    try
        erlang:iolist_to_binary(beamtalk_primitive:deep_unwrap_strings(Iolist))
    catch
        error:badarg ->
            beamtalk_error:raise_type_error(
                'Binary',
                Selector,
                <<"Argument must be a valid iolist (list of binaries, integers 0-255, or nested iolists)">>
            )
    end.

%% The bytes of a Binary receiver (a bare binary, or a tagged `String`, which
%% is a Binary of its UTF-8 bytes), or a `type_error` for `Selector`.
-spec receiver_bytes(term(), atom()) -> binary().
receiver_bytes(Value, Selector) ->
    beamtalk_text:unwrap_or_raise(Value, 'Binary', Selector, <<"Receiver must be a Binary">>).

%% As `receiver_bytes/2`, for a Binary argument.
-spec argument_bytes(term(), atom()) -> binary().
argument_bytes(Value, Selector) ->
    beamtalk_text:unwrap_or_raise(Value, 'Binary', Selector, <<"Argument must be a Binary">>).

-doc """
Validate UTF-8, returning the binary on success or the byte offset of the
first invalid byte on failure. Shared core of `as_string/1` (which wraps
the outcome in a Result) and `print_string/1` (which picks a rendering).

Also the shared validator for native text boundaries (BT-4171): Json
leaf/key construction routes text through here instead of duplicating
validation logic, so the boundary constructs a validated String rather
than a binary that merely sniffs as text. Out-of-repo natives (Yaml, HTTP)
use `beamtalk_primitive:is_utf8/1` — same check, already released — until
they can depend on this export.
""".
-spec check_utf8(binary()) -> {ok, binary()} | {error, non_neg_integer()}.
check_utf8(Bin) ->
    case unicode:characters_to_binary(Bin, utf8) of
        Bin2 when is_binary(Bin2) ->
            {ok, Bin2};
        {error, _Good, _Bad} ->
            {error, find_invalid_utf8_offset(Bin, 0)};
        {incomplete, _Good, _Bad} ->
            {error, find_invalid_utf8_offset(Bin, 0)}
    end.

-doc "Build the structured parse_error for an invalid-UTF-8 byte offset.".
-spec invalid_utf8_error(non_neg_integer()) -> beamtalk_error:error().
invalid_utf8_error(Offset) ->
    Error0 = beamtalk_error:new(parse_error, 'Binary'),
    Error1 = beamtalk_error:with_selector(Error0, asString),
    Error2 = beamtalk_error:with_message(
        Error1,
        beamtalk_error:chars_to_binary(io_lib:format("Invalid UTF-8 at byte offset ~B", [Offset]))
    ),
    Error3 = beamtalk_error:with_hint(
        Error2, <<"Use asStringUnchecked to skip validation">>
    ),
    beamtalk_error:with_details(Error3, #{offset => Offset}).

-doc "Find offset of first invalid UTF-8 byte.".
find_invalid_utf8_offset(<<>>, Offset) ->
    Offset;
find_invalid_utf8_offset(Bin, Offset) ->
    case Bin of
        <<_/utf8, Rest/binary>> ->
            find_invalid_utf8_offset(Rest, Offset + erlang:byte_size(Bin) - erlang:byte_size(Rest));
        _ ->
            Offset
    end.

-spec replace_invalid(binary(), binary()) -> binary().
replace_invalid(<<>>, Acc) ->
    Acc;
replace_invalid(<<Char/utf8, Rest/binary>>, Acc) ->
    replace_invalid(Rest, <<Acc/binary, Char/utf8>>);
replace_invalid(Bin, Acc) ->
    Skip = ill_formed_length(Bin),
    <<_:Skip/binary, Rest/binary>> = Bin,
    replace_invalid(Rest, <<Acc/binary, 16#FFFD/utf8>>).

%% The length of the maximal subpart at the head of `Bin`, which does not
%% start with a well-formed character: the lead byte plus as many of the
%% following bytes as could still continue a well-formed sequence.
-spec ill_formed_length(<<_:8, _:_*8>>) -> 1..3.
ill_formed_length(<<Lead, Second, Rest/binary>>) ->
    case second_byte_range(Lead) of
        {Low, High} when Second >= Low, Second =< High ->
            case Rest of
                <<2#10:2, _:6, _/binary>> when Lead >= 16#F0 -> 3;
                _ -> 2
            end;
        _ ->
            1
    end;
ill_formed_length(_) ->
    1.

%% The second bytes that may follow the lead byte of a 3- or 4-byte sequence
%% (Unicode table 3-7). A 2-byte lead with a good second byte is a whole
%% character, so it is never ill-formed here.
-spec second_byte_range(byte()) -> {byte(), byte()} | none.
second_byte_range(16#E0) -> {16#A0, 16#BF};
second_byte_range(16#ED) -> {16#80, 16#9F};
second_byte_range(Lead) when Lead >= 16#E1, Lead =< 16#EF -> {16#80, 16#BF};
second_byte_range(16#F0) -> {16#90, 16#BF};
second_byte_range(Lead) when Lead >= 16#F1, Lead =< 16#F3 -> {16#80, 16#BF};
second_byte_range(16#F4) -> {16#80, 16#8F};
second_byte_range(_) -> none.

-doc "Convert binary to hex string representation.".
bytes_to_hex(<<>>) ->
    <<>>;
bytes_to_hex(Bin) ->
    HexParts = [io_lib:format("~2.16.0B", [B]) || <<B>> <= Bin],
    iolist_to_binary(lists:join(<<" ">>, HexParts)).

-doc "Build a structured parse_error for a malformed base64 string.".
-spec base64_decode_error(atom()) -> beamtalk_error:error().
base64_decode_error(Selector) ->
    beamtalk_error:new(
        parse_error,
        'Binary',
        Selector,
        <<"Expected a well-formed base64 string (correct alphabet and padding)">>
    ).
