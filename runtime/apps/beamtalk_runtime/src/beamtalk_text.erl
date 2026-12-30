%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_text).

%%% **DDD Context:** Object System Context / Shared Kernel

-moduledoc """
Single authority for normalising a name-like term (atom, binary, string, or
arbitrary term) to a UTF-8 binary.

Before this module, `to_binary/1` was re-typed five times: the complete
atom/binary/list/other version in `beamtalk_repl_protocol` and (as
`format_name/1`) `beamtalk_repl_errors`, and two *incomplete* atom/binary-only
copies in `beamtalk_interface` and `beamtalk_compiler_port` that would raise
`function_clause` if ever handed a list. All but `beamtalk_compiler_port`'s
now delegate here — `beamtalk_compiler` is a peer of `beamtalk_runtime`, not a
dependent (ADR 0022: "the compiler has no dependency on the runtime"), so its
copy cannot reach this module without breaking that boundary. Its copy is
narrower by construction (every call site guards `is_atom/1 orelse
is_binary/1` before calling it, so it can never hit the list/other case) and
is pinned by a golden test instead — see `beamtalk_compiler_port_tests.erl`.
""".

-export([
    replace_invalid/1,
    to_binary/1,
    to_existing_atom/1,
    unwrap/1,
    unwrap_or_raise/4,
    unwrap_or_raise_arg/5,
    unwrap_or_raise_message/4,
    utf8_prefix/2
]).

-doc "Normalise an atom, binary, String, list, or arbitrary term to a UTF-8 binary.".
-spec to_binary(term()) -> binary().
to_binary({beamtalk_string, Bin}) when is_binary(Bin) ->
    %% BT-4170: a tagged `String` unwraps to its bytes (valid UTF-8 by
    %% construction). A bare binary below is bytes, passed through as-is.
    Bin;
to_binary(Name) when is_atom(Name) ->
    atom_to_binary(Name, utf8);
to_binary(Name) when is_binary(Name) ->
    Name;
to_binary(Name) when is_list(Name) ->
    list_to_binary(Name);
to_binary(Name) ->
    list_to_binary(io_lib:format("~p", [beamtalk_value_redaction:redact(Name)])).

-doc """
Resolve a name (bare binary, charlist, or tagged `String`) to an atom that
already exists — **never creates one**. Client text must not grow the VM atom
table (atoms are never collected).

Answers `{ok, Atom}`, or `error` for an empty name, a name with no existing
atom, malformed UTF-8, or any non-text term. This is the single
existing-atom conversion for the workspace and stdlib; callers decide what
"unknown" means (a not-found error, an empty result, a skip).
""".
-spec to_existing_atom(term()) -> {ok, atom()} | error.
to_existing_atom({beamtalk_string, Bin}) when is_binary(Bin) ->
    to_existing_atom(Bin);
to_existing_atom(<<>>) ->
    error;
to_existing_atom(Bin) when is_binary(Bin) ->
    try binary_to_existing_atom(Bin, utf8) of
        Atom -> {ok, Atom}
    catch
        error:badarg -> error
    end;
to_existing_atom([_ | _] = Chars) ->
    try list_to_existing_atom(Chars) of
        Atom -> {ok, Atom}
    catch
        error:badarg -> error
    end;
to_existing_atom(_) ->
    error.

-doc """
Unwrap a text value — a tagged `String` or a bare binary — to its bytes.
Answers `error` for anything else (including a tagged value whose payload is
not a binary).
""".
-spec unwrap(term()) -> {ok, binary()} | error.
unwrap({beamtalk_string, Bin}) when is_binary(Bin) -> {ok, Bin};
unwrap(Bin) when is_binary(Bin) -> {ok, Bin};
unwrap(_) -> error.

-doc """
Unwrap a text value (tagged `String` or bare binary) to its bytes, or raise a
`type_error` for `Class`/`Selector` carrying `Hint`.

Pass `undefined` as `Hint` for a type error with no hint. Shared by the
stdlib primitives that accept either spelling of text (`File`, `String`,
`Subprocess`, ...) so none re-types the unwrap-or-raise clauses.
""".
-spec unwrap_or_raise(term(), atom(), atom(), term()) -> binary() | no_return().
unwrap_or_raise(Value, Class, Selector, Hint) ->
    case unwrap(Value) of
        {ok, Bin} -> Bin;
        error -> beamtalk_error:raise_type_error(Class, Selector, Hint, #{got => Value})
    end.

-doc """
As `unwrap_or_raise/4`, but a non-text `Value` raises the one ADR 0160
`type_error` (`Argument N of 'sel' on Class expects String | Binary, got X`).

For a text parameter declared `String | Binary`, which has no generated guard
(a union), so this is its one check. `Class` is the receiver's class (`'Uuid
class'` on the class side) and `Selector` the one the user called.
""".
-spec unwrap_or_raise_arg(term(), atom(), atom(), pos_integer(), atom()) ->
    binary() | no_return().
unwrap_or_raise_arg(Value, Class, Selector, N, ParamName) ->
    case unwrap(Value) of
        {ok, Bin} ->
            Bin;
        error ->
            beamtalk_error:raise_arg_type(Class, Selector, N, ParamName, 'String | Binary', Value)
    end.

-doc """
As `unwrap_or_raise/4`, but the `type_error` carries `Message` as its message
(no hint) — for call sites that author the whole message text.
""".
-spec unwrap_or_raise_message(term(), atom(), atom(), term()) -> binary() | no_return().
unwrap_or_raise_message(Value, Class, Selector, Message) ->
    case unwrap(Value) of
        {ok, Bin} -> Bin;
        error -> beamtalk_error:raise_type_error_message(Class, Selector, Message)
    end.

-doc """
The longest prefix of `Bin` that is at most `MaxBytes` long and valid UTF-8: a
cut inside a character drops that character's leading bytes, and the prefix
stops before any invalid byte. A valid `Bin` within the limit comes back
unchanged. The one byte-capped UTF-8 cut for runtime and workspace text (error
reasons, the audit author of a save).
""".
-spec utf8_prefix(binary(), non_neg_integer()) -> binary().
utf8_prefix(Bin, MaxBytes) ->
    Cut = binary:part(Bin, 0, min(byte_size(Bin), MaxBytes)),
    case unicode:characters_to_binary(Cut, utf8, utf8) of
        Valid when is_binary(Valid) -> Valid;
        {incomplete, Valid, _Rest} -> Valid;
        {error, Valid, _Rest} -> Valid
    end.

-doc """
`Bin` as UTF-8, with U+FFFD for each maximal subpart of an ill-formed sequence
(Unicode §3.9, the WHATWG decoder's rule).
""".
-spec replace_invalid(binary()) -> binary().
replace_invalid(Bin) ->
    replace_invalid(Bin, <<>>).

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
