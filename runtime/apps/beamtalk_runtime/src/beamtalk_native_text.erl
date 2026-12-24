%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_native_text).

%%% **DDD Context:** Object System Context

-moduledoc """
Conversion of Beamtalk Strings (UTF-8 binaries) to the VM's native OS string
encoding, shared by every primitive that hands text to the OS (environment
variables, shell commands).

BT-5737 / BT-6390: `os:getenv/1`, `os:putenv/2`, `os:unsetenv/1` and the
`args` of `open_port/2` take strings in the VM's native name encoding
(the `+fnu` / `+fnl` flag; always Unicode on Windows). In a Unicode VM that is
a list of code points, so a UTF-8 binary converts with
`unicode:characters_to_list/1`; `list_to_binary/1` raises `badarg` above U+00FF
and `binary_to_list/1` hands the OS the UTF-8 bytes as Latin-1 code points. In
a Latin-1 VM (no UTF-8 locale) the list holds the raw bytes instead, so the
UTF-8 bytes go in unchanged.

Every Beamtalk launcher boots a Unicode VM (`+fnu`, BT-6926), so the Latin-1
branch is for a node somebody else starts.
""".

-export([to_native/1, to_path/1, shown_path/1, from_native/1, from_native/2, argument/1]).

-doc "Convert a UTF-8 binary to a string in the VM's native name encoding.".
-spec to_native(binary()) -> string().
to_native(Bin) ->
    case file:native_name_encoding() of
        utf8 ->
            case unicode:characters_to_list(Bin) of
                Str when is_list(Str) -> Str;
                %% Not valid UTF-8: hand the OS the raw bytes, as before.
                _ -> binary_to_list(Bin)
            end;
        latin1 ->
            binary_to_list(Bin)
    end.

-doc """
The bytes `Bin` of a file name as a name to open the file with: `to_native/1`, unless
that string names another file. On a UTF-8 node the characters of a name that is not
UTF-8 are encoded again, so such a name stays the raw bytes (BT-6796, BT-6867). For text
that is only shown, and for a name that is known to be UTF-8, `to_native/1` is enough.
""".
-spec to_path(binary()) -> file:filename_all().
to_path(Bin) ->
    Native = to_native(Bin),
    case from_native(Native) of
        Bin -> Native;
        _ -> Bin
    end.

-doc """
A file name as text to show: each byte that is not UTF-8 is written `\xE9`, so that
the name can be read and found (BT-6867).
""".
-spec shown_path(file:filename_all()) -> binary().
shown_path(Path) ->
    shown_bytes(from_native(Path)).

-spec shown_bytes(binary()) -> binary().
shown_bytes(Bytes) ->
    case unicode:characters_to_binary(Bytes) of
        Text when is_binary(Text) ->
            Text;
        {_, Text, Rest} ->
            <<Byte, More/binary>> = iolist_to_binary(Rest),
            <<Text/binary, "\\x", (binary:encode_hex(<<Byte>>))/binary, (shown_bytes(More))/binary>>
    end.

-doc "`from_native/2` under this node's file name encoding.".
-spec from_native(file:filename_all()) -> binary().
from_native(Name) ->
    from_native(Name, file:native_name_encoding()).

-doc """
The bytes on disk of a name as `file`, `filelib` or `os` answers it: the
inverse of `to_native/1`.

A binary is a raw name already. A charlist holds characters in `utf8` mode, and
one character per byte in `latin1` mode (a node started under `LANG=C`). A
charlist with a character above U+00FF cannot be a `latin1` name (it came from
elsewhere, such as the compile info of a module built on another machine), so
it is encoded as UTF-8. A code point no UTF-8 text can hold (a surrogate)
becomes U+FFFD, so the answer is always a binary.
""".
-spec from_native(file:filename_all(), latin1 | utf8) -> binary().
from_native(Name, _Encoding) when is_binary(Name) -> Name;
from_native(Name, latin1) ->
    try
        list_to_binary(Name)
    catch
        error:badarg -> from_native(Name, utf8)
    end;
from_native(Name, utf8) ->
    case unicode:characters_to_binary(Name) of
        Bin when is_binary(Bin) ->
            Bin;
        _ ->
            unicode:characters_to_binary([replace_non_scalar(C) || C <- Name])
    end.

-doc """
A program argument, as `init:get_plain_arguments/0` or an escript's `main/1`
gives it, as the bytes the operating system passed.

In a Unicode VM OTP answers an argument that is not valid UTF-8 as
`{error, Decoded, Rest}` instead of a string. Its bytes are kept, and
`beamtalk_script_harness` then refuses the argument with a structured error.
""".
-spec argument(string() | {error | incomplete, string(), iodata()}) -> binary().
argument({Tag, Decoded, Rest}) when Tag =:= error; Tag =:= incomplete ->
    iolist_to_binary([from_native(Decoded), Rest]);
argument(Arg) ->
    from_native(Arg).

-spec replace_non_scalar(char()) -> char().
replace_non_scalar(C) when C >= 16#D800, C =< 16#DFFF -> 16#FFFD;
replace_non_scalar(C) -> C.
