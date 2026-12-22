%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_native_text).

%%% **DDD Context:** Object System Context

-moduledoc """
Conversion of Beamtalk Strings (UTF-8 binaries) to the VM's native OS string
encoding, shared by every primitive that hands text to the OS (environment
variables, shell commands).

BT-5737 / BT-6390: `os:getenv/1`, `os:putenv/2`, `os:unsetenv/1` and
`open_port({spawn, Cmd}, _)` take strings in the VM's native name encoding
(the `+fnu` / `+fnl` flag; always Unicode on Windows). In a Unicode VM that is
a list of code points, so a UTF-8 binary converts with
`unicode:characters_to_list/1`; `list_to_binary/1` raises `badarg` above U+00FF
and `binary_to_list/1` hands the OS the UTF-8 bytes as Latin-1 code points. In
a Latin-1 VM (no UTF-8 locale) the list holds the raw bytes instead, so the
UTF-8 bytes go in unchanged.
""".

-export([to_native/1, from_native/1, from_native/2]).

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
        error:badarg -> unicode:characters_to_binary(Name)
    end;
from_native(Name, utf8) ->
    case unicode:characters_to_binary(Name) of
        Bin when is_binary(Bin) ->
            Bin;
        _ ->
            unicode:characters_to_binary([replace_non_scalar(C) || C <- Name])
    end.

-spec replace_non_scalar(char()) -> char().
replace_non_scalar(C) when C >= 16#D800, C =< 16#DFFF -> 16#FFFD;
replace_non_scalar(C) -> C.
