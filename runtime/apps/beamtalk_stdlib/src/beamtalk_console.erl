%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_console).

%%% **DDD Context:** Object System Context

-moduledoc """
Console class implementation — the running process's standard I/O (ADR 0099 §1).

`Console` wraps the BEAM `standard_io` / `standard_error` of the *current*
OS process: line-oriented, point-to-point with the terminal. It is distinct
from `Transcript` (`TranscriptStream`), which is the per-workspace
pub/sub log. A CLI tool writes to `Console`; a live-coding session observes
`Transcript`.

All methods are class-side — `Console` has no instances.

## Methods

| Selector      | Description                                       |
|---------------|---------------------------------------------------|
| `print:`      | Write a value to stdout (no newline)              |
| `printLine:`  | Write a value to stdout followed by a newline     |
| `error:`      | Write a value to stderr (no newline)              |
| `errorLine:`  | Write a value to stderr followed by a newline     |
| `writeBytes:` | Write a `Binary` to stdout unchanged (raw bytes)  |
| `flush`       | Flush buffered output (no-op on the BEAM io layer)|
| `readLine`    | Read one line from stdin; `nil` at EOF            |
| `readLine:`   | Write a prompt to stdout, then read one line      |
| `readLineLossy`  | `readLine`, invalid UTF-8 becomes U+FFFD       |
| `readLineLossy:` | `readLine:`, invalid UTF-8 becomes U+FFFD      |

## Text and bytes (BT-6597)

Text is UTF-8: the node boots with `-kernel standard_io_encoding unicode`
(BT-6585), so `print:` and friends write a `String` as UTF-8 and `readLine`
decodes UTF-8. A `Binary` handed to `print:` is *text*, so bytes that are not
valid UTF-8 cannot go through it. `writeBytes:` is the byte path: it writes a
`Binary` to stdout unchanged, whatever its bytes. It switches the device to
latin1 for the one write (a latin1 device passes bytes through), then
restores the previous encoding. Other writers to the same device during
that window are written as latin1, so use `writeBytes:` from one process at a
time.

## Invalid UTF-8 on input

In unicode mode OTP does not reject an invalid byte on stdin: it falls back to
latin1 for the line, so `0xFF` would arrive as `ÿ`. To keep that mojibake out
of a `String`, the read side reads the raw bytes (device switched to latin1
for the read) and validates them itself.

* `readLine` / `readLine:` (strict, the default) raise
  `#beamtalk_error{kind = io_error}` with details `reason => invalid_utf8`,
  `offset` (0-based, within the line, as `Binary asString` reports it) and `byte`.
* `readLineLossy` / `readLineLossy:` replace each invalid byte with U+FFFD.

## Rendering

`print:` / `printLine:` / `error:` / `errorLine:` render their argument via the
`displayString` protocol (ADR 0094) using `beamtalk_primitive:display_string/1`
— the same rendering `Transcript show:` uses — so `"abc"` prints as `abc`,
not `"abc"`.

## Error contract (ADR 0099 §1 Open Questions, resolved here)

Both the read and write sides share one principle: **a closed or absent device
is benign; a genuine I/O failure is surfaced.**

* **Read side.** `readLine` / `readLine:` map `eof` to `nil`. A closed or
  never-opened stdin — `{error, terminated}` (the io server for a detached
  node has gone) and `{error, ebadf}` (stdin was never opened) — is treated as
  end-of-input and also maps to `nil`. Any *other* `{error, Reason}` (a genuine
  mid-stream failure) raises `#beamtalk_error{kind = io_error}`, keeping EOF and
  a real read error distinguishable.
  * `{error, enotsup}` is **not** on the closed-stdin allowlist: ordinary
    piped/redirected stdin returns data then `eof`, and `enotsup` is a property
    of `io:getopts`/tty queries rather than a `get_line` result, so a
    `get_line` yielding `enotsup` is a genuine anomaly worth surfacing.

* **Write side.** `print:` / `printLine:` / `error:` / `errorLine:` / `flush`
  drop silently (returning `nil`) when the device is closed/absent/broken —
  writing to a detached node's stdout, or to a downstream pipe that has closed,
  must not crash a program. `io:put_chars/2` does not *return* `{error, Reason}`
  (its OTP spec is `-> ok`); a device failure *raises*. Empirically a broken pipe
  (`… | head -1`) raises `error:terminated` (the writer process crashes with
  `epipe` and the caller sees the io server gone), so `terminated` / `ebadf` /
  `epipe` are all treated as closed-device and drop — `prog | head -1` exits 0,
  the conventional Unix behaviour. A *genuine* data error (e.g. `badarg`) raises
  `#beamtalk_error{kind = io_error}`.

## REPL caveat

Under a detached/persistent workspace these calls reach the *node's* stdio, not
the connected client's terminal, and `readLine` typically sees a closed stdin
and returns `nil`. Interactive console I/O is a `beamtalk run` / packaged-script
story; inside the REPL prefer `Transcript`.
""".

-export([print/1, printLine/1, error/1, errorLine/1, writeBytes/1]).
-export([flush/0, readLine/0, readLine/1, readLineLossy/0, readLineLossy/1]).
%% Shared with beamtalk_file (line streams).
-export([strip_eol/1]).

-ifdef(TEST).
%% Expose pure internal helpers for EUnit testing.
-export([closed_device/1, to_binary/1, lossy_utf8/1]).
-endif.

%%% ============================================================================
%%% Public API — write side
%%% ============================================================================

-doc "Write a value to stdout with no trailing newline. Returns nil.".
-spec print(term()) -> 'nil'.
print(Value) ->
    write(standard_io, render(Value), 'print:').

-doc "Write a value to stdout followed by a newline. Returns nil.".
-spec printLine(term()) -> 'nil'.
printLine(Value) ->
    write(standard_io, [render(Value), $\n], 'printLine:').

-doc "Write a value to stderr with no trailing newline. Returns nil.".
-spec error(term()) -> 'nil'.
error(Value) ->
    write(standard_error, render(Value), 'error:').

-doc "Write a value to stderr followed by a newline. Returns nil.".
-spec errorLine(term()) -> 'nil'.
errorLine(Value) ->
    write(standard_error, [render(Value), $\n], 'errorLine:').

-doc """
Write a `Binary` to stdout unchanged. Returns nil.

Unlike `print:`, the bytes are not text: any byte value (including bytes that
are not valid UTF-8) reaches the device as is. A `String` is a `Binary`, so its UTF-8 bytes are written; any other
value raises a `type_error`. Closed/absent devices drop silently, as for `print:`.
""".
-spec writeBytes(term()) -> 'nil'.
writeBytes(Bytes) when is_binary(Bytes) ->
    write_bytes(standard_io, Bytes, 'writeBytes:');
writeBytes({beamtalk_string, Bytes}) when is_binary(Bytes) ->
    %% A String is a Binary: its UTF-8 bytes go out unchanged.
    write_bytes(standard_io, Bytes, 'writeBytes:');
writeBytes(_Other) ->
    beamtalk_error:raise_type_error(
        'Console', 'writeBytes:', <<"Argument must be a Binary (use print: for text)">>
    ).

-doc """
Flush buffered output. Returns nil.

The BEAM io protocol is synchronous request/reply, so output written via
`print:`/`printLine:` has already been delivered to the io server by the time
the call returns; there is no user-space buffer above the io layer to flush
(ADR 0099 §3). `flush` therefore exists for API symmetry and forward
compatibility and is currently a no-op.
""".
-spec flush() -> 'nil'.
flush() ->
    nil.

%%% ============================================================================
%%% Public API — read side
%%% ============================================================================

-doc """
Read one line from stdin, with the trailing newline stripped.

Returns the line as a String, or `nil` at end of input (including a
closed/absent stdin). Raises `#beamtalk_error{kind = io_error}` on a genuine
mid-stream read failure. See the module doc for the closed-stdin allowlist.
""".
-spec readLine() -> beamtalk_string:t() | 'nil'.
readLine() ->
    read(<<>>, readLine, strict).

-doc """
Write a prompt to stdout (no newline), then read one line from stdin.

Same return contract as `readLine`.
""".
-spec readLine(term()) -> beamtalk_string:t() | 'nil'.
readLine(Prompt) ->
    read(render(Prompt), 'readLine:', strict).

-doc """
Like `readLine`, but invalid UTF-8 bytes are replaced with U+FFFD instead of
raising.
""".
-spec readLineLossy() -> beamtalk_string:t() | 'nil'.
readLineLossy() ->
    read(<<>>, readLineLossy, lossy).

-doc "Like `readLine:`, but invalid UTF-8 bytes are replaced with U+FFFD.".
-spec readLineLossy(term()) -> beamtalk_string:t() | 'nil'.
readLineLossy(Prompt) ->
    read(render(Prompt), 'readLineLossy:', lossy).

%%% ============================================================================
%%% Internal helpers
%%% ============================================================================

-doc "Render a value via the displayString protocol (matches Transcript show:).".
-spec render(term()) -> binary().
render(Value) ->
    beamtalk_primitive:display_string(Value).

-doc """
Write iodata to a device, applying the write-side error contract.

A closed/absent device drops silently (returns nil); any other failure raises
`#beamtalk_error{kind = io_error}`.
""".
-spec write(atom(), iodata(), atom()) -> 'nil'.
write(Device, Data, Selector) ->
    %% io:put_chars/2 returns `ok`; device failures surface as *exceptions*, not a
    %% `{error, Reason}` return (its OTP spec is `-> ok`). Empirically, a broken
    %% downstream pipe (`… | head -1`) raises `error:terminated` — the writer
    %% process crashes with `epipe` and the caller sees the io server as gone — so
    %% the `error`-class catch routes it through the allowlist (`terminated` /
    %% `ebadf` / `epipe` drop; genuine data errors like `badarg` raise). An
    %% `exit`-class exception (a graceful/`noproc` shutdown mid-write) is likewise
    %% the closed/absent-device case and drops (symmetric with read/2).
    try
        %% Text is Unicode chardata; the node boots with a UTF-8 `standard_io`
        %% (`-kernel standard_io_encoding unicode`, set by every launcher, BT-6585).
        io:put_chars(Device, Data),
        nil
    catch
        error:Reason -> handle_io_error(Reason, Selector);
        exit:_Reason -> nil
    end.

-doc """
Read one line from stdin after writing the (already-rendered) prompt iodata,
applying the read-side error contract.

The line is read as raw bytes (device briefly in latin1, see the moduledoc) and
decoded here, so invalid UTF-8 is detected rather than silently turned into
latin1 characters. `Mode` is `strict` (raise) or `lossy` (U+FFFD).
""".
-spec read(iodata(), atom(), strict | lossy) -> beamtalk_string:t() | 'nil'.
read(Prompt, Selector, Mode) ->
    %% The prompt is text, so it is written before the device is switched.
    _ = write_prompt(Prompt, Selector),
    try with_latin1_device(standard_io, fun() -> io:get_line(standard_io, "") end) of
        eof -> nil;
        {error, Reason} -> handle_io_error(Reason, Selector);
        Data -> to_string(strip_eol(to_binary(Data)), Selector, Mode)
    catch
        error:Reason -> handle_io_error(Reason, Selector);
        %% A dead io-server process surfaces as an exit-class exception — the
        %% closed/absent-stdin case, treated as end-of-input (nil).
        exit:_Reason -> nil
    end.

-spec write_prompt(iodata(), atom()) -> 'nil'.
write_prompt(<<>>, _Selector) -> nil;
write_prompt(Prompt, Selector) -> write(standard_io, Prompt, Selector).

-doc """
Write raw bytes to a device with the same error contract as `write/3`.

A latin1 device passes bytes through untouched, so the device is switched to
latin1 for the one request and restored afterwards.
""".
-spec write_bytes(atom(), binary(), atom()) -> 'nil'.
write_bytes(Device, Bytes, Selector) ->
    try
        case
            with_latin1_device(Device, fun() -> io:request(Device, {put_chars, latin1, Bytes}) end)
        of
            ok -> nil;
            {error, WriteReason} -> handle_io_error(WriteReason, Selector)
        end
    catch
        error:Reason -> handle_io_error(Reason, Selector);
        exit:_Reason -> nil
    end.

-doc """
Run `Fun` with `Device` in latin1 (a byte pass-through), then restore the
previous encoding even if `Fun` raises. If the device refuses the switch
(or is gone) `Fun` runs as is.
""".
-spec with_latin1_device(atom(), fun(() -> T)) -> T when T :: term().
with_latin1_device(Device, Fun) ->
    Previous = device_encoding(Device),
    Switched = Previous =/= latin1 andalso set_encoding(Device, latin1) =:= ok,
    try
        Fun()
    after
        case Switched of
            true ->
                _ = set_encoding(Device, Previous),
                ok;
            false ->
                ok
        end
    end.

-spec device_encoding(atom()) -> latin1 | unicode.
device_encoding(Device) ->
    case catch io:getopts(Device) of
        Opts when is_list(Opts) ->
            case proplists:get_value(encoding, Opts, unicode) of
                latin1 -> latin1;
                _ -> unicode
            end;
        _ ->
            unicode
    end.

-spec set_encoding(atom(), latin1 | unicode) -> ok | {error, term()}.
set_encoding(Device, Encoding) ->
    try io:setopts(Device, [{encoding, Encoding}]) of
        ok -> ok;
        Other -> {error, Other}
    catch
        _:Reason -> {error, Reason}
    end.

-doc """
Apply the shared error contract: a closed/absent device maps to `nil`, any
other reason raises `#beamtalk_error{kind = io_error}`.
""".
-spec handle_io_error(term(), atom()) -> 'nil' | no_return().
handle_io_error(Reason, Selector) ->
    case closed_device(Reason) of
        true -> nil;
        false -> raise_io_error(Selector, Reason)
    end.

-doc """
The closed/absent/broken-device allowlist for **error-class** io failures.

`terminated` — the io server (e.g. a detached node's, or a broken downstream
pipe whose writer process crashed) has gone. `ebadf` — the descriptor was never
opened. `epipe` — a broken downstream pipe, included defensively in case a
backend surfaces it as the raw reason rather than `terminated` (so `prog |
head -1` is the conventional silent exit-0 either way).

Everything else (e.g. `badarg` from malformed data) is a genuine failure and
raises. A dead io-*server process* can also surface as an `exit`-class exception
(`noproc`, `{normal, _}`, `{shutdown, _}`, …), which the read/write catch clauses
treat as the closed/absent-device case (`exit:_ -> nil`); those reasons never
reach this error-class allowlist.
""".
-spec closed_device(term()) -> boolean().
closed_device(terminated) -> true;
closed_device(ebadf) -> true;
closed_device(epipe) -> true;
closed_device(_) -> false.

-doc """
Convert io:get_line/2 output to a binary of raw bytes.

A list is what a latin1 device returns (each element is a byte); an element
above 255 means the device did not switch and decoded for us, so fall back to
encoding the code points as UTF-8.
""".
-spec to_binary(string() | binary()) -> binary().
to_binary(Data) when is_binary(Data) ->
    Data;
to_binary(Data) when is_list(Data) ->
    try
        list_to_binary(Data)
    catch
        error:badarg ->
            case unicode:characters_to_binary(Data) of
                Bin when is_binary(Bin) -> Bin;
                _ -> iolist_to_binary(Data)
            end
    end.

-doc """
Construct the declared `String` from a line of input (BT-6389).

A bare binary is a `Binary`, so the line is validated and wrapped through
`beamtalk_primitive:string_from_binary/1`. Bytes that are not valid UTF-8
cannot be a `String`: strict mode raises `#beamtalk_error{kind = io_error}`
naming the first bad byte; lossy mode replaces them with U+FFFD (BT-6597).
""".
-spec to_string(binary(), atom(), strict | lossy) -> beamtalk_string:t() | no_return().
to_string(Bin, Selector, Mode) ->
    case beamtalk_binary:check_utf8(Bin) of
        {ok, Valid} ->
            beamtalk_primitive:string_from_binary(Valid);
        {error, _Offset} when Mode =:= lossy ->
            beamtalk_primitive:string_from_binary(lossy_utf8(Bin));
        {error, Offset} ->
            raise_invalid_utf8(Selector, Bin, Offset)
    end.

-doc "Replace every byte that is not part of a valid UTF-8 sequence with U+FFFD.".
-spec lossy_utf8(binary()) -> binary().
lossy_utf8(Bin) ->
    lossy_utf8(Bin, <<>>).

-spec lossy_utf8(binary(), binary()) -> binary().
lossy_utf8(Bin, Acc) ->
    case unicode:characters_to_binary(Bin, utf8, utf8) of
        Valid when is_binary(Valid) ->
            <<Acc/binary, Valid/binary>>;
        {Tag, Good, Rest} when Tag =:= error; Tag =:= incomplete ->
            %% Drop one byte of the bad sequence and carry on after it.
            <<_, Tail/binary>> = Rest,
            lossy_utf8(Tail, <<Acc/binary, Good/binary, "\xEF\xBF\xBD">>)
    end.

-spec raise_invalid_utf8(atom(), binary(), non_neg_integer()) -> no_return().
raise_invalid_utf8(Selector, Bin, Offset) ->
    <<_:Offset/binary, Byte, _/binary>> = Bin,
    Error0 = beamtalk_error:new(
        io_error, 'Console', Selector, <<"Console input is not valid UTF-8">>
    ),
    Error1 = beamtalk_error:with_hint(
        Error0, <<"Use readLineLossy to replace invalid bytes with U+FFFD">>
    ),
    beamtalk_error:raise(
        beamtalk_error:with_details(Error1, #{
            reason => invalid_utf8, offset => Offset, byte => Byte
        })
    ).

-doc "Strip a single trailing line terminator (\\n or \\r\\n) from a line.".
-spec strip_eol(binary()) -> binary().
strip_eol(Bin) ->
    Size = byte_size(Bin),
    case Bin of
        <<Head:(Size - 2)/binary, "\r\n">> when Size >= 2 -> Head;
        <<Head:(Size - 1)/binary, "\n">> when Size >= 1 -> Head;
        _ -> Bin
    end.

-spec raise_io_error(atom(), term()) -> no_return().
raise_io_error(Selector, Reason) ->
    Error = beamtalk_error:new(
        io_error, 'Console', Selector, <<"Console I/O operation failed">>
    ),
    beamtalk_error:raise(beamtalk_error:with_details(Error, #{reason => Reason})).
