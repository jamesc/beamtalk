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
| `linesDo:`    | Run a block with each line left on stdin          |
| `readAll`     | Read the rest of stdin; `""` at EOF               |
| `isTerminal`  | Does stdout go to a terminal                      |
| `isErrorTerminal` | Does stderr go to a terminal                  |
| `isInputTerminal` | Does stdin come from a terminal               |
| `columns`     | Width of the terminal written to; `nil` without   |

## Unread input (BT-6631)

`linesDo:` reads a stdin that is a regular file in chunks of a megabyte, so it
holds input past the line its block is running with. That input stays in the
calling process (its process dictionary), where `readLine`, `readLine:`,
`readAll` and `linesDo:` take it before they ask the device. So a block may read the next line itself, and a
block that ends the loop early (`^`, an exception) loses nothing. Another
process that reads stdin does not see it.

## Rendering

`print:` / `printLine:` / `error:` / `errorLine:` render their argument via the
`displayString` protocol (ADR 0094) using `beamtalk_primitive:display_string/1`
— the same rendering `Transcript show:` uses — so `"abc"` prints as `abc`,
not `"abc"`.

## Text and bytes (BT-6597)

Text is UTF-8: the node boots with `-kernel standard_io_encoding unicode`
(BT-6585; `+fnu` does the same for arguments, environment variables and file
names, BT-6926), so `print:` and friends write a `String` as UTF-8 and `readLine`
decodes UTF-8. A `Binary` handed to `print:` is *text*, so bytes that are not
valid UTF-8 cannot go through it. `writeBytes:` is the byte path: it writes a
`Binary` to stdout unchanged, whatever its bytes. It switches the device to
latin1 for the one write (a latin1 device passes bytes through), then
restores the previous encoding. The switch, write and restore run in a helper
process under a node-local lock (`beamtalk_fifo_lock`), so a caller killed
mid-write cannot leave the device in latin1 and concurrent `writeBytes:` calls
take turns. Text another process prints to the same device during the write
is written as latin1: code points up to U+00FF come out as single non-UTF-8
bytes, and a code point above U+00FF cannot be encoded, so that other write may
fail with an `io_error`. The lock is node-wide: a device that never answers
stalls every `writeBytes:` caller.

## Invalid UTF-8 on stdin

Not detected. In unicode mode the BEAM decodes a stdin line that is not valid
UTF-8 as latin1 (`0xFF` reads as `ÿ`) before `readLine` sees it, so the
result is a valid but wrong `String`. Reading raw stdin bytes needs a
different mechanism than the shared `user` io device; that is future work.

## Error contract (ADR 0099 §1 Open Questions, resolved here)

Both the read and write sides share one principle: **a closed or absent device
is benign; a genuine I/O failure is surfaced.**

* **Read side.** `linesDo:` ends where `readLine` answers `nil`.
  `readLine` / `readLine:` map `eof` to `nil` (`readAll` to
  `""`, or to whatever it read before the end). A closed or
  never-opened stdin — `{error, terminated}` (the io server for a detached
  node has gone) and `{error, ebadf}` (stdin was never opened) — is treated as
  end-of-input and also maps to `nil` (`readAll`: ends the read). Any *other* `{error, Reason}` (a genuine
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
  `#beamtalk_error{kind = io_error}`. On Windows every write stderr refuses
  drops, a full disk too: the reason is only a message text there
  (`stderr_write_failure/2`).

## REPL caveat

Under a detached/persistent workspace these calls reach the *node's* stdio, not
the connected client's terminal, and `readLine` typically sees a closed stdin
and returns `nil` (`readAll` returns `""`). Interactive console I/O is a `beamtalk run` / packaged-script
story; inside the REPL prefer `Transcript`.

`writeBytes:` needs a device it can switch to latin1. The REPL's capture device
refuses that (`enotsup`) and re-encodes the bytes as UTF-8, so in the REPL a
byte above 0x7F is not written unchanged; it is a `beamtalk run` / script feature.
""".

-include_lib("kernel/include/file.hrl").

-export([print/1, printLine/1, error/1, errorLine/1, writeBytes/1]).
-export([flush/0, readLine/0, readLine/1, readAll/0, linesDo/1]).
-export([isTerminal/0, isErrorTerminal/0, isInputTerminal/0, columns/0]).
%% Shared with beamtalk_file (line streams).
-export([strip_eol/1]).

-ifdef(TEST).
%% Expose pure internal helpers for EUnit testing.
-export([closed_device/1, to_binary/1, stderr_write_failure/2, shows_output/3, is_null_stdin/1]).
-export([lines_do/2, read_chunk/0]).
-endif.

%% Process dictionary key: stdin read by this process and not yet answered.
-define(UNREAD, '$beamtalk_console_unread').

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
are not valid UTF-8) reaches the device as is. A `String` is a `Binary`, so its
UTF-8 bytes are written; any other value raises a `type_error`. Closed/absent
devices drop silently, as for `print:`.
""".
-spec writeBytes(term()) -> 'nil'.
writeBytes(Bytes) when is_binary(Bytes) ->
    write_bytes(standard_io, Bytes, 'writeBytes:');
writeBytes({beamtalk_string, Bytes}) when is_binary(Bytes) ->
    %% A String is a Binary: its UTF-8 bytes go out unchanged.
    write_bytes(standard_io, Bytes, 'writeBytes:');
writeBytes(Other) ->
    beamtalk_error:raise_type_error(
        'Console', 'writeBytes:', <<"Argument must be a Binary (use print: for text)">>, #{
            got => Other
        }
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
    read(<<>>, readLine).

-doc """
Write a prompt to stdout (no newline), then read one line from stdin.

Same return contract as `readLine`.
""".
-spec readLine(term()) -> beamtalk_string:t() | 'nil'.
readLine(Prompt) ->
    read(render(Prompt), 'readLine:').

-doc """
Read everything left on stdin as one String.

Returns `""` when stdin is already at end of input (including a closed/absent
stdin). Reads through the standard io server in large chunks
(`io:get_chars/3`) with the device switched to binary mode for the read and
restored afterwards, never by taking over file descriptor 0, so a later
`readLine` and an attached REPL still work. Same error contract as `readLine`:
a stdin that closes mid-read ends the read, a genuine read failure raises
`#beamtalk_error{kind = io_error}`.
""".
-spec readAll() -> beamtalk_string:t().
readAll() ->
    %% `standard_io` is in list mode in a Beamtalk process, where each 1 MB
    %% chunk would come back as a million-element character list; binary mode
    %% answers UTF-8 binaries, about 2x faster again (BT-6630).
    Unread = [Bin || Bin <- [erase(?UNREAD)], is_binary(Bin)],
    with_device_option(standard_io, binary, true, false, fun() -> read_all(Unread) end).

-doc """
Run `Block` with each line left on stdin, its line ending stripped. Returns nil.

The lines are those a `readLine` loop answers, each as soon as it arrives. A
stdin that is a regular file is read several times faster than by that loop, in
chunks of a megabyte (`line_source/0`), with the device in binary mode for each
read and never while `Block` runs. See "Unread input" in the module doc for what
a block that stops early leaves behind. Same error contract as `readLine`.
""".
-spec linesDo(fun((beamtalk_string:t()) -> term())) -> 'nil'.
linesDo(Block) when is_function(Block, 1) ->
    lines_do(line_source(), Block);
linesDo(Other) ->
    beamtalk_error:raise_type_error(
        'Console', 'linesDo:', <<"Expected a Block with 1 argument">>, #{got => Other}
    ).

-spec lines_do(beamtalk_line_splitter:source(), fun((beamtalk_string:t()) -> term())) -> 'nil'.
lines_do(Source, Block) ->
    case next_line(Source, 'linesDo:') of
        nil ->
            nil;
        Line ->
            _ = Block(Line),
            lines_do(Source, Block)
    end.

%%% ============================================================================
%%% Public API — terminal
%%%
%%% Asked of the device that `Console` writes to and reads from, so that code
%%% whose output a REPL captures gets `false`: that device knows no `stdout`.
%%% `standard_error` has no such option, but it is always the node's own.
%%% ============================================================================

-doc "Whether what `print:` writes goes to a terminal.".
-spec isTerminal() -> boolean().
isTerminal() ->
    shows_output(
        os:type(), device_option(standard_io, stdout, false), device_columns(standard_io)
    ).

-doc "Whether what `error:` writes goes to a terminal.".
-spec isErrorTerminal() -> boolean().
isErrorTerminal() ->
    shows_output(os:type(), prim_tty:isatty(stderr), device_columns(standard_error)).

-doc "Whether `readLine` reads from a terminal.".
-spec isInputTerminal() -> boolean().
isInputTerminal() ->
    device_option(standard_io, stdin, false) =:= true andalso
        not is_null_stdin(node(group_leader())).

%% The device can be another node's: under a release's `rpc` it is the client's.
%% That node may be plain Erlang, which knows nothing of the null device.
-spec is_null_stdin(node()) -> boolean().
is_null_stdin(Node) when Node =:= node() ->
    beamtalk_null_stdin:is_null();
is_null_stdin(Node) ->
    try
        erpc:call(Node, beamtalk_null_stdin, is_null, [], 5000)
    catch
        _:_ -> false
    end.

-doc """
The width of the terminal that stdout goes to, or else stderr; `nil` when
neither does, or when the terminal doesn't know its width.
""".
-spec columns() -> pos_integer() | 'nil'.
columns() ->
    case {isTerminal(), isErrorTerminal()} of
        {true, _} -> device_columns(standard_io);
        {false, true} -> device_columns(standard_error);
        {false, false} -> nil
    end.

%% Windows takes the null device for a terminal, but one without a width. On Unix
%% a terminal may have none: a pseudo terminal whose size nobody set.
-spec shows_output({atom(), atom()}, term(), pos_integer() | nil) -> boolean().
shows_output({win32, _}, IsTty, Columns) -> IsTty =:= true andalso Columns =/= nil;
shows_output(_OsType, IsTty, _Columns) -> IsTty =:= true.

-spec device_columns(atom()) -> pos_integer() | nil.
device_columns(Device) ->
    try io:columns(Device) of
        {ok, Columns} when Columns > 0 -> Columns;
        _ -> nil
    catch
        _:_ -> nil
    end.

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
        error:Reason:Stacktrace ->
            handle_io_error(write_failure(Device, Reason, Stacktrace), Selector);
        exit:_Reason ->
            nil
    end.

-doc """
The device's own reason for a failed write, where `io` hides it in a `badarg`.

A write that the descriptor refuses (stderr's reader has gone) stops the
`standard_error` server with that reason, which `io:put_chars/2` raises as
`badarg` with the cause `{device, epipe}` (BT-6953). Later writes find no
server under the name: `terminated`.
""".
-spec write_failure(atom(), term(), list()) -> term().
write_failure(Device, badarg, [{_Module, _Function, _Args, Info} | _]) ->
    case proplists:get_value(error_info, Info) of
        #{cause := {device, DeviceReason}} when Device =:= standard_error ->
            stderr_write_failure(os:type(), DeviceReason);
        #{cause := {device, DeviceReason}} ->
            DeviceReason;
        _ ->
            %% `standard_io` is an alias of the group leader, not a name.
            case Device =:= standard_error andalso whereis(Device) =:= undefined of
                true -> terminated;
                false -> badarg
            end
    end;
write_failure(_Device, Reason, _Stacktrace) ->
    Reason.

-doc """
What `standard_error` answered for a write, as a reason `closed_device/1` knows.

On Unix the reason of a write the descriptor refused is a POSIX name. On
Windows it is the system's message text as an atom (`'The pipe is being
closed.\\r\\n'`), in the language of the system, so a hung-up reader cannot be
told from another refusal such as a full disk (BT-7003). The server stops
after every refused write, so on Windows each one counts as `terminated`,
which is what stdout reports for them on every system. `put_chars` is the
one atom that is not about the descriptor: the text could not be encoded.
""".
-spec stderr_write_failure({atom(), atom()}, term()) -> term().
stderr_write_failure({win32, _}, Reason) when is_atom(Reason), Reason =/= put_chars ->
    terminated;
stderr_write_failure(_OsType, Reason) ->
    Reason.

-doc """
Read one line from stdin after writing the (already-rendered) prompt iodata,
applying the read-side error contract.
""".
-spec read(iodata(), atom()) -> beamtalk_string:t() | 'nil'.
read(Prompt, Selector) ->
    case get(?UNREAD) of
        undefined ->
            case read_device(fun() -> io:get_line(standard_io, Prompt) end) of
                eof -> nil;
                {error, Reason} -> raise_io_error(Selector, Reason);
                {ok, Line} -> to_string(strip_eol(Line), Selector)
            end;
        _ ->
            Prompt =:= <<>> orelse write(standard_io, Prompt, Selector),
            next_line(fun read_device_line/0, Selector)
    end.

-doc """
The next line of the unread input followed by what `Source` reads, or `nil` at
end of input. What `Source` read past the line is left as the unread input.
""".
-spec next_line(beamtalk_line_splitter:source(), atom()) -> beamtalk_string:t() | 'nil'.
next_line(Source, Selector) ->
    Unread =
        case get(?UNREAD) of
            undefined -> <<>>;
            Bin -> Bin
        end,
    case beamtalk_line_splitter:next(Unread, Source) of
        {line, Line, Rest} ->
            put_unread(Rest),
            to_string(strip_eol(Line), Selector);
        eof ->
            nil;
        {error, Reason, Rest} ->
            put_unread(Rest),
            raise_io_error(Selector, Reason)
    end.

-spec put_unread(binary()) -> ok.
put_unread(<<>>) ->
    _ = erase(?UNREAD),
    ok;
put_unread(Rest) ->
    _ = put(?UNREAD, Rest),
    ok.

-spec read_device_line() -> {ok, binary()} | eof | {error, term()}.
read_device_line() ->
    read_device(fun() -> io:get_line(standard_io, "") end).

-doc """
How `linesDo:` reads this stdin: a large chunk at a time when it is a regular
file, else a line at a time.

A chunk is answered when it is full or the input ends. On a pipe that stays open
(`tail -f log | program`) or a terminal that would keep back lines that have
arrived, and OTP's io server has no request for "what is there now": it hands
even a `get_until` function one line at a time.
""".
-spec line_source() -> beamtalk_line_splitter:source().
line_source() ->
    %% A capturing device reports no `stdin`; another node's is not our file.
    case
        device_option(standard_io, stdin, undefined) =:= false andalso
            node(group_leader()) =:= node() andalso is_regular_file("/dev/stdin")
    of
        true -> fun read_chunk/0;
        false -> fun read_device_line/0
    end.

%% `/dev/stdin` names what fd 0 is open on. Windows has no such name, so there
%% stdin is read line by line.
-spec is_regular_file(file:filename()) -> boolean().
is_regular_file(Path) ->
    case file:read_file_info(Path) of
        {ok, #file_info{type = regular}} -> true;
        _ -> false
    end.

-doc """
Read a large chunk of stdin.

One request per megabyte instead of one per line is what makes it fast
(BT-6630). `standard_io` is in list mode in a Beamtalk process, where a chunk
would come back as a million-element character list, hence binary mode.
""".
-spec read_chunk() -> {ok, binary()} | eof | {error, term()}.
read_chunk() ->
    with_device_option(standard_io, binary, true, false, fun read_device_chunk/0).

-spec read_device_chunk() -> {ok, binary()} | eof | {error, term()}.
read_device_chunk() ->
    read_device(fun() ->
        io:get_chars(standard_io, "", beamtalk_line_splitter:chunk_size())
    end).

-doc """
Run one read of stdin and classify its answer. End of input is `eof` or a
closed/absent device (the read-side allowlist).
""".
-spec read_device(fun(() -> term())) -> {ok, binary()} | eof | {error, term()}.
read_device(Read) ->
    try Read() of
        eof -> eof;
        {error, Reason} -> read_failure(Reason);
        Data -> {ok, to_binary(Data)}
    catch
        error:Reason -> read_failure(Reason);
        %% A dead io-server process surfaces as an exit-class exception: the
        %% closed/absent-stdin case, treated as end of input.
        exit:_Reason -> eof
    end.

-spec read_failure(term()) -> eof | {error, term()}.
read_failure(Reason) ->
    case closed_device(Reason) of
        true -> eof;
        false -> {error, Reason}
    end.

-doc """
Read chunks until end of input, collecting them newest-first in `Acc`, then
join once. What was read before a failure stays as the unread input.
""".
-spec read_all([binary()]) -> beamtalk_string:t().
read_all(Acc) ->
    case read_device_chunk() of
        {ok, Chunk} ->
            read_all([Chunk | Acc]);
        eof ->
            joined(Acc);
        {error, Reason} ->
            put_unread(iolist_to_binary(lists:reverse(Acc))),
            raise_io_error(readAll, Reason)
    end.

-spec joined([binary()]) -> beamtalk_string:t().
joined(Acc) ->
    to_string(iolist_to_binary(lists:reverse(Acc)), readAll).

-doc """
Write raw bytes to a device with the same error contract as `write/3`.

A latin1 device passes bytes through untouched, so the device is switched to
latin1 for the one request and restored afterwards.
""".
-spec write_bytes(atom(), binary(), atom()) -> 'nil'.
write_bytes(Device, Bytes, Selector) ->
    %% The switch, the write and the restore run in a helper that is not linked
    %% to the caller: if the caller is killed mid-write (a linked crash, a
    %% supervisor shutdown) the helper still finishes and restores the encoding,
    %% so the node's stdout is never left in latin1. The lock makes concurrent
    %% `writeBytes:` calls take turns (they would otherwise save and restore each
    %% other's encoding). The helper inherits the caller's group leader.
    Tag = make_ref(),
    Caller = self(),
    {_Pid, MRef} = spawn_monitor(fun() ->
        Result =
            try
                %% Node-wide key: processes with different group leaders (an
                %% application master forwards to `user`) can share one device
                %% and one encoding, so the key cannot be the group leader.
                case
                    beamtalk_fifo_lock:with_lock(?MODULE, infinity, fun() ->
                        with_latin1_device(Device, fun() ->
                            io:request(Device, {put_chars, latin1, Bytes})
                        end)
                    end)
                of
                    {ok, Written} -> Written;
                    {error, _} = LockError -> LockError
                end
            catch
                Class:Reason -> {raised, Class, Reason}
            end,
        Caller ! {Tag, Result}
    end),
    receive
        {Tag, Result0} ->
            erlang:demonitor(MRef, [flush]),
            write_bytes_result(Result0, Selector);
        %% The helper died without answering: treat as a closed device.
        {'DOWN', MRef, process, _, _} ->
            nil
    end.

-spec write_bytes_result(term(), atom()) -> 'nil'.
write_bytes_result(ok, _Selector) -> nil;
write_bytes_result({error, Reason}, Selector) -> handle_io_error(Reason, Selector);
write_bytes_result({raised, error, Reason}, Selector) -> handle_io_error(Reason, Selector);
%% A dead io server (exit-class) is the closed-device case, as in write/3.
write_bytes_result(_Other, _Selector) -> nil.

-doc """
Run `Fun` with `Device` in latin1 (a byte pass-through), then restore the
previous encoding even if `Fun` raises. If the device refuses the switch
(or is gone) `Fun` runs as is.
""".
-spec with_latin1_device(atom(), fun(() -> T)) -> T when T :: term().
with_latin1_device(Device, Fun) ->
    with_device_option(Device, encoding, latin1, unicode, Fun).

-doc """
Run `Fun` with the io option `Key` of `Device` set to `Wanted`, then restore
the previous value even if `Fun` raises. `Default` is the value assumed when
the device does not report `Key`. If the device refuses the switch (or is
gone) `Fun` runs as is, so `Fun` must cope with the unswitched device. A
caller killed during `Fun` leaves the option switched.
""".
-spec with_device_option(atom(), atom(), term(), term(), fun(() -> T)) -> T when T :: term().
with_device_option(Device, Key, Wanted, Default, Fun) ->
    Previous = device_option(Device, Key, Default),
    Switched = Previous =/= Wanted andalso set_option(Device, Key, Wanted) =:= ok,
    try
        Fun()
    after
        case Switched of
            true ->
                _ = set_option(Device, Key, Previous),
                ok;
            false ->
                ok
        end
    end.

-spec device_option(atom(), atom(), term()) -> term().
device_option(Device, Key, Default) ->
    try io:getopts(Device) of
        Opts when is_list(Opts) -> proplists:get_value(Key, Opts, Default);
        _ -> Default
    catch
        _:_ -> Default
    end.

-spec set_option(atom(), atom(), term()) -> ok | {error, term()}.
set_option(Device, Key, Value) ->
    try io:setopts(Device, [{Key, Value}]) of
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

-doc "Convert io:get_line/2 output (a codepoint list or binary) to a UTF-8 binary.".
-spec to_binary(string() | binary()) -> binary().
to_binary(Data) when is_binary(Data) ->
    Data;
to_binary(Data) when is_list(Data) ->
    case unicode:characters_to_binary(Data) of
        Bin when is_binary(Bin) -> Bin;
        _ -> iolist_to_binary(Data)
    end.

-doc """
Construct the declared `String` from a line of input (BT-6389).

A bare binary is a `Binary`, so the line is validated and wrapped through
`beamtalk_primitive:string_from_binary/1`. Bytes that are not valid UTF-8
cannot be a `String`; that is a genuine read failure and raises
`#beamtalk_error{kind = io_error}` rather than building a mis-tagged `String`.
""".
-spec to_string(binary(), atom()) -> beamtalk_string:t() | no_return().
to_string(Bin, Selector) ->
    case beamtalk_primitive:is_utf8(Bin) of
        true -> beamtalk_primitive:string_from_binary(Bin);
        false -> raise_io_error(Selector, invalid_utf8)
    end.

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
