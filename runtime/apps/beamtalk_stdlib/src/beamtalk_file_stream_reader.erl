%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_file_stream_reader).

%%% **DDD Context:** Object System Context

-moduledoc """
Read-only descriptor for a FIFO or character device that answers data as it
arrives.

## Why this exists

A descriptor from `file:open/2` reads through the `prim_file` NIF, and its read
loops until the requested size is filled or the file ends. On a regular file
that is the same as one `read(2)`. On a pipe or a terminal it is not: a
`file:read_line/1` on `/dev/stdin` asks for a whole read-ahead chunk, so it
answers nothing until the writer has sent that many bytes or closed the pipe.
`File open: "/dev/stdin" do: [:h | h lines do: …]` then sees every line at once,
at end-of-file, instead of one at a time (BT-6643). Nothing else in the node is
held up meanwhile: the read blocks one dirty I/O scheduler and no lock that code
loading or any other process needs.

## How it reads

`open/1` starts a process that opens the path `raw` (only to own the file
descriptor), takes its descriptor number with `prim_file:get_handle/1`, and
reads it through an `{fd, In, In}` port. The port driver polls the descriptor
and hands over each chunk as soon as `read(2)` returns it, so a line is
answered as soon as its newline arrives.

The port is open only while a request is waiting for data, so nothing reads
ahead of the consumer: a fast writer fills the pipe and blocks, instead of
filling this process's mailbox. Closing a port leaves the descriptor open; the
`raw` handle closes it when the reader closes.

The process speaks the Erlang I/O protocol, so `file:read_line/1`,
`file:read/2` and `file:close/1` work on it exactly as on a `file_io_server`:

* `get_line` answers a line with its newline, or the unterminated tail at end
  of file, or `eof`.
* `get_chars` answers `N` bytes, or fewer only at end of file (the
  `FileHandle>>read:` contract).
* Bytes come back as they were read, encoded `latin1` (raw bytes), the same as
  a binary `file_io_server`; UTF-8 checking stays with the caller (BT-6585).
* Writes answer `{error, ebadf}`, `position` answers `{error, espipe}`.

Like a `file_io_server`, it monitors the process that opened it and closes
when that process exits.

`wants_stream_reader/1` says which paths should come here, and why only on
Linux. On macOS, the BSDs and Windows a program that reads a pipe gets the
`file:open/2` behaviour above: every line and the end of file, but in chunks,
once the writer has filled one or closed the pipe.
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("kernel/include/file.hrl").

-export([open/1, wants_stream_reader/1]).

-ifdef(TEST).
%% Expose the device-number classifier for EUnit.
-export([terminal_device/1]).
-endif.

-record(st, {
    owner_mon :: reference(),
    raw :: file:fd(),
    fd :: non_neg_integer(),
    buf = <<>> :: binary(),
    eof = false :: boolean(),
    %% The posix reason a read failed with, answered once the buffer is empty.
    error = none :: none | term()
}).

-type st() :: #st{}.

%% `st_mode` file-type bits (POSIX `<sys/stat.h>`).
-define(S_IFMT, 8#170000).
-define(S_IFCHR, 8#020000).

%%% ============================================================================
%%% API
%%% ============================================================================

-doc """
Whether a read-only open of `PathStr` should use `open/1`.

True on Linux for a FIFO or a terminal: the reads that would otherwise wait
for a full chunk. `read_file_info/1` follows a symlink such as `/dev/stdin`.
False for a regular file, a directory, a path that does not exist (the caller
reports the open error), and any other device (`/dev/null`, a disk, a tape),
which keeps `position` and `seek:` through `file:open/2`. The decision uses
metadata only: opening a device just to probe it has side effects on some
(a tape rewinds on close, a watchdog stays armed).

Linux only. The port switches its descriptor to `O_NONBLOCK`, a flag of the
open file description. On Linux, opening `/dev/stdin` (`/proc/self/fd/0`)
creates a new description, so the flag stays with this reader. On macOS and
the BSDs, opening `/dev/fd/0` duplicates fd 0, and the description is shared
with the runtime's own stdin and, on a terminal, the parent shell; a VM that
halted mid-read could leave the shell's terminal non-blocking. The VM also
polls with `kqueue` on macOS, which does not report the end of file of a FIFO:
a read that waits for it would never answer (BT-6821). On Windows,
`prim_file:get_handle/1` answers a `HANDLE`, not a C runtime descriptor.
Those systems keep the `file:open/2` behaviour.
""".
-spec wants_stream_reader(file:filename_all()) -> boolean().
wants_stream_reader(PathStr) ->
    case os:type() of
        {unix, linux} ->
            case file:read_file_info(PathStr) of
                {ok, #file_info{type = other}} ->
                    true;
                {ok, #file_info{type = device, mode = Mode, minor_device = Rdev}} ->
                    %% A character device: majors 3 and 136-143 also name
                    %% block devices (IDE disks, DAC960), which can seek.
                    Mode band ?S_IFMT =:= ?S_IFCHR andalso terminal_device(Rdev);
                _ ->
                    false
            end;
        _ ->
            false
    end.

-doc """
Whether a Linux device number names a terminal.

For a device, `#file_info.minor_device` holds the whole `st_rdev`; the major
number is decoded as glibc's `gnu_dev_major` does. The majors are the
terminal ones from the kernel's `devices.txt`: BSD pty slaves (3), virtual
consoles and serial ports (4), `/dev/tty` and `/dev/console` (5), Unix98 pty
slaves (136-143), USB modems (166), USB serial (188) and low-density serial
ports (204). A terminal not in this list keeps `file:open/2`, which still
reads it, only a whole chunk at a time.
""".
-spec terminal_device(non_neg_integer()) -> boolean().
terminal_device(Rdev) ->
    Major = ((Rdev bsr 8) band 16#fff) bor ((Rdev bsr 32) band (bnot 16#fff)),
    lists:member(Major, [3, 4, 5, 166, 188, 204]) orelse (Major >= 136 andalso Major =< 143).

-doc """
Open `PathStr` for reading and answer the reader process as an I/O device.

The calling process owns the reader: it closes when the caller exits. Linux
only: call it for a path `wants_stream_reader/1` accepts.
Answers `{error, Reason}` with the posix reason when the path cannot be
opened.
""".
-spec open(file:filename_all()) -> {ok, pid()} | {error, term()}.
open(PathStr) ->
    Owner = self(),
    Ref = make_ref(),
    {Pid, Mon} = spawn_monitor(fun() -> init(Owner, Ref, PathStr) end),
    receive
        {Ref, {ok, Pid}} ->
            erlang:demonitor(Mon, [flush]),
            {ok, Pid};
        {Ref, {error, _} = Error} ->
            erlang:demonitor(Mon, [flush]),
            Error;
        {'DOWN', Mon, process, Pid, Reason} ->
            {error, Reason}
    end.

%%% ============================================================================
%%% Reader process
%%% ============================================================================

-spec init(pid(), reference(), file:filename_all()) -> ok.
init(Owner, Ref, PathStr) ->
    logger:set_process_metadata(#{domain => [beamtalk, stdlib]}),
    %% A port that fails a read exits with the posix reason; trapping turns
    %% that into `{error, Reason}` for the waiting caller.
    process_flag(trap_exit, true),
    OwnerMon = erlang:monitor(process, Owner),
    case file:open(PathStr, [read, binary, raw]) of
        {ok, Raw} ->
            %% `prim_file:get_handle/1` is exported but undocumented OTP API
            %% (it backs `file:sendfile/5`). If a later OTP drops or changes
            %% it, this open fails, and so does every FIFO test in
            %% `beamtalk_file_stream_reader_tests`, which the otp-window run
            %% covers.
            case prim_file:get_handle(Raw) of
                <<FdNum:32/native-signed>> when FdNum >= 0 ->
                    Owner ! {Ref, {ok, self()}},
                    loop(#st{owner_mon = OwnerMon, raw = Raw, fd = FdNum});
                Other ->
                    _ = file:close(Raw),
                    Owner ! {Ref, {error, {no_descriptor, Other}}},
                    ok
            end;
        {error, _} = Error ->
            Owner ! {Ref, Error},
            ok
    end.

-spec loop(st()) -> ok.
loop(#st{owner_mon = OwnerMon} = St) ->
    receive
        {io_request, From, ReplyAs, Request} ->
            {Reply, St1} = io_request(Request, St),
            From ! {io_reply, ReplyAs, Reply},
            loop(St1);
        {file_request, From, Ref, close} ->
            close(St),
            From ! {file_reply, Ref, ok},
            ok;
        {file_request, From, Ref, Request} ->
            From ! {file_reply, Ref, file_request(Request)},
            loop(St);
        {'DOWN', OwnerMon, process, _, _} ->
            close(St),
            ok;
        {'EXIT', Port, _} when is_port(Port) ->
            %% A closed port's link; nothing to do.
            loop(St);
        Unexpected ->
            ?LOG_WARNING("File stream reader ignored a message", #{message => Unexpected}),
            loop(St)
    end.

-spec close(st()) -> ok.
close(#st{raw = Raw}) ->
    _ = file:close(Raw),
    ok.

-spec file_request(term()) -> {error, atom()}.
file_request({position, _}) -> {error, espipe};
file_request(_) -> {error, enotsup}.

-spec io_request(term(), st()) -> {term(), st()}.
io_request({get_line, Encoding, _Prompt}, St) ->
    get_line(Encoding, St);
io_request({get_line, _Prompt}, St) ->
    get_line(latin1, St);
io_request({get_chars, Encoding, _Prompt, Count}, St) when is_integer(Count), Count >= 0 ->
    get_chars(Encoding, Count, St);
io_request({get_chars, _Prompt, Count}, St) when is_integer(Count), Count >= 0 ->
    get_chars(latin1, Count, St);
io_request(getopts, St) ->
    {[{binary, true}, {encoding, latin1}], St};
io_request({put_chars, _, _}, St) ->
    {{error, ebadf}, St};
io_request({put_chars, _, _, _, _}, St) ->
    {{error, ebadf}, St};
io_request(_, St) ->
    {{error, request}, St}.

-spec get_line(latin1 | unicode | utf8, st()) -> {term(), st()}.
get_line(Encoding, St0) ->
    %% Only the new chunk can hold the first newline, so scan just that: a long
    %% line arriving in many chunks stays linear.
    St = fill(fun(_Buf, New) -> binary:match(New, <<"\n">>) =/= nomatch end, St0),
    case {binary:match(St#st.buf, <<"\n">>), St#st.buf} of
        {{Pos, 1}, Buf} ->
            <<Line:(Pos + 1)/binary, Rest/binary>> = Buf,
            {encode(Encoding, Line), St#st{buf = Rest}};
        {nomatch, <<>>} ->
            {at_end(St), St};
        {nomatch, Tail} ->
            {encode(Encoding, Tail), St#st{buf = <<>>}}
    end.

-spec get_chars(latin1 | unicode | utf8, non_neg_integer(), st()) -> {term(), st()}.
get_chars(Encoding, 0, St) ->
    {encode(Encoding, <<>>), St};
get_chars(Encoding, Count, St0) ->
    St = fill(fun(Buf, _New) -> byte_size(Buf) >= Count end, St0),
    case St#st.buf of
        <<>> ->
            {at_end(St), St};
        <<Chunk:Count/binary, Rest/binary>> ->
            {encode(Encoding, Chunk), St#st{buf = Rest}};
        Short ->
            {encode(Encoding, Short), St#st{buf = <<>>}}
    end.

-doc "What a read answers once the buffer is empty and no more will come.".
-spec at_end(st()) -> eof | {error, term()}.
at_end(#st{error = none}) -> eof;
at_end(#st{error = Reason}) -> {error, Reason}.

-spec encode(latin1 | unicode | utf8, binary()) -> binary().
encode(latin1, Bytes) -> Bytes;
%% A unicode request on a latin1 device widens each byte to a code point, as
%% `file_io_server` does for a file opened without an `encoding` option.
encode(_Unicode, Bytes) -> unicode:characters_to_binary(Bytes, latin1, unicode).

-doc """
Read until `Done(Buffer, NewChunk)` holds, or the descriptor reports end of
file or a read error.

The port lives only for this call, so the descriptor is read only while
somebody waits. If the owner exits mid-read the reader closes and exits.
""".
-spec fill(fun((binary(), binary()) -> boolean()), st()) -> st().
fill(Done, #st{buf = Buf, eof = Eof} = St) ->
    case Eof orelse Done(Buf, Buf) of
        true ->
            St;
        false ->
            Port = erlang:open_port({fd, St#st.fd, St#st.fd}, [in, binary, eof, stream]),
            St1 = fill_from(Port, Done, St),
            ok = close_port(Port),
            drain(Port, St1)
    end.

-spec fill_from(port(), fun((binary(), binary()) -> boolean()), st()) -> st().
fill_from(Port, Done, #st{owner_mon = OwnerMon} = St) ->
    receive
        {Port, {data, Data}} ->
            Buf = <<(St#st.buf)/binary, Data/binary>>,
            case Done(Buf, Data) of
                true -> St#st{buf = Buf};
                false -> fill_from(Port, Done, St#st{buf = Buf})
            end;
        {Port, eof} ->
            St#st{eof = true};
        {'EXIT', Port, Reason} ->
            %% The port died on a failed read (`eio` after a terminal
            %% hangup, say). Treat it as the end, reporting the reason.
            St#st{eof = true, error = Reason};
        {'DOWN', OwnerMon, process, _, _} ->
            close_port(Port),
            close(St),
            exit(normal)
    end.

-spec close_port(port()) -> ok.
close_port(Port) ->
    try erlang:port_close(Port) of
        true -> ok
    catch
        error:badarg -> ok
    end.

-doc """
Keep the data a closed port had already delivered.

`port_close/1` is synchronous, so every chunk the port read before it closed
is already in the mailbox, and none comes after.
""".
-spec drain(port(), st()) -> st().
drain(Port, St) ->
    receive
        {Port, {data, Data}} -> drain(Port, St#st{buf = <<(St#st.buf)/binary, Data/binary>>});
        {Port, eof} -> drain(Port, St#st{eof = true});
        {'EXIT', Port, normal} -> drain(Port, St);
        {'EXIT', Port, Reason} -> drain(Port, St#st{eof = true, error = Reason})
    after 0 -> St
    end.
