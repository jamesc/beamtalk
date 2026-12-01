%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_io_capture).

%%% **DDD Context:** REPL Session Context

-moduledoc """
IO capture for Beamtalk REPL evaluation.

Captures stdout during eval by temporarily replacing the group_leader
with a custom IO server process.
Optionally forwards IO chunks to a subscriber for streaming.
Handles stdin requests by forwarding to subscriber.

Extracted from beamtalk_repl_eval.erl.
""".

-include_lib("kernel/include/logger.hrl").

-export([start/0, start/1, stop/1]).

%% Exported for testing
-ifdef(TEST).
-export([
    io_capture_loop/3,
    io_passthrough_loop/1,
    reset_captured_group_leaders/2,
    is_stdin_request/1,
    handle_stdin_request/2,
    prompt_to_binary/1,
    handle_io_request/2
]).
-endif.

-define(IO_CAPTURE_TIMEOUT, 5000).
%% Timeout for stdin input during eval (30 seconds)
-define(STDIN_TIMEOUT, 30000).

-doc """
Start capturing IO output for the current process.
Convenience wrapper for start(undefined).
""".
% elp:fixme W0048 intentional suppression for dynamic dispatch
-dialyzer({no_unused, start/0}).
-spec start() -> {pid(), pid()}.
start() ->
    start(undefined).

-doc """
Start capturing IO output with optional streaming subscriber.
When Subscriber is a pid, each IO chunk is forwarded as {eval_out, Chunk}.
""".
-spec start(pid() | undefined) -> {pid(), pid()}.
start(Subscriber) ->
    OldGL = group_leader(),
    %% BT-5418: the caller's evaluation output limit, if it has one.
    Owner = self(),
    Bytes = beamtalk_eval_limits:output_limit_bytes(),
    CapturePid = spawn(fun() ->
        %% An owner killed mid-eval (its heap limit, an interrupt) never calls
        %% stop/1: the monitor lets the capture hand its children back to the
        %% original group leader and not wait forever.
        Ref = erlang:monitor(process, Owner),
        Limit = #{
            owner => Owner,
            ref => Ref,
            old_gl => OldGL,
            bytes => Bytes,
            owner_bytes => 0,
            dropped => false,
            over => false
        },
        io_capture_loop(<<>>, Subscriber, Limit)
    end),
    group_leader(CapturePid, self()),
    {CapturePid, OldGL}.

-doc """
Stop capturing IO and return all captured output as a binary.
Restores the original group_leader. Returns <<>> on timeout or if
the capture process has already exited.

After restoring the eval process's group_leader, also resets
the group_leader of any processes that inherited the capture process
as their group_leader during eval (e.g., spawned actors).
""".
-spec stop({pid(), pid()}) -> binary().
stop({CapturePid, OldGL}) ->
    group_leader(OldGL, self()),
    %% Reset group_leader for any processes spawned during eval
    %% that inherited the capture process as their group_leader.
    reset_captured_group_leaders(CapturePid, OldGL),
    case is_process_alive(CapturePid) of
        true ->
            CapturePid ! {get_captured, self(), OldGL},
            receive
                {captured_output, Output, Overflowed} ->
                    %% BT-5418: output past the limit was refused; the
                    %% evaluation's result becomes the output-limit error.
                    case Overflowed of
                        true -> beamtalk_eval_limits:mark_output_exceeded();
                        false -> ok
                    end,
                    Output
            after ?IO_CAPTURE_TIMEOUT ->
                ?LOG_WARNING("IO capture output retrieval timed out", #{
                    domain => [beamtalk, runtime]
                }),
                <<>>
            end;
        false ->
            <<>>
    end.

-doc """
IO server loop that captures put_chars output.
Handles both {put_chars, Enc, Chars} and {put_chars, Enc, Mod, Func, Args}
(the latter is used by io:format).
When Subscriber is a pid, forwards each chunk as {eval_out, Chunk}.
When Subscriber is a pid, handles get_line/get_chars/get_until by
sending {need_input, CapturePid, Prompt} to Subscriber and waiting for
{stdin_input, Data} response.
After capture stops, proxies IO to the original group_leader so that
processes spawned during eval still have a working IO path.

`Limit` holds the captured output to a size (BT-5418). Output past it is not
kept. A write past it from the evaluation worker (the owner) is refused with an
I/O error, so a loop that floods stdout stops, and the overflow is reported to
the worker when it collects the output (`stop/1`). A write past it from a
process the evaluation started is dropped, and neither that process nor the
evaluation fails for it. If the owner dies without collecting the output, the
processes still writing here are handed back to the original group leader.
""".
-spec io_capture_loop(binary(), pid() | undefined, output_limit()) -> ok.
io_capture_loop(Buffer, Subscriber, Limit) ->
    receive
        {io_request, From, ReplyAs, Request} ->
            case is_stdin_request(Request) of
                {true, Prompt} ->
                    %% Handle stdin request
                    Reply = handle_stdin_request(Subscriber, Prompt),
                    From ! {io_reply, ReplyAs, Reply},
                    io_capture_loop(Buffer, Subscriber, Limit);
                false ->
                    {Reply, NewBuffer} = handle_io_request(Request, Buffer),
                    Added = byte_size(NewBuffer) - byte_size(Buffer),
                    case charge(From, Added, byte_size(Buffer), Limit) of
                        {keep, Limit1} ->
                            From ! {io_reply, ReplyAs, Reply},
                            forward_chunk(Subscriber, Buffer, NewBuffer),
                            io_capture_loop(NewBuffer, Subscriber, Limit1);
                        {drop, Limit1} ->
                            From ! {io_reply, ReplyAs, Reply},
                            stream_note_once(Subscriber, Limit, Limit1),
                            io_capture_loop(Buffer, Subscriber, Limit1);
                        over ->
                            From ! {io_reply, ReplyAs, {error, eval_output_limit}},
                            io_capture_loop(Buffer, Subscriber, Limit#{over => true})
                    end
            end;
        {get_captured, Pid, OldGL} ->
            demonitor_owner(Limit),
            Pid ! {captured_output, kept_output(Buffer, Limit), maps:get(over, Limit)},
            io_passthrough_loop(OldGL);
        {'DOWN', Ref, process, _Owner, _Reason} when Ref =:= map_get(ref, Limit) ->
            OldGL = map_get(old_gl, Limit),
            reset_captured_group_leaders(self(), OldGL),
            io_passthrough_loop(OldGL)
    end.

-type output_limit() :: #{
    owner := pid() | undefined,
    bytes := pos_integer() | unlimited,
    owner_bytes := non_neg_integer(),
    dropped := boolean(),
    over := boolean(),
    ref := reference(),
    old_gl := pid()
}.

%% What to do with a write of `Added` bytes from `From`, with `Held` bytes
%% kept so far. At most the limit is ever kept, whoever wrote it. Only the
%% evaluation's own writes (the owner's) count towards its limit: the owner's
%% write past it is refused (`over`), and so is every owner write after that,
%% so none of the evaluation's own later writes are kept after a refused one
%% (a child's may still fit). A write that is accepted but does not
%% fit in what is kept (a child's, or the owner's once children filled the
%% buffer) is dropped, and the output is marked truncated.
-spec charge(pid(), non_neg_integer(), non_neg_integer(), output_limit()) ->
    {keep | drop, output_limit()} | over.
charge(_From, _Added, _Held, #{bytes := unlimited} = Limit) ->
    {keep, Limit};
charge(Owner, Added, _Held, #{owner := Owner, over := true}) when Added > 0 ->
    over;
charge(Owner, Added, Held, #{owner := Owner, bytes := Bytes, owner_bytes := Own} = Limit) when
    Own + Added =< Bytes
->
    keep_if_room(Added, Held, Limit#{owner_bytes => Own + Added});
charge(Owner, _Added, _Held, #{owner := Owner}) ->
    over;
charge(_Child, Added, Held, Limit) ->
    keep_if_room(Added, Held, Limit).

-spec keep_if_room(non_neg_integer(), non_neg_integer(), output_limit()) ->
    {keep | drop, output_limit()}.
keep_if_room(Added, Held, #{bytes := Bytes} = Limit) when Held + Added =< Bytes ->
    {keep, Limit};
keep_if_room(_Added, _Held, Limit) ->
    {drop, Limit#{dropped => true}}.

%% The output to hand back: what was kept, with a note when writes the
%% evaluation was not failed for were dropped (an over-limit evaluation's
%% error already says its output was truncated).
-spec kept_output(binary(), output_limit()) -> binary().
kept_output(Buffer, #{dropped := true, over := false} = Limit) ->
    <<Buffer/binary, (truncation_note(Limit))/binary>>;
kept_output(Buffer, _Limit) ->
    Buffer.

-spec truncation_note(output_limit()) -> binary().
truncation_note(#{bytes := Bytes}) ->
    Mb = Bytes div beamtalk_eval_limits:mb_to_bytes(1),
    iolist_to_binary(
        io_lib:format("~n[output truncated: the evaluation output limit (~B MB) was reached]~n", [
            Mb
        ])
    ).

%% Stream the truncation note the first time output is dropped: a streaming
%% client (the REPL) prints chunks and never sees the final buffer.
-spec stream_note_once(pid() | undefined, output_limit(), output_limit()) -> ok.
stream_note_once(Subscriber, #{dropped := false}, #{dropped := true} = Limit1) ->
    forward_chunk(Subscriber, <<>>, truncation_note(Limit1));
stream_note_once(_Subscriber, _Limit, _Limit1) ->
    ok.

-spec demonitor_owner(output_limit()) -> ok.
demonitor_owner(#{ref := Ref}) ->
    erlang:demonitor(Ref, [flush]),
    ok.

%% Forward the chunk `NewBuffer` added to `Buffer` to a streaming subscriber.
-spec forward_chunk(pid() | undefined, binary(), binary()) -> ok.
forward_chunk(Subscriber, Buffer, NewBuffer) when
    is_pid(Subscriber), byte_size(NewBuffer) > byte_size(Buffer)
->
    Chunk = binary:part(NewBuffer, byte_size(Buffer), byte_size(NewBuffer) - byte_size(Buffer)),
    Subscriber ! {eval_out, Chunk},
    ok;
forward_chunk(_Subscriber, _Buffer, _NewBuffer) ->
    ok.

-doc """
After capture, forward all IO to the original group_leader.
Keeps this process alive so spawned children don't get a dead group_leader.
Exits after 60 seconds of inactivity to avoid leaking processes.
""".
-spec io_passthrough_loop(pid()) -> ok.
io_passthrough_loop(OldGL) ->
    receive
        {io_request, From, ReplyAs, Request} ->
            OldGL ! {io_request, From, ReplyAs, Request},
            io_passthrough_loop(OldGL)
    after 60000 ->
        ok
    end.

-doc """
Reset group_leader for processes that inherited the capture process.
Scans all processes to find those whose group_leader is the capture
process and resets them to the original group_leader.
""".
-spec reset_captured_group_leaders(pid(), pid()) -> ok.
reset_captured_group_leaders(CapturePid, OldGL) ->
    lists:foreach(
        fun(Pid) ->
            case Pid =/= self() andalso is_process_alive(Pid) of
                true ->
                    case erlang:process_info(Pid, group_leader) of
                        {group_leader, CapturePid} ->
                            %% Guard against TOCTOU race — Pid may die
                            %% between is_process_alive/1 and group_leader/2.
                            try
                                group_leader(OldGL, Pid)
                            catch
                                error:badarg -> ok
                            end;
                        {group_leader, _} ->
                            % Different GL, leave it alone
                            ok;
                        undefined ->
                            % Process died between checks, nothing to do
                            ok
                    end;
                false ->
                    ok
            end
        end,
        erlang:processes()
    ).

-doc """
Check if an IO request is a stdin (input) request.
Returns {true, Prompt} for get_line/get_chars/get_until, false otherwise.
Supports the Erlang IO protocol input requests.
""".
-spec is_stdin_request(term()) -> {true, binary()} | false.
is_stdin_request({get_line, _Encoding, Prompt}) ->
    {true, prompt_to_binary(Prompt)};
is_stdin_request({get_line, Prompt}) ->
    {true, prompt_to_binary(Prompt)};
is_stdin_request({get_chars, _Encoding, Prompt, _Count}) ->
    {true, prompt_to_binary(Prompt)};
is_stdin_request({get_chars, Prompt, _Count}) ->
    {true, prompt_to_binary(Prompt)};
is_stdin_request({get_until, _Encoding, Prompt, _Mod, _Func, _Args}) ->
    {true, prompt_to_binary(Prompt)};
is_stdin_request({get_until, Prompt, _Mod, _Func, _Args}) ->
    {true, prompt_to_binary(Prompt)};
is_stdin_request(_) ->
    false.

-doc "Convert an IO prompt to a binary string.".
-spec prompt_to_binary(term()) -> binary().
prompt_to_binary(Prompt) when is_binary(Prompt) -> Prompt;
prompt_to_binary(Prompt) when is_list(Prompt) ->
    try unicode:characters_to_binary(Prompt, utf8) of
        Bin when is_binary(Bin) -> Bin;
        _ -> <<"? ">>
    catch
        _:_ -> <<"? ">>
    end;
prompt_to_binary(Prompt) when is_atom(Prompt) ->
    atom_to_binary(Prompt, utf8);
prompt_to_binary(_) ->
    <<"? ">>.

-doc """
Handle a stdin IO request by notifying the subscriber and waiting for input.
When no subscriber is present (sync eval), returns {error, enotsup}.
Sends {need_input, CapturePid, Ref, Prompt} to subscriber, waits for
{stdin_input, Ref, Data} response with timeout. The Ref prevents late replies
from a timed-out prompt being consumed by a subsequent prompt.
""".
-spec handle_stdin_request(pid() | undefined, binary()) -> term().
handle_stdin_request(undefined, _Prompt) ->
    {error, enotsup};
handle_stdin_request(Subscriber, Prompt) when is_pid(Subscriber) ->
    Ref = make_ref(),
    Subscriber ! {need_input, self(), Ref, Prompt},
    receive
        {stdin_input, Ref, Data} when is_binary(Data) ->
            Data;
        {stdin_input, Ref, eof} ->
            eof
    after ?STDIN_TIMEOUT ->
        ?LOG_WARNING("Stdin input timed out after ~pms", [?STDIN_TIMEOUT], #{
            domain => [beamtalk, runtime]
        }),
        {error, timeout}
    end.

-doc """
Handle a single IO protocol request.
Always replies ok for output requests to avoid changing program behavior.
""".
-spec handle_io_request(term(), binary()) -> {term(), binary()}.
handle_io_request({put_chars, Encoding, Chars}, Buffer) ->
    try unicode:characters_to_binary(Chars, Encoding, utf8) of
        Bin when is_binary(Bin) -> {ok, <<Buffer/binary, Bin/binary>>};
        _ -> {ok, Buffer}
    catch
        _:_ -> {ok, Buffer}
    end;
handle_io_request({put_chars, Chars}, Buffer) ->
    %% Legacy IO protocol form without encoding
    try unicode:characters_to_binary(Chars, latin1, utf8) of
        Bin when is_binary(Bin) -> {ok, <<Buffer/binary, Bin/binary>>};
        _ -> {ok, Buffer}
    catch
        _:_ -> {ok, Buffer}
    end;
handle_io_request({put_chars, Encoding, Mod, Func, Args}, Buffer) ->
    try unicode:characters_to_binary(apply(Mod, Func, Args), Encoding, utf8) of
        Bin when is_binary(Bin) -> {ok, <<Buffer/binary, Bin/binary>>};
        _ -> {ok, Buffer}
    catch
        _:_ -> {ok, Buffer}
    end;
handle_io_request(_Other, Buffer) ->
    {{error, enotsup}, Buffer}.
