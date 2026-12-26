%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Object System Context

-module(beamtalk_transcript_handler).
-moduledoc """
The logger handler that prints a program's `Transcript` on stdout (BT-7140).

`logger` runs a handler in the process that logs, and this one writes there, to
this node's `user`, and waits for the io server's answer, as `Console` does. So
a program that prints faster than its reader reads is slowed down, and there is
no queue whose lines could be dropped or still be waiting when the program ends.
`logger_std_h` has one, with limits meant for log messages: it writes at most
500 in a second.

The writer cannot wait for itself: `user` is OTP's own process, which only
handles io requests, and the text is made before the request is sent. A `user`
that ends while a writer waits ends the wait with an error.

A process whose group leader is on another node, one started from there, say,
also sends the line to that leader (BT-7143).
`beamtalk_logging_config:transcript_leader_metadata/0` names the leader. It
does not wait for that answer: the other node is a reader this program does not
control (`bin/<name> rpc`, a remote shell), and one that stops reading, or goes
away, must not stop the processes here, which may keep its group leader for as
long as they live. What that node has not yet written waits there, in its
leader's mailbox. Lines of one process arrive in the order printed. The other
node's Logger configuration does not apply to the line.
""".

-behaviour(logger_handler).

-export([log/2]).

-spec log(logger:log_event(), logger:handler_config()) -> ok.
log(#{meta := Meta} = Event, #{formatter := {Formatter, FormatterConfig}}) ->
    try
        %% Made once, for both copies; the request to the leader carries a binary.
        Text = unicode:characters_to_binary(Formatter:format(Event, FormatterConfig)),
        write_user(Text),
        case Meta of
            #{beamtalk_transcript_leader := Leader} -> send(Leader, Text);
            #{} -> ok
        end
    catch
        %% An exception that leaves `log/2` makes `logger` remove the handler,
        %% and with it every later line: only this one is lost.
        _:_ -> ok
    end.

-spec write_user(unicode:chardata()) -> ok.
write_user(Text) ->
    try
        io:put_chars(user, Text)
    catch
        %% The reader has gone (`| head -1`), or it refuses this text. Caught
        %% here so that the line still goes to a leader on another node.
        _:_ -> ok
    end.

%% The io protocol's write request, without the wait for its reply.
%%
%% `noconnect`: a node that has gone is not dialled again, from the printing
%% process, for each line. The send does suspend while the connection's buffer
%% is full, as every send to that node does, until the node reads or is
%% disconnected (`net_ticktime`); `nosuspend` would instead lose lines of a
%% program that prints many at once.
%%
%% It can raise: `system_limit`, from `spawn/1` when the process table is full.
-spec send(pid(), binary()) -> ok.
send(Leader, Text) ->
    %% An io server takes requests from a pid and answers it: this one has
    %% ended, so the answer goes nowhere.
    NoReply = spawn(fun() -> ok end),
    Request = {io_request, NoReply, make_ref(), {put_chars, unicode, Text}},
    _ = erlang:send(Leader, Request, [noconnect]),
    ok.
