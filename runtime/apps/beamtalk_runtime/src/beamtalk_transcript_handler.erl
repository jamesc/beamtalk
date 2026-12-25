%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Object System Context

-module(beamtalk_transcript_handler).
-moduledoc """
The logger handler that prints a program's `Transcript` on stdout (BT-7140).

`logger` runs a handler in the process that logs, and this one writes there and
waits for the io server's answer, as `Console` does. So a program that prints
faster than its reader reads is slowed down, and there is no queue whose lines
could be dropped or still be waiting when the program ends. `logger_std_h` has
one, with limits meant for log messages: it writes at most 500 in a second.

The writer cannot wait for itself: `user` is OTP's own process, which only
handles io requests, and the text is made before the request is sent. A `user`
that ends while a writer waits ends the wait with an error.

A process whose group leader is on another node, one started from there, say,
also writes the line to that leader, as `Console` does, and waits in the same
way (BT-7143). `beamtalk_logging_config:transcript_leader_metadata/0` names the leader.
The other node's Logger configuration does not apply to the line.
""".

-behaviour(logger_handler).

-export([log/2]).

-spec log(logger:log_event(), logger:handler_config()) -> ok.
log(#{meta := Meta} = Event, #{formatter := {Formatter, FormatterConfig}}) ->
    %% A binary: to a node it is not connected to yet, `io:put_chars/2` sends a
    %% list as a latin-1 request.
    try unicode:characters_to_binary(Formatter:format(Event, FormatterConfig)) of
        Text ->
            write(user, Text),
            case Meta of
                #{beamtalk_transcript_leader := Leader} -> write(Leader, Text);
                #{} -> ok
            end
    catch
        _:_ -> ok
    end.

-spec write(io:device(), unicode:chardata()) -> ok.
write(Device, Text) ->
    try
        io:put_chars(Device, Text)
    catch
        %% The reader has gone (`| head -1`, a lost node), or it refuses this
        %% text: only this write is lost. An exception that leaves `log/2` makes
        %% `logger` remove the handler, and with it every later line.
        _:_ -> ok
    end.
