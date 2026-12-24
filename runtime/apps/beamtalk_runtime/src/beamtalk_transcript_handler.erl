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
""".

-behaviour(logger_handler).

-export([log/2]).

-spec log(logger:log_event(), logger:handler_config()) -> ok.
log(Event, #{formatter := {Formatter, FormatterConfig}}) ->
    try
        io:put_chars(user, Formatter:format(Event, FormatterConfig))
    catch
        %% The reader of stdout has gone (`| head -1`): the text has no place to
        %% go. Raising would make `logger` remove this handler.
        _:_ -> ok
    end.
