%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Runtime Context

-module(beamtalk_text_formatter).
-moduledoc """
The formatter of the logs in text: OTP's `logger_formatter`, with its
configuration, except that a program that logs what somebody else chose can't be made
to forge a line (BT-7500).

- A control character is written as an escape: `\\r`, `\\e`, `\\x{9B}`. On a terminal
  it could overwrite the line or change its colours. A tab stays.
- With `single_line => false`, each further line of an event is indented, so
  none looks like the start of another event. With `true`, OTP joins the lines.
""".

-export([format/2, check_config/1]).
%% For a log's text that is printed in another way.
-export([escape/1]).

%% Before a line of an event that is not its first.
-define(INDENT, "    ").

-spec format(logger:log_event(), logger:formatter_config()) -> unicode:chardata().
format(Event, Config) ->
    Escaped = escape(beamtalk_log_format:to_binary(logger_formatter:format(Event, Config))),
    case Config of
        #{single_line := false} -> indent(Escaped);
        _ -> Escaped
    end.

-spec check_config(logger:formatter_config()) -> ok | {error, term()}.
check_config(Config) ->
    logger_formatter:check_config(Config).

-spec crlf_as_lf(binary()) -> binary().
crlf_as_lf(Text) ->
    binary:replace(Text, <<"\r\n">>, <<"\n">>, [global]).

-doc "The text with its control characters as escapes, but for tabs and line feeds.".
-spec escape(binary()) -> binary().
escape(Text) ->
    <<<<(escape_char(Char))/binary>> || <<Char/utf8>> <= crlf_as_lf(Text)>>.

-spec escape_char(char()) -> binary().
escape_char($\t) ->
    <<"\t">>;
escape_char($\n) ->
    <<"\n">>;
escape_char($\r) ->
    <<"\\r">>;
escape_char($\e) ->
    <<"\\e">>;
escape_char(Char) ->
    case beamtalk_log_format:is_control(Char) of
        true -> beamtalk_error:format_text("\\x{~.16B}", [Char]);
        false -> <<Char/utf8>>
    end.

%% The line feed at the end starts no line.
-spec indent(binary()) -> binary().
indent(Text) ->
    case byte_size(Text) of
        0 ->
            Text;
        Size ->
            binary:replace(Text, <<"\n">>, <<"\n", ?INDENT>>, [
                global, {scope, {0, Size - 1}}
            ])
    end.
