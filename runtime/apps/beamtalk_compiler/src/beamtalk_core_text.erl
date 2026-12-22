%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_core_text).

%%% **DDD Context:** Compilation Context

-moduledoc """
Parse Core Erlang text into a `cerl' module tree.

The one scan and parse of generated Core Erlang, for the compiler server (live
compiles), the build worker (batch builds) and the port's pretty-printer.

The text is scanned a line at a time (BT-6764). `core_scan:string/1' over the
whole text holds it three times as a character list, 16 bytes per character and
copy; a live reload does this in the install job, whose heap is limited.
""".

-export([parse/1]).

-doc """
Parse `Text`, the source of one Core Erlang module. Nothing is compiled or
loaded.
""".
-spec parse(binary()) ->
    {ok, cerl:c_module()} | {error, {core_scan_error | core_parse_error, term()}}.
parse(Text) when is_binary(Text) ->
    case scan(Text) of
        {ok, Tokens} ->
            case core_parse:parse(Tokens) of
                {ok, CoreModule} -> {ok, CoreModule};
                {error, ParseError} -> {error, {core_parse_error, ParseError}}
            end;
        {error, ScanError} ->
            {error, {core_scan_error, ScanError}}
    end.

-spec scan(binary()) -> {ok, [term()]} | {error, term()}.
scan(Text) ->
    case scan_lines(binary:split(Text, <<"\n">>, [global]), 1, []) of
        {ok, Tokens} -> {ok, Tokens};
        split_token -> scan_whole(Text)
    end.

%% A line that scans on its own gives the tokens the whole text would: only a
%% quoted atom, a string or a `$' character can run past a newline, and each of
%% them fails to scan when it is cut there.
-spec scan_lines([binary()], pos_integer(), [term()]) ->
    {ok, [term()]} | split_token.
scan_lines([Line | Lines], LineNo, Acc) ->
    case core_scan:string(binary_to_list(Line), LineNo) of
        {ok, Tokens, _} -> scan_lines(Lines, LineNo + 1, lists:reverse(Tokens, Acc));
        {error, _, _} -> split_token
    end;
scan_lines([], _LineNo, Acc) ->
    {ok, lists:reverse(Acc)}.

%% The text has a token that spans lines, or an error: `core_scan' decides which.
-spec scan_whole(binary()) -> {ok, [term()]} | {error, term()}.
scan_whole(Text) ->
    case core_scan:string(binary_to_list(Text)) of
        {ok, Tokens, _} -> {ok, Tokens};
        {error, ScanError, _Loc} -> {error, ScanError}
    end.
