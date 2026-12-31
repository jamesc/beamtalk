%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_json_formatter).

%%% **DDD Context:** Runtime Context

-moduledoc """
JSON log formatter for the OTP logger framework.

Implements the `logger_formatter` behaviour to produce structured JSON
log lines. Used when the operator switches log format to `json` via
`beamtalk_logging_config:logFormat/1`.

Output format (one JSON object per line):
```json
{"time":"2026-03-17T14:23:01.234Z","level":"info","msg":"Actor initialized",
 "domain":"runtime","class":"Counter","selector":"increment"}
```

Uses the OTP `json` module (OTP 27+) for JSON encoding.
""".

-export([format/2, check_config/1]).

-doc "Format a log event as a single-line JSON object followed by a newline.".
-spec format(logger:log_event(), logger:formatter_config()) -> unicode:chardata().
format(#{level := Level, msg := Msg, meta := Meta}, _Config) ->
    try
        format_json(Level, Msg, Meta)
    catch
        Class:Reason:Stack ->
            %% A logger formatter must never crash.
            format_fallback(Level, Msg, Meta, {Class, Reason, Stack})
    end.

%% Only the fields that every line has, and what the formatter raised. The encoder keeps
%% all of it on one line, as in any other.
-spec format_fallback(atom(), term(), map(), {atom(), term(), list()}) -> unicode:chardata().
format_fallback(Level, Msg, Meta, {Class, Reason, Stack}) ->
    Error = io_lib:format("~0tp:~0tp in ~0tp", [Class, Reason, lists:sublist(Stack, 1)]),
    encode_line([
        {<<"time">>, format_time(Meta)},
        {<<"level">>, atom_to_binary(Level, utf8)},
        {<<"msg">>, beamtalk_log_format:to_binary(format_msg_fallback(Msg))},
        {<<"formatter_error">>, beamtalk_log_format:to_binary(Error)}
    ]).

-spec encode_line([{binary(), term()}]) -> unicode:chardata().
encode_line(Fields) ->
    Json = iolist_to_binary(json:encode(maps:from_list(Fields))),
    [escape_controls(Json), $\n].

-doc """
Build the JSON log line. Separated from format/2 so the try-catch
wrapper stays small.
""".
-spec format_json(atom(), term(), map()) -> unicode:chardata().
format_json(Level, Msg, Meta) ->
    TimeBin = format_time(Meta),
    {MsgBin, ReportFields} = format_msg_structured(Msg, Meta),
    Fields0 = [
        {<<"time">>, TimeBin},
        {<<"level">>, atom_to_binary(Level, utf8)},
        {<<"msg">>, MsgBin}
    ],
    Fields1 = maybe_add(<<"domain">>, format_domain(Msg, Meta), Fields0),
    Fields2 = maybe_add(<<"class">>, maps:get(beamtalk_class, Meta, undefined), Fields1),
    Fields3 = maybe_add(<<"selector">>, maps:get(beamtalk_selector, Meta, undefined), Fields2),
    Fields4 = maybe_add(<<"mfa">>, beamtalk_log_format:format_mfa(Meta), Fields3),
    Fields5 = maybe_add(<<"pid">>, format_pid(Meta), Fields4),
    %% Append structured fields extracted from OTP reports
    Fields6 = lists:foldl(fun({K, V}, Acc) -> maybe_add(K, V, Acc) end, Fields5, ReportFields),
    %% Append extra metadata fields (reason, stacktrace, etc.) not already handled
    Fields7 = append_extra_meta(Meta, Fields6),
    encode_line(lists:reverse(Fields7)).

%% `json` escapes only what the format demands. A terminal may act on DEL and C1 too.
%% Going through every character takes as long as the rest of the formatter, so only a
%% line with DEL or the byte that C1 characters start with is gone through.
-spec escape_controls(binary()) -> binary().
escape_controls(Json) ->
    Has = fun(Byte) -> binary:match(Json, Byte) =/= nomatch end,
    case Has(<<16#7F>>) orelse Has(<<16#C2>>) of
        true -> escape_each(Json);
        false -> Json
    end.

-spec escape_each(binary()) -> binary().
escape_each(Json) ->
    <<
        <<
            (case beamtalk_log_format:is_control(Char) of
                true -> beamtalk_error:format_text("\\u~4.16.0B", [Char]);
                false -> <<Char/utf8>>
            end)/binary
        >>
     || <<Char/utf8>> <= Json
    >>.

-doc "Validate formatter configuration. Accepts any config.".
-spec check_config(logger:formatter_config()) -> ok | {error, term()}.
check_config(_Config) ->
    ok.

%%====================================================================
%% Internal helpers
%%====================================================================

-doc "Format the timestamp from metadata as an ISO 8601 UTC string.".
-spec format_time(map()) -> binary().
format_time(Meta) ->
    beamtalk_log_format:format_time(Meta).

-doc "Best-effort message extraction for the crash fallback path.".
-spec format_msg_fallback(term()) -> unicode:chardata().
format_msg_fallback({string, Msg}) ->
    Msg;
format_msg_fallback({report, Report}) ->
    io_lib:format("~tp", [Report]);
format_msg_fallback({Format, Args}) when is_list(Format), is_list(Args) ->
    try
        io_lib:format(Format, Args)
    catch
        _:_ -> io_lib:format("~tp", [{Format, Args}])
    end;
format_msg_fallback(Other) ->
    io_lib:format("~tp", [Other]).

-doc """
Format the log message and extract structured fields from OTP reports.

Returns {MessageBinary, ExtraFields} where ExtraFields is a list of
{Key, Value} pairs extracted from structured OTP reports.
""".
-spec format_msg_structured(term(), map()) -> {binary(), [{binary(), term()}]}.
format_msg_structured({string, Msg}, _Meta) ->
    {beamtalk_log_format:to_binary(Msg), []};
format_msg_structured({report, Report}, Meta) when is_map(Report) ->
    %% Try to decompose structured OTP reports into fields
    case extract_report_fields(Report, Meta) of
        {MsgBin, Fields} ->
            {MsgBin, Fields};
        undefined ->
            {format_report_fallback(Report, Meta), []}
    end;
format_msg_structured({report, Report}, Meta) ->
    {format_report_fallback(Report, Meta), []};
format_msg_structured({Format, Args}, _Meta) ->
    {beamtalk_log_format:to_binary(io_lib:format(Format, Args)), []}.

-doc """
Extract structured fields from OTP report maps.

Recognises gen_server terminate, supervisor, and proc_lib crash reports.
""".
-spec extract_report_fields(map(), map()) ->
    {binary(), [{binary(), term()}]} | undefined.
extract_report_fields(#{label := {gen_server, terminate}, name := Name, reason := Reason}, _Meta) ->
    Msg = format_reason_with_bt_error(
        io_lib:format("gen_server ~tp terminated", [Name]), Reason
    ),
    Fields = [
        {<<"report_type">>, <<"gen_server_terminate">>},
        {<<"name">>, beamtalk_log_format:to_binary(io_lib:format("~tp", [Name]))},
        {<<"reason">>, beamtalk_log_format:to_binary(io_lib:format("~tp", [Reason]))}
    ],
    {Msg, Fields};
extract_report_fields(
    #{label := {supervisor, progress}, report := Report}, _Meta
) when is_list(Report) ->
    %% OTP supervisor format: data in proplist under `report` key
    Sup = proplists:get_value(supervisor, Report, unknown),
    Started = proplists:get_value(started, Report, []),
    ChildId =
        case Started of
            L when is_list(L) -> proplists:get_value(id, L, unknown);
            _ -> unknown
        end,
    Msg = beamtalk_log_format:to_binary(
        io_lib:format("Supervisor: ~tp. Started: id=~tp.", [Sup, ChildId])
    ),
    Fields = [
        {<<"report_type">>, <<"supervisor_progress">>},
        {<<"name">>, beamtalk_log_format:to_binary(io_lib:format("~tp", [Sup]))}
    ],
    {Msg, Fields};
extract_report_fields(
    #{label := {supervisor, progress}, supervisor := Sup, started := Started}, _Meta
) ->
    ChildId =
        case Started of
            L when is_list(L) -> proplists:get_value(id, L, unknown);
            _ -> unknown
        end,
    Msg = beamtalk_log_format:to_binary(
        io_lib:format("Supervisor: ~tp. Started: id=~tp.", [Sup, ChildId])
    ),
    Fields = [
        {<<"report_type">>, <<"supervisor_progress">>},
        {<<"name">>, beamtalk_log_format:to_binary(io_lib:format("~tp", [Sup]))}
    ],
    {Msg, Fields};
extract_report_fields(
    #{label := {supervisor, child_terminated}, report := Report}, _Meta
) when is_list(Report) ->
    %% OTP supervisor format: data is in a proplist under `report` key
    Sup = proplists:get_value(supervisor, Report, unknown),
    Reason = proplists:get_value(reason, Report, unknown),
    Offender = proplists:get_value(offender, Report, []),
    ChildId =
        case Offender of
            L when is_list(L) -> proplists:get_value(id, L, unknown);
            _ -> unknown
        end,
    Msg = format_reason_with_bt_error(
        io_lib:format("Supervisor: ~tp child ~tp terminated", [Sup, ChildId]), Reason
    ),
    Fields = [
        {<<"report_type">>, <<"supervisor_child_terminated">>},
        {<<"name">>, beamtalk_log_format:to_binary(io_lib:format("~tp", [Sup]))},
        {<<"reason">>, format_reason_concise(Reason)}
    ],
    {Msg, Fields};
extract_report_fields(
    #{
        label := {supervisor, child_terminated},
        supervisor := Sup,
        reason := Reason,
        offender := Offender
    },
    _Meta
) ->
    %% Fallback: top-level keys (used by tests / older OTP)
    ChildId =
        case Offender of
            L when is_list(L) -> proplists:get_value(id, L, unknown);
            _ -> unknown
        end,
    Msg = format_reason_with_bt_error(
        io_lib:format("Supervisor: ~tp child ~tp terminated", [Sup, ChildId]), Reason
    ),
    Fields = [
        {<<"report_type">>, <<"supervisor_child_terminated">>},
        {<<"name">>, beamtalk_log_format:to_binary(io_lib:format("~tp", [Sup]))},
        {<<"reason">>, format_reason_concise(Reason)}
    ],
    {Msg, Fields};
extract_report_fields(
    #{label := {supervisor, child_terminated}, supervisor := Sup, reason := Reason}, _Meta
) ->
    Msg = format_reason_with_bt_error(
        io_lib:format("Supervisor: ~tp child terminated", [Sup]), Reason
    ),
    Fields = [
        {<<"report_type">>, <<"supervisor_child_terminated">>},
        {<<"name">>, beamtalk_log_format:to_binary(io_lib:format("~tp", [Sup]))},
        {<<"reason">>, format_reason_concise(Reason)}
    ],
    {Msg, Fields};
extract_report_fields(#{label := {proc_lib, crash}, report := CrashInfo}, _Meta) when
    is_list(CrashInfo)
->
    Reason = proplists:get_value(error_info, CrashInfo, unknown),
    InitCall = proplists:get_value(initial_call, CrashInfo, unknown),
    Msg = beamtalk_log_format:to_binary(io_lib:format("process crash: ~tp", [Reason])),
    Fields = [
        {<<"report_type">>, <<"proc_lib_crash">>},
        {<<"initial_call">>, beamtalk_log_format:to_binary(io_lib:format("~tp", [InitCall]))}
    ],
    {Msg, Fields};
extract_report_fields(_Report, _Meta) ->
    undefined.

-doc "Extract and format a beamtalk error from a term. Returns the formatted message, or undefined if Term contains no beamtalk error or extraction fails.".
-spec try_format_bt_error(term()) -> binary() | undefined.
try_format_bt_error(Term) ->
    try
        case beamtalk_error:extract_beamtalk_error(Term, 4) of
            undefined -> undefined;
            BtError -> beamtalk_error:format(BtError)
        end
    catch
        _:_ -> undefined
    end.

-doc """
Build a human-readable message, appending any beamtalk error found in
the OTP crash reason. Falls back to the raw reason if no beamtalk error.
""".
-spec format_reason_with_bt_error(iolist(), term()) -> binary().
format_reason_with_bt_error(Prefix, Reason) ->
    case try_format_bt_error(Reason) of
        undefined ->
            beamtalk_log_format:to_binary(io_lib:format("~ts: ~tp", [Prefix, Reason]));
        BtMsg ->
            beamtalk_log_format:to_binary(io_lib:format("~ts: ~ts", [Prefix, BtMsg]))
    end.

-doc """
Format a crash reason concisely for the "reason" JSON field.
Extracts beamtalk error message if present, otherwise uses ~tp.
""".
-spec format_reason_concise(term()) -> binary().
format_reason_concise(Reason) ->
    case try_format_bt_error(Reason) of
        undefined -> beamtalk_log_format:to_binary(io_lib:format("~tp", [Reason]));
        BtMsg -> BtMsg
    end.

-doc "Format a report using the report callback or fallback.".
-spec format_report_fallback(term(), map()) -> binary().
format_report_fallback(Report, Meta) ->
    beamtalk_log_format:to_binary(beamtalk_log_format:report_chardata(Report, Meta)).

-doc """
Format the domain metadata as a dot-separated binary.

Uses explicit domain from metadata if present. Otherwise, infers domain
from OTP report labels (gen_server, supervisor, proc_lib → "otp").
""".
-spec format_domain(term(), map()) -> binary() | undefined.
format_domain(Msg, Meta) ->
    case beamtalk_log_format:format_domain(Meta) of
        undefined ->
            case Msg of
                {report, Report} when is_map(Report) -> infer_domain_from_report(Report);
                _ -> undefined
            end;
        Domain ->
            Domain
    end.

-doc "Infer domain from OTP report labels.".
-spec infer_domain_from_report(map()) -> binary() | undefined.
infer_domain_from_report(#{label := {gen_server, _}}) -> <<"otp">>;
infer_domain_from_report(#{label := {supervisor, _}}) -> <<"otp">>;
infer_domain_from_report(#{label := {proc_lib, _}}) -> <<"otp">>;
infer_domain_from_report(#{label := {application_controller, _}}) -> <<"otp">>;
infer_domain_from_report(_) -> undefined.

-doc "Format the PID metadata as a binary.".
-spec format_pid(map()) -> binary() | undefined.
format_pid(Meta) ->
    beamtalk_log_format:format_pid(Meta).

-doc """
Append user-supplied metadata fields that aren't handled by the core formatter.

OTP standard keys (time, pid, gl, file, line, mfa, domain, report_cb, etc.)
are excluded. Everything else is formatted as `~tp` and included.
A key with the name of one of the log's own fields gets the prefix `meta_` (`is_taken/3`).
""".
-spec append_extra_meta(map(), [{binary(), term()}]) -> [{binary(), term()}].
append_extra_meta(Meta, Fields) ->
    Dominated = [
        domain,
        beamtalk_class,
        beamtalk_selector,
        %% `beamtalk_log_files:files_only/1`
        beamtalk_log_files_only
        | beamtalk_log_format:logger_keys()
    ],
    Extra = maps:without(Dominated, Meta),
    maps:fold(
        fun(Key, Value, Acc) ->
            %% BT-7500: it must not replace a field, such as the level or the message.
            Name = beamtalk_log_format:free_name(
                key_to_binary(Key), fun(Taken) -> is_taken(Taken, Key, Acc) end
            ),
            maybe_add(Name, format_extra_value(Key, Value), Acc)
        end,
        Fields,
        Extra
    ).

-doc """
Whether the metadata key `Key` can't have the name `Name` in the line: it has a field of
that name, or it could have one.

The runtime's own events name what they are about with the plain atoms `class` and
`selector`, so these two are the log's field unless the event has `beamtalk_class` or
`beamtalk_selector`. A program's `Logger` send never gets here with those atoms
(`beamtalk_logging_config:log/3`), only with a String key, which is a binary.
""".
-spec is_taken(binary(), term(), [{binary(), term()}]) -> boolean().
is_taken(Name, Key, Fields) ->
    lists:keymember(Name, 1, Fields) orelse
        (not is_atom(Key) andalso
            lists:member(Name, [
                <<"mfa">>, <<"pid">>, <<"domain">>, <<"class">>, <<"selector">>
            ])).

-doc """
Format an extra metadata value for JSON output.

Stacktraces get special formatting: Erlang stacktrace lists become a JSON
array of structured frames (`beamtalk_stack_frame:structured_frame/1`: display
string, raw module/function/arity, file, line, `hidden`). Non-list stacktraces
(e.g., tuples from Core Erlang catch) are scanned for beamtalk errors.
""".
-spec format_extra_value(atom() | binary(), term()) -> binary() | [map()].
format_extra_value(stacktrace, Stack) when is_list(Stack) ->
    %% Standard Erlang stacktrace: one structured frame per entry, carrying the
    %% display string and the raw MFA (ADR 0139, decision 4), hidden ones flagged.
    try
        beamtalk_stack_frame:structured_frames(Stack)
    catch
        _:_ ->
            %% Fallback if wrap fails
            [raw_frame(Frame) || Frame <- Stack]
    end;
format_extra_value(stacktrace, Stack) ->
    %% Non-list stacktrace (e.g., tuple from Core Erlang catch).
    %% Try to extract a beamtalk error for a useful message, then append raw term.
    Text =
        case try_format_bt_error(Stack) of
            undefined ->
                beamtalk_log_format:to_binary(io_lib:format("~tp", [Stack]));
            ErrorMsg ->
                beamtalk_log_format:to_binary(io_lib:format("~ts\n  raw: ~tp", [ErrorMsg, Stack]))
        end,
    [raw_text_frame(Text)];
format_extra_value(_Key, Value) when is_binary(Value) ->
    beamtalk_primitive:ensure_utf8(Value);
format_extra_value(_Key, Value) when is_atom(Value) ->
    atom_to_binary(Value, utf8);
format_extra_value(_Key, Value) when is_integer(Value) ->
    integer_to_binary(Value);
format_extra_value(_Key, Value) when is_pid(Value) ->
    list_to_binary(pid_to_list(Value));
format_extra_value(_Key, Value) ->
    beamtalk_log_format:to_binary(io_lib:format("~tp", [Value])).

%% The `stacktrace` field is always an array of frame objects. A frame the
%% renderer could not take apart (fallback shapes) carries only `display`.
-spec raw_frame(term()) -> map().
raw_frame(Frame) ->
    raw_text_frame(beamtalk_log_format:to_binary(io_lib:format("~tp", [Frame]))).

-spec raw_text_frame(binary()) -> map().
raw_text_frame(Text) ->
    #{
        <<"display">> => Text,
        <<"module">> => null,
        <<"function">> => null,
        <<"arity">> => 0,
        <<"file">> => null,
        <<"line">> => null,
        <<"hidden">> => false
    }.

-doc """
Convert a metadata key to a binary.  Keys are usually atoms, but
user-supplied metadata (e.g. from Beamtalk Dictionary) may use binaries.
""".
-spec key_to_binary(atom() | binary()) -> binary().
key_to_binary(Key) when is_atom(Key) -> atom_to_binary(Key, utf8);
key_to_binary(Key) when is_binary(Key) -> beamtalk_primitive:ensure_utf8(Key);
key_to_binary(Key) -> beamtalk_error:term_text(Key).

-doc "Conditionally prepend a key-value pair if the value is not undefined.".
-spec maybe_add(binary(), term(), [{binary(), term()}]) -> [{binary(), term()}].
maybe_add(_Key, undefined, Acc) ->
    Acc;
maybe_add(Key, Value, Acc) when is_atom(Value) ->
    [{Key, atom_to_binary(Value, utf8)} | Acc];
maybe_add(Key, Value, Acc) ->
    [{Key, Value} | Acc].
