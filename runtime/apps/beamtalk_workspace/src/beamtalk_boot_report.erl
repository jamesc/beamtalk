%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_boot_report).

%%% **DDD Context:** REPL Session Context

-moduledoc """
What a workspace node says about how its start-up ended (BT-6761).

A node in the foreground writes its error to stderr (`failed/3`). A detached
node has no stderr and the CLI cannot collect its exit status, so the
startup `-eval` leaves both on disk, next to `startup.log`:

* `startup.status` holds `ok`, `exit N` (`Program exit: N` escaped the start:
  a deliberate end) or `crash`.
* `startup.log` gets a report block between `=== startup report ===` and
  `=== end report ===`: the error-level messages the application logged during
  this start and, for a crash, the error itself. The CLI prints this block.
  Every line in it is indented, so a logged message cannot fake a marker. A
  crash's full term and stack trace follow the block.

A node that ends without writing a status (`Erlang erlang halt: 3`) is
reported by the CLI as having ended during start-up.

Messages are captured by a Logger handler, which runs in the logging process,
so a message logged just before the node ends is not lost.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([begin_boot/0, started/1, failed/3, failed/4]).
-ifdef(TEST).
-export([record_failure/4, terminal_report/3]).
-endif.
%% Logger handler callback.
-export([log/2]).

-define(TABLE, ?MODULE).
%% The most logged messages kept; older ones are still in `workspace.log`.
-define(MAX_MESSAGES, 50).

-doc "Start capturing the error-level messages of this start-up.".
-spec begin_boot() -> ok.
begin_boot() ->
    ?TABLE = ets:new(?TABLE, [named_table, public, ordered_set]),
    ok = logger:add_handler(?MODULE, ?MODULE, #{level => error}).

-doc "Record that the node started, and stop capturing.".
-spec started(file:filename_all()) -> ok.
started(LogPath) ->
    end_capture(),
    write_status(LogPath, "ok").

-doc """
Say on stderr why the start-up of a foreground node failed, and halt the node with
the status `failed/4` uses.
""".
-spec failed(error | exit | throw, term(), list()) -> no_return().
failed(Class, Reason, Stacktrace) ->
    {Text, Code} = terminal_report(Class, Reason, Stacktrace),
    io:put_chars(standard_error, Text),
    beamtalk_script_harness:halt_node(Code).

%% A stack trace only for an error that has no message of its own.
-doc false.
-spec terminal_report(error | exit | throw, term(), list()) -> {unicode:chardata(), 0..255}.
terminal_report(Class, Reason, Stacktrace) ->
    case {find_exit(Reason), find_error(Reason)} of
        {{ok, N}, _} -> {[], N};
        {none, {ok, _}} -> {[error_text(Reason), "\n"], 1};
        {none, none} -> {[error_text(Reason), "\n", trace(Class, Reason, Stacktrace)], 1}
    end.

-doc """
Record why the start-up failed, and halt the node: with status `N` for a
`Program exit: N` that escaped the start, with 1 for anything else.
""".
-spec failed(error | exit | throw, term(), list(), file:filename_all()) -> no_return().
failed(Class, Reason, Stacktrace, LogPath) ->
    Code = record_failure(Class, Reason, Stacktrace, LogPath),
    beamtalk_script_harness:halt_node(Code).

-doc false.
-spec record_failure(error | exit | throw, term(), list(), file:filename_all()) -> 0..255.
record_failure(Class, Reason, Stacktrace, LogPath) ->
    Logged = logged(),
    {Status, Code, Lines, Detail} =
        case find_exit(Reason) of
            {ok, N} ->
                {["exit ", integer_to_list(N)], N, Logged, []};
            none ->
                Trace = trace(Class, Reason, Stacktrace),
                {"crash", 1, Logged ++ [error_text(Reason)], Trace}
        end,
    Report = [
        "\n=== startup report ===\n",
        [indent(Line) || Line <- Lines],
        "=== end report ===\n",
        Detail
    ],
    _ = file:write_file(LogPath, unicode:characters_to_binary(Report), [append]),
    write_status(LogPath, Status),
    end_capture(),
    Code.

-spec trace(error | exit | throw, term(), list()) -> io_lib:chars().
trace(Class, Reason, Stacktrace) ->
    io_lib:format("~tp:~tp~n~tp~n", [
        Class,
        beamtalk_value_redaction:redact(Reason),
        beamtalk_value_redaction:redact(Stacktrace)
    ]).

-spec write_status(file:filename_all(), iodata()) -> ok.
write_status(LogPath, Status) ->
    Path = filename:join(filename:dirname(LogPath), "startup.status"),
    Tmp = [Path, ".tmp"],
    _ = file:write_file(Tmp, Status),
    _ = file:rename(Tmp, Path),
    ok.

-spec end_capture() -> ok.
end_capture() ->
    _ = logger:remove_handler(?MODULE),
    case ets:whereis(?TABLE) of
        undefined ->
            ok;
        _ ->
            true = ets:delete(?TABLE),
            ok
    end.

-doc false.
-spec log(logger:log_event(), logger:handler_config()) -> ok.
log(#{meta := Meta} = Event, _Config) ->
    case from_application(Meta) of
        true ->
            Text = logger_formatter:format(Event, #{
                template => [msg], single_line => false
            }),
            keep(unicode:characters_to_binary(Text));
        false ->
            ok
    end.

%% A handler runs in the logging process, so it may still be here after
%% `end_capture/0` deleted the table. That message has nowhere to go; raising
%% would have Logger remove the handler and report it.
-spec keep(binary()) -> ok.
keep(Text) ->
    try
        true = ets:insert(?TABLE, {erlang:unique_integer([monotonic]), Text}),
        drop_oldest(ets:info(?TABLE, size))
    catch
        error:badarg -> ok
    end.

%% `Logger error:` logs under `[beamtalk, user]`; an application's own Erlang
%% code logs without a domain. OTP's and the runtime's reports are left out.
-spec from_application(map()) -> boolean().
from_application(#{domain := [beamtalk, user | _]}) -> true;
from_application(#{domain := _}) -> false;
from_application(_) -> true.

-spec drop_oldest(non_neg_integer()) -> ok.
drop_oldest(Size) when Size > ?MAX_MESSAGES ->
    true = ets:delete(?TABLE, ets:first(?TABLE)),
    ok;
drop_oldest(_) ->
    ok.

-spec logged() -> [binary()].
logged() ->
    case ets:whereis(?TABLE) of
        undefined -> [];
        _ -> [Text || {_, Text} <- ets:tab2list(?TABLE)]
    end.

-spec indent(unicode:chardata()) -> unicode:chardata().
indent(Text) ->
    Lines = string:split(string:trim(Text, trailing), "\n", all),
    [["  ", Line, "\n"] || Line <- Lines].

%% The `Program exit:` throw, however deeply the supervisors and the
%% application controller wrapped it.
-spec find_exit(term()) -> {ok, 0..255} | none.
find_exit({beamtalk_script_exit, N}) when is_integer(N), N >= 0, N =< 255 ->
    {ok, N};
find_exit(Term) ->
    find_first(fun find_exit/1, children(Term)).

-spec find_error(term()) -> {ok, #beamtalk_error{}} | none.
find_error(#beamtalk_error{} = Error) ->
    {ok, Error};
find_error(Term) ->
    find_first(fun find_error/1, children(Term)).

-spec children(term()) -> [term()].
children(Term) when is_tuple(Term) -> tuple_to_list(Term);
children(Term) when is_map(Term) -> maps:values(Term);
children([Head | Tail]) -> [Head, Tail];
children(_) -> [].

-spec find_first(fun((term()) -> {ok, T} | none), [term()]) -> {ok, T} | none.
find_first(_Find, []) ->
    none;
find_first(Find, [Term | Rest]) ->
    case Find(Term) of
        none -> find_first(Find, Rest);
        Found -> Found
    end.

%% The error without the layers around it: a Beamtalk error as it is shown
%% anywhere else, or the innermost Erlang reason.
-spec error_text(term()) -> unicode:chardata().
error_text(Reason) ->
    case find_error(Reason) of
        {ok, Error} -> beamtalk_error:format_safe(Error);
        none -> io_lib:format("~tP", [beamtalk_value_redaction:redact(unwrap(Reason)), 30])
    end.

-spec unwrap(term()) -> term().
unwrap({badmatch, Reason}) -> unwrap(Reason);
unwrap({error, Reason}) -> unwrap(Reason);
unwrap({shutdown, Reason}) -> unwrap(Reason);
unwrap({failed_to_start_child, _Id, Reason}) -> unwrap(Reason);
unwrap({_App, {Reason, {_Module, start, _Args}}}) -> unwrap(Reason);
unwrap({'EXIT', Reason}) -> unwrap(Reason);
unwrap(Reason) -> Reason.
