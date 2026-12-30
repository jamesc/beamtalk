%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Runtime Context

-module(beamtalk_log_files).
-moduledoc """
The log files that a program adds with `Logger addFile:path:` (BT-7481). The
Beamtalk side, with the checks of the arguments, is `beamtalk_logger_files`.

Each file is a logger handler of this module, which is OTP's `logger_std_h`
except for what `beamtalk_std_handler` says.

## Which lines a file gets

A line names its file in the metadata: `#{log => requests}`.

- A file of `named` lines gets the lines with its name.
- A file of `all` lines gets every line but those that another file has taken.
- The node's log (`workspace.log`, a program's stderr, a release's stdout) gets
  every line but those that a file has taken, too (`node_log_filter/2`).

A file **takes** a line that has its name, if the file is open and the line's level
is not below the file's (`taken/1`). Any other line is treated as one without a name,
so no line is in neither place. For the same reason a file's row is in the table
only while its handler is there: it is written after the handler is added and deleted
before it is removed. In between a line may be in both.

A file that is added again as it is stays open (`is_open/3`), as a restarted actor does
that. One that is added with another path or other options is closed first. Until the
new one is open its lines go to the node's log, which leaves out those below its level.

## Lines below the node's level

`Logger info:` makes no event when the node's level is `notice`, as it is in a
program and in a release. A file has a level of its own, so
`beamtalk_logging_config:log/3` asks `wants/2`, and makes an event with
`?FILES_ONLY` in its metadata if a file wants it. A filter keeps it from every other
handler that is there when a file is added or removed, such as an exporter of the
program's `sys.config`; the node never had the event before.

## Secrets and crash reports

The secrets of an event are redacted in a primary filter
(`beamtalk_actor_redaction:crash_report_filter/2`), before any handler sees it.
A `proc_lib` crash report goes to no file, as it goes not to `workspace.log`
(`beamtalk_log_filter`). `Transcript` output is not a log line.

## Code loading and dead owners

Filters are external funs of this module, and nothing here holds a block or a
process of the program. So reloading the class that added a file changes nothing,
and when its process dies, the file stays until it is removed or added again.
""".

-include_lib("kernel/include/file.hrl").
-include_lib("kernel/include/logger.hrl").

-export([add/3, remove/1, files/0, wants/2, files_only/1, not_files_only/1, ensure_table/0]).

%% Logger handler callbacks.
-export([log/2, adding_handler/1, changing_config/3, removing_handler/1, filter_config/1]).
%% `beamtalk_script_harness:flush_loggers/0` calls it when a node halts.
-export([filesync/1]).
%% Logger filters (external funs, so they survive a reload of this module).
-export([file_filter/2, node_log_filter/2]).

-type name() :: atom().
-type options() :: #{
    max_bytes := pos_integer(),
    older_files := non_neg_integer(),
    level := logger:level(),
    format := text | json,
    lines := named | all
}.
-type reason() ::
    invalid_name
    | {same_file, name() | node_log}
    | not_a_file
    | term().
-export_type([name/0, options/0, reason/0]).

-define(TABLE, beamtalk_log_files).

%% The lowest level of a file, or `none`: what a `Logger` send below the node's
%% level reads first. An atom, so changing it does not make the node collect garbage.
-define(LEVEL_FLAG, beamtalk_log_files_level).

%% In the metadata of an event that was made only for a file. Not printed.
-define(FILES_ONLY, beamtalk_log_files_only).

-define(NODE_FILTER, beamtalk_log_files).

%% The handlers of the node that must not show what a file has taken. Any other shows
%% it (such as the live view of the log), but not what was made for a file only.
-define(NODE_LOGS, [beamtalk_file_log, default]).

%% How many lines may wait to be written.
-define(MAX_WAITING, 100000).

-record(file, {
    name :: name() | '_',
    handler :: logger:handler_id() | '_',
    %% The handler's process.
    process :: pid() | undefined | '_',
    lines :: named | all | '_',
    level :: logger:level() | '$1' | '_',
    path :: string() | '_',
    options :: options() | '_'
}).

%%====================================================================
%% Adding and removing
%%====================================================================

-doc """
Open the log file `Name` at `Path`, creating its parent directories. A file of that
name is replaced if the path or an option differs, but only once the new one can be
written; else it stays as it is.
A failure is logged as a warning, too.
""".
-spec add(name(), string(), options()) -> ok | {error, reason()}.
add(Name, Path0, Options) ->
    Path = filename:absname(Path0),
    Result = beamtalk_logging_config:one_at_a_time(fun() ->
        maybe
            {ok, Handler} ?= handler_id(Name),
            false ?= is_open(Name, Path, Options) andalso ok,
            %% First, as the other check creates the file.
            ok ?= check_unused(Name, Path),
            ok ?= check_writable(Path),
            open(Name, Handler, Path, Options)
        end
    end),
    case Result of
        ok ->
            ok;
        {error, Reason} ->
            ?LOG_WARNING(
                "Can't write the log file ~tp (~ts); its lines stay in the node's log",
                [Name, Path],
                #{reason => Reason, domain => [beamtalk, runtime]}
            ),
            {error, Reason}
    end.

-doc "Close the log file `Name`, with all its lines written. Nothing happens if there is none.".
-spec remove(name()) -> ok.
remove(Name) ->
    beamtalk_logging_config:one_at_a_time(fun() ->
        case handler_id(Name) of
            {ok, Handler} -> close(Name, Handler);
            {error, invalid_name} -> ok
        end
    end).

-doc "The names of the open files with their absolute paths.".
-spec files() -> [{name(), string()}].
files() ->
    ok = ensure_table(),
    [{Name, Path} || #file{name = Name, path = Path} <- ets:tab2list(?TABLE)].

-spec ensure_table() -> ok.
ensure_table() ->
    beamtalk_ets_heir:ensure_shared_table(?TABLE, [set, named_table, public, {keypos, #file.name}]).

-spec is_open(name(), string(), options()) -> boolean().
is_open(Name, Path, Options) ->
    ok = ensure_table(),
    case ets:lookup(?TABLE, Name) of
        [#file{path = Path, options = Options, process = Process}] when is_pid(Process) ->
            is_process_alive(Process);
        _ ->
            false
    end.

%% `logger` needs an atom, whose text has at most 255 characters. One atom for each
%% name, which is an atom already.
-spec handler_id(name()) -> {ok, logger:handler_id()} | {error, invalid_name}.
handler_id(Name) ->
    Text = "beamtalk_log_files_" ++ atom_to_list(Name),
    %% OTP makes another atom of it, with a prefix.
    case length(Text) =< 200 of
        true -> {ok, list_to_atom(Text)};
        false -> {error, invalid_name}
    end.

%% Whether lines can be appended. A device or a pipe can't be rotated, and to open a
%% pipe waits for its reader.
-spec check_writable(string()) -> ok | {error, term()}.
check_writable(Path) ->
    case filelib:ensure_dir(Path) of
        ok ->
            case file:read_file_info(Path) of
                {ok, #file_info{type = Type}} when Type =/= regular -> {error, not_a_file};
                _ -> check_append(Path)
            end;
        {error, _} = Error ->
            Error
    end.

-spec check_append(string()) -> ok | {error, term()}.
check_append(Path) ->
    case file:open(Path, [append, raw]) of
        {ok, File} -> file:close(File);
        {error, _} = Error -> Error
    end.

%% Two handlers on one file would each move it away under the other.
-spec check_unused(name(), string()) -> ok | {error, {same_file, name() | node_log}}.
check_unused(Name, Path) ->
    Id = file_id(Path),
    Used =
        [{Other, OtherPath} || {Other, OtherPath} <- files(), Other =/= Name] ++
            [
                {node_log, File}
             || Handler <- ?NODE_LOGS,
                {ok, #{config := #{file := File}}} <- [logger:get_handler_config(Handler)]
            ],
    case
        [
            Other
         || {Other, OtherPath} <- Used,
            OtherPath =:= Path orelse file_id(OtherPath) =:= Id orelse
                is_older_file(Path, OtherPath) orelse is_older_file(OtherPath, Path)
        ]
    of
        [] -> ok;
        [Other | _] -> {error, {same_file, Other}}
    end.

%% Whether `Path` is the name that a full file of `Log` gets: `Log.0`, `Log.1`, … When
%% `Log` is full, that file is overwritten.
-spec is_older_file(string(), string()) -> boolean().
is_older_file(Path, Log) ->
    case string:prefix(filename:basename(Path), filename:basename(Log) ++ ".") of
        [_ | _] = Suffix ->
            lists:all(fun(Char) -> Char >= $0 andalso Char =< $9 end, Suffix) andalso
                file_id(filename:dirname(Path)) =:= file_id(filename:dirname(Log));
        _ ->
            false
    end.

%% What tells one file from another, whatever path names it. Windows has no inodes.
-spec file_id(string()) -> term().
file_id(Path) ->
    case file:read_file_info(Path) of
        {ok, #file_info{major_device = Device, inode = Inode}} when Inode =/= 0 -> {Device, Inode};
        _ -> {path, Path}
    end.

-spec open(name(), logger:handler_id(), string(), options()) -> ok | {error, term()}.
open(Name, Handler, Path, #{lines := Lines, level := Level} = Options) ->
    ok = close(Name, Handler),
    case logger:add_handler(Handler, ?MODULE, handler_config(Name, Path, Options)) of
        ok ->
            File = #file{
                name = Name,
                handler = Handler,
                process = whereis(process_name(Handler)),
                lines = Lines,
                level = Level,
                path = Path,
                options = Options
            },
            true = ets:insert(?TABLE, File),
            sync_node_logs();
        {error, _} = Error ->
            Error
    end.

-spec close(name(), logger:handler_id()) -> ok.
close(Name, Handler) ->
    ok = ensure_table(),
    %% First, so that the node's log has the lines from here on.
    true = ets:delete(?TABLE, Name),
    %% `{error, _}`: there is none.
    _ = logger:remove_handler(Handler),
    sync_node_logs().

-spec handler_config(name(), string(), options()) -> logger:handler_config().
handler_config(Name, Path, #{
    max_bytes := MaxBytes,
    older_files := OlderFiles,
    level := Level,
    format := Format,
    lines := Lines
}) ->
    #{
        level => Level,
        filter_default => stop,
        filters => [{?NODE_FILTER, {fun ?MODULE:file_filter/2, {Lines, Name}}}],
        formatter => formatter(Format),
        config => #{
            file => Path,
            max_no_bytes => MaxBytes,
            max_no_files => OlderFiles,
            %% A line that a file has taken is in no other log, so it must not be
            %% dropped because there are many. OTP drops what comes after 500 lines in
            %% a second, or when 200 lines wait. Here a sender waits once 10 lines do
            %% (OTP's `sync_mode_qlen`). ?MAX_WAITING is for a disk that hangs, so
            %% that the lines don't fill the memory. OTP throws away all that wait at
            %% `flush_qlen`, which is therefore never reached.
            burst_limit_enable => false,
            drop_mode_qlen => ?MAX_WAITING,
            flush_qlen => 100 * ?MAX_WAITING
        }
    }.

-spec formatter(text | json) -> {module(), map()}.
formatter(json) ->
    {beamtalk_json_formatter, #{}};
formatter(text) ->
    Sender =
        {beamtalk_class, [beamtalk_class, ">>", beamtalk_selector, " "], [{mfa, [mfa, " "], []}]},
    {beamtalk_text_formatter, #{
        template => [time, " [", level, "] ", Sender, msg, "\n"], single_line => true
    }}.

%% The name OTP gives the process of a handler, which `logger_std_h:filesync/1` uses.
-spec process_name(logger:handler_id()) -> atom().
process_name(Handler) ->
    list_to_atom("logger_std_h_" ++ atom_to_list(Handler)).

%% After a change of the table: what `wants/2` reads, and the filters of the node's log.
-spec sync_node_logs() -> ok.
sync_node_logs() ->
    Lowest = lowest_level(ets:select(?TABLE, [{#file{level = '$1', _ = '_'}, [], ['$1']}])),
    ok = persistent_term:put(?LEVEL_FLAG, Lowest),
    lists:foreach(
        fun(Handler) ->
            Hidden =
                case lists:member(Handler, ?NODE_LOGS) of
                    true -> all;
                    false -> files_only
                end,
            %% Errors: the handler is gone, or the filter is (not) there already.
            _ =
                case Lowest of
                    none ->
                        logger:remove_handler_filter(Handler, ?NODE_FILTER);
                    _ ->
                        logger:add_handler_filter(
                            Handler, ?NODE_FILTER, {fun ?MODULE:node_log_filter/2, Hidden}
                        )
                end
        end,
        [Id || #{id := Id, module := Module} <- logger:get_handler_config(), Module =/= ?MODULE]
    ).

-spec lowest_level([logger:level()]) -> logger:level() | none.
lowest_level([]) ->
    none;
lowest_level([First | Rest]) ->
    lists:foldl(
        fun(Level, Lowest) ->
            case logger:compare_levels(Level, Lowest) of
                lt -> Level;
                _ -> Lowest
            end
        end,
        First,
        Rest
    ).

%%====================================================================
%% Which lines go where
%%====================================================================

-doc "Whether a file wants a `Logger` send of this level, which the node's level leaves out.".
-spec wants(logger:level(), logger:metadata()) -> boolean().
wants(Level, Meta) ->
    case persistent_term:get(?LEVEL_FLAG, none) of
        none ->
            false;
        Lowest ->
            logger:compare_levels(Level, Lowest) =/= lt andalso
                %% Also if the handler has died: it is removed when it gets an event.
                (named_file(Level, Meta) =/= none orelse
                    lists:any(
                        fun(FileLevel) -> logger:compare_levels(Level, FileLevel) =/= lt end,
                        levels_of_all()
                    ))
    end.

%% The levels of the files that get all lines.
-spec levels_of_all() -> [logger:level()].
levels_of_all() ->
    try
        ets:select(?TABLE, [{#file{lines = all, level = '$1', _ = '_'}, [], ['$1']}])
    catch
        %% No table: the runtime is stopping.
        error:badarg -> []
    end.

-doc """
The metadata of an event that is made for a file only. Its group leader is local, so
that OTP doesn't send it to another node, which would log it.
""".
-spec files_only(logger:metadata()) -> logger:metadata().
files_only(Meta) ->
    Meta#{?FILES_ONLY => true, gl => self()}.

-doc "The metadata of any other event. A program can't mark one as made for a file only.".
-spec not_files_only(logger:metadata()) -> logger:metadata().
not_files_only(Meta) ->
    maps:remove(?FILES_ONLY, Meta).

-doc "The filter of a file.".
-spec file_filter(logger:log_event(), {named | all, name()}) -> logger:filter_return().
file_filter(#{meta := Meta} = Event, {Lines, Name}) ->
    Belongs =
        is_line(Event) andalso
            case Lines of
                named -> maps:get(log, Meta, undefined) =:= Name;
                all -> not taken(Event)
            end,
    case Belongs of
        true -> Event;
        false -> stop
    end.

-doc "The filter of the node's log while there is a file.".
-spec node_log_filter(logger:log_event(), all | files_only) -> logger:filter_return().
node_log_filter(#{meta := #{?FILES_ONLY := true}}, _) ->
    stop;
node_log_filter(Event, all) ->
    case taken(Event) of
        true -> stop;
        false -> ignore
    end;
node_log_filter(_Event, files_only) ->
    ignore.

%% Whether a file of its own has this event.
-spec taken(logger:log_event()) -> boolean().
taken(#{level := Level, meta := Meta} = Event) ->
    case named_file(Level, Meta) of
        #file{process = Process} when is_pid(Process) ->
            is_process_alive(Process) andalso is_line(Event);
        _ ->
            false
    end.

%% The file that the metadata names, if it has lines of this level.
-spec named_file(logger:level(), logger:metadata()) -> #file{} | none.
named_file(Level, #{log := Name}) when is_atom(Name) ->
    try ets:lookup(?TABLE, Name) of
        [#file{lines = named, level = FileLevel} = File] ->
            case logger:compare_levels(Level, FileLevel) of
                lt -> none;
                _ -> File
            end;
        _ ->
            none
    catch
        error:badarg -> none
    end;
named_file(_Level, _Meta) ->
    none.

%% What no file gets: the crash report that `workspace.log` leaves out, and output.
-spec is_line(logger:log_event()) -> boolean().
is_line(Event) ->
    beamtalk_log_filter:filter_proc_lib_crash(Event, []) =:= ignore andalso
        logger_filters:domain(
            Event, {stop, sub, beamtalk_logging_config:transcript_domain()}
        ) =:= ignore.

%%====================================================================
%% The logger handler
%%====================================================================

-spec log(logger:log_event(), logger:handler_config()) -> ok.
log(Event, Config) -> beamtalk_std_handler:log(Event, Config, fun remove_dead/1).

%% A file that is added again has the same handler id, and a process that logs may have
%% read the configuration of the handler before. So look whether the one there now is
%% dead, while no other change runs. In a process of its own, as the caller may be
%% within such a change.
-spec remove_dead(logger:handler_id()) -> ok.
remove_dead(Handler) ->
    _ = spawn(fun() ->
        beamtalk_logging_config:one_at_a_time(fun() ->
            case whereis(process_name(Handler)) of
                undefined ->
                    %% `{error, _}`: it was removed already.
                    _ = logger:remove_handler(Handler),
                    ok;
                _ ->
                    ok
            end
        end)
    end),
    ok.

-spec adding_handler(logger:handler_config()) -> {ok, logger:handler_config()} | {error, term()}.
adding_handler(Config) -> beamtalk_std_handler:adding_handler(?MODULE, Config).

-spec changing_config(set | update, logger:handler_config(), logger:handler_config()) ->
    {ok, logger:handler_config()} | {error, term()}.
changing_config(SetOrUpdate, Old, New) ->
    beamtalk_std_handler:changing_config(?MODULE, SetOrUpdate, Old, New).

-doc """
`close/2` has deleted the row before. If it is still there, OTP removes the handler
because its process ended: the file could not be opened again after it was moved or
its directory deleted. The lines go to the node's log from here on.
""".
-spec removing_handler(logger:handler_config()) -> ok.
removing_handler(#{id := Handler} = Config) ->
    try ets:match_object(?TABLE, #file{handler = Handler, _ = '_'}) of
        [#file{name = Name, path = Path} = File] ->
            true = ets:delete_object(?TABLE, File),
            %% In a process of its own: `logger` waits for this one.
            _ = spawn(fun() ->
                ok = beamtalk_logging_config:one_at_a_time(fun sync_node_logs/0),
                ?LOG_WARNING(
                    "The log file ~tp (~ts) can't be written any more; "
                    "its lines go to the node's log",
                    [Name, Path],
                    #{domain => [beamtalk, runtime]}
                )
            end),
            ok;
        [] ->
            ok
    catch
        error:badarg -> ok
    end,
    beamtalk_std_handler:removing_handler(Config).

-spec filter_config(logger:handler_config()) -> logger:handler_config().
filter_config(Config) -> logger_std_h:filter_config(Config).

-doc "Write what is still queued.".
-spec filesync(logger:handler_id()) -> ok | {error, term()}.
filesync(Handler) -> logger_std_h:filesync(Handler).
