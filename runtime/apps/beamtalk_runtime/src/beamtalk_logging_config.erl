%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_logging_config).

%%% **DDD Context:** Runtime Context

-moduledoc """
Logging configuration API for the Beamtalk runtime.

Provides functions to query and control OTP logger settings from
Beamtalk code. `Logger` delegates to this module for
log-level management, per-subsystem debug toggling, and logger
introspection.

Debug targets are tracked in an ETS table so that
`activeDebugTargets/0` can report what is currently enabled.

`enableDebug/1` is polymorphic on argument type:
- **Symbol** (atom) — enables debug for a named subsystem
- **Class reference** (`#beamtalk_object{}` with class tag) —
  installs a primary logger filter for `beamtalk_class` metadata
- **Actor instance** (`#beamtalk_object{}` with PID) —
  adds the actor's pid to a single shared primary filter. The setting is
  tied to that pid: it is dropped when the actor process exits (so it is
  also gone after an actor restart, which gets a new pid), and the shared
  filter is removed with the last actor.

The debug-target table is created at runtime app start and names the
runtime's ETS heir, so it outlives whichever process first enabled debug.
Every filter fun registered with `logger` is an external fun
(`fun ?MODULE:name/2`) so it survives code reloads of this module.
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([
    log/3,
    set_domain/1,
    transcript_domain/0,
    log_to_stderr/0,
    admit_beamtalk_events/0,
    ignore_forwarded_events/0,
    not_forwarded/2,
    install_transcript_handler/0,
    flush_transcript/0,
    logLevel/0,
    logLevel/1,
    logFormat/0,
    logFormat/1,
    debugTargets/0,
    enableDebug/1,
    disableDebug/1,
    activeDebugTargets/0,
    disableAllDebug/0,
    loggerInfo/0
]).

%% Internal
-export([ensure_table/0, actor_down/1]).

%% Logger filter callbacks (external funs, so they survive code reloads).
-export([class_filter/2, domain_filter/2, actor_filter/2]).

%% Exported for testing
-export([mcp_signal_path/0]).

-define(DEBUG_TABLE, beamtalk_debug_targets).

%% The one primary filter shared by every actor debug target (BT-5022): a
%% per-pid filter id would mint one atom per actor and grow the filter list.
-define(ACTOR_FILTER, beamtalk_debug_actors).

%% ADR 0129 §5: the `Transcript` Logger route.
-define(TRANSCRIPT_HANDLER, beamtalk_transcript_log).
-define(TRANSCRIPT_DEFAULT_FILTER, beamtalk_transcript_domain).
-define(TRANSCRIPT_DOMAIN, [beamtalk, user, transcript]).

%% The ids of the filters OTP gives its stock `default` handler.
-define(STOCK_FILTERS, [remote_gl, domain, no_domain]).
%% Lets Beamtalk's events through OTP's stock default handler.
-define(BEAMTALK_DEFAULT_FILTER, beamtalk_domain).

-define(VALID_LEVELS, [
    emergency, alert, critical, error, warning, notice, info, debug, all, none
]).

-define(VALID_FORMATS, [text, json]).

%%====================================================================
%% Subsystem registry
%%====================================================================

-spec subsystem_modules(atom()) ->
    {module_level, [module()]} | {domain, [atom()]} | {mcp_signal, []} | unknown.
subsystem_modules(actor) ->
    {module_level, [beamtalk_actor]};
subsystem_modules(supervisor) ->
    {module_level, [beamtalk_supervisor, beamtalk_runtime_sup]};
subsystem_modules(dispatch) ->
    {module_level, [beamtalk_dispatch, beamtalk_message_dispatch, beamtalk_class_dispatch]};
subsystem_modules(compiler) ->
    {module_level, [beamtalk_compiler_server, beamtalk_compiler_port, beamtalk_repl_compiler]};
subsystem_modules(workspace) ->
    {module_level, [beamtalk_workspace_sup, beamtalk_workspace_bootstrap]};
subsystem_modules(stdlib) ->
    {module_level, [beamtalk_stdlib, beamtalk_class_registry]};
subsystem_modules(hotreload) ->
    {module_level, [beamtalk_hot_reload]};
subsystem_modules(mcp) ->
    {mcp_signal, []};
subsystem_modules(runtime) ->
    {domain, [beamtalk, runtime]};
subsystem_modules(user) ->
    {domain, [beamtalk, user]};
subsystem_modules(_) ->
    unknown.

%%====================================================================
%% Public API
%%====================================================================

-doc """
File one `Logger` send (`Logger info:` / `warn:` / `error:` / `debug:` and
their `metadata:` variants) with OTP `logger` and answer `nil`.

Both the call-site `Logger` intrinsic and the `@intrinsic logger*` method
bodies lower to this call, so the String-to-OTP translation lives in one
place (BT-4321). A Beamtalk `String` is the tagged term
`{beamtalk_string, Bin}` (BT-4170), which OTP's formatters cannot render:
`~ts` over the tuple files a `FORMAT ERROR` dump instead of the message.
So the message and the metadata (keys and values, recursively) are unwrapped
to bare binaries via `beamtalk_primitive:deep_unwrap_strings/1` first. A
message that is still not text after unwrapping (e.g. an Integer sent
through `perform:`) is printed with `~tp` instead of failing the format.

The unwrap is skipped when `Level` is below the primary level. The gate
checks the primary level only, never `logger:allow(Level, ?MODULE)`: every
user `Logger` send funnels through this module, so a module-level override
on it must not silence or unlock user logging. The event carries no `mfa`,
so `logger:log/4` also applies only the primary level, matching the previous
inline `logger:log/3` call.
""".
-spec log(logger:level(), term(), map()) -> nil.
log(Level, Message, Meta) ->
    case logger:compare_levels(Level, maps:get(level, logger:get_primary_config())) =/= lt of
        true ->
            Msg = beamtalk_primitive:deep_unwrap_strings(Message),
            Format =
                case is_binary(Msg) of
                    true -> "~ts";
                    false -> "~tp"
                end,
            logger:log(Level, Format, [Msg], beamtalk_primitive:deep_unwrap_strings(Meta));
        false ->
            ok
    end,
    nil.

-doc """
Set the OTP logger process-metadata domain for the calling process.

Writes `#{domain => [beamtalk, SubDomain]}` via `logger:set_process_metadata/1`.
Call once from a gen_server `init/1` so every subsequent log call from that
process inherits the domain without repeating the map literal.
""".
-spec set_domain(atom()) -> ok.
set_domain(SubDomain) ->
    logger:set_process_metadata(#{domain => [beamtalk, SubDomain]}).

-doc """
The Logger domain of `Transcript show:` events outside an interactive
workspace (ADR 0129 §5): `[beamtalk, user, transcript]`.
""".
-spec transcript_domain() -> [atom()].
transcript_domain() ->
    ?TRANSCRIPT_DOMAIN.

-doc """
Make `standard_error` the log of a program that runs in the foreground and
ends with it: `beamtalk run Class method`, `beamtalk test`, an escript and a
release's `eval` (BT-6934). Such a node has no log file, so an event that is
not written here is lost.

Every event of level `warning` and above is written, whatever its domain;
`Logger logLevel:` moves that level. Stdout is the program's own output and
never gets a log line. The launchers call this first, before any application
starts, so a failing start is reported too.

This replaces OTP's `default` handler under the same id. OTP does not allow
changing the device of an existing handler, and its stock filters drop every
event that carries a domain other than its own, which all of Beamtalk's do.

A configuration someone chose wins (a release's `sys.config`, `ERL_FLAGS`): its
level, filters and formatter are kept, and a `default` handler that is absent
or does not write to stdout is left alone.

When the reader of stderr goes away (`2>&1 | head -1`), the handler is removed
at the next event, and the program runs on (`beamtalk_stderr_handler`).
""".
-spec log_to_stderr() -> ok.
log_to_stderr() ->
    case logger:get_handler_config(default) of
        {ok, #{module := logger_std_h, config := #{type := standard_io}} = Config} ->
            ok = logger:remove_handler(default),
            ok = logger:add_handler(
                default,
                beamtalk_stderr_handler,
                (program_log_config(Config))#{config := #{type => standard_error}}
            );
        _ ->
            ok
    end.

%% `Config` with OTP's stock level, filters and formatter, whichever it still
%% has, replaced by those of a program's log.
-spec program_log_config(logger:handler_config()) -> logger:handler_config().
program_log_config(#{level := all} = Config) ->
    program_log_config(Config#{level := warning});
program_log_config(#{formatter := {logger_formatter, #{legacy_header := true}}} = Config) ->
    program_log_config(Config#{formatter := stderr_text_formatter()});
program_log_config(#{filters := Filters} = Config) ->
    case has_stock_filters(Config) of
        true ->
            Kept = [F || {Id, _} = F <- Filters, not lists:member(Id, ?STOCK_FILTERS)],
            Config#{filter_default := log, filters := Kept};
        false ->
            Config
    end.

%% Whether a handler has the filters OTP gives `default`: they pass only events
%% without a domain or with OTP's own.
-spec has_stock_filters(logger:handler_config()) -> boolean().
has_stock_filters(#{filter_default := stop, filters := Filters}) ->
    case lists:keyfind(domain, 1, Filters) of
        {domain, {_, {log, super, [otp, sasl]}}} -> true;
        _ -> false
    end;
has_stock_filters(_) ->
    false.

-doc """
Let Beamtalk's events through OTP's stock `default` handler (BT-6934), for a
node whose log is that handler, such as a release in the foreground.

The stock filters pass only events without a domain or with OTP's own, so
`Logger error:` and the runtime's warnings were dropped. They also stop an
event of a process that a caller on another node started (`bin/<name> rpc`),
which OTP sends to that caller's node instead; a node's log must hold what
happens on the node, as the workspace's log file does, so that filter goes. A
handler with other filters (a `sys.config` that chose its own) is left as it is.
""".
-spec admit_beamtalk_events() -> ok.
admit_beamtalk_events() ->
    case logger:get_handler_config(default) of
        {ok, Config} ->
            case has_stock_filters(Config) of
                true ->
                    _ = logger:remove_handler_filter(default, remote_gl),
                    _ = logger:add_handler_filter(
                        default,
                        ?BEAMTALK_DEFAULT_FILTER,
                        {fun logger_filters:domain/2, {log, sub, [beamtalk]}}
                    ),
                    ok;
                false ->
                    ok
            end;
        {error, _} ->
            ok
    end.

-doc """
Keep the events of another node off this node's `default` handler, for a thin
client such as `bin/<name> rpc` (BT-6934).

OTP also sends an event to the node of the process's group leader, and does so
before the primary filters of the node it happened on have redacted it. The
client's stdout is the entry's output, and the node it calls has the redacted
event in its own log (`admit_beamtalk_events/0`).
""".
-spec ignore_forwarded_events() -> ok.
ignore_forwarded_events() ->
    _ = logger:add_handler_filter(default, forwarded, {fun ?MODULE:not_forwarded/2, []}),
    ok.

-doc "The filter of `ignore_forwarded_events/0`.".
-spec not_forwarded(logger:log_event(), term()) -> logger:filter_return().
not_forwarded(#{meta := #{pid := Pid}}, _) when node(Pid) =/= node() -> stop;
not_forwarded(_, _) -> ignore.

-doc """
Install the `beamtalk_transcript_log` handler and the default-handler filter
that keeps transcript events off the default handler (ADR 0129 §5).

The handler is a `logger_std_h` on `standard_io` with template
`[msg, "\\n"]` that accepts only the transcript domain, so the output is plain
text, one line per event, with no report header. The default handler stops
that domain so nothing prints twice. Idempotent.
""".
-spec install_transcript_handler() -> ok.
install_transcript_handler() ->
    HandlerConfig = #{
        config => #{type => standard_io},
        filter_default => stop,
        filters => [
            {?TRANSCRIPT_DEFAULT_FILTER, {
                fun logger_filters:domain/2, {log, sub, ?TRANSCRIPT_DOMAIN}
            }}
        ],
        formatter => {logger_formatter, #{template => [msg, "\n"]}}
    },
    case logger:add_handler(?TRANSCRIPT_HANDLER, logger_std_h, HandlerConfig) of
        ok ->
            ok;
        {error, {already_exist, _}} ->
            ok;
        {error, Reason} ->
            ?LOG_WARNING(
                "Failed to add transcript log handler",
                #{reason => Reason, domain => [beamtalk, runtime]}
            )
    end,
    %% The default handler may be absent (e.g. a release with custom logging);
    %% then there is nothing to filter.
    _ = logger:add_handler_filter(
        default,
        ?TRANSCRIPT_DEFAULT_FILTER,
        {fun logger_filters:domain/2, {stop, sub, ?TRANSCRIPT_DOMAIN}}
    ),
    ok.

-doc """
Synchronously flush the transcript handler so no output is lost when the node
halts (ADR 0129 §5). Best-effort: a missing or busy handler is ignored.
""".
-spec flush_transcript() -> ok.
flush_transcript() ->
    _ =
        try
            logger_std_h:filesync(?TRANSCRIPT_HANDLER)
        catch
            _:_ -> ok
        end,
    ok.

-doc "Return the current OTP primary log level as an atom.".
%% Narrow return: the primary log level is one of the eight standard
%% OTP levels, or the special `all`/`none` sentinels that disable filtering.
%% Naming this union (rather than bare `atom()`) documents the real return set
%% for Dialyzer and readers.
%%
%% NOTE: this union contains the atom `error`, but it also has atoms beyond
%% `ok`/`error`, so `beamtalk_spec_reader:map_union/2` treats it as a genuine
%% enumeration (`has_non_result_atom/1`) and emits the singleton union
%% `#emergency | ... | #none` rather than applying ADR-0076 ok/error Result
%% recognition. `map_type_singleton_union_with_error_atom_is_singleton_test`
%% locks that in.
-spec logLevel() ->
    emergency | alert | critical | error | warning | notice | info | debug | all | none.
logLevel() ->
    #{level := Level} = logger:get_primary_config(),
    Level.

-doc """
Set the OTP primary log level. Returns `nil` on success or a
`#beamtalk_error{}` for an invalid level.
""".
-spec logLevel(atom()) -> nil | #beamtalk_error{}.
logLevel(Level) when is_atom(Level) ->
    case lists:member(Level, ?VALID_LEVELS) of
        true ->
            ok = logger:set_primary_config(level, Level),
            %% The node's log has a level of its own: move it too, so that
            %% `Logger logLevel: #debug` makes debug messages visible.
            lists:foreach(
                fun({Id, _}) -> logger:update_handler_config(Id, level, Level) end,
                log_handlers()
            ),
            nil;
        false ->
            beamtalk_error:with_message(
                beamtalk_error:new(type_error, 'Logger', logLevel),
                beamtalk_error:format_text(
                    "Invalid log level: ~tp. Valid levels: ~tp",
                    [Level, ?VALID_LEVELS]
                )
            )
    end;
logLevel(Level) ->
    beamtalk_error:with_message(
        beamtalk_error:new(type_error, 'Logger', logLevel),
        beamtalk_error:format_text(
            "Log level must be an atom, got: ~tp",
            [Level]
        )
    ).

-doc """
Return the current log format as an atom (`text` or `json`).

Inspects the formatter of the node's log: the workspace's log file, or the
stderr of a foreground program (`log_to_stderr/0`). Returns `json` if it uses
`beamtalk_json_formatter`, and `text` otherwise or if the node has neither.
""".
-spec logFormat() -> text | json.
logFormat() ->
    case log_handlers() of
        [{_, #{formatter := {beamtalk_json_formatter, _}}} | _] ->
            json;
        _ ->
            text
    end.

-doc """
Switch the format of the node's log: the workspace's log file, or the stderr
of a foreground program (`log_to_stderr/0`).

`text` configures `logger_formatter`.
`json` configures `beamtalk_json_formatter` for structured JSON output.
Returns `nil` on success or a `#beamtalk_error{}` for an invalid format.
""".
-spec logFormat(atom()) -> nil | #beamtalk_error{}.
logFormat(Format) when Format =:= text; Format =:= json ->
    lists:foreach(
        fun({Id, _}) ->
            ok = logger:update_handler_config(Id, formatter, formatter(Id, Format))
        end,
        log_handlers()
    ),
    nil;
logFormat(Format) when is_atom(Format) ->
    beamtalk_error:with_message(
        beamtalk_error:new(type_error, 'Logger', logFormat),
        beamtalk_error:format_text(
            "Invalid log format: ~tp. Valid formats: ~tp",
            [Format, ?VALID_FORMATS]
        )
    );
logFormat(Format) ->
    beamtalk_error:with_message(
        beamtalk_error:new(type_error, 'Logger', logFormat),
        beamtalk_error:format_text(
            "Log format must be an atom, got: ~tp",
            [Format]
        )
    ).

-doc "Return the list of available debug target symbols.".
-spec debugTargets() -> [atom()].
debugTargets() ->
    [actor, supervisor, dispatch, compiler, workspace, stdlib, hotreload, mcp, runtime, user].

-doc """
Enable debug logging for a subsystem, class, or actor instance.

Accepts three argument types:
- Atom (symbol): enables debug for a named subsystem
- Class reference (#beamtalk_object with class tag): installs a primary
  logger filter matching #{beamtalk_class => ClassName} metadata and sets
  module level on the compiled class module
- Actor instance (#beamtalk_object with PID): enables debug for that pid via
  the shared actor filter (dropped when the actor process exits)
""".
-spec enableDebug(term()) -> nil | #beamtalk_error{}.
enableDebug(Target) when is_atom(Target) ->
    case subsystem_modules(Target) of
        {module_level, Modules} ->
            ensure_table(),
            lists:foreach(fun(M) -> logger:set_module_level(M, debug) end, Modules),
            FilterIds =
                case Target of
                    supervisor -> enable_supervisor_progress();
                    _ -> []
                end,
            ets:insert(?DEBUG_TABLE, {Target, subsystem, FilterIds}),
            nil;
        {mcp_signal, _} ->
            ensure_table(),
            case write_mcp_signal_file() of
                ok ->
                    ets:insert(?DEBUG_TABLE, {Target, subsystem, []}),
                    nil;
                {error, Reason} ->
                    beamtalk_error:with_message(
                        beamtalk_error:new(runtime_error, 'Logger', enableDebug),
                        beamtalk_error:format_text(
                            "Failed to write MCP debug signal file: ~tp",
                            [Reason]
                        )
                    )
            end;
        {domain, Domain} ->
            ensure_table(),
            % elp:fixme W0023 intentional atom creation
            FilterId = list_to_atom("beamtalk_debug_domain_" ++ atom_to_list(Target)),
            %% Add a handler with a domain filter so debug-level messages
            %% from this domain reach the default handler.
            logger:add_handler(FilterId, logger_std_h, #{
                level => debug,
                filter_default => stop,
                filters => [{FilterId, {fun ?MODULE:domain_filter/2, Domain}}],
                config => #{type => standard_io}
            }),
            ets:insert(?DEBUG_TABLE, {Target, subsystem, [FilterId]}),
            nil;
        unknown ->
            beamtalk_error:with_message(
                beamtalk_error:new(type_error, 'Logger', enableDebug),
                beamtalk_error:format_text(
                    "Unknown debug target: ~tp. Available: ~tp",
                    [Target, debugTargets()]
                )
            )
    end;
enableDebug(Target) ->
    case detect_target_type(Target) of
        {class, ClassName} ->
            enable_class_debug(ClassName);
        {actor, Pid, ClassName} ->
            enable_actor_debug(Pid, ClassName);
        unknown ->
            beamtalk_error:with_message(
                beamtalk_error:new(type_error, 'Logger', enableDebug),
                beamtalk_error:format_text(
                    "enableDebug: expects a symbol, class, or actor, got: ~tp",
                    [Target]
                )
            )
    end.

-doc "Disable debug logging for a subsystem, class, or actor instance.".
-spec disableDebug(term()) -> nil | #beamtalk_error{}.
disableDebug(Target) when is_atom(Target) ->
    case subsystem_modules(Target) of
        {module_level, Modules} ->
            ensure_table(),
            lists:foreach(fun logger:unset_module_level/1, Modules),
            case Target of
                supervisor -> disable_supervisor_progress();
                _ -> ok
            end,
            ets:delete(?DEBUG_TABLE, Target),
            nil;
        {mcp_signal, _} ->
            ensure_table(),
            remove_mcp_signal_file(),
            ets:delete(?DEBUG_TABLE, Target),
            nil;
        {domain, _Domain} ->
            ensure_table(),
            case ets:lookup(?DEBUG_TABLE, Target) of
                [{Target, subsystem, FilterIds}] ->
                    lists:foreach(fun logger:remove_handler/1, FilterIds),
                    ets:delete(?DEBUG_TABLE, Target),
                    nil;
                [] ->
                    nil
            end;
        unknown ->
            beamtalk_error:with_message(
                beamtalk_error:new(type_error, 'Logger', disableDebug),
                beamtalk_error:format_text(
                    "Unknown debug target: ~tp. Available: ~tp",
                    [Target, debugTargets()]
                )
            )
    end;
disableDebug(Target) ->
    case detect_target_type(Target) of
        {class, ClassName} ->
            disable_class_debug(ClassName);
        {actor, Pid, _ClassName} ->
            disable_actor_debug(Pid);
        unknown ->
            beamtalk_error:with_message(
                beamtalk_error:new(type_error, 'Logger', disableDebug),
                beamtalk_error:format_text(
                    "disableDebug: expects a symbol, class, or actor, got: ~tp",
                    [Target]
                )
            )
    end.

-doc """
Return the list of currently enabled debug targets.

Returns a mixed list:
- Atoms for subsystem targets (e.g. `actor`, `compiler`)
- `{class, ClassName}` tuples for class debug targets
- `{actor, Pid, ClassName}` tuples for per-actor debug targets
""".
-spec activeDebugTargets() -> list().
activeDebugTargets() ->
    ensure_table(),
    lists:map(
        fun
            ({Name, subsystem, _Ids}) ->
                Name;
            ({ClassName, user_class, _Ids}) ->
                {class, ClassName};
            ({Pid, actor_instance, ClassName}) ->
                {actor, Pid, ClassName}
        end,
        ets:tab2list(?DEBUG_TABLE)
    ).

-doc "Disable all debug targets and clear module-level overrides.".
-spec disableAllDebug() -> nil.
disableAllDebug() ->
    ensure_table(),
    %% Rows go first: the watcher keeps the monitor of any pid that still has a
    %% row, so an `unwatch` must not be sent while its row is in the table.
    %% Draining row by row means a row enabled meanwhile is either cleaned up
    %% here or left for its own disable, never deleted uncleaned.
    Targets = drain_table(),
    lists:foreach(
        fun
            ({Target, subsystem, FilterIds}) ->
                case subsystem_modules(Target) of
                    {module_level, Modules} ->
                        lists:foreach(fun logger:unset_module_level/1, Modules),
                        case Target of
                            supervisor -> disable_supervisor_progress();
                            _ -> ok
                        end;
                    {mcp_signal, _} ->
                        remove_mcp_signal_file();
                    {domain, _Domain} ->
                        lists:foreach(fun logger:remove_handler/1, FilterIds);
                    unknown ->
                        ok
                end;
            ({ClassName, user_class, FilterIds}) ->
                lists:foreach(fun logger:remove_primary_filter/1, FilterIds),
                case beamtalk_class_metadata:lookup_module(ClassName) of
                    {ok, Module} -> logger:unset_module_level(Module);
                    not_found -> ok
                end;
            ({Pid, actor_instance, _ClassName}) ->
                beamtalk_debug_actor_watcher:unwatch(Pid)
        end,
        Targets
    ),
    sync_actor_filter(),
    nil.

-doc "Remove and return every row of the debug table, one `ets:take/2` at a time.".
-spec drain_table() -> [tuple()].
drain_table() ->
    drain_table(ets:first(?DEBUG_TABLE), []).

-spec drain_table(term(), [tuple()]) -> [tuple()].
drain_table('$end_of_table', Acc) ->
    Acc;
drain_table(Key, Acc) ->
    Rows = ets:take(?DEBUG_TABLE, Key),
    drain_table(ets:first(?DEBUG_TABLE), Rows ++ Acc).

-doc "Return a formatted string describing the current logger state.".
-spec loggerInfo() -> beamtalk_string:t().
loggerInfo() ->
    %% BT-4173: user-facing text answers a String.
    beamtalk_primitive:string_from_binary(logger_info_bin()).

-spec logger_info_bin() -> binary().
logger_info_bin() ->
    Level = logLevel(),
    Active = activeDebugTargets(),
    ActiveStr =
        case Active of
            [] ->
                <<"  (none)">>;
            _ ->
                iolist_to_binary(
                    [format_debug_target(T) || T <- Active]
                )
        end,
    LogFile = find_log_file(),
    Format = logFormat(),
    beamtalk_error:chars_to_binary(
        io_lib:format(
            "Log level: ~ts\nFormat: ~ts\nLog file: ~ts\nActive debug targets:\n~ts",
            [Level, Format, LogFile, ActiveStr]
        )
    ).

%%====================================================================
%% Internal helpers — format switching
%%====================================================================

-doc """
The handlers that are this node's log, with their configuration: the
workspace's log file and the `default` handler once it writes to stderr
(`log_to_stderr/0`, or a release's `sys.config`). Empty when there is neither.
""".
-spec log_handlers() -> [{logger:handler_id(), logger:handler_config()}].
log_handlers() ->
    File =
        case logger:get_handler_config(beamtalk_file_log) of
            {ok, FileConfig} -> [{beamtalk_file_log, FileConfig}];
            {error, _} -> []
        end,
    case logger:get_handler_config(default) of
        {ok, #{config := #{type := standard_error}} = Config} -> File ++ [{default, Config}];
        _ -> File
    end.

-spec formatter(logger:handler_id(), text | json) -> {module(), map()}.
formatter(_Id, json) ->
    {beamtalk_json_formatter, #{}};
formatter(default, text) ->
    stderr_text_formatter();
formatter(_Id, text) ->
    {logger_formatter, #{
        template => [time, " [", level, "] ", mfa, " ", msg, "\n"],
        single_line => true
    }}.

%% For a person at a terminal: a crash report keeps its lines.
-spec stderr_text_formatter() -> {module(), map()}.
stderr_text_formatter() ->
    {logger_formatter, #{
        template => [time, " [", level, "] ", msg, "\n"],
        single_line => false
    }}.

%%====================================================================
%% Internal helpers — target type detection
%%====================================================================

-doc "Detect whether a non-atom target is a class reference or actor instance.".
-spec detect_target_type(term()) -> {class, atom()} | {actor, pid(), atom()} | unknown.
detect_target_type(Class) when ?IS_CLASS_OBJECT(Class) ->
    {class, beamtalk_class_object:name(Class)};
detect_target_type(#beamtalk_object{class = ClassName, pid = Pid}) ->
    %% Actor instance — has a PID and a plain class name
    {actor, Pid, ClassName};
detect_target_type(_) ->
    unknown.

%%====================================================================
%% Internal helpers — class debug
%%====================================================================

-doc """
Enable debug logging for a user class.

Installs a primary logger filter that allows debug events where
`#{beamtalk_class => ClassName}` metadata matches. Also sets module
level on the compiled class module for direct `?LOG_*` calls.
""".
-spec enable_class_debug(atom()) -> nil | #beamtalk_error{}.
enable_class_debug(ClassName) ->
    ensure_table(),
    % elp:fixme W0023 intentional atom creation
    FilterId = list_to_atom("beamtalk_debug_class_" ++ atom_to_list(ClassName)),
    logger:add_primary_filter(FilterId, {fun ?MODULE:class_filter/2, ClassName}),
    %% Also set module level on the compiled class module
    case beamtalk_class_metadata:lookup_module(ClassName) of
        {ok, Module} ->
            logger:set_module_level(Module, debug);
        not_found ->
            ok
    end,
    ets:insert(?DEBUG_TABLE, {ClassName, user_class, [FilterId]}),
    nil.

-doc "Disable debug logging for a user class.".
-spec disable_class_debug(atom()) -> nil.
disable_class_debug(ClassName) ->
    ensure_table(),
    case ets:lookup(?DEBUG_TABLE, ClassName) of
        [{ClassName, user_class, FilterIds}] ->
            lists:foreach(fun logger:remove_primary_filter/1, FilterIds),
            case beamtalk_class_metadata:lookup_module(ClassName) of
                {ok, Module} -> logger:unset_module_level(Module);
                not_found -> ok
            end,
            ets:delete(?DEBUG_TABLE, ClassName),
            nil;
        [] ->
            nil
    end.

%%====================================================================
%% Internal helpers — actor debug
%%====================================================================

-doc """
Enable debug logging for a specific actor process.

Records the pid in the debug table and makes sure the one shared primary
filter (`actor_filter/2`) is installed; the filter passes events whose `pid`
metadata has a row in the table. The pid is monitored by
`beamtalk_debug_actor_watcher`, which calls `actor_down/1` when the actor
exits, so the setting does not outlive the process.
""".
-spec enable_actor_debug(pid(), atom()) -> nil.
enable_actor_debug(Pid, ClassName) ->
    ensure_table(),
    ets:insert(?DEBUG_TABLE, {Pid, actor_instance, ClassName}),
    %% Sync before watch: if the watcher call exits (timeout), the enable is
    %% still complete -- the row and the filter agree.
    sync_actor_filter(),
    ok = beamtalk_debug_actor_watcher:watch(Pid),
    nil.

-doc "Disable debug logging for a specific actor process.".
-spec disable_actor_debug(pid()) -> nil.
disable_actor_debug(Pid) ->
    ensure_table(),
    case ets:lookup(?DEBUG_TABLE, Pid) of
        [{Pid, actor_instance, _ClassName}] ->
            ets:delete(?DEBUG_TABLE, Pid),
            beamtalk_debug_actor_watcher:unwatch(Pid),
            sync_actor_filter(),
            nil;
        [] ->
            nil
    end.

-doc """
Drop the debug state of an actor that has exited.

Called by `beamtalk_debug_actor_watcher` on the actor's `'DOWN'`.
""".
-spec actor_down(pid()) -> ok.
actor_down(Pid) ->
    ensure_table(),
    ets:delete(?DEBUG_TABLE, Pid),
    sync_actor_filter().

-doc """
Make the shared actor filter present exactly while some actor row exists.

Idempotent, and re-checks after acting so a concurrent enable/disable that
changed the table in between cannot leave the filter missing or orphaned.
""".
-spec sync_actor_filter() -> ok.
sync_actor_filter() ->
    Want = has_actor_rows(),
    _ =
        case Want of
            true -> logger:add_primary_filter(?ACTOR_FILTER, {fun ?MODULE:actor_filter/2, []});
            false -> logger:remove_primary_filter(?ACTOR_FILTER)
        end,
    case has_actor_rows() =:= Want of
        true -> ok;
        false -> sync_actor_filter()
    end.

-spec has_actor_rows() -> boolean().
has_actor_rows() ->
    ets:select_count(?DEBUG_TABLE, [{{'_', actor_instance, '_'}, [], [true]}]) > 0.

%%====================================================================
%% Logger filter callbacks
%%====================================================================

-doc "Primary filter for a class target: pass events tagged with `ClassName`.".
-spec class_filter(logger:log_event(), atom()) -> logger:filter_return().
class_filter(#{meta := #{beamtalk_class := C}} = LogEvent, ClassName) when C =:= ClassName ->
    LogEvent;
class_filter(_LogEvent, _ClassName) ->
    ignore.

-doc "Handler filter for a domain target: pass events whose domain starts with `Domain`.".
-spec domain_filter(logger:log_event(), [atom()]) -> logger:filter_return().
domain_filter(#{meta := #{domain := D}} = LogEvent, Domain) when is_list(D) ->
    case lists:prefix(Domain, D) of
        true -> LogEvent;
        false -> ignore
    end;
domain_filter(_LogEvent, _Domain) ->
    ignore.

-doc "Primary filter for actor targets: pass events from a pid with a debug row.".
-spec actor_filter(logger:log_event(), term()) -> logger:filter_return().
actor_filter(#{meta := #{pid := P}} = LogEvent, _Extra) when is_pid(P) ->
    try ets:member(?DEBUG_TABLE, P) of
        true -> LogEvent;
        false -> ignore
    catch
        %% Table gone (runtime stopping): behave as if nothing is enabled.
        error:badarg -> ignore
    end;
actor_filter(_LogEvent, _Extra) ->
    ignore.

%%====================================================================
%% Internal helpers — formatting
%%====================================================================

-doc "Format a debug target entry for loggerInfo output.".
-spec format_debug_target(term()) -> iodata().
format_debug_target({class, ClassName}) ->
    [<<"  ">>, atom_to_binary(ClassName, utf8), <<" (class) -> metadata filter\n">>];
format_debug_target({actor, Pid, ClassName}) ->
    PidBin = list_to_binary(pid_to_list(Pid)),
    [
        <<"  ">>,
        atom_to_binary(ClassName, utf8),
        <<" actor (">>,
        PidBin,
        <<") -> process filter\n">>
    ];
format_debug_target(T) when is_atom(T) ->
    ModulesStr =
        case subsystem_modules(T) of
            {module_level, Ms} ->
                iolist_to_binary(
                    lists:join(
                        <<", ">>,
                        [atom_to_binary(M, utf8) || M <- Ms]
                    )
                );
            {mcp_signal, _} ->
                <<"signal file (cross-process)">>;
            {domain, D} ->
                beamtalk_error:format_text("domain=~tp", [D]);
            unknown ->
                <<"(unknown)">>
        end,
    [<<"  ">>, atom_to_binary(T, utf8), <<" -> ">>, ModulesStr, <<"\n">>].

%%====================================================================
%% Internal helpers — ETS and logger
%%====================================================================

-doc """
Ensure the debug-targets ETS table exists.

`beamtalk_runtime_app` creates it at start; this is the fallback for a caller
that runs without the app. Either way it names the runtime's ETS heir, so the
table (and with it the record of every installed filter) outlives the process
that created it.
""".
-spec ensure_table() -> ok.
ensure_table() ->
    beamtalk_ets_heir:ensure_shared_table(?DEBUG_TABLE, [set, named_table, public]).

-doc """
Enable OTP progress reports for the supervisor subsystem by removing
the default progress-report filter.
""".
-spec enable_supervisor_progress() -> [atom()].
enable_supervisor_progress() ->
    case logger:get_handler_config(default) of
        {ok, #{filters := Filters}} ->
            case lists:keyfind(otp_progress, 1, Filters) of
                false ->
                    [];
                _ ->
                    logger:remove_handler_filter(default, otp_progress),
                    [otp_progress]
            end;
        _ ->
            []
    end.

-doc "Re-install the OTP progress report filter on the default handler.".
-spec disable_supervisor_progress() -> ok.
disable_supervisor_progress() ->
    logger:add_handler_filter(
        default,
        otp_progress,
        {fun logger_filters:progress/2, stop}
    ),
    ok.

-doc "Try to find the current log file path from the file log handler.".
-spec find_log_file() -> binary().
find_log_file() ->
    case logger:get_handler_config(beamtalk_file_log) of
        {ok, #{config := #{file := File}}} ->
            beamtalk_native_text:from_native(File);
        _ ->
            case logger:get_handler_config(default) of
                {ok, #{config := #{file := File}}} ->
                    beamtalk_native_text:from_native(File);
                {ok, #{config := #{type := standard_error}}} ->
                    <<"(standard_error)">>;
                _ ->
                    <<"(standard_io)">>
            end
    end.

%%====================================================================
%% Internal helpers — MCP debug signal file
%%====================================================================

-doc """
Return the path to the MCP debug signal file for the current workspace.

The signal file lives at `~/.beamtalk/workspaces/{id}/mcp_debug_enabled`.
The MCP server (Rust process) watches for this file and adjusts its
tracing filter level accordingly.
""".
-spec mcp_signal_path() -> {ok, string()} | {error, term()}.
mcp_signal_path() ->
    case beamtalk_workspace_meta:get_metadata() of
        {ok, #{workspace_id := WorkspaceId}} ->
            case beamtalk_platform:workspace_dir(WorkspaceId) of
                undefined -> {error, no_home_dir};
                WsDir -> {ok, filename:join(WsDir, "mcp_debug_enabled")}
            end;
        {error, _} ->
            {error, workspace_not_started}
    end.

-doc "Write the MCP debug signal file to enable debug logging in the MCP server.".
-spec write_mcp_signal_file() -> ok | {error, term()}.
write_mcp_signal_file() ->
    case mcp_signal_path() of
        {ok, Path} ->
            case filelib:ensure_dir(Path) of
                ok ->
                    case file:write_file(Path, <<"debug\n">>) of
                        ok ->
                            ?LOG_INFO(#{
                                msg => "MCP debug signal file written",
                                path => Path,
                                domain => [beamtalk, runtime]
                            }),
                            ok;
                        {error, Reason} ->
                            ?LOG_ERROR(#{
                                msg => "Failed to write MCP debug signal file",
                                path => Path,
                                reason => Reason,
                                domain => [beamtalk, runtime]
                            }),
                            {error, Reason}
                    end;
                {error, DirReason} ->
                    ?LOG_ERROR(#{
                        msg => "Failed to create directory for MCP debug signal file",
                        path => Path,
                        reason => DirReason,
                        domain => [beamtalk, runtime]
                    }),
                    {error, DirReason}
            end;
        {error, Reason} ->
            {error, Reason}
    end.

-doc "Remove the MCP debug signal file to disable debug logging in the MCP server.".
-spec remove_mcp_signal_file() -> ok.
remove_mcp_signal_file() ->
    case mcp_signal_path() of
        {ok, Path} ->
            case file:delete(Path) of
                ok ->
                    ?LOG_INFO(#{
                        msg => "MCP debug signal file removed",
                        path => Path,
                        domain => [beamtalk, runtime]
                    }),
                    ok;
                {error, enoent} ->
                    ok;
                {error, Reason} ->
                    ?LOG_WARNING(#{
                        msg => "Failed to remove MCP debug signal file",
                        path => Path,
                        reason => Reason,
                        domain => [beamtalk, runtime]
                    }),
                    ok
            end;
        {error, _} ->
            ok
    end.
