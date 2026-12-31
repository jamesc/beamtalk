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
- **Symbol** (atom): a named subsystem of the runtime, or all user code
- **Class reference** (`#beamtalk_object{}` with class tag): the `Logger`
  sends in the methods of that class, by name, so a reload keeps it
- **Actor instance** (`#beamtalk_object{}` with PID): the `Logger` sends in
  that process. The setting is dropped when the process exits, so it is also
  gone after an actor restart, which gets a new pid.

A debug event of a target passes two gates (BT-6954):
1. Where it is made. A `Logger` send asks `is_target_send/1` when its level is
   below the primary level; a runtime module gets OTP's module level. The
   primary level stays as it is, so nothing else is built.
2. At the node's log, whose handler has a level too. While a target is active
   that level is `debug` and `scope_filter/2` keeps the configured one for
   every event that is not a target's (`sync_scope/0`).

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
    transcript_leader_metadata/0,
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
-export([ensure_table/0, actor_down/1, one_at_a_time/1]).

%% Logger filter callbacks (external funs, so they survive code reloads).
-export([scope_filter/2]).

%% Exported for testing
-export([mcp_signal_path/0]).

-define(DEBUG_TABLE, beamtalk_debug_targets).

%% `true` while a target is active whose events go to the node's log: what a
%% `Logger` send below the primary level reads first. A copy of
%% `has_log_targets/0`, kept by `sync_scope/0`; an atom, so that changing it
%% does not make the node collect garbage.
-define(TARGETS_FLAG, beamtalk_debug_targets_active).

%% The name of the process that changes the log (`one_at_a_time/1`).
-define(LOG_CHANGE, beamtalk_log_change).

%% The one filter on the node's log while a debug target is active.
-define(SCOPE_FILTER, beamtalk_debug_scope).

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

%% The targets whose events are those of a few runtime modules.
-define(MODULE_TARGETS, [
    actor, supervisor, dispatch, compiler, workspace, stdlib, hotreload
]).

-spec subsystem_modules(atom()) ->
    {module_level, [module()]} | {domain, [atom()]} | {mcp_signal, []} | unknown.
subsystem_modules(actor) ->
    {module_level, [beamtalk_actor]};
subsystem_modules(supervisor) ->
    %% `supervisor` is OTP's: its progress reports.
    {module_level, [beamtalk_supervisor, beamtalk_runtime_sup, supervisor]};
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

%% The modules that must make their debug events for a target. User code needs
%% none: `log/3` asks for each send. Never the `Transcript` facade: its module
%% level is `install_transcript_handler/0`'s (BT-7186), and turning a target off
%% would take it away.
-spec traced_modules(atom()) -> [module()].
traced_modules(Target) ->
    lists:delete(beamtalk_transcript_facade, target_modules(Target)).

-spec target_modules(atom()) -> [module()].
target_modules(runtime) ->
    lists:append([
        Modules
     || App <- [beamtalk_runtime, beamtalk_compiler, beamtalk_stdlib, beamtalk_workspace],
        {ok, Modules} <- [application:get_key(App, modules)]
    ]);
target_modules(Target) ->
    case subsystem_modules(Target) of
        {module_level, Modules} -> Modules;
        _ -> []
    end.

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

The unwrap is skipped when `Level` is below the primary level, unless the send is
one of a debug target (`enableDebug/1`) or a file wants it that `Logger addFile:path:`
added (`beamtalk_log_files:wants/2`). `none` turns the files off too. The gate checks the primary level
only, never `logger:allow(Level, ?MODULE)`: every user `Logger` send funnels
through this module, so a module-level override on it must not silence or
unlock user logging. `logger:macro_log/5`, what the `?LOG_*` macros expand to,
files the event without a second look at the primary level; the primary filters
(redaction) run as for any event.
""".
-spec log(logger:level(), term(), map()) -> nil.
log(Level, Message, Meta) ->
    #{level := Primary} = logger:get_primary_config(),
    Send =
        case logger:compare_levels(Level, Primary) =/= lt orelse is_target_send(Meta) of
            true ->
                {true, beamtalk_log_files:not_files_only(program_meta(Meta))};
            false ->
                Primary =/= none andalso beamtalk_log_files:wants(Level, Meta) andalso
                    {true, beamtalk_log_files:files_only(program_meta(Meta))}
        end,
    case Send of
        {true, SendMeta} ->
            Msg = beamtalk_primitive:deep_unwrap_strings(Message),
            Format =
                case is_binary(Msg) of
                    true -> "~ts";
                    false -> "~tp"
                end,
            log_allowed(Level, Format, [Msg], SendMeta);
        false ->
            ok
    end,
    nil.

%% BT-7500: OTP and the formatters read these keys of the metadata as their own, so a
%% program that sets one gets another. `class` and `selector` are what the runtime's own
%% events say of themselves (`beamtalk_json_formatter`). The compiler's `domain`, `beamtalk_class` and
%% `beamtalk_selector` replace the program's already. Strings are unwrapped here too.
-spec program_meta(map()) -> map().
program_meta(Meta0) ->
    lists:foldl(
        fun(Key, Acc) ->
            case Acc of
                #{Key := Value} ->
                    %% A binary, as a String key is by now. The JSON formatter tells
                    %% it from a Symbol key of the same name.
                    Name = beamtalk_log_format:free_name(
                        <<"meta_", (atom_to_binary(Key))/binary>>,
                        fun(Taken) -> is_map_key(Taken, Acc) end
                    ),
                    (maps:remove(Key, Acc))#{Name => Value};
                #{} ->
                    Acc
            end
        end,
        beamtalk_primitive:deep_unwrap_strings(Meta0),
        [class, selector | beamtalk_log_format:logger_keys()]
    ).

%% Log without a second look at the primary level. OTP's contract asks for the
%% call's Erlang location, which a `Logger` send does not have; the code merges
%% it into the metadata, and an invented one would show in the log as `mfa`.
-dialyzer({nowarn_function, log_allowed/4}).
-spec log_allowed(logger:level(), io:format(), [term()], logger:metadata()) -> ok.
log_allowed(Level, Format, Args, Meta) ->
    logger:macro_log(#{}, Level, Format, Args, Meta).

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
What a `Transcript` event of the calling process needs, beside its domain, when
the process's group leader is on another node (BT-7143); else an empty map.

OTP sends every event of such a process to that node through `logger_proxy`,
one process whose queue drops events when very many wait. So when
`beamtalk_transcript_handler` prints the transcript, the event does not take
that route: its `gl` is local, and it names the leader, to which the handler
sends the line from the calling process. A transcript handler of another module, which a
release's `sys.config` can define, leaves OTP's route as it is.

So does a leader whose node is not connected (an actor can outlive the node that
started it): there is nothing to send to, and OTP's route is what reaches a node
that connects again.
""".
-spec transcript_leader_metadata() -> logger:metadata().
transcript_leader_metadata() ->
    Leader = group_leader(),
    case
        node(Leader) =/= node() andalso
            lists:member(node(Leader), nodes(connected)) andalso
            own_transcript_handler()
    of
        true -> #{gl => self(), beamtalk_transcript_leader => Leader};
        false -> #{}
    end.

-spec own_transcript_handler() -> boolean().
own_transcript_handler() ->
    case logger:get_handler_config(?TRANSCRIPT_HANDLER) of
        {ok, #{module := beamtalk_transcript_handler}} -> true;
        _ -> false
    end.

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
or writes to neither stdout nor stderr is left alone.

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
                (program_log_config(program_log_level(Config)))#{
                    config := #{type => standard_error}
                }
            );
        {ok, #{module := logger_std_h, config := #{type := standard_error}} = Config} ->
            %% Chosen (`ERL_FLAGS`): only the module changes.
            ok = logger:remove_handler(default),
            ok = logger:add_handler(default, beamtalk_stderr_handler, Config);
        _ ->
            ok
    end.

%% The level of a program's log: `warning`, unless `ERL_FLAGS` chose one, for the
%% handler or for the node. Only the handler's: the primary level is the node's
%% own, and what other handlers get follows it.
-spec program_log_level(logger:handler_config()) -> logger:handler_config().
program_log_level(#{level := all} = Config) ->
    case logger:get_primary_config() of
        #{level := notice} -> Config#{level := warning};
        _ -> Config
    end;
program_log_level(Config) ->
    Config.

%% `Config` with OTP's stock filters and formatter, whichever it still
%% has, replaced by those of a program's log.
-spec program_log_config(logger:handler_config()) -> logger:handler_config().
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
The lines look as before, but with control characters escaped and every line after an
event's first indented (`beamtalk_text_formatter`).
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
                    case Config of
                        #{formatter := {logger_formatter, Options}} ->
                            _ = logger:update_handler_config(
                                default, formatter, {beamtalk_text_formatter, Options}
                            ),
                            ok;
                        _ ->
                            ok
                    end;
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

`Transcript` lines are output rather than log events, and do reach the client:
`beamtalk_transcript_handler` writes them to the group leader itself (BT-7143).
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

The handler is `beamtalk_transcript_handler`, which writes to stdout in the
process that prints, so no line is dropped (BT-7140). Its template is
`[msg, "\\n"]` and it accepts only the transcript domain, so the output is plain
text, one line per event, with no report header. The default handler stops
that domain so nothing prints twice. Idempotent.
""".
-spec install_transcript_handler() -> ok.
install_transcript_handler() ->
    %% BT-7186: a `Transcript` line is the program's output, so the node's log
    %% level must not drop it. A module level replaces the primary level for
    %% what that module logs, and the facade logs nothing but those lines.
    ok = logger:set_module_level(beamtalk_transcript_facade, notice),
    HandlerConfig = #{
        filter_default => stop,
        filters => [
            {?TRANSCRIPT_DEFAULT_FILTER, {
                fun logger_filters:domain/2, {log, sub, ?TRANSCRIPT_DOMAIN}
            }}
        ],
        formatter => {logger_formatter, #{template => [msg, "\n"]}}
    },
    case logger:add_handler(?TRANSCRIPT_HANDLER, beamtalk_transcript_handler, HandlerConfig) of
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
halts (ADR 0129 §5). `beamtalk_transcript_handler` has nothing to flush: this is
for a release whose `sys.config` defines the handler itself, as a `logger_std_h`.
Best-effort: a missing or busy handler is ignored.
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

-doc """
Return the current OTP primary log level as an atom.

A program's log starts at `warning`, above the primary level
(`program_log_level/1`), until `logLevel/1` sets both. That start is not
reported here: this answers the node's level, and writing a handler's own
level back would raise it for every other handler too.
""".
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
            ok = one_at_a_time(fun() ->
                ok = logger:set_primary_config(level, Level),
                %% The node's log has a level of its own: move it too, so that
                %% `Logger logLevel: #debug` makes debug messages visible.
                lists:foreach(fun({Id, _}) -> set_log_level(Id, Level) end, log_handlers())
            end),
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

`text` configures `beamtalk_text_formatter`.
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
- Class reference (#beamtalk_object with class tag): the `Logger` sends in
  that class's methods
- Actor instance (#beamtalk_object with PID): the `Logger` sends in that
  process (dropped when it exits)

The events go to the node's log, whatever its level. Enabling a target twice
is the same as once.
""".
-spec enableDebug(term()) -> nil | #beamtalk_error{}.
enableDebug(Target) when is_atom(Target) ->
    case subsystem_modules(Target) of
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
        unknown ->
            beamtalk_error:with_message(
                beamtalk_error:new(type_error, 'Logger', enableDebug),
                beamtalk_error:format_text(
                    "Unknown debug target: ~tp. Available: ~tp",
                    [Target, debugTargets()]
                )
            );
        _ ->
            ensure_table(),
            %% A second enable keeps what the first one has to restore.
            _ = ets:insert_new(?DEBUG_TABLE, {Target, subsystem, enable_progress(Target)}),
            sync_modules(traced_modules(Target)),
            sync_scope(),
            nil
    end;
enableDebug(Target) ->
    case detect_target_type(Target) of
        {class, _ClassName} ->
            %% A class that is not there raises `class_not_found`. `disableDebug/1`
            %% does not ask: the target of a class that is gone can be turned off.
            {ClassName, _Module} = beamtalk_refactor_support:argument_class(Target),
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
        {mcp_signal, _} ->
            ensure_table(),
            remove_mcp_signal_file(),
            ets:delete(?DEBUG_TABLE, Target),
            nil;
        unknown ->
            beamtalk_error:with_message(
                beamtalk_error:new(type_error, 'Logger', disableDebug),
                beamtalk_error:format_text(
                    "Unknown debug target: ~tp. Available: ~tp",
                    [Target, debugTargets()]
                )
            );
        _ ->
            ensure_table(),
            forget_subsystems(ets:take(?DEBUG_TABLE, Target)),
            nil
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
    forget_subsystems(Targets),
    _ = [remove_mcp_signal_file() || {mcp, subsystem, _} <- Targets],
    _ = [beamtalk_debug_actor_watcher:unwatch(Pid) || {Pid, actor_instance, _} <- Targets],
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
    {beamtalk_text_formatter, #{
        template => [time, " [", level, "] ", mfa, " ", msg, "\n"],
        single_line => true
    }}.

%% For a person at a terminal: a crash report keeps its lines, which are indented.
-spec stderr_text_formatter() -> {module(), map()}.
stderr_text_formatter() ->
    {beamtalk_text_formatter, #{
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

The compiler puts the class name in the metadata of each `Logger` send, so the
name is all there is to record: it holds for a class that is reloaded, and for
one that is removed and defined again.
""".
-spec enable_class_debug(atom()) -> nil.
enable_class_debug(ClassName) ->
    ensure_table(),
    ets:insert(?DEBUG_TABLE, {ClassName, user_class, []}),
    sync_scope(),
    nil.

-doc "Disable debug logging for a user class.".
-spec disable_class_debug(atom()) -> nil.
disable_class_debug(ClassName) ->
    ensure_table(),
    ets:delete(?DEBUG_TABLE, ClassName),
    sync_scope(),
    nil.

%%====================================================================
%% Internal helpers — actor debug
%%====================================================================

-doc """
Enable debug logging for a specific actor process.

Records the pid in the debug table. The pid is monitored by
`beamtalk_debug_actor_watcher`, which calls `actor_down/1` when the actor
exits, so the setting does not outlive the process.
""".
-spec enable_actor_debug(pid(), atom()) -> nil.
enable_actor_debug(Pid, ClassName) ->
    ensure_table(),
    ets:insert(?DEBUG_TABLE, {Pid, actor_instance, ClassName}),
    %% Sync before watch: if the watcher call exits (timeout), the enable is
    %% still complete -- the row and the filter agree.
    sync_scope(),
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
            sync_scope(),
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
    sync_scope().

%%====================================================================
%% Internal helpers — the two gates of a debug event
%%====================================================================

%% Clean up after subsystem rows that are no longer in the table.
-spec forget_subsystems([tuple()]) -> ok.
forget_subsystems(Rows) ->
    Subsystems = [{Target, Restore} || {Target, subsystem, Restore} <- Rows],
    lists:foreach(
        fun({Target, Restore}) ->
            restore_progress(Restore),
            sync_modules(traced_modules(Target))
        end,
        Subsystems
    ),
    sync_scope().

%% Give each module OTP's module level while a target still in the table needs
%% it, so that disabling one target leaves the modules of the others alone.
%% Re-checks after acting, in case a target came or went meanwhile.
-spec sync_modules([module()]) -> ok.
sync_modules(Modules) ->
    Targets = module_targets(),
    Traced = lists:usort(lists:append([traced_modules(T) || T <- Targets])),
    {On, Off} = lists:partition(fun(M) -> ordsets:is_element(M, Traced) end, Modules),
    ok = logger:set_module_level(On, debug),
    ok = logger:unset_module_level(Off),
    case module_targets() of
        Targets -> ok;
        _ -> sync_modules(Modules)
    end.

%% The active targets that need module levels.
-spec module_targets() -> [atom()].
module_targets() ->
    [T || T <- [runtime | ?MODULE_TARGETS], ets:member(?DEBUG_TABLE, T)].

-doc """
Open the node's log to debug events exactly while a target is active.

While one is, the handler's level is `debug` and `scope_filter/2` holds the
configured level; afterwards the handler has that level back. Idempotent. One
change runs at a time and reads the table itself, so the last of several
concurrent ones leaves the log as the table says.
""".
-spec sync_scope() -> ok.
sync_scope() ->
    one_at_a_time(fun() ->
        Want = has_log_targets(),
        ok = persistent_term:put(?TARGETS_FLAG, Want),
        lists:foreach(fun(Id) -> sync_scope(Id, Want) end, [beamtalk_file_log, default])
    end).

%% Level and filter change in one call, so that no interleaving of two callers
%% leaves the one without the other.
-spec sync_scope(logger:handler_id(), boolean()) -> ok.
sync_scope(Id, Want) ->
    case logger:get_handler_config(Id) of
        {ok, #{level := Level, filters := Filters} = Config} ->
            _ =
                case {Want, configured_level(Config)} of
                    {true, none} ->
                        logger:update_handler_config(Id, #{
                            level => debug, filters => Filters ++ [scope(Level)]
                        });
                    {false, {ok, Configured}} ->
                        logger:update_handler_config(Id, #{
                            level => Configured,
                            filters => lists:keydelete(?SCOPE_FILTER, 1, Filters)
                        });
                    _ ->
                        ok
                end,
            ok;
        {error, _} ->
            ok
    end.

-spec scope(logger:level() | all | none) -> {logger:filter_id(), logger:filter()}.
scope(Configured) ->
    {?SCOPE_FILTER, {fun ?MODULE:scope_filter/2, Configured}}.

%% The level a handler has when no target is active, if one is now.
-spec configured_level(logger:handler_config()) -> {ok, logger:level() | all | none} | none.
configured_level(#{filters := Filters}) ->
    case lists:keyfind(?SCOPE_FILTER, 1, Filters) of
        {_, {_, Level}} -> {ok, Level};
        false -> none
    end.

%% `Logger logLevel:` for one handler of the node's log; call it with the lock.
-spec set_log_level(logger:handler_id(), logger:level() | all | none) -> ok.
set_log_level(Id, Level) ->
    case logger:get_handler_config(Id) of
        {ok, #{filters := Filters} = Config} ->
            Change =
                case configured_level(Config) of
                    none -> #{level => Level};
                    {ok, _} -> #{filters => lists:keystore(?SCOPE_FILTER, 1, Filters, scope(Level))}
                end,
            _ = logger:update_handler_config(Id, Change),
            ok;
        {error, _} ->
            ok
    end.

-doc """
Run `Change`, a change of the log's handlers, and answer its result.

It reads a handler's configuration and writes it back, so only one runs at a time on
this node: in a process with a fixed name, for whose end the next one waits. The
caller's death does not leave a change half done.
""".
-spec one_at_a_time(fun(() -> Result)) -> Result.
one_at_a_time(Change) ->
    Caller = self(),
    Tag = make_ref(),
    {Pid, Ref} = spawn_monitor(fun() ->
        ok = take_turn(),
        Caller ! {Tag, Change()}
    end),
    receive
        {'DOWN', Ref, process, Pid, normal} ->
            receive
                {Tag, Result} -> Result
            end;
        {'DOWN', Ref, process, Pid, Reason} ->
            error({log_change_failed, Reason})
    end.

-spec take_turn() -> ok.
take_turn() ->
    try register(?LOG_CHANGE, self()) of
        true -> ok
    catch
        error:badarg ->
            Ref = monitor(process, ?LOG_CHANGE),
            receive
                {'DOWN', Ref, process, _, _} -> take_turn()
            end
    end.

%% Whether a target is active whose events go to the node's log.
-spec has_log_targets() -> boolean().
has_log_targets() ->
    ets:select_count(?DEBUG_TABLE, [{{'$1', '_', '_'}, [{'=/=', '$1', mcp}], [true]}]) > 0.

-doc """
The filter of the node's log while a target is active: what the configured
level passes, and the events of a target.
""".
-spec scope_filter(logger:log_event(), logger:level() | all | none) -> logger:filter_return().
scope_filter(#{level := Level, meta := Meta}, Configured) ->
    case logger:compare_levels(Level, Configured) =/= lt orelse is_target_event(Meta) of
        true -> ignore;
        false -> stop
    end.

-doc "Whether a `Logger` send in this process belongs to an active debug target.".
-spec is_target_send(logger:metadata()) -> boolean().
is_target_send(Meta) ->
    persistent_term:get(?TARGETS_FLAG, false) andalso is_target_event(Meta#{pid => self()}).

-doc "Whether an event with this metadata belongs to an active debug target.".
-spec is_target_event(logger:metadata()) -> boolean().
is_target_event(Meta) ->
    IsActive = fun(Key) -> ets:member(?DEBUG_TABLE, Key) end,
    try
        IsActive(maps:get(beamtalk_class, Meta, undefined)) orelse
            IsActive(maps:get(pid, Meta, undefined)) orelse
            case Meta of
                #{domain := [beamtalk, user | _]} -> IsActive(user);
                %% The compiler, the stdlib and the workspace have their own.
                #{domain := [beamtalk | _]} -> IsActive(runtime);
                _ -> false
            end orelse
            case Meta of
                #{mfa := {Module, _, _}} ->
                    lists:any(
                        fun(T) -> IsActive(T) andalso lists:member(Module, traced_modules(T)) end,
                        ?MODULE_TARGETS
                    );
                _ ->
                    false
            end
    catch
        %% No table: the runtime is stopping.
        error:badarg -> false
    end.

%%====================================================================
%% Internal helpers — formatting
%%====================================================================

-doc "Format a debug target entry for loggerInfo output.".
-spec format_debug_target(term()) -> iodata().
format_debug_target({class, ClassName}) ->
    [<<"  ">>, atom_to_binary(ClassName, utf8), <<" (class) -> its Logger sends\n">>];
format_debug_target({actor, Pid, ClassName}) ->
    PidBin = list_to_binary(pid_to_list(Pid)),
    [
        <<"  ">>,
        atom_to_binary(ClassName, utf8),
        <<" actor (">>,
        PidBin,
        <<") -> Logger sends in its process\n">>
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
Let OTP's progress reports through the default handler for the supervisor
subsystem, if a filter stops them there. Answers what `restore_progress/1` has
to put back.
""".
-spec enable_progress(atom()) -> [atom()].
enable_progress(supervisor) ->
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
    end;
enable_progress(_) ->
    [].

-doc "Re-install the OTP progress report filter on the default handler.".
-spec restore_progress([atom()]) -> ok.
restore_progress([]) ->
    ok;
restore_progress([otp_progress]) ->
    _ = logger:add_handler_filter(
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
