%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_runtime_app).
-behaviour(application).

%%% **DDD Context:** Object System Context

-moduledoc "Application callback module for the Beamtalk runtime.".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([start/2, stop/1]).

-doc """
Start the Beamtalk runtime application, initializing ETS tables and supervisor tree.
""".
-spec start(application:start_type(), term()) -> {ok, pid()} | {error, term()}.
start(_StartType, _StartArgs) ->
    %% BT-5185: first, before any Beamtalk code resolves a path from HOME: a
    %% release node booted with a private cookie home gets the real one back.
    _ = beamtalk_cookie_home:restore(),

    %% BT-7460: before any program is started, which would inherit the variable.
    ok = beamtalk_original_path:capture(),

    %% BT-7008: before any class of a release that is started in the foreground, whose
    %% stdin is empty, can read it. A launcher that calls this too finds it done.
    ok = beamtalk_null_stdin:end_input_if_null(),

    %% Configure SASL before it starts (started as a beamtalk_workspace dep).
    %% Suppress the legacy SASL error logger — reports flow through the standard
    %% logger framework (OTP 21+) and are captured by the workspace file handler.
    application:set_env(sasl, sasl_error_logger, false),

    %% Actor spawn options from the app env (BT-4997): none unless
    %% `actor_min_heap_size` is set.
    ok = beamtalk_actor:refresh_spawn_options(),

    %% Class-side shadow flags are authoritative from here on (before this the
    %% compiled self-send fast path declines to the always-correct walk).
    beamtalk_class_shadow_flags:mark_ready(),

    %% Create the unified class metadata ETS table (hierarchy, module and
    %% method-selector columns share one row) at app startup so it's owned
    %% by the application master.
    beamtalk_class_metadata:new(),

    %% The records of renames, owned by the application master.
    beamtalk_class_registry:ensure_rename_tables(),
    beamtalk_class_heritage:ensure_table(),

    %% Create collision warnings ETS table at app startup.
    beamtalk_class_registry:ensure_class_warnings_table(),

    %% The static call key index (BT-4316), owned by the application master
    %% for the same reason: an index row lost with a dying owner would leave
    %% its `persistent_term` key unerasable.
    beamtalk_class_registry:ensure_static_call_keys_table(),

    %% Root application supervisor registry (`Program rootSupervisor`), owned by
    %% the runtime so it works in REPL, run, service and release alike.
    beamtalk_supervisor:ensure_root_table(),
    beamtalk_supervisor_init_gate:ensure_init_gate_table(),
    %% BT-3994: `supervise`'s start lock (owned here so it outlives callers).
    beamtalk_fifo_lock:ensure_table(),
    %% BT-6427: removal generations, owned here so they outlive the remover.
    beamtalk_class_removal:ensure_table(),

    %% ADR 0068 Phase 2c: Initialize protocol registry ETS table.
    beamtalk_protocol_registry:init(),

    %% BT-5022: the `Logger enableDebug:` target table, owned here (and re-heired
    %% below) rather than by whichever short-lived process enables debug first.
    ok = beamtalk_logging_config:ensure_table(),
    %% The files of `Logger addFile:path:`, for the same reason.
    ok = beamtalk_log_files:ensure_table(),

    %% BT-6934: OTP's stock default handler drops Beamtalk's events.
    ok = beamtalk_logging_config:admit_beamtalk_events(),

    %% ADR 0129 §5: plain-format handler for `Transcript` output outside an
    %% interactive workspace. Installed before any user code can run.
    ok = beamtalk_logging_config:install_transcript_handler(),

    %% BT-4666: redact declared actor secrets in `proc_lib` crash reports,
    %% which do not go through an actor's format_status/1.
    ok = beamtalk_actor_redaction:install_crash_report_filter(),

    %% BT-6958: the same for events OTP sends to another node before that filter.
    ok = beamtalk_log_forwarder:install(),

    %% BT-4820: show Beamtalk names (Class>>selector) in crash reports.
    ok = beamtalk_crash_report_filter:install(),

    %% Start the runtime supervisor tree (which starts beamtalk_bootstrap, beamtalk_stdlib,
    %% and the other runtime workers; pg is conditionally started inside beamtalk_bootstrap:init/1)
    case beamtalk_runtime_sup:start_link() of
        {ok, _} = Ok ->
            beamtalk_class_registry:ensure_pending_errors_table(),
            %% Now that `beamtalk_ets_heir` (the supervisor's first child) is
            %% alive, retroactively make it the heir of every ETS table created
            %% above, before it existed. This ensures the tables survive even
            %% if the application master process is replaced.
            ok = beamtalk_ets_heir:adopt_owned_tables(),
            %% ADR 0036 Phase 1: Post-bootstrap self-grounding assertion.
            %% Validates that Metaclass class class == Metaclass class holds
            %% after bootstrap. This is a soft assertion (logs on failure, does not crash).
            verify_metaclass_self_grounding(),
            Ok;
        Error ->
            Error
    end.

-doc """
Verify the ADR 0036 metaclass self-grounding invariant after bootstrap.

The invariant: `Metaclass class class == Metaclass class`
In Erlang terms: class_of_object(class_of_object(MetaclassRef)) =:= class_of_object(MetaclassRef)
This holds because class_of_object/1 is idempotent for metaclass objects.
""".
-spec verify_metaclass_self_grounding() -> ok.
verify_metaclass_self_grounding() ->
    case beamtalk_class_registry:class_exists('Metaclass') of
        false ->
            %% Metaclass not registered — bootstrap may not have run yet.
            ok;
        true ->
            MetaclassRef = beamtalk_class_object:new('Metaclass'),
            %% MetaclassClass is "Metaclass class" (tag='Metaclass')
            MetaclassClass = beamtalk_primitive:class_of_object(MetaclassRef),
            %% MetaclassClassClass is "Metaclass class class" (must equal MetaclassClass)
            MetaclassClassClass = beamtalk_primitive:class_of_object(MetaclassClass),
            case MetaclassClass =:= MetaclassClassClass of
                true ->
                    ?LOG_INFO(
                        "ADR 0036: Metaclass self-grounding OK (Metaclass class class == Metaclass class)",
                        #{module => ?MODULE, domain => [beamtalk, runtime]}
                    ),
                    ok;
                false ->
                    ?LOG_ERROR(
                        "ADR 0036: Metaclass self-grounding FAILED: Metaclass class class =/= Metaclass class",
                        #{
                            module => ?MODULE,
                            metaclass_class => MetaclassClass,
                            metaclass_class_class => MetaclassClassClass,
                            domain => [beamtalk, runtime]
                        }
                    ),
                    ok
            end
    end.

-doc "Stop the Beamtalk runtime application.".
-spec stop(term()) -> ok.
stop(_State) ->
    %% BT-4666: the crash-report filter stays installed. Actors spawned
    %% unlinked (`Module:spawn/0`) can outlive the runtime's supervision
    %% tree, and removing the filter would let their crash reports through
    %% raw. It ignores every other event, and installing it again on the
    %% next start is a no-op.
    %%
    %% BT-6929: the program's applications have stopped, so what they wrote is
    %% queued; `init` halts after this and would wait for a stuck child for ever.
    case stop_status() of
        {ok, Code} -> beamtalk_node_halt:halt_if_stuck(Code);
        none -> ok
    end.

%% The status a stopping node ends with, if nothing else limits the wait for a child.
%% `beamtalk run` and escripts have no such limit, so a stop that the program did not
%% ask for (SIGTERM) counts too: OTP ends it with 0. A workspace node or a release has
%% `+zhft`, which reports what was lost with status 255.
-spec stop_status() -> {ok, 0..255} | none.
stop_status() ->
    case {beamtalk_script_harness:stop_requested(), beamtalk_capability:recorded()} of
        {{ok, Code}, _} ->
            {ok, Code};
        {none, {ok, #{mode := run, node_owning := true}}} ->
            case init:get_status() of
                {stopping, _} -> {ok, 0};
                _ -> none
            end;
        {none, _} ->
            none
    end.
