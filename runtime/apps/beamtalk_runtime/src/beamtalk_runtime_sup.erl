%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_runtime_sup).
-behaviour(supervisor).

%%% **DDD Context:** Object System Context

-moduledoc "Top-level supervisor for the Beamtalk runtime.".

-export([start_link/0]).
-export([init/1]).

-include_lib("kernel/include/logger.hrl").

-doc "Start the runtime supervisor.".
-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    Result = supervisor:start_link({local, ?MODULE}, ?MODULE, []),
    case Result of
        {ok, Pid} ->
            ?LOG_INFO("Runtime supervisor started", #{pid => Pid, domain => [beamtalk, runtime]});
        _ ->
            ok
    end,
    Result.

init([]) ->
    SupFlags = #{
        strategy => one_for_one,
        intensity => 5,
        period => 10
    },

    ChildSpecs = [
        %% Heir of every runtime ETS table (BT-3787). MUST be the first child:
        %% every later child may create a table whose `heir_option/0` names
        %% it, and beamtalk_runtime_app re-heirs its own boot-time tables to
        %% it once this supervisor is up.
        #{
            id => beamtalk_ets_heir,
            start => {beamtalk_ets_heir, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_ets_heir]
        },
        %% Cross-reference index for SystemNavigation queries (ADR 0087).
        %% MUST be the first child after beamtalk_ets_heir so its tables exist before any
        %% `register_class/0` runs in beamtalk_bootstrap / beamtalk_stdlib.
        #{
            id => beamtalk_xref,
            start => {beamtalk_xref, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_xref]
        },
        %% Supervisor of the constructor owners (ADR 0167 §4). MUST come before
        %% beamtalk_class_sup, so that at shutdown the owners outlive the classes.
        beamtalk_constructor_owner_sup:child_spec(),
        %% Supervisor for class gen_servers. MUST come before
        %% beamtalk_bootstrap so the stub classes (Class/Metaclass/
        %% ClassBuilder) already register through the supervision tree.
        #{
            id => beamtalk_class_sup,
            start => {beamtalk_class_sup, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => supervisor,
            modules => [beamtalk_class_sup]
        },
        %% Eager crash recovery for class processes. Same ordering
        %% constraint as beamtalk_class_sup: up before any class registers.
        #{
            id => beamtalk_class_monitor,
            start => {beamtalk_class_monitor, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_class_monitor]
        },
        %% The one writer of class metadata (ADR 0167 §1). After the class supervisor and the
        %% monitor, which it uses, and before anything that registers a class.
        #{
            id => beamtalk_class_registrar,
            start => {beamtalk_class_registrar, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_class_registrar]
        },
        %% Bootstrap the class hierarchy first
        #{
            id => beamtalk_bootstrap,
            start => {beamtalk_bootstrap, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_bootstrap]
        },
        %% Typed Announcements event bus (ADR 0093 Layer 1). MUST come AFTER
        %% beamtalk_bootstrap, which starts pg — the bus stands up a dedicated
        %% `beamtalk_pg` scope and relies on pg being available.
        #{
            id => beamtalk_announcements,
            start => {beamtalk_announcements, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_announcements]
        },
        %% Drops `Logger enableDebug:` state for actors that exit (BT-5022).
        %% It re-monitors from the debug-target table on restart, so it holds
        %% no state of its own.
        #{
            id => beamtalk_debug_actor_watcher,
            start => {beamtalk_debug_actor_watcher, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_debug_actor_watcher]
        },
        %% Then register stdlib primitive classes (Integer, String, etc.)
        #{
            id => beamtalk_stdlib,
            start => {beamtalk_stdlib, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_stdlib]
        },
        %% Supervisor for Subprocess gen_servers (simple_one_for_one, temporary)
        #{
            id => beamtalk_subprocess_sup,
            start => {beamtalk_subprocess_sup, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => supervisor,
            modules => [beamtalk_subprocess_sup]
        },
        %% Supervisor for ReactiveSubprocess gen_servers (simple_one_for_one, temporary)
        #{
            id => beamtalk_reactive_subprocess_sup,
            start => {beamtalk_reactive_subprocess_sup, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => supervisor,
            modules => [beamtalk_reactive_subprocess_sup]
        },
        %% Trace store for actor observability (ADR 0069)
        #{
            id => beamtalk_trace_store,
            start => {beamtalk_trace_store, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_trace_store]
        },
        %% Per-object change subscriptions — live Inspector push substrate
        %% (ADR 0095 §5, Cockpit Phase 3). Owns the public
        %% `beamtalk_object_watch_pids` table the actor dispatch path reads.
        #{
            id => beamtalk_object_watch,
            start => {beamtalk_object_watch, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_object_watch]
        },
        %% `File open:mode:` handle-registry: tracks outstanding
        %% caller-owned FileHandles and closes an owner's handles on its
        %% 'DOWN'. Same monitor-owner/react-to-'DOWN' shape as
        %% beamtalk_object_watch above; unlike it, this module's source lives
        %% in the beamtalk_stdlib app (alongside the rest of File), not here.
        %% That is safe only because this is a monorepo with a single release
        %% — every app's .beam files share one code path regardless of which
        %% OTP application "owns" a given module or has formally started, so
        %% beamtalk_runtime_sup can start a beamtalk_stdlib-sourced worker
        %% with no special wiring. It is NOT safe to assume for a build that
        %% ships beamtalk_runtime without beamtalk_stdlib, if one is ever
        %% introduced — that would need this moved into beamtalk_runtime, or
        %% supervised from a beamtalk_stdlib-owned supervisor instead.
        #{
            id => beamtalk_file_handle_registry,
            start => {beamtalk_file_handle_registry, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_file_handle_registry]
        },
        %% Cluster membership events (ADR 0126 §8): re-announces
        %% `net_kernel:monitor_nodes/2` nodeup/nodedown as NodeUp/NodeDown on
        %% the system bus, so it MUST come after beamtalk_announcements.
        %% Starts cleanly on a non-distributed node (monitoring is VM-level).
        #{
            id => beamtalk_node_monitor,
            start => {beamtalk_node_monitor, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_node_monitor]
        }
    ],

    ChildIds = [maps:get(id, S) || S <- ChildSpecs],
    ?LOG_DEBUG("Runtime supervisor init", #{
        strategy => one_for_one,
        intensity => 5,
        period => 10,
        children => ChildIds,
        domain => [beamtalk, runtime]
    }),
    {ok, {SupFlags, ChildSpecs}}.
