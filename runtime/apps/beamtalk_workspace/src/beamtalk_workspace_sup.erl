%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_sup).
-behaviour(supervisor).

%%% **DDD Context:** Workspace Context

-moduledoc """
Per-workspace supervisor

This supervisor manages all components of a persistent workspace:
- REPL TCP server for client connections
- Idle monitor for auto-cleanup
- Workspace metadata tracking
- Session supervision (one per REPL connection)

Architecture (from ADR 0004):
```
beamtalk_workspace_sup
  ├─ beamtalk_workspace_install_job_sup % Install jobs: the edits (ADR 0157)
  ├─ beamtalk_workspace_edit_executor % Single writer: queues edits, runs each in a job (ADR 0157 A2)
  ├─ beamtalk_eval_module_pool    % Module names of evaluations, used again
  ├─ beamtalk_workspace_meta      % Metadata (project path, created_at)
  ├─ beamtalk_workspace_changelog % Append-only ChangeLog (ADR 0082)
  ├─ beamtalk_workspace_bootstrap % Class var bootstrap (ADR 0019)
  │     (also initialises sealed Object singletons: Workspace)
  │   -- mode => workspace only below this line --
  ├─ beamtalk_workspace_signature_store % Signature-generation store (ADR 0105)
  ├─ beamtalk_workspace_shape_store % Shape-generation store (ADR 0105)
  ├─ beamtalk_alias_xref          % Alias-name -> dependent-class index (ADR 0108)
  ├─ beamtalk_workspace_shape_recheck_worker % Serialised shape re-check queue (ADR 0105)
  ├─ beamtalk_workspace_findings_store % Reload-induced findings store (ADR 0105)
  ├─ beamtalk_workspace_turns     % The question a hosted agent works on (ADR 0169)
  ├─ beamtalk_workspace_agent_work % Which files and commits are a hosted agent's (ADR 0169)
  │   -- mode => workspace, or mode => release with console => true --
  ├─ 'Transcript' (TranscriptStream) % REPL stream (ADR 0129 §5)
  ├─ beamtalk_session_sup         % Supervises session shell processes (before repl_server)
  ├─ beamtalk_repl_server         % TCP server (session-per-connection)
  │   -- mode => workspace only --
  └─ beamtalk_idle_monitor        % Tracks activity, self-terminates if idle
```

## Modes (ADR 0125 §1.4)

The config's required `mode` key selects the child set:

| | `run` | `workspace` | `release` |
|---|---|---|---|
| bootstrap | ✓ | ✓ | ✓ |
| `beamtalk_compiler` app | ✓ (unless `start_compiler => false`) | ✓ | only with `include_compiler => true` |
| workspace file logger | ✗ | ✓ | ✗ |
| ChangeLog | memory-only | on disk | memory-only |
| ADR 0105 stores + recheck worker, `alias_xref` | ✗ | ✓ | ✗ |
| `'Transcript'` stream + `beamtalk_session_sup` + `beamtalk_repl_server` | ✗ | ✓ | only with `console => true` |
| `beamtalk_idle_monitor` | ✗ | ✓ | never |

`init/1` also records the node's capabilities (`beamtalk_capability:set/1`),
which is what makes a `release` node refuse compiler and workspace
operations (ADR 0125 §1.5) and a node without a compiler (`start_compiler =>
false`, or a release without `include_compiler`) refuse compile operations
(ADR 0129 §4). `include_compiler` is recorded in every mode, derived from
`starts_compiler/2`. The first child, `beamtalk_workspace_capability_guard`,
clears the capabilities when this supervisor shuts down. Also, for `release` mode, logs a boot warning if
`bind_addr` is non-loopback (`maybe_warn_non_loopback_console/3`, ADR 0125
§1.6). The console-cookie boot refusal (also §1.6) is checked one level up,
in `beamtalk_workspace_app:maybe_start_workspace/0`, before this
supervisor is even asked to start — see that module's doc.
""".

-include_lib("kernel/include/logger.hrl").

-export([start_link/1]).
-export([init/1]).
-export([sync_file_logger/0]).

%% Exported for white-box tests only (BT-3680 directory-site agreement test).
-ifdef(TEST).
-export([setup_file_logger/1]).
-endif.

-type mode() :: beamtalk_capability:mode().

-type workspace_config() :: #{
    workspace_id => binary(),
    project_path => binary() | undefined,
    %% Required: `run` (no REPL), `workspace` (live development) or `release`
    %% (an OTP release) — ADR 0125 §1.4.
    mode := mode(),
    %% `release` mode only: start the REPL listener (default `false`).
    console => boolean(),
    %% `release` mode only: the release bundles the compiler, so start it and
    %% re-enable the compiler-dependent ops (default `false`; ADR 0125 §1.5).
    include_compiler => boolean(),
    %% The program owns the node (`beamtalk run`, escript, release `eval` /
    %% `foreground`), so `Program exit:` stops it gracefully and `System halt:`
    %% halts it. Recorded as a capability (BT-3634). Default `false`.
    node_owning => boolean(),
    %% `run` / `workspace` modes only: `false` skips starting the compiler app
    %% (a packaged escript ships no compiler port). Default `true`.
    start_compiler => boolean(),
    tcp_port => inet:port_number() | undefined,
    bind_addr => inet:ip4_address(),
    auto_cleanup => boolean(),
    %% web_port (the Phase-1 browser HTTP listener) has been removed.
    max_idle_seconds => integer()
}.

-export_type([workspace_config/0, mode/0]).

-doc "Start the workspace supervisor.".
-spec start_link(workspace_config()) -> {ok, pid()} | {error, term()}.
start_link(Config) ->
    supervisor:start_link({local, ?MODULE}, ?MODULE, Config).

init(Config) ->
    SupFlags = #{
        strategy => one_for_one,
        intensity => 5,
        period => 10
    },

    %% Extract configuration
    Mode = config_mode(Config),
    WorkspaceId = maps:get(workspace_id, Config),
    ProjectPath = maps:get(project_path, Config, undefined),
    Console = starts_console(Mode, Config),
    TcpPort = maps:get(tcp_port, Config, undefined),
    BindAddr = maps:get(bind_addr, Config, {127, 0, 0, 1}),
    AutoCleanup = maps:get(auto_cleanup, Config, true),
    MaxIdleSeconds = maps:get(max_idle_seconds, Config, 3600 * 4),

    %% Fail fast: a mode that starts the REPL listener requires a TCP port —
    %% run mode, and a release without a console, do not.
    case {Console, TcpPort} of
        {true, undefined} -> erlang:error({bad_config, missing_tcp_port_for_repl});
        _ -> ok
    end,

    %% A release console bound to a non-loopback address is allowed (an
    %% operator inside a private overlay network has a legitimate reason)
    %% but never silent (ADR 0125 §1.6).
    maybe_warn_non_loopback_console(Mode, Console, BindAddr),

    %% Owned here, so a restarted child finds what the node has loaded.
    ok = beamtalk_workspace_dependency_sync:ensure_table(),
    ok = beamtalk_workspace_native_build:ensure_table(),

    %% Set up file logging before children start (they may log during init).
    %% Workspace mode only — run and release modes create no workspace
    %% artifacts on disk.
    case Mode of
        workspace -> setup_file_logger(WorkspaceId);
        _ -> ok
    end,

    %% Set up WebSocket log handler for live log streaming.
    %% Registered in all modes — subscribers opt in per-session.
    setup_ws_log_handler(),

    %% Start the compiler application (ADR 0022)
    %% This is started dynamically rather than as a static app dependency
    %% because the compiler port binary may not be available in all environments
    %% (e.g., unit tests).
    %%
    %% A packaged escript (ADR 0099 §4) runs precompiled classes and ships no
    %% compiler-port binary, so it sets `start_compiler => false` to skip this —
    %% otherwise the compiler server crashes on the missing port and dumps a
    %% spurious SASL crash report to stderr. A release ships no compiler unless
    %% it was built with `include_compiler` (ADR 0125 §1.5).
    %%
    %% The two-clause match is intentionally fail-loud — an unexpected value is
    %% a programming error, not a runtime input, so it should crash rather than
    %% be silently coerced.
    StartsCompiler = starts_compiler(Mode, Config),
    %% Record what this node may do before any child (or REPL op) runs, so a
    %% release refuses compiler and workspace operations (ADR 0125 §1.5) and a
    %% node without a compiler refuses compile operations in every mode
    %% (ADR 0129 §4). `include_compiler` is derived from `starts_compiler/2`.
    Capabilities = #{
        mode => Mode,
        include_compiler => StartsCompiler,
        node_owning => maps:get(node_owning, Config, false)
    },
    ok = beamtalk_capability:set(Capabilities),
    %% A release built with `include-compiler` opted into a live-patchable
    %% production image (ADR 0125 §1.5) — name the three risks that decision
    %% carries every time this node boots, not just at build time, so an
    %% operator inspecting logs sees it even if they weren't the one who
    %% built the release.
    case {Mode, StartsCompiler} of
        {release, true} ->
            ?LOG_WARNING(
                "Release built with [release] include-compiler = true: this production node "
                "ships a compiler and can be sent live code. (1) A compiler is now reachable "
                "past the ADR 0058 trust boundary, widening what an authenticated caller can "
                "do. (2) Live patches bypass the release artifact and are lost on the next "
                "redeploy — the running node can silently diverge from beamtalk-provenance.json. "
                "(3) A class recompiled live loses its provenance stamp. See ADR 0125 §1.5.",
                #{domain => [beamtalk, runtime]}
            );
        _ ->
            ok
    end,
    case StartsCompiler of
        false ->
            ok;
        true ->
            %% ADR 0167 §4: only a class compiled in a development workspace gets the check of
            %% constructors that run in the caller, like the development builds it starts from.
            ok = application:set_env(beamtalk_compiler, constructor_check, Mode =:= workspace),
            case beamtalk_workspace_compiler:start() of
                ok ->
                    ok;
                {error, Error} when Mode =:= workspace ->
                    error(Error);
                {error, Error} ->
                    ?LOG_ERROR(
                        "Running without a compiler: ~ts",
                        [beamtalk_error:format_safe(Error)],
                        #{domain => [beamtalk, runtime]}
                    )
            end
    end,

    ChildSpecs =
        [
            %% Capability guard: starts first so it stops last, and clears the
            %% recorded capabilities when this supervisor shuts down (a stopped
            %% workspace must not look present, ADR 0129 §4).
            #{
                id => beamtalk_workspace_capability_guard,
                start => {beamtalk_workspace_capability_guard, start_link, [Capabilities]},
                restart => permanent,
                shutdown => 5000,
                type => worker,
                modules => [beamtalk_workspace_capability_guard]
            },

            %% In-flight flush staging files (BT-5409): starts early so it
            %% stops after the sessions that flush, and deletes any staging
            %% file still recorded on SIGTERM or on stop. Files of the project
            %% are staged under its `_build/`, outside the source tree (BT-5648).
            #{
                id => beamtalk_workspace_staging,
                start =>
                    {beamtalk_workspace_staging, start_link, [#{project_path => ProjectPath}]},
                restart => permanent,
                shutdown => 5000,
                type => worker,
                modules => [beamtalk_workspace_staging]
            },

            %% Install jobs (ADR 0157 A1a, BT-5923): the critical section of an
            %% edit runs in a job under this supervisor, so a kill of the
            %% caller cannot split the install.
            #{
                id => beamtalk_workspace_install_job_sup,
                start => {beamtalk_workspace_install_job_sup, start_link, []},
                restart => permanent,
                shutdown => infinity,
                type => supervisor,
                modules => [beamtalk_workspace_install_job_sup]
            },

            %% Edit executor (ADR 0157 A2, BT-5952): the single writer. Method
            %% save and remove queue here and run one at a time, each in an
            %% install job. After the job supervisor, whose jobs it starts a
            %% restart waits for.
            #{
                id => beamtalk_workspace_edit_executor,
                start => {beamtalk_workspace_edit_executor, start_link, []},
                restart => permanent,
                shutdown => 5000,
                type => worker,
                modules => [beamtalk_workspace_edit_executor]
            },

            %% The module names of evaluations (BT-7286), in every mode: the
            %% Inspector's `evaluate:` needs one without a REPL too. Starts
            %% before anything that evaluates.
            #{
                id => beamtalk_eval_module_pool,
                start => {beamtalk_eval_module_pool, start_link, []},
                restart => permanent,
                shutdown => 5000,
                type => worker,
                modules => [beamtalk_eval_module_pool]
            },

            %% Workspace metadata (must start first among the stores - others may query it)
            #{
                id => beamtalk_workspace_meta,
                start =>
                    {beamtalk_workspace_meta, start_link, [
                        #{
                            workspace_id => WorkspaceId,
                            project_path => ProjectPath,
                            created_at => erlang:system_time(second),
                            repl_port => TcpPort,
                            mode => Mode
                        }
                    ]},
                restart => permanent,
                shutdown => 5000,
                type => worker,
                modules => [beamtalk_workspace_meta]
            },

            %% ChangeLog gen_server (ADR 0082 Phase 1).
            %% Append-only log of live in-memory method mutations; dirty-state +
            %% undo store, consumed cross-surface (REPL/MCP/LSP/browser). Owns the
            %% two-part on-disk persistence under <workspace>/changes/. Depends only
            %% on workspace_id, so it can start right after meta. In run and
            %% release modes the id is dropped to undefined so the log stays
            %% memory-only — no workspace artifacts on disk, matching workspace_meta.
            #{
                id => beamtalk_workspace_changelog,
                start =>
                    {beamtalk_workspace_changelog, start_link, [
                        #{workspace_id => changelog_workspace_id(Mode, WorkspaceId)}
                    ]},
                restart => permanent,
                shutdown => 5000,
                type => worker,
                modules => [beamtalk_workspace_changelog]
            },

            %% The actor registry is runtime-owned (BT-3633). The `Transcript`
            %% stream is a REPL-server child (see console_child_specs/1) and
            %% `Workspace` is a class-side facade with no process.

            %% The bespoke class-loaded / bindings-changed /
            %% flush-completion pub/sub gen_servers were retired. Those
            %% workspace push streams now ride the SystemAnnouncer bus
            %% (`beamtalk_announcements`, started under `beamtalk_runtime_sup`)
            %% and are subscribed through `beamtalk_repl_subscriptions`.

            %% Bootstrap worker — activates compiled project modules.
            %% Must start before REPL server accepts connections.
            #{
                id => beamtalk_workspace_bootstrap,
                start => {beamtalk_workspace_bootstrap, start_link, [ProjectPath]},
                restart => permanent,
                shutdown => 5000,
                type => worker,
                modules => [beamtalk_workspace_bootstrap]
            },

            %% The stops recorded for stoppable test runs (BT-5826).
            #{
                id => beamtalk_repl_test_stops,
                start => {beamtalk_repl_test_stops, start_link, []},
                restart => permanent,
                shutdown => 5000,
                type => worker,
                modules => [beamtalk_repl_test_stops]
            }
        ] ++
            repl_child_specs(Mode, #{
                console => Console,
                tcp_port => TcpPort,
                workspace_id => WorkspaceId,
                bind_addr => BindAddr,
                auto_cleanup => AutoCleanup,
                max_idle_seconds => MaxIdleSeconds
            }),

    {ok, {SupFlags, ChildSpecs}}.

%%% Mode

-doc """
Read and validate the required `mode` key. There is no default and no
`repl => boolean()` compatibility clause: a missing, stale or unknown key is
a programming error at the call site, so it fails loudly.
""".
-spec config_mode(map()) -> mode().
config_mode(#{repl := _}) ->
    erlang:error({bad_config, {removed_key, repl, use_mode}});
config_mode(#{mode := Mode}) when Mode =:= run; Mode =:= workspace; Mode =:= release ->
    Mode;
config_mode(#{mode := Mode}) ->
    erlang:error({bad_config, {invalid_mode, Mode}});
config_mode(_Config) ->
    erlang:error({bad_config, missing_mode}).

-doc """
Whether this mode starts the REPL listener (`beamtalk_session_sup` +
`beamtalk_repl_server`): always in workspace mode, never in run mode, and in
release mode only when the config opts in with `console => true`.
""".
-spec starts_console(mode(), map()) -> boolean().
starts_console(run, _Config) -> false;
starts_console(workspace, _Config) -> true;
starts_console(release, Config) -> maps:get(console, Config, false).

-doc """
Log a boot `?LOG_WARNING` naming ADR 0058 and the reverse-proxy alternative
when a release's console is bound to a non-loopback address. Not a refusal —
an operator inside a private overlay network (Tailscale/WireGuard) has a
legitimate reason — but never silent (ADR 0125 §1.6). A no-op for every
other `{Mode, Console}` combination: `run`/`workspace` are CLI-driven
development nodes, not a release an operator deploys.
""".
-spec maybe_warn_non_loopback_console(mode(), boolean(), inet:ip4_address()) -> ok.
maybe_warn_non_loopback_console(release, true, BindAddr) when BindAddr =/= {127, 0, 0, 1} ->
    ?LOG_WARNING(
        "Release console bound to a non-loopback address. Beamtalk implements no TLS of "
        "its own (ADR 0058): terminate TLS with a reverse proxy (Caddy/nginx) in front of "
        "this listener, or reach it over a private overlay network (Tailscale/WireGuard) "
        "instead of exposing it directly.",
        #{bind => BindAddr, domain => [beamtalk, runtime]}
    );
maybe_warn_non_loopback_console(_Mode, _Console, _BindAddr) ->
    ok.

-doc """
Whether to start the `beamtalk_compiler` application. Run and workspace modes
start it unless `start_compiler => false` (a packaged escript); a release
ships no compiler unless built with `include_compiler => true`.
""".
-spec starts_compiler(mode(), map()) -> boolean().
starts_compiler(release, Config) -> maps:get(include_compiler, Config, false);
starts_compiler(_Mode, Config) -> maps:get(start_compiler, Config, true).

%%% REPL Child Specs

-doc """
Return the mode-dependent child specs that follow the children common to every
mode (ADR 0125 §1.4):

- `run` — none: no TCP listener, no idle monitor, no session supervisor, no
  ADR 0105 stores.
- `workspace` — the ADR 0105 / ADR 0108 live-development stores, then the
  REPL listener, then the idle monitor.
- `release` — the REPL listener only, and only with `console => true`. Never
  the stores (a release has no live-edit path to feed them) and never the
  idle monitor (it calls `init:stop/0`, which would halt a healthy
  production node that simply had no REPL traffic).

Wherever the listener is started, `beamtalk_session_sup` precedes
`beamtalk_repl_server` (see `console_child_specs/1`).
""".
-spec repl_child_specs(mode(), map()) -> [supervisor:child_spec()].
repl_child_specs(run, _Opts) ->
    [];
repl_child_specs(workspace, Opts) ->
    live_development_child_specs() ++ console_child_specs(Opts) ++ [idle_monitor_child_spec(Opts)];
repl_child_specs(release, #{console := true} = Opts) ->
    console_child_specs(Opts);
repl_child_specs(release, _Opts) ->
    [].

-doc """
The workspace-mode-only live-development children: the ADR 0105 signature /
shape / findings stores and recheck worker, and the ADR 0108 alias xref.
""".
-spec live_development_child_specs() -> [supervisor:child_spec()].
live_development_child_specs() ->
    [
        %% Signature-generation store (ADR 0105 Phase 1).
        %% Per-selector previous-generation method signatures, captured at
        %% patch time so a diff survives the class-state metadata wipe. Only
        %% meaningful in workspace mode — run and release modes execute a
        %% precompiled artifact with no live-edit path (no way to reach
        %% beamtalk_repl_loader_methods:install_method/9 without a compiler and a
        %% working tree), so there is nothing for it to capture there.
        %% Started before session_sup/repl_server so
        %% it's ready before any REPL connection could trigger an install.
        #{
            id => beamtalk_workspace_signature_store,
            start => {beamtalk_workspace_signature_store, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_workspace_signature_store]
        },

        %% Shape-generation store (ADR 0105 Phase 2).
        %% Per-class previous-generation `state:`/`field:` slot sets, captured
        %% around a full class-body reload so a diff survives the module
        %% replacement (companion to the signature store above, for shape
        %% rather than per-method signature changes). Same workspace-mode-only
        %% rationale as the signature store.
        #{
            id => beamtalk_workspace_shape_store,
            start => {beamtalk_workspace_shape_store, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_workspace_shape_store]
        },

        %% Alias-name -> dependent-class index (ADR 0108 hot-reload re-check
        %% trigger). Populated at class-install time from the
        %% compiler port's `referenced_aliases` response field; consulted by
        %% `beamtalk_recheck:trigger_alias_change/1` so a live alias
        %% redefinition re-checks only its recorded dependents instead of
        %% sweeping every live class. Same workspace-mode-only rationale as its
        %% siblings above.
        #{
            id => beamtalk_alias_xref,
            start => {beamtalk_alias_xref, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_alias_xref]
        },

        %% Shape re-check worker (ADR 0105 Phase 2).
        %% Serialises `beamtalk_repl_loader_activate:activate_module/3`'s shape
        %% re-check behind a single gen_server mailbox so a burst of
        %% class-body reloads can't flood `beamtalk_compiler_server` (ADR
        %% 0022) with unbounded concurrent recheck traffic — see that
        %% worker's moduledoc. Started right after the shape store it reads
        %% from (via `beamtalk_repl_loader_recheck:maybe_trigger_shape_recheck/1`).
        #{
            id => beamtalk_workspace_shape_recheck_worker,
            start => {beamtalk_workspace_shape_recheck_worker, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_workspace_shape_recheck_worker]
        },

        %% Reload-induced findings store (ADR 0105 Phase 1).
        %% Live, session-only findings keyed by caller class, published to
        %% every surface (LSP / REPL / workspace UI) via the
        %% `'ReloadCheckCompleted'` system announcement
        %% (`beamtalk_repl_loader_recheck:maybe_trigger_recheck/4`). Downstream of the
        %% signature and shape stores (a re-check needs a classified diff
        %% first), so it starts right after them — before any REPL connection
        %% could trigger an install.
        #{
            id => beamtalk_workspace_findings_store,
            start => {beamtalk_workspace_findings_store, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_workspace_findings_store]
        },

        %% The question that the IDE's agent works on (ADR 0169 Decision 4), read
        %% for each request of its connection. An agent is hosted for a workspace
        %% only, where its edits are recorded.
        #{
            id => beamtalk_workspace_turns,
            start => {beamtalk_workspace_turns, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_workspace_turns]
        },
        %% What is that agent's own work (ADR 0169 Amendment 6). A restart of the server
        %% above doesn't change that, so it is one of its own.
        #{
            id => beamtalk_workspace_agent_work,
            start => {beamtalk_workspace_agent_work, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_workspace_agent_work]
        },
        %% The objects that the IDE lends to its agent (ADR 0169, BT-7371). Only a
        %% workspace has an agent.
        #{
            id => beamtalk_workspace_lent_names,
            start => {beamtalk_workspace_lent_names, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_workspace_lent_names]
        },

        %% What a person ran in the IDE, encrypted by it (BT-7376).
        #{
            id => beamtalk_workspace_kept_runs,
            start => {beamtalk_workspace_kept_runs, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_workspace_kept_runs]
        },

        %% The actors that crashed last, for the IDE's Inspector (BT-7386).
        #{
            id => beamtalk_workspace_crashes,
            start => {beamtalk_workspace_crashes, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_workspace_crashes]
        },
        %% What is in the project's test files, for the IDE (BT-7374). Reads nothing until it is
        %% asked.
        #{
            id => beamtalk_workspace_test_index,
            start => {beamtalk_workspace_test_index, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_workspace_test_index]
        },

        %% The load of the project's tests that goes on when the page is closed (BT-7374).
        #{
            id => beamtalk_workspace_test_load,
            start => {beamtalk_workspace_test_load, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_workspace_test_load]
        },
        %% The test runs that go on when nobody waits, and the last results (BT-7497).
        #{
            id => beamtalk_workspace_test_runs,
            start => {beamtalk_workspace_test_runs, start_link, []},
            restart => permanent,
            shutdown => 5000,
            type => worker,
            modules => [beamtalk_workspace_test_runs]
        }
    ].

-doc """
The REPL listener: `beamtalk_session_sup` then `beamtalk_repl_server`, in
that order (see the comment on `beamtalk_session_sup` below).
""".
-spec console_child_specs(map()) -> [supervisor:child_spec()].
console_child_specs(#{tcp_port := TcpPort, workspace_id := WorkspaceId, bind_addr := BindAddr}) ->
    %% The registered `'Transcript'` process is the REPL's shared log
    %% (ADR 0129 §5), so it starts only alongside the REPL server, never in
    %% `run` mode. It keeps its registered name; `Transcript` output routes to
    %% it only while it is registered and is a `TranscriptStream`.
    [transcript_child_spec()] ++
        [
            %% Session supervisor (one child per REPL connection).
            %%
            %% MUST start before beamtalk_repl_server: the REPL server's init/1 binds
            %% the cowboy `/ws` listener AND writes the port file (the CLI's readiness
            %% signal) before returning. If session_sup started after repl_server, the
            %% CLI could discover the port and open a `/ws` connection during the window
            %% where session_sup does not yet exist, so beamtalk_ws_handler's
            %% create_session -> supervisor:start_child(beamtalk_session_sup, _) exits
            %% with `noproc`, the handler crashes, and the connection is dropped. The CLI
            %% sees "port accepting TCP but WebSocket health check failed" and retries on
            %% a fresh node (flaky workspace-startup CI failures). Ordering
            %% session_sup first gates the port file behind a ready session tier.
            #{
                id => beamtalk_session_sup,
                start => {beamtalk_session_sup, start_link, []},
                restart => permanent,
                shutdown => infinity,
                type => supervisor,
                modules => [beamtalk_session_sup]
            },

            %% REPL WebSocket server (session-per-connection architecture)
            #{
                id => beamtalk_repl_server,
                start =>
                    {beamtalk_repl_server, start_link, [
                        #{
                            port => TcpPort,
                            workspace_id => WorkspaceId,
                            bind_addr => BindAddr
                        }
                    ]},
                restart => permanent,
                shutdown => 5000,
                type => worker,
                modules => [beamtalk_repl_server]
            }
        ].

-doc """
The idle monitor (workspace mode only). Its `max_idle_seconds` expiry calls
`init:stop/0` and halts the node, which is why no other mode starts it.
""".
-spec idle_monitor_child_spec(map()) -> supervisor:child_spec().
idle_monitor_child_spec(#{auto_cleanup := AutoCleanup, max_idle_seconds := MaxIdleSeconds}) ->
    %% Idle monitor for auto-cleanup (only if enabled)
    #{
        id => beamtalk_idle_monitor,
        start =>
            {beamtalk_idle_monitor, start_link, [
                #{
                    enabled => AutoCleanup,
                    max_idle_seconds => MaxIdleSeconds
                }
            ]},
        restart => permanent,
        shutdown => 5000,
        type => worker,
        modules => [beamtalk_idle_monitor]
    }.

%%% ChangeLog workspace id

-doc """
Resolve the workspace id passed to the ChangeLog gen_server.
Run and release modes return `undefined` so the log stays memory-only and
writes no artifacts to disk; workspace mode passes the real id through.
""".
-spec changelog_workspace_id(mode(), binary()) -> binary() | undefined.
changelog_workspace_id(run, _WorkspaceId) -> undefined;
changelog_workspace_id(workspace, WorkspaceId) -> WorkspaceId;
changelog_workspace_id(release, _WorkspaceId) -> undefined.

%%% Singleton Child Specs

-doc """
Child spec for the REPL-only `'Transcript'` process: a
`TranscriptStream` (a Beamtalk actor) registered as `'Transcript'` with a
1000-entry buffer.
""".
-spec transcript_child_spec() -> supervisor:child_spec().
transcript_child_spec() ->
    #{
        id => 'bt@stdlib@transcript_stream',
        %% The awaited, named start: a refused buffer size fails the start.
        start =>
            {beamtalk_supervisor, start_actor_child, [
                'bt@stdlib@transcript_stream', #{maxBuffer => 1000}, {local, 'Transcript'}
            ]},
        restart => permanent,
        shutdown => 5000,
        type => worker,
        modules => ['bt@stdlib@transcript_stream']
    }.

%%% File Logging

-doc """
Set up a file-based logger handler for the workspace node.
Writes to ~/.beamtalk/workspaces/{workspace_id}/workspace.log with rotation.
Disabled when BEAMTALK_NO_FILE_LOG=1 is set.
""".
-spec setup_file_logger(binary()) -> ok.
setup_file_logger(WorkspaceId) ->
    case os:getenv("BEAMTALK_NO_FILE_LOG") of
        "1" ->
            ok;
        _ ->
            do_setup_file_logger(WorkspaceId)
    end.

do_setup_file_logger(WorkspaceId) ->
    case beamtalk_platform:workspace_dir(WorkspaceId) of
        undefined ->
            ?LOG_WARNING(
                "No home directory; skipping file logger",
                #{workspace_id => WorkspaceId, domain => [beamtalk, runtime]}
            ),
            ok;
        WsDir ->
            LogFile = filename:join(WsDir, "workspace.log"),
            case beamtalk_workspace_file:ensure_private_dir(WsDir) of
                ok ->
                    %% Read log level from app env (set by --log-level CLI flag),
                    %% defaulting to info.
                    % elp:fixme W0011 intentional cross-app read
                    Level = application:get_env(beamtalk_runtime, log_level, info),
                    HandlerConfig = #{
                        config => #{
                            file => LogFile,
                            % 10 MB per file
                            max_no_bytes => 10485760,
                            max_no_files => 5
                        },
                        level => Level,
                        formatter =>
                            {beamtalk_json_formatter, #{}}
                    },
                    %% Set primary logger level (from --log-level CLI flag, default info).
                    %% Use `Logger logLevel: #debug` at runtime to change dynamically.
                    logger:set_primary_config(level, Level),
                    case logger:add_handler(beamtalk_file_log, logger_std_h, HandlerConfig) of
                        ok ->
                            %% Suppress redundant proc_lib crash reports for beamtalk
                            %% actors — they just say "process crash: unknown" and add
                            %% nothing beyond the gen_server/supervisor reports.
                            logger:add_handler_filter(
                                beamtalk_file_log,
                                beamtalk_suppress_proc_lib_crash,
                                {fun beamtalk_log_filter:filter_proc_lib_crash/2, []}
                            ),
                            ?LOG_INFO("Workspace log file: ~ts", [LogFile], #{
                                domain => [beamtalk, runtime]
                            }),
                            ok;
                        {error, {already_exist, _}} ->
                            ?LOG_INFO(
                                "Reusing existing workspace file logger",
                                #{path => LogFile, domain => [beamtalk, runtime]}
                            ),
                            ok;
                        {error, Reason} ->
                            ?LOG_WARNING(
                                "Failed to add file logger",
                                #{reason => Reason, path => LogFile, domain => [beamtalk, runtime]}
                            ),
                            ok
                    end;
                {error, Reason} ->
                    ?LOG_WARNING(
                        "Failed to create log directory",
                        #{path => LogFile, reason => Reason, domain => [beamtalk, runtime]}
                    ),
                    ok
            end
    end.

-doc """
Write out everything the workspace file logger has buffered, and wait until
it is on disk.

The `logger_std_h` handler opens `workspace.log` with `delayed_write`, so
lines sit in memory until the handler has been idle for a while or the
write delay passes. The `health` op calls this so that once a client sees
a healthy workspace (`beamtalk workspace create --background` returns on
it), every line logged before then, including the startup lines, is in the
file (BT-5507). A node with no file logger (`BEAMTALK_NO_FILE_LOG=1`, run
or release mode) has nothing to sync. Never raises: a sync that cannot be
done is logged (or skipped) and the caller carries on.
""".
-spec sync_file_logger() -> ok.
sync_file_logger() ->
    try logger_std_h:filesync(beamtalk_file_log) of
        ok ->
            ok;
        {error, Reason} ->
            ?LOG_WARNING(
                "Failed to sync workspace file logger",
                #{reason => Reason, domain => [beamtalk, runtime]}
            ),
            ok
    catch
        %% No file logger on this node (`noproc`), or it went away mid-call
        %% (removed or restarted during shutdown): nothing to sync, and the
        %% `health` op must still answer.
        exit:_ ->
            ok
    end.

%%% WebSocket Log Handler

-doc """
Register the WebSocket log handler with OTP logger.
The handler forwards log events to subscribed WebSocket sessions.
""".
-spec setup_ws_log_handler() -> ok.
setup_ws_log_handler() ->
    case
        logger:add_handler(beamtalk_ws_log, beamtalk_ws_log_handler, #{
            level => debug
        })
    of
        ok ->
            ok;
        {error, {already_exist, _}} ->
            ok;
        {error, Reason} ->
            ?LOG_WARNING(
                "Failed to add WebSocket log handler",
                #{reason => Reason, domain => [beamtalk, runtime]}
            ),
            ok
    end.
