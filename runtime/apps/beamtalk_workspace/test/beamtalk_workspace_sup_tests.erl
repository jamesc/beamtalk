%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_sup_tests).

-moduledoc """
Unit tests for beamtalk_workspace_sup module

Tests workspace supervisor behavior, child specifications, and startup.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%====================================================================
%% Tests
%%====================================================================

%%% Test helpers

test_project_path() ->
    {beamtalk_string, TmpDir} = beamtalk_file:'tempDirectory'(),
    <<TmpDir/binary, "/bt-sup-test">>.

%% The supervisor makes the tables that live as long as the workspace, so its `init/1`
%% runs in a process of its own: made in EUnit's, they would outlive this suite.
init_sup(Config) ->
    beamtalk_test_proc:in_fresh_process(fun() -> beamtalk_workspace_sup:init(Config) end).

test_config() ->
    #{
        mode => workspace,
        workspace_id => <<"test123">>,
        project_path => test_project_path(),
        tcp_port => 49152,
        % Disable for testing
        auto_cleanup => false
    }.

%%% Supervisor flags tests

supervisor_strategy_test() ->
    {ok, {SupFlags, _ChildSpecs}} = init_sup(test_config()),

    %% Should use one_for_one strategy
    ?assertEqual(one_for_one, maps:get(strategy, SupFlags)).

supervisor_intensity_test() ->
    {ok, {SupFlags, _ChildSpecs}} = init_sup(test_config()),

    %% Should allow 5 restarts in 10 seconds
    ?assertEqual(5, maps:get(intensity, SupFlags)),
    ?assertEqual(10, maps:get(period, SupFlags)).

%%% Child specification tests

children_count_test() ->
    {ok, {_SupFlags, ChildSpecs}} = init_sup(test_config()),

    %% Should have 17 children: workspace_capability_guard, workspace_meta, workspace_changelog,
    %% workspace_signature_store, workspace_shape_store,
    %% workspace_shape_recheck_worker, workspace_findings_store,
    %% transcript_stream, workspace_bootstrap, repl_server,
    %% idle_monitor, session_sup.
    %% Workspace is a class-side facade (no gen_server).
    %% the class_events / bindings_events / flush_events pub/sub
    %% gen_servers were retired — those push streams now ride the SystemAnnouncer
    %% bus (`beamtalk_announcements`, supervised under `beamtalk_runtime_sup`).
    %% ADR 0105 Phase 1: workspace_signature_store added.
    %% ADR 0105 Phase 1: workspace_findings_store added.
    %% ADR 0169 Decision 4: workspace_turns added.
    %% ADR 0105 Phase 2: workspace_shape_store and
    %% workspace_shape_recheck_worker added.
    %% ADR 0108 hot-reload re-check trigger: beamtalk_alias_xref added.
    %% ADR 0129: beamtalk_workspace_capability_guard added (first child).
    %% BT-3633: the actor registry is owned by beamtalk_runtime_sup.
    %% BT-5409 / BT-5415: workspace_staging and workspace_class_lock added.
    %% BT-5957: workspace_class_lock removed (the edit executor is the only
    %% exclusion).
    %% BT-5826: repl_test_stops added.
    %% BT-5923: workspace_install_job_sup added.
    %% BT-5952: workspace_edit_executor added.
    %% BT-7286: eval_module_pool added.
    %% BT-7371: workspace_lent_names added.
    %% BT-7376: workspace_kept_runs added.
    %% BT-7386: workspace_crashes added.
    %% BT-7374: workspace_test_index and workspace_test_load added.
    %% BT-7497: workspace_test_runs added.
    %% BT-7490: workspace_agent_work added.
    ?assertEqual(26, length(ChildSpecs)).

children_ids_test() ->
    {ok, {_SupFlags, ChildSpecs}} = init_sup(test_config()),

    %% Verify all expected children are present.
    %% Workspace is a class-side facade —
    %% they are NOT gen_server children of this supervisor.
    Ids = [maps:get(id, Spec) || Spec <- ChildSpecs],
    ?assert(lists:member(beamtalk_workspace_meta, Ids)),
    ?assert(lists:member(beamtalk_workspace_changelog, Ids)),
    ?assert(lists:member(beamtalk_workspace_signature_store, Ids)),
    ?assert(lists:member(beamtalk_workspace_shape_store, Ids)),
    ?assert(lists:member(beamtalk_workspace_shape_recheck_worker, Ids)),
    ?assert(lists:member(beamtalk_workspace_findings_store, Ids)),
    ?assert(lists:member(beamtalk_workspace_turns, Ids)),
    ?assert(lists:member(beamtalk_workspace_agent_work, Ids)),
    ?assert(lists:member(beamtalk_workspace_test_index, Ids)),
    ?assert(lists:member(beamtalk_workspace_test_load, Ids)),
    %% ADR 0108 hot-reload re-check trigger.
    ?assert(lists:member(beamtalk_alias_xref, Ids)),
    ?assert(lists:member('bt@stdlib@transcript_stream', Ids)),
    ?assertNot(lists:member('bt@stdlib@beamtalk', Ids)),
    ?assertNot(lists:member('bt@stdlib@workspace', Ids)),
    %% The actor registry is owned by beamtalk_runtime_sup (BT-3633).
    ?assertNot(lists:member(beamtalk_actor_registry, Ids)),
    %% class_events / bindings_events / flush_events retired.
    ?assertNot(lists:member(beamtalk_class_events, Ids)),
    ?assertNot(lists:member(beamtalk_bindings_events, Ids)),
    ?assertNot(lists:member(beamtalk_flush_events, Ids)),
    ?assert(lists:member(beamtalk_repl_server, Ids)),
    ?assert(lists:member(beamtalk_idle_monitor, Ids)),
    ?assert(lists:member(beamtalk_session_sup, Ids)),
    ?assert(lists:member(beamtalk_workspace_bootstrap, Ids)),
    %% BT-5826: the stops recorded for stoppable test runs.
    ?assert(lists:member(beamtalk_repl_test_stops, Ids)).

workspace_meta_spec_test() ->
    {ok, {_SupFlags, ChildSpecs}} = init_sup(test_config()),

    %% Find workspace_meta child spec
    [MetaSpec] = [S || S <- ChildSpecs, maps:get(id, S) == beamtalk_workspace_meta],

    %% Should be a worker, permanent, with correct module
    ?assertEqual(worker, maps:get(type, MetaSpec)),
    ?assertEqual(permanent, maps:get(restart, MetaSpec)),

    %% Start function should use beamtalk_workspace_meta:start_link with config map
    {Mod, Fun, [Config]} = maps:get(start, MetaSpec),
    ?assertEqual(beamtalk_workspace_meta, Mod),
    ?assertEqual(start_link, Fun),
    ?assert(maps:is_key(workspace_id, Config)).

actor_registry_not_a_workspace_child_test() ->
    {ok, {_SupFlags, ChildSpecs}} = init_sup(test_config()),
    ?assertEqual([], [S || S <- ChildSpecs, maps:get(id, S) == beamtalk_actor_registry]).

repl_server_spec_test() ->
    {ok, {_SupFlags, ChildSpecs}} = init_sup(test_config()),

    %% Find repl_server child spec
    [ReplSpec] = [S || S <- ChildSpecs, maps:get(id, S) == beamtalk_repl_server],
    ?assertEqual(worker, maps:get(type, ReplSpec)),
    ?assertEqual(permanent, maps:get(restart, ReplSpec)),
    ?assertEqual(
        {beamtalk_repl_server, start_link, [
            #{
                port => 49152,
                workspace_id => <<"test123">>,
                bind_addr => {127, 0, 0, 1}
            }
        ]},
        maps:get(start, ReplSpec)
    ).

idle_monitor_spec_test() ->
    Config = test_config(),
    {ok, {_SupFlags, ChildSpecs}} = init_sup(Config),

    %% Find idle_monitor child specs
    MonitorSpecs = [S || S <- ChildSpecs, maps:get(id, S) == beamtalk_idle_monitor],

    %% With auto_cleanup => false, idle_monitor should still be in child specs
    %% (supervisor filters at runtime, not init time)
    ?assertEqual(1, length(MonitorSpecs)),

    [MonitorSpec] = MonitorSpecs,
    ?assertEqual(worker, maps:get(type, MonitorSpec)),
    ?assertEqual(permanent, maps:get(restart, MonitorSpec)).

session_sup_spec_test() ->
    {ok, {_SupFlags, ChildSpecs}} = init_sup(test_config()),

    %% Find session_sup child spec
    [SessionSupSpec] = [S || S <- ChildSpecs, maps:get(id, S) == beamtalk_session_sup],

    %% Should be a supervisor, permanent
    ?assertEqual(supervisor, maps:get(type, SessionSupSpec)),
    ?assertEqual(permanent, maps:get(restart, SessionSupSpec)),
    ?assertEqual({beamtalk_session_sup, start_link, []}, maps:get(start, SessionSupSpec)).

%%% Singleton child spec tests (ADR 0010 Phase 2)

transcript_stream_spec_test() ->
    {ok, {_SupFlags, ChildSpecs}} = init_sup(test_config()),

    [Spec] = [S || S <- ChildSpecs, maps:get(id, S) == 'bt@stdlib@transcript_stream'],
    ?assertEqual(worker, maps:get(type, Spec)),
    ?assertEqual(permanent, maps:get(restart, Spec)),
    ?assertEqual(
        {beamtalk_supervisor, start_actor_child, [
            'bt@stdlib@transcript_stream', #{maxBuffer => 1000}, {local, 'Transcript'}
        ]},
        maps:get(start, Spec)
    ).

system_dictionary_spec_test() ->
    {ok, {_SupFlags, ChildSpecs}} = init_sup(test_config()),

    %% Beamtalk is a plain class, not a singleton — it must NOT appear as a supervisor child.
    Specs = [S || S <- ChildSpecs, maps:get(id, S) == 'bt@stdlib@beamtalk'],
    ?assertEqual([], Specs).

singletons_after_metadata_test() ->
    {ok, {_SupFlags, ChildSpecs}} = init_sup(test_config()),

    Ids = [maps:get(id, S) || S <- ChildSpecs],
    %% Actor singletons must come after workspace_meta (boot ordering)
    MetaIdx = index_of(beamtalk_workspace_meta, Ids),
    TranscriptIdx = index_of('bt@stdlib@transcript_stream', Ids),
    ?assert(TranscriptIdx > MetaIdx).

%%% Bootstrap child spec tests (ADR 0019 Phase 2)

bootstrap_spec_test() ->
    {ok, {_SupFlags, ChildSpecs}} = init_sup(test_config()),

    [Spec] = [S || S <- ChildSpecs, maps:get(id, S) == beamtalk_workspace_bootstrap],
    ?assertEqual(worker, maps:get(type, Spec)),
    ?assertEqual(permanent, maps:get(restart, Spec)),
    %% ProjectPath from test_config is propagated to bootstrap start args (module activation)
    ?assertEqual(
        {beamtalk_workspace_bootstrap, start_link, [test_project_path()]}, maps:get(start, Spec)
    ).

bootstrap_after_singletons_before_repl_test() ->
    {ok, {_SupFlags, ChildSpecs}} = init_sup(test_config()),

    Ids = [maps:get(id, S) || S <- ChildSpecs],
    BootstrapIdx = index_of(beamtalk_workspace_bootstrap, Ids),
    ReplServerIdx = index_of(beamtalk_repl_server, Ids),
    ?assert(BootstrapIdx > 0),
    ?assert(BootstrapIdx < ReplServerIdx).

session_sup_before_repl_server_test() ->
    %% The session supervisor MUST start before the REPL server. repl_server's
    %% init/1 binds the cowboy `/ws` listener and writes the port file (the CLI's
    %% readiness signal) before returning; if session_sup is not yet up when a
    %% client connects, beamtalk_ws_handler:create_session exits with `noproc` and
    %% the connection is dropped, surfacing as the flaky "port accepting TCP but
    %% WebSocket health check failed" CI failure.
    {ok, {_SupFlags, ChildSpecs}} = init_sup(test_config()),

    Ids = [maps:get(id, S) || S <- ChildSpecs],
    SessionSupIdx = index_of(beamtalk_session_sup, Ids),
    ReplServerIdx = index_of(beamtalk_repl_server, Ids),
    ?assert(SessionSupIdx < ReplServerIdx).

%%% Helpers

index_of(Elem, List) ->
    index_of(Elem, List, 1).

index_of(_Elem, [], _N) ->
    not_found;
index_of(Elem, [Elem | _], N) ->
    N;
index_of(Elem, [_ | Rest], N) ->
    index_of(Elem, Rest, N + 1).

%%% Startup smoke tests

all_children_alive_test() ->
    %% Boot the runtime and the real stdlib: the `bt@stdlib@transcript_stream`
    %% child sends `Queue new` in `initialize`, so the supervisor cannot start
    %% unless the stdlib `Queue` class is loaded. Must not depend on an earlier
    %% suite having loaded it (BT-6347).
    ok = beamtalk_test_boot:boot_transcript_stream(),

    %% The repl_server child boots a cowboy listener (`cowboy:start_clear`), which
    %% needs ranch/cowboy already running. When this suite runs as an isolated
    %% module (`rebar3 eunit --module=…`) the beamtalk_workspace app — and thus its
    %% cowboy dependency — is not started, so the child would fail with
    %% `{noproc, ranch_sup …}`. Starting cowboy here makes the single-module run
    %% deterministic.
    {ok, _} = application:ensure_all_started(cowboy),

    %% Set trap_exit before start_link
    OldTrap = process_flag(trap_exit, true),

    %% Use ephemeral port to avoid flakiness from port conflicts
    Config0 = test_config(),
    Config = Config0#{tcp_port => 0},

    %% A suite that started `beamtalk_alias_xref` bare and left it running makes
    %% the supervisor's own child fail with `already_started` (BT-4934).
    case whereis(beamtalk_workspace_sup) of
        undefined -> ok = beamtalk_test_proc:stop_registered(beamtalk_alias_xref);
        _ -> ok
    end,

    %% Handle already-started supervisor (registered name)
    {Sup, WeStarted} =
        case beamtalk_workspace_sup:start_link(Config) of
            {ok, Pid} -> {Pid, true};
            {error, {already_started, Pid}} -> {Pid, false}
        end,

    %% If supervisor was already running, give children time to stabilize
    case WeStarted of
        false -> ok = beamtalk_test_wait:sync(Sup);
        true -> ok
    end,

    try
        %% Get all children
        Children = supervisor:which_children(Sup),

        %% Verify each child has correct ID and is alive.
        %% Workspace is a class-side facade — not children.
        %% class_events / bindings_events / flush_events retired (those
        %% push streams now ride the SystemAnnouncer bus).
        ExpectedIds = [
            %% ADR 0129: clears node capabilities on shutdown.
            beamtalk_workspace_capability_guard,
            %% BT-5409: deletes in-flight flush staging files on stop.
            beamtalk_workspace_staging,
            %% BT-5923: supervises the install jobs.
            beamtalk_workspace_install_job_sup,
            %% BT-5952: the single-writer edit executor.
            beamtalk_workspace_edit_executor,
            %% BT-7286: the module names of evaluations.
            beamtalk_eval_module_pool,
            beamtalk_workspace_meta,
            beamtalk_workspace_changelog,
            %% ADR 0105 Phase 1.
            beamtalk_workspace_signature_store,
            %% ADR 0105 Phase 2.
            beamtalk_workspace_shape_store,
            beamtalk_workspace_shape_recheck_worker,
            %% ADR 0105 Phase 1.
            beamtalk_workspace_findings_store,
            beamtalk_workspace_turns,
            beamtalk_workspace_agent_work,
            %% BT-7371: what the IDE lends to its agent.
            beamtalk_workspace_lent_names,
            %% BT-7376: what a person ran in the IDE.
            beamtalk_workspace_kept_runs,
            %% BT-7386: the actors that crashed last.
            beamtalk_workspace_crashes,
            %% BT-7374: what is in the project's test files.
            beamtalk_workspace_test_index,
            %% BT-7374: the load of the tests that no page owns.
            beamtalk_workspace_test_load,
            %% BT-7497: the test runs that nobody has to wait for.
            beamtalk_workspace_test_runs,
            %% ADR 0108 hot-reload re-check trigger.
            beamtalk_alias_xref,
            'bt@stdlib@transcript_stream',
            beamtalk_workspace_bootstrap,
            %% BT-5826: stops recorded for stoppable test runs.
            beamtalk_repl_test_stops,
            beamtalk_repl_server,
            beamtalk_idle_monitor,
            beamtalk_session_sup
        ],
        ActualIds = [Id || {Id, _Pid, _Type, _Modules} <- Children],
        ?assertEqual(lists:sort(ExpectedIds), lists:sort(ActualIds)),

        %% Verify each child process is alive
        lists:foreach(
            fun({_Id, ChildPid, _Type, _Modules}) ->
                ?assert(is_process_alive(ChildPid))
            end,
            Children
        )
    after
        %% Only shut down supervisor if we started it
        case WeStarted of
            true ->
                exit(Sup, shutdown),
                receive
                    {'EXIT', Sup, _} -> ok
                after 1000 -> error({exit_not_received, Sup})
                end;
            false ->
                ok
        end,
        process_flag(trap_exit, OldTrap)
    end.

%%% Default config value tests

default_auto_cleanup_test() ->
    %% Config without auto_cleanup should default to true
    Config = #{
        mode => workspace,
        workspace_id => <<"test-defaults">>,
        project_path => test_project_path(),
        tcp_port => 49152
    },
    {ok, {_SupFlags, ChildSpecs}} = init_sup(Config),

    [MonitorSpec] = [S || S <- ChildSpecs, maps:get(id, S) == beamtalk_idle_monitor],
    {beamtalk_idle_monitor, start_link, [MonitorConfig]} = maps:get(start, MonitorSpec),
    ?assertEqual(true, maps:get(enabled, MonitorConfig)).

default_max_idle_seconds_test() ->
    %% Config without max_idle_seconds should default to 4 hours
    Config = #{
        mode => workspace,
        workspace_id => <<"test-defaults">>,
        project_path => test_project_path(),
        tcp_port => 49152
    },
    {ok, {_SupFlags, ChildSpecs}} = init_sup(Config),

    [MonitorSpec] = [S || S <- ChildSpecs, maps:get(id, S) == beamtalk_idle_monitor],
    {beamtalk_idle_monitor, start_link, [MonitorConfig]} = maps:get(start, MonitorSpec),
    ?assertEqual(3600 * 4, maps:get(max_idle_seconds, MonitorConfig)).

idle_monitor_config_propagation_test() ->
    %% Custom max_idle_seconds should be propagated
    Config0 = test_config(),
    Config = Config0#{max_idle_seconds => 1800},
    {ok, {_SupFlags, ChildSpecs}} = init_sup(Config),

    [MonitorSpec] = [S || S <- ChildSpecs, maps:get(id, S) == beamtalk_idle_monitor],
    {beamtalk_idle_monitor, start_link, [MonitorConfig]} = maps:get(start, MonitorSpec),
    ?assertEqual(1800, maps:get(max_idle_seconds, MonitorConfig)).

%%% Shutdown configuration tests

session_sup_shutdown_infinity_test() ->
    {ok, {_SupFlags, ChildSpecs}} = init_sup(test_config()),

    [SessionSupSpec] = [S || S <- ChildSpecs, maps:get(id, S) == beamtalk_session_sup],
    ?assertEqual(infinity, maps:get(shutdown, SessionSupSpec)).

%%% Workspace interface child spec test

workspace_environment_spec_test() ->
    {ok, {_SupFlags, ChildSpecs}} = init_sup(test_config()),

    %% Workspace is a class-side facade — must NOT appear as a supervisor child.
    Specs = [S || S <- ChildSpecs, maps:get(id, S) == 'bt@stdlib@workspace'],
    ?assertEqual([], Specs).

%%% File logger tests

file_logger_disabled_by_env_test() ->
    %% BEAMTALK_NO_FILE_LOG=1 should skip file logger setup entirely
    OldVal = os:getenv("BEAMTALK_NO_FILE_LOG"),
    try
        os:putenv("BEAMTALK_NO_FILE_LOG", "1"),
        %% init should succeed without adding a file handler
        {ok, {_SupFlags, _ChildSpecs}} = init_sup(test_config()),
        ok
    after
        case OldVal of
            false -> os:unsetenv("BEAMTALK_NO_FILE_LOG");
            Val -> os:putenv("BEAMTALK_NO_FILE_LOG", Val)
        end
    end.

%%% Bootstrap child spec details test

bootstrap_spec_modules_test() ->
    {ok, {_SupFlags, ChildSpecs}} = init_sup(test_config()),

    [Spec] = [S || S <- ChildSpecs, maps:get(id, S) == beamtalk_workspace_bootstrap],
    ?assertEqual([beamtalk_workspace_bootstrap], maps:get(modules, Spec)),
    ?assertEqual(5000, maps:get(shutdown, Spec)).

%%% Singleton child spec generation tests

singleton_specs_have_local_registration_test() ->
    {ok, {_SupFlags, ChildSpecs}} = init_sup(test_config()),

    %% Actor singletons use {local, Name} registration.
    %% Workspace is a class-side facade — not children.
    SingletonIds = [
        'bt@stdlib@transcript_stream'
    ],
    lists:foreach(
        fun(Id) ->
            [Spec] = [S || S <- ChildSpecs, maps:get(id, S) == Id],
            %% BT-5862: a Beamtalk actor child is started by the awaited, named
            %% `start_actor_child/3`; the registration is its `{local, Name}` arg.
            {beamtalk_supervisor, start_actor_child, [_Mod, _Args, {local, _Name}]} =
                maps:get(start, Spec),
            ok
        end,
        SingletonIds
    ).

%%% REPL server config test

repl_server_config_test() ->
    Config0 = test_config(),
    Config = Config0#{tcp_port => 12345, workspace_id => <<"ws-custom">>},
    {ok, {_SupFlags, ChildSpecs}} = init_sup(Config),

    [ReplSpec] = [S || S <- ChildSpecs, maps:get(id, S) == beamtalk_repl_server],
    ?assertEqual(
        {beamtalk_repl_server, start_link, [
            #{
                port => 12345,
                workspace_id => <<"ws-custom">>,
                bind_addr => {127, 0, 0, 1}
            }
        ]},
        maps:get(start, ReplSpec)
    ).

%%% Bind address config test

repl_server_custom_bind_addr_test() ->
    Config0 = test_config(),
    Config = Config0#{bind_addr => {192, 168, 1, 5}},
    {ok, {_SupFlags, ChildSpecs}} = init_sup(Config),

    [ReplSpec] = [S || S <- ChildSpecs, maps:get(id, S) == beamtalk_repl_server],
    {beamtalk_repl_server, start_link, [ReplConfig]} = maps:get(start, ReplSpec),
    ?assertEqual({192, 168, 1, 5}, maps:get(bind_addr, ReplConfig)).

%%% Workspace meta config test

workspace_meta_config_test() ->
    Config = #{
        mode => workspace,
        workspace_id => <<"meta-test">>,
        project_path => <<"/home/test/project">>,
        tcp_port => 5555,
        auto_cleanup => false
    },
    {ok, {_SupFlags, ChildSpecs}} = init_sup(Config),

    [MetaSpec] = [S || S <- ChildSpecs, maps:get(id, S) == beamtalk_workspace_meta],
    {beamtalk_workspace_meta, start_link, [MetaConfig]} = maps:get(start, MetaSpec),
    ?assertEqual(<<"meta-test">>, maps:get(workspace_id, MetaConfig)),
    ?assertEqual(<<"/home/test/project">>, maps:get(project_path, MetaConfig)),
    ?assertEqual(5555, maps:get(repl_port, MetaConfig)),
    ?assert(is_integer(maps:get(created_at, MetaConfig))).

%%% Mode tests (ADR 0125 §1.4)
%%%
%%% `mode => run | workspace | release` selects the child set. Each mode's
%%% exact child-id list is asserted below, so a child added to (or dropped
%%% from) a mode shows up here.

%% Ids common to every mode, in start order: capability guard, staging,
%% install-job supervisor (BT-5923), edit executor (BT-5952), eval module names (BT-7286), meta, changelog, bootstrap, test-run stops (BT-5826).
base_child_ids() ->
    [beamtalk_workspace_capability_guard, beamtalk_workspace_staging] ++
        [beamtalk_workspace_install_job_sup] ++
        [beamtalk_workspace_edit_executor, beamtalk_eval_module_pool] ++
        [beamtalk_workspace_meta, beamtalk_workspace_changelog] ++
        [beamtalk_workspace_bootstrap, beamtalk_repl_test_stops].

live_development_child_ids() ->
    [
        beamtalk_workspace_signature_store,
        beamtalk_workspace_shape_store,
        beamtalk_alias_xref,
        beamtalk_workspace_shape_recheck_worker,
        beamtalk_workspace_findings_store,
        beamtalk_workspace_turns,
        beamtalk_workspace_agent_work,
        beamtalk_workspace_lent_names,
        beamtalk_workspace_kept_runs,
        beamtalk_workspace_crashes,
        beamtalk_workspace_test_index,
        beamtalk_workspace_test_load,
        beamtalk_workspace_test_runs
    ].

%% The `'Transcript'` stream (the TranscriptStream actor) starts
%% alongside the REPL server only (ADR 0129 §5), never in `run` mode.
console_child_ids() ->
    ['bt@stdlib@transcript_stream', beamtalk_session_sup, beamtalk_repl_server].

child_ids(Config) ->
    {ok, {_SupFlags, ChildSpecs}} = init_sup(Config),
    [maps:get(id, S) || S <- ChildSpecs].

child_spec(Id, Config) ->
    {ok, {_SupFlags, ChildSpecs}} = init_sup(Config),
    [Spec] = [S || S <- ChildSpecs, maps:get(id, S) == Id],
    Spec.

run_mode_config() ->
    #{
        mode => run,
        workspace_id => <<"run-mode-test">>,
        project_path => test_project_path()
        %% tcp_port intentionally omitted — not required in run mode
    }.

release_mode_config() ->
    #{
        mode => release,
        workspace_id => <<"release-mode-test">>,
        project_path => undefined
        %% tcp_port omitted — not required without a console
    }.

release_console_config() ->
    (release_mode_config())#{console => true, tcp_port => 49153}.

%% A release-mode init/1 records release capabilities in a persistent_term;
%% restore the default so later tests in this VM are unaffected.
with_capabilities_restored(Fun) ->
    try
        Fun()
    after
        beamtalk_capability:clear()
    end.

run_mode_has_no_transcript_stream_test() ->
    %% ADR 0129 §5: the 'Transcript' process starts only alongside the REPL server.
    with_capabilities_restored(fun() ->
        ?assertNot(lists:member('bt@stdlib@transcript_stream', child_ids(run_mode_config()))),
        ?assert(lists:member('bt@stdlib@transcript_stream', child_ids(test_config()))),
        ?assertNot(lists:member('bt@stdlib@transcript_stream', child_ids(release_mode_config()))),
        ?assert(lists:member('bt@stdlib@transcript_stream', child_ids(release_console_config())))
    end).

run_mode_child_ids_test() ->
    %% Run mode: the base set only — no REPL listener, no idle monitor, no
    %% ADR 0105 / 0108 live-development stores.
    ?assertEqual(base_child_ids(), child_ids(run_mode_config())).

workspace_mode_child_ids_test() ->
    ?assertEqual(
        base_child_ids() ++ live_development_child_ids() ++ console_child_ids() ++
            [beamtalk_idle_monitor],
        child_ids(test_config())
    ).

%% ADR 0167 §4: only a development workspace compiles with the check of constructors that run in
%% the caller. A release with a compiler does not, nor does run mode.
constructor_check_only_in_workspace_mode_test() ->
    with_capabilities_restored(fun() ->
        beamtalk_test_boot:with_app_env(beamtalk_compiler, constructor_check, false, fun() ->
            Checks = fun(Config) ->
                _ = child_ids(Config#{include_compiler => true}),
                application:get_env(beamtalk_compiler, constructor_check, false)
            end,
            ?assert(Checks(test_config())),
            ?assertNot(Checks(release_mode_config())),
            ?assertNot(Checks(run_mode_config()))
        end)
    end).

release_mode_child_ids_test() ->
    %% Release without a console: the base set only. Never the idle monitor
    %% (it calls init:stop/0), never the live-development stores.
    with_capabilities_restored(fun() ->
        ?assertEqual(base_child_ids(), child_ids(release_mode_config()))
    end).

release_mode_with_console_child_ids_test() ->
    %% `console => true` adds the REPL listener — and nothing else.
    with_capabilities_restored(fun() ->
        ?assertEqual(base_child_ids() ++ console_child_ids(), child_ids(release_console_config()))
    end).

release_mode_console_preserves_session_sup_ordering_test() ->
    %% session_sup must start before repl_server in every mode that has them.
    with_capabilities_restored(fun() ->
        Ids = child_ids(release_console_config()),
        ?assert(
            string:str(Ids, [beamtalk_session_sup]) < string:str(Ids, [beamtalk_repl_server])
        )
    end).

release_mode_never_idle_monitor_test() ->
    %% Even with auto_cleanup set, a release never starts the idle monitor.
    with_capabilities_restored(fun() ->
        Config = (release_console_config())#{auto_cleanup => true, max_idle_seconds => 1},
        ?assertNot(lists:member(beamtalk_idle_monitor, child_ids(Config)))
    end).

release_mode_console_requires_tcp_port_test() ->
    with_capabilities_restored(fun() ->
        ?assertError(
            {bad_config, missing_tcp_port_for_repl},
            init_sup((release_mode_config())#{console => true})
        )
    end).

release_mode_ignores_console_key_outside_release_test() ->
    %% `console` is a release-mode option: run mode never starts a listener.
    Ids = child_ids((run_mode_config())#{console => true, tcp_port => 49154}),
    ?assertNot(lists:member(beamtalk_repl_server, Ids)).

release_mode_records_capabilities_test() ->
    with_capabilities_restored(fun() ->
        _ = child_ids(release_mode_config()),
        ?assertEqual(
            #{mode => release, include_compiler => false, node_owning => false},
            beamtalk_capability:current()
        ),
        _ = child_ids((release_mode_config())#{include_compiler => true}),
        ?assertEqual(
            #{mode => release, include_compiler => true, node_owning => false},
            beamtalk_capability:current()
        )
    end).

%% BT-4792: the runtime reaches the workspace pipeline through a registered
%% callback module that lives exactly as long as the capability guard.
capability_guard_registers_workspace_callback_test() ->
    PrevCaps = beamtalk_capability:recorded(),
    PrevCallback = beamtalk_workspace_callback:registered_module(),
    ok = beamtalk_workspace_callback:unregister(),
    try
        {ok, Pid} = beamtalk_workspace_capability_guard:start_link(#{
            mode => workspace, include_compiler => true
        }),
        ?assertEqual(
            {ok, beamtalk_workspace_callback_impl}, beamtalk_workspace_callback:registered_module()
        ),
        ok = gen_server:stop(Pid),
        ?assertEqual(none, beamtalk_workspace_callback:registered_module()),
        ?assertEqual(none, beamtalk_capability:recorded())
    after
        case PrevCaps of
            {ok, Caps} -> ok = beamtalk_capability:set(Caps);
            none -> ok = beamtalk_capability:clear()
        end,
        case PrevCallback of
            {ok, Mod} -> ok = beamtalk_workspace_callback:register(Mod);
            none -> ok = beamtalk_workspace_callback:unregister()
        end
    end.

%% A callback registered before the workspace started (as `beamtalk test` does)
%% is put back when the guard stops, not erased.
capability_guard_restores_previous_callback_test() ->
    PrevCaps = beamtalk_capability:recorded(),
    PrevCallback = beamtalk_workspace_callback:registered_module(),
    ok = beamtalk_workspace_callback:register(?MODULE),
    try
        {ok, Pid} = beamtalk_workspace_capability_guard:start_link(#{
            mode => workspace, include_compiler => true
        }),
        ?assertEqual(
            {ok, beamtalk_workspace_callback_impl}, beamtalk_workspace_callback:registered_module()
        ),
        ok = gen_server:stop(Pid),
        ?assertEqual({ok, ?MODULE}, beamtalk_workspace_callback:registered_module())
    after
        case PrevCaps of
            {ok, Caps} -> ok = beamtalk_capability:set(Caps);
            none -> ok = beamtalk_capability:clear()
        end,
        case PrevCallback of
            {ok, Mod} -> ok = beamtalk_workspace_callback:register(Mod);
            none -> ok = beamtalk_workspace_callback:unregister()
        end
    end.

workspace_mode_records_capabilities_test() ->
    with_capabilities_restored(fun() ->
        _ = child_ids(test_config()),
        ?assertEqual(
            #{mode => workspace, include_compiler => true, node_owning => false},
            beamtalk_capability:current()
        )
    end).

%% ADR 0129 §4: `include_compiler` is recorded in run mode too, derived from
%% `start_compiler`.
run_mode_records_compiler_availability_test() ->
    with_capabilities_restored(fun() ->
        _ = child_ids(run_mode_config()),
        ?assertEqual(
            {ok, #{mode => run, include_compiler => true, node_owning => false}},
            beamtalk_capability:recorded()
        ),
        _ = child_ids((run_mode_config())#{start_compiler => false}),
        ?assertEqual(
            {ok, #{mode => run, include_compiler => false, node_owning => false}},
            beamtalk_capability:recorded()
        ),
        ?assertNot(beamtalk_capability:available('load:'))
    end).

%% BT-3634: `node_owning` is recorded as a capability from the start config, and
%% `exit_policy/0` follows it (`none` with nothing recorded).
node_owning_recorded_as_capability_test() ->
    with_capabilities_restored(fun() ->
        _ = child_ids((run_mode_config())#{node_owning => true}),
        ?assertMatch({ok, #{node_owning := true}}, beamtalk_capability:recorded()),
        ?assertEqual(node, beamtalk_capability:exit_policy()),
        _ = child_ids(run_mode_config()),
        ?assertEqual(shared, beamtalk_capability:exit_policy()),
        beamtalk_capability:clear(),
        ?assertEqual(none, beamtalk_capability:exit_policy())
    end).

%% ADR 0129 §4: the capability guard (first child) clears the capabilities
%% when the supervisor shuts down.
capability_guard_clears_on_shutdown_test() ->
    with_capabilities_restored(fun() ->
        Caps = #{mode => run, include_compiler => false},
        {ok, Guard} = beamtalk_workspace_capability_guard:start_link(Caps),
        ?assertEqual({ok, Caps}, beamtalk_capability:recorded()),
        ok = gen_server:stop(Guard),
        ?assertEqual(none, beamtalk_capability:recorded())
    end).

%% ADR 0125 §1.5: a release built with `include-compiler` must log a
%% warning naming the three risks every time it boots, not just once at
%% build time — an operator reading logs must see it even if they weren't
%% the one who set the flag.
%% `{timeout, 10, ...}`: EUnit's own default 5s timetrap would otherwise
%% race the 3s `receive_include_compiler_warning/1` wait below (plus this
%% test's own setup) under the full suite's scheduler contention — this
%% raises the *test's* budget, independent of that wait.
release_mode_include_compiler_logs_boot_warning_test_() ->
    {timeout, 10, fun() ->
        with_capabilities_restored(fun() ->
            beamtalk_test_log:with_capture(all, fun() ->
                _ = child_ids((release_mode_config())#{include_compiler => true}),
                ?assert(receive_include_compiler_warning(500))
            end)
        end)
    end}.

release_mode_without_include_compiler_logs_no_boot_warning_test() ->
    with_capabilities_restored(fun() ->
        beamtalk_test_log:with_capture(all, fun() ->
            _ = child_ids(release_mode_config()),
            ?assertNot(receive_include_compiler_warning(200))
        end)
    end).

%% Wait for a captured log event whose formatted message contains Needle.
%% One implementation for every boot-warning test in this suite (ADR 0125 §1.5's
%% include-compiler warning and §1.6's non-loopback-bind warning below).
receive_log_message_containing(Needle, Timeout) ->
    Matches = fun(#{msg := Msg} = Event) ->
        string:find(unicode:characters_to_list(format_msg(Msg, Event)), Needle) =/= nomatch
    end,
    beamtalk_test_log:await(Matches, Timeout) =/= timeout.

receive_include_compiler_warning(Timeout) ->
    receive_log_message_containing("include-compiler", Timeout).

format_msg({string, Str}, _Event) ->
    Str;
format_msg({report, Report}, _Event) when is_map(Report) ->
    io_lib:format("~p", [Report]);
format_msg({Format, Args}, _Event) ->
    io_lib:format(Format, Args);
format_msg(Msg, _Event) ->
    io_lib:format("~p", [Msg]).

%% ADR 0125 §1.6: a release console bound to a non-loopback address must log
%% a boot warning naming ADR 0058 and the reverse-proxy alternative — never
%% silently. Not a refusal: `child_ids/1` (and so `init/1`) must still
%% succeed with the REPL listener child present.
release_mode_non_loopback_bind_logs_boot_warning_test_() ->
    {timeout, 10, fun() ->
        with_capabilities_restored(fun() ->
            beamtalk_test_log:with_capture(all, fun() ->
                Config = (release_console_config())#{bind_addr => {0, 0, 0, 0}},
                Ids = child_ids(Config),
                ?assert(lists:member(beamtalk_repl_server, Ids)),
                ?assert(receive_log_message_containing("non-loopback", 500))
            end)
        end)
    end}.

release_mode_loopback_bind_logs_no_boot_warning_test() ->
    with_capabilities_restored(fun() ->
        beamtalk_test_log:with_capture(all, fun() ->
            Config = (release_console_config())#{bind_addr => {127, 0, 0, 1}},
            _ = child_ids(Config),
            ?assertNot(receive_log_message_containing("non-loopback", 200))
        end)
    end).

%% Only `mode => release, console => true` is checked — a workspace-mode
%% node bound non-loopback (a CLI-driven development node) logs nothing.
workspace_mode_non_loopback_bind_logs_no_boot_warning_test() ->
    beamtalk_test_log:with_capture(all, fun() ->
        Config = (test_config())#{bind_addr => {0, 0, 0, 0}},
        _ = child_ids(Config),
        ?assertNot(receive_log_message_containing("non-loopback", 200))
    end).

run_mode_no_tcp_port_required_test() ->
    %% Starting in run mode with no tcp_port should succeed.
    ?assert(length(child_ids(run_mode_config())) > 0).

run_mode_required_children_present_test() ->
    Ids = child_ids(run_mode_config()),
    ?assert(lists:member(beamtalk_workspace_meta, Ids)),
    ?assert(lists:member(beamtalk_workspace_bootstrap, Ids)).

%%% Mode passed to workspace_meta

meta_mode(Config) ->
    {beamtalk_workspace_meta, start_link, [MetaConfig]} =
        maps:get(start, child_spec(beamtalk_workspace_meta, Config)),
    maps:get(mode, MetaConfig).

run_mode_meta_gets_mode_run_test() ->
    ?assertEqual(run, meta_mode(run_mode_config())).

workspace_mode_meta_gets_mode_workspace_test() ->
    ?assertEqual(workspace, meta_mode(test_config())).

release_mode_meta_gets_mode_release_test() ->
    with_capabilities_restored(fun() ->
        ?assertEqual(release, meta_mode(release_mode_config()))
    end).

%%% ChangeLog workspace id (memory-only outside workspace mode)

changelog_workspace_id(Config) ->
    {beamtalk_workspace_changelog, start_link, [#{workspace_id := Id}]} =
        maps:get(start, child_spec(beamtalk_workspace_changelog, Config)),
    Id.

run_mode_changelog_memory_only_test() ->
    ?assertEqual(undefined, changelog_workspace_id(run_mode_config())).

workspace_mode_changelog_on_disk_test() ->
    ?assertEqual(<<"test123">>, changelog_workspace_id(test_config())).

release_mode_changelog_memory_only_test() ->
    with_capabilities_restored(fun() ->
        ?assertEqual(undefined, changelog_workspace_id(release_mode_config()))
    end).

%%% Config validation

workspace_mode_missing_tcp_port_fails_fast_test() ->
    %% Workspace mode without tcp_port must fail fast, not silently pass
    %% undefined into the REPL server child spec.
    Config = #{
        mode => workspace,
        workspace_id => <<"fail-fast-test">>,
        project_path => test_project_path()
    },
    ?assertError(
        {bad_config, missing_tcp_port_for_repl},
        init_sup(Config)
    ).

missing_mode_fails_fast_test() ->
    %% `mode` is required — there is no default.
    ?assertError(
        {bad_config, missing_mode},
        init_sup(maps:remove(mode, test_config()))
    ).

invalid_mode_fails_fast_test() ->
    ?assertError(
        {bad_config, {invalid_mode, repl}},
        init_sup((test_config())#{mode => repl})
    ).

removed_repl_key_fails_fast_test() ->
    %% No transitional `repl => boolean()` clause: a stale caller fails loudly
    %% instead of being silently mapped to a mode.
    ?assertError(
        {bad_config, {removed_key, repl, use_mode}},
        init_sup((run_mode_config())#{repl => false})
    ).

%%% sync_file_logger/0 (BT-5507)

%% Earlier tests here may leave the real `beamtalk_file_log` handler
%% installed; set it aside for the duration of `Fun` and put it back after.
without_file_log_handler(Fun) ->
    Saved =
        case logger:get_handler_config(beamtalk_file_log) of
            {ok, Config} ->
                ok = logger:remove_handler(beamtalk_file_log),
                {ok, Config};
            {error, _} ->
                none
        end,
    try
        Fun()
    after
        case Saved of
            {ok, #{module := Module} = Cfg} ->
                ok = logger:add_handler(beamtalk_file_log, Module, Cfg);
            none ->
                ok
        end
    end.

%% No file logger on the node (run/release mode, BEAMTALK_NO_FILE_LOG=1):
%% nothing to sync, and the `health` op must still answer.
sync_file_logger_without_file_logger_is_ok_test() ->
    without_file_log_handler(fun() ->
        ?assertEqual(ok, beamtalk_workspace_sup:sync_file_logger())
    end).

%% A line logged just before the sync is in the file once it returns, even
%% though `logger_std_h` holds it in its `delayed_write` buffer otherwise.
sync_file_logger_writes_buffered_lines_test() ->
    without_file_log_handler(fun sync_file_logger_writes_buffered_lines/0).

sync_file_logger_writes_buffered_lines() ->
    File = "bt5507_sync_file_logger_test.log",
    _ = file:delete(File),
    ok = logger:add_handler(beamtalk_file_log, logger_std_h, #{
        config => #{file => File},
        level => info,
        filter_default => stop,
        filters => [{only_this_test, {fun only_bt5507/2, []}}]
    }),
    %% Other tests in the suite may leave the primary level above info.
    #{level := PrimaryLevel} = logger:get_primary_config(),
    ok = logger:set_primary_config(level, info),
    try
        logger:info("bt5507 startup line", #{bt5507 => true}),
        ok = beamtalk_workspace_sup:sync_file_logger(),
        {ok, Content} = file:read_file(File),
        ?assertNotEqual(nomatch, binary:match(Content, <<"bt5507 startup line">>))
    after
        ok = logger:set_primary_config(level, PrimaryLevel),
        ok = logger:remove_handler(beamtalk_file_log),
        _ = file:delete(File)
    end.

only_bt5507(#{meta := #{bt5507 := true}} = Event, _) -> Event;
only_bt5507(_, _) -> stop.

%%% BT-6928: a compiler that can't start

a_workspace_without_its_compiler_does_not_start_test_() ->
    on_unix(fun() ->
        beamtalk_test_boot:with_compiler_script("exit 3", fun(Path) ->
            Result = beamtalk_test_proc:in_fresh_process(fun() ->
                process_flag(trap_exit, true),
                beamtalk_workspace_sup:start_link(test_config())
            end),
            {error, {#beamtalk_error{kind = compiler_unavailable} = Error, _}} = Result,
            Text = beamtalk_error:format_safe(Error),
            ?assertNotEqual(nomatch, string:find(Text, Path)),
            ?assertNotEqual(nomatch, string:find(Text, "ended at once")),
            ?assertNotEqual(nomatch, string:find(Text, "BEAMTALK_COMPILER_PORT_BIN"))
        end)
    end).

%% A program may never compile anything.
a_program_runs_without_its_compiler_test_() ->
    on_unix(fun() ->
        beamtalk_test_boot:with_compiler_script("exit 3", fun(_) ->
            ?assertEqual(base_child_ids(), child_ids(run_mode_config())),
            Release = release_mode_config(),
            ?assertEqual(child_ids(Release), child_ids(Release#{include_compiler => true}))
        end)
    end).

a_release_without_a_compiler_does_not_look_for_one_test_() ->
    on_unix(fun() ->
        Marker = "\"$0.ran\"",
        beamtalk_test_boot:with_compiler_script(": > " ++ Marker, fun(Path) ->
            _ = child_ids(release_mode_config()),
            ?assertNot(filelib:is_file(Path ++ ".ran"))
        end)
    end).

on_unix(Test) ->
    [fun() -> with_capabilities_restored(Test) end || {unix, _} <- [os:type()]].
