%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_install_job_sup).
-behaviour(supervisor).

%%% **DDD Context:** Workspace Context

-moduledoc """
Supervisor of install jobs (ADR 0157, stage A1a, BT-5923).

A `simple_one_for_one` supervisor of `temporary` children under
`beamtalk_workspace_sup`. Each child is one `beamtalk_workspace_install_job`:
the critical section of an edit (read of the stored source,
compile, load, activate, store, ChangeLog). A job is linked to this
supervisor and to nothing else, so killing the eval worker, WebSocket
handler or shell that asked for the edit cannot stop it part-way.
""".

-export([start_link/0, start_job/1]).
-export([init/1]).

-doc "Start the install-job supervisor.".
-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    supervisor:start_link({local, ?MODULE}, ?MODULE, []).

-doc "Start one job under the supervisor. `{ok, undefined}`: the executor that asked for it is dead.".
-spec start_job(beamtalk_workspace_install_job:job()) ->
    {ok, pid() | undefined} | {error, term()}.
start_job(Job) ->
    supervisor:start_child(?MODULE, [Job]).

-spec init([]) -> {ok, {supervisor:sup_flags(), [supervisor:child_spec()]}}.
init([]) ->
    %% The commit rows of running jobs (`beamtalk_workspace_install_job`).
    _ = ets:new(beamtalk_install_job_commits, [named_table, public, set]),
    %% The journal outlives this supervisor: its heir is the workspace
    %% supervisor (ADR 0157, A1b).
    ok = beamtalk_workspace_install_journal:ensure_table(parent_pid()),
    SupFlags = #{strategy => simple_one_for_one, intensity => 0, period => 1},
    Child = #{
        id => beamtalk_workspace_install_job,
        start => {beamtalk_workspace_install_job, start_link, []},
        restart => temporary,
        shutdown => 5000,
        type => worker,
        modules => [beamtalk_workspace_install_job]
    },
    {ok, {SupFlags, [Child]}}.

-spec parent_pid() -> pid() | undefined.
parent_pid() ->
    case erlang:get('$ancestors') of
        [Pid | _] when is_pid(Pid) -> Pid;
        [Name | _] when is_atom(Name) -> whereis(Name);
        _ -> undefined
    end.
