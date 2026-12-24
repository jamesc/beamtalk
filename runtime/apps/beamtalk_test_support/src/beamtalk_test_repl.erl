%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_repl).

%%% **DDD Context:** REPL Context (test support)

-moduledoc """
Shared EUnit helpers for REPL/workspace suites (BT-4677): protocol message
construction and cross-reference table reset. Replaces the per-file
`make_msg/3` and `clear_xref/0` copies.
""".

-export([
    make_msg/3,
    clear_xref/0,
    ensure_xref/0,
    release_xref/0,
    assert_error_response/1,
    fake_self/2,
    install_wrapper/1,
    inject_shell_worker/4,
    inject_shell_worker/5,
    backdate_workspace_activity/2
]).

-doc """
The process that watches the install job `JobPid` (BT-6965). It starts the job and monitors it
after that, so a job that has just announced itself may not have its monitor yet: wait for it.
""".
-spec install_wrapper(pid()) -> pid().
install_wrapper(JobPid) ->
    beamtalk_test_wait:value(
        fun() ->
            {monitored_by, Watchers} = process_info(JobPid, monitored_by),
            Wrappers = [
                P
             || P <- Watchers,
                is_pid(P),
                {beamtalk_workspace_install_job, wrapper_main, _} <- [
                    proc_lib:translate_initial_call(P)
                ]
            ],
            case Wrappers of
                [Wrapper] -> {ok, Wrapper};
                _ -> Wrappers
            end
        end,
        2000
    ).

-doc """
Install a stand-in eval worker in a `beamtalk_repl_shell` (BT-6066).

White-box: pins the shell's state as `{SessionId, ReplState, Worker}` with
`Worker = {Pid, MonitorRef, Reply} | undefined`. No public API installs a
worker without a real eval. `MonFun(Worker)` builds the monitor ref and
`StateFun(ReplState)` the new REPL state; both run inside the shell process, so a
monitor taken in `MonFun` is the shell's, as a real eval worker's is.
""".
-spec inject_shell_worker(pid(), pid(), fun((pid()) -> term()), term()) -> ok.
inject_shell_worker(Shell, Worker, MonFun, Reply) ->
    inject_shell_worker(Shell, Worker, MonFun, Reply, fun(State) -> State end).

-spec inject_shell_worker(pid(), pid(), fun((pid()) -> term()), term(), fun((term()) -> term())) ->
    ok.
%% White-box: restore plumbing: installs a stand-in worker into the shell state; the shell has no public way to do so.
inject_shell_worker(Shell, Worker, MonFun, Reply, StateFun) ->
    sys:replace_state(Shell, fun({SId, State, _W}) ->
        {SId, StateFun(State), {Worker, MonFun(Worker), Reply}}
    end),
    ok.

-doc """
Move `beamtalk_workspace_meta`'s last-activity stamp `Seconds` into the past
(BT-6066), so idle-timeout tests need not wait.

White-box: `#state.last_activity` is element 6 of the meta server's state (record
tag, workspace_id, project_path, package_name, created_at, last_activity); the
match fails loudly if the layout shifts. The server exposes no setter.
""".
-spec backdate_workspace_activity(pid(), non_neg_integer()) -> ok.
%% White-box: edits the workspace-meta state's last-activity field; the server exposes no setter.
backdate_workspace_activity(MetaPid, Seconds) ->
    {ok, Now} = beamtalk_workspace_meta:get_last_activity(),
    _ = sys:replace_state(MetaPid, fun(State) ->
        Now = element(6, State),
        setelement(6, State, Now - Seconds)
    end),
    ok.

-doc "Build a REPL `protocol_msg` with no params.".
-spec make_msg(binary(), binary(), binary() | undefined) -> tuple().
make_msg(Op, Id, Session) ->
    {protocol_msg, Op, Id, Session, #{}}.

-doc """
Empty the `beamtalk_xref` tables (methods, senders, references, class
generations) in place, if the server is running; a no-op otherwise. Best
effort: a server that dies mid-reset is ignored.
""".
-spec clear_xref() -> ok.
%% White-box: empties the xref tables in place; they are protected, so only the owner can clear them.
clear_xref() ->
    case whereis(beamtalk_xref) of
        undefined ->
            ok;
        _Pid ->
            try
                sys:replace_state(beamtalk_xref, fun(S) ->
                    ets:delete_all_objects(beamtalk_xref_methods),
                    ets:delete_all_objects(beamtalk_xref_senders),
                    ets:delete_all_objects(beamtalk_xref_references),
                    ets:delete_all_objects(xref_class_gen),
                    S
                end)
            catch
                _:_ -> ok
            end,
            ok
    end.

-doc """
Make sure a `beamtalk_xref` server is running (starting an unsupervised one if
the supervised one is absent) and empty its tables. The `setup` half of the
xref-backed suites; pair with `clear_xref/0` in cleanup.
""".
-spec ensure_xref() -> ok.
ensure_xref() ->
    _ = beamtalk_test_boot:ensure_server(beamtalk_xref),
    clear_xref().

-doc """
The `cleanup` half of `ensure_xref/0`: stop the `beamtalk_xref` server if
`ensure_xref/0` started it bare (a supervised one is left alone).
""".
-spec release_xref() -> ok.
release_xref() ->
    beamtalk_test_proc:stop_if_bare(beamtalk_xref).

-doc """
Decode a JSON-encoded REPL response, assert it is a `done`/`error` response with
a binary `error` field, and return the decoded map.
""".
-spec assert_error_response(iodata()) -> map().
assert_error_response(Response) ->
    Decoded = json:decode(iolist_to_binary(Response)),
    #{<<"status">> := [<<"done">>, <<"error">>], <<"error">> := Error} = Decoded,
    true = is_binary(Error),
    Decoded.

-doc """
A `beamtalk_object` tuple standing in for the `self` of a stdlib singleton
(`workspace` or `beamtalk`) whose process is `Pid`.
""".
-spec fake_self(workspace | beamtalk, pid()) -> tuple().
fake_self(workspace, Pid) ->
    {beamtalk_object, 'Workspace', 'bt@stdlib@workspace', Pid};
fake_self(beamtalk, Pid) ->
    {beamtalk_object, 'Beamtalk class', 'bt@stdlib@beamtalk', Pid}.
