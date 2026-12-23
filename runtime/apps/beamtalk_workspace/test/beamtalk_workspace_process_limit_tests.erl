%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_process_limit_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
What the workspace's long-lived processes do on a node at its process limit (BT-6917): a
REPL session, a connection's request jobs and the edit executor. See
`beamtalk_test_process_limit`; the tests run on a peer.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% Called on the peer.
-export([session_eval/0, request_job/0, unwatched_job/0, edit/0]).

-import(beamtalk_test_process_limit, [at_limit/3]).

process_limit_test_() ->
    {timeout, 60,
        {setup, fun() -> beamtalk_test_process_limit:start_peer([beamtalk_runtime]) end,
            fun peer:stop/1, fun(Peer) ->
                [
                    {Title, fun() -> ?assertEqual(ok, peer:call(Peer, ?MODULE, Test, [], 4000)) end}
                 || {Title, Test} <- [
                        {"an eval that cannot start is answered and the session lives on",
                            session_eval},
                        {"a request job that cannot start is refused", request_job},
                        {"a request job whose owner cannot be watched never runs", unwatched_job},
                        {"an edit that cannot start is refused and the queue goes on", edit}
                    ]
                ]
            end}}.

session_eval() ->
    {ok, Shell} = beamtalk_repl_shell:start_link(<<"bt6917">>),
    Self = self(),
    Eval = fun(Pid) ->
        ok = beamtalk_repl_shell:eval_async(Pid, "1", Self, #{}),
        beamtalk_repl_shell:eval(Pid, "1")
    end,
    {Shell, Answer} = at_limit(0, fun() -> Shell end, Eval),
    ?assertMatch(
        {error, #beamtalk_error{kind = resource_error, details = #{reason := system_limit}}, _, _},
        Answer
    ),
    ?awaitMessage({eval_error, #beamtalk_error{kind = resource_error}, _, _}),
    %% The next one gets a worker: the session is idle, not busy. (An empty expression
    %% needs no compiler.)
    {error, Reason, _, _} = beamtalk_repl_shell:eval(Shell, ""),
    ?assertNotMatch(#beamtalk_error{kind = resource_error}, Reason),
    ?assertNotMatch(#beamtalk_error{kind = eval_busy}, Reason),
    beamtalk_repl_shell:stop(Shell),
    ok.

request_job() ->
    ok = refused_job(0),
    Self = self(),
    {ok, Pid, _} = beamtalk_repl_jobs:start(Self, <<"req-1">>, fun() -> done end),
    ?awaitMessage({request_job_done, Pid, done}),
    ok.

%% Room for the job, none for its watcher.
unwatched_job() ->
    refused_job(1).

refused_job(Free) ->
    Self = self(),
    Ran = make_ref(),
    Start = fun(Id) -> beamtalk_repl_jobs:start(Self, Id, fun() -> Self ! Ran end) end,
    {Id, Answer} = at_limit(Free, fun erlang:make_ref/0, Start),
    ?assertEqual({error, system_limit}, Answer),
    %% Nothing is left of it: no registration, no message to its owner.
    beamtalk_test_wait:until(fun() -> beamtalk_repl_jobs:interrupt(Self, Id) =:= not_found end),
    receive
        Ran -> error(job_ran);
        {'DOWN', _, process, _, _} = Down -> error({unexpected, Down})
    after 0 -> ok
    end.

edit() ->
    {ok, _} = beamtalk_workspace_install_job_sup:start_link(),
    {ok, Executor} = beamtalk_workspace_edit_executor:start_link(),
    Self = self(),
    Run = fun(Keys) ->
        beamtalk_workspace_edit_executor:run(#{keys => Keys}, fun() -> Self ! ran end)
    end,
    %% No room for the wrapper, for its job, for the job's watchdog.
    [
        ?assertMatch(
            {_,
                {error, #beamtalk_error{
                    kind = resource_error, details = #{reason := system_limit}
                }}},
            at_limit(Free, fun() -> [<<"Bt6917">>] end, Run)
        )
     || Free <- [0, 1, 2]
    ],
    ?assertEqual(Executor, whereis(beamtalk_workspace_edit_executor)),
    receive
        ran -> error(edit_ran)
    after 0 -> ok
    end,
    ?assertEqual({ok, ran}, Run([<<"Bt6917">>])),
    ok.
