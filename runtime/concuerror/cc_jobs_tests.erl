%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
-module(cc_jobs_tests).
-export([interrupt_vs_finish/0]).

%% Owner (this process), job, interrupter: the job finishing while an
%% interrupt for it arrives. The contract (`beamtalk_repl_jobs:interrupt/2`, BT-6414):
%%  - when the kill ends the job (`'DOWN'` reason `killed`), the verdict is in the
%%    owner's mailbox before that `'DOWN'`;
%%  - when the job ends by itself (reason `normal`), its reply came first, and the
%%    verdict, if any, may arrive after it (the owner drops it).
interrupt_vs_finish() ->
    ets:new(cc_pg, [public, named_table, bag]),
    Session = self(),
    {ok, Job, Mon} = beamtalk_repl_jobs:start(Session, id1, fun() -> done end),
    true = ets:insert(cc_pg, {{parent, Job}, self()}),
    Me = self(),
    spawn(fun() -> R = beamtalk_repl_jobs:interrupt(Session, id1), Me ! {interrupt_result, R} end),
    Msgs = collect(Job, Mon, false, false, []),
    Verdicts = [M || M = {request_job_interrupted, _, _} <- Msgs],
    {down, Job, Reason} = lists:keyfind(down, 1, Msgs),
    case Reason of
        killed ->
            [V] = Verdicts,
            true = idx(V, Msgs) < idx({down, Job, Reason}, Msgs);
        normal ->
            %% It finished by itself: the reply is first, so the owner has the answer.
            true = lists:member({request_job_done, Job, done}, Msgs),
            true = idx({request_job_done, Job, done}, Msgs) < idx({down, Job, Reason}, Msgs),
            true = length(Verdicts) =< 1
    end,
    ok.

%% Messages in arrival order until the DOWN and the interrupter's result are both in.
collect(_Job, _Mon, true, true, Acc) -> lists:reverse(Acc);
collect(Job, Mon, Down, Res, Acc) ->
    receive
        {'DOWN', Mon, process, Job, Reason} ->
            collect(Job, Mon, true, Res, [{down, Job, Reason} | Acc]);
        {interrupt_result, ok} -> collect(Job, Mon, Down, true, Acc);
        {interrupt_result, not_found} -> collect(Job, Mon, Down, true, Acc);
        {request_job_interrupted, _, _} = V -> collect(Job, Mon, Down, Res, [V | Acc]);
        {request_job_done, Job, done} = D -> collect(Job, Mon, Down, Res, [D | Acc])
    end.

idx(X, L) -> length(lists:takewhile(fun(Y) -> Y =/= X end, L)).
