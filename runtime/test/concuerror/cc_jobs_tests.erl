%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
-module(cc_jobs_tests).
-export([interrupt_vs_finish/0]).

%% Owner (this process), job, interrupter: the job finishing while an
%% interrupt for it arrives. Invariants: the owner always sees the job's DOWN;
%% a `request_job_interrupted` verdict is queued before that DOWN.
interrupt_vs_finish() ->
    ets:new(cc_pg, [public, named_table, bag]),
    Session = self(),
    {ok, Job, Mon} = beamtalk_repl_jobs:start(Session, id1, fun() -> done end),
    true = ets:insert(cc_pg, {{parent, Job}, self()}),
    Me = self(),
    spawn(fun() -> R = beamtalk_repl_jobs:interrupt(Session, id1), Me ! {interrupt_result, R} end),
    Msgs = collect(Job, Mon, false, false, []),
    %% The documented ordering: an interrupt verdict is queued before the DOWN.
    case [M || M = {request_job_interrupted, _, _} <- Msgs] of
        [] -> ok;
        [V] -> true = idx(V, Msgs) < idx({down, Job}, Msgs)
    end,
    ok.

%% Messages in arrival order until the DOWN and the interrupter's result are both in.
collect(_Job, _Mon, true, true, Acc) -> lists:reverse(Acc);
collect(Job, Mon, Down, Res, Acc) ->
    receive
        {'DOWN', Mon, process, Job, _} -> collect(Job, Mon, true, Res, [{down, Job} | Acc]);
        {interrupt_result, ok} -> collect(Job, Mon, Down, true, Acc);
        {interrupt_result, not_found} -> collect(Job, Mon, Down, true, Acc);
        {request_job_interrupted, _, _} = V -> collect(Job, Mon, Down, Res, [V | Acc]);
        {request_job_done, Job, done} = D -> collect(Job, Mon, Down, Res, [D | Acc])
    end.

idx(X, L) -> length(lists:takewhile(fun(Y) -> Y =/= X end, L)).
