%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_open_port).

%%% **DDD Context:** Actor System Context

-moduledoc """
The options a function under test opens its ports with.

On Windows a port with `exit_status` can end before its output has been read
(BT-7118), which no test on another platform can observe. The options can be
checked everywhere.
""".

-export([lossy/1]).

-doc """
Run `Fun` in a process of its own and answer `{Result, Lossy}`, where `Lossy`
holds the options of each port that it or a process it started opened with
`exit_status` and without `{packet, _}`.
""".
-spec lossy(fun(() -> T)) -> {T, [[term()]]}.
lossy(Fun) ->
    Session = trace:session_create(?MODULE, self(), []),
    try
        _ = code:ensure_loaded(erlang),
        1 = trace:function(Session, {erlang, open_port, 2}, true, []),
        Self = self(),
        {Pid, MRef} = spawn_monitor(fun() ->
            receive
                run -> Self ! {self(), Fun()}
            end
        end),
        1 = trace:process(Session, Pid, true, [call, set_on_spawn]),
        Pid ! run,
        receive
            {Pid, Result} ->
                erlang:demonitor(MRef, [flush]),
                Delivered = trace:delivered(Session, all),
                {Result, opened(Delivered, [])};
            {'DOWN', MRef, process, Pid, Reason} ->
                error(Reason)
        end
    after
        trace:session_destroy(Session)
    end.

-spec opened(reference(), [[term()]]) -> [[term()]].
opened(Delivered, Acc) ->
    receive
        {trace, _, call, {erlang, open_port, [_Name, Options]}} ->
            case
                lists:member(exit_status, Options) andalso not lists:keymember(packet, 1, Options)
            of
                true -> opened(Delivered, [Options | Acc]);
                false -> opened(Delivered, Acc)
            end;
        {trace_delivered, all, Delivered} ->
            lists:reverse(Acc)
    end.
