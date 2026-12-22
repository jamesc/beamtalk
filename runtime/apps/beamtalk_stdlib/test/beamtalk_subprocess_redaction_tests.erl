%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Actor System Context

-module(beamtalk_subprocess_redaction_tests).
-moduledoc """
What a `writeLine:` writes never reaches a crash report or `sys:get_status`
(BT-6730): callers send secrets that way. Both subprocess servers are crashed
during a write, once inside it and once with it still queued.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-define(SECRET, "s3cret-token-6730").

redaction_test_() ->
    case os:type() of
        {unix, _} ->
            {setup,
                fun() ->
                    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime)
                end,
                [
                    {atom_to_list(Module) ++ " " ++ Name, fun() -> Test(Module) end}
                 || Module <- [beamtalk_subprocess, beamtalk_reactive_subprocess],
                    {Name, Test} <- [
                        {"crash inside writeLine:", fun crash_inside_write/1},
                        {"crash with writeLine: queued", fun crash_with_write_queued/1},
                        {"get_status log", fun status_log/1}
                    ]
                ]};
        {win32, _} ->
            []
    end.

start_cat(Module) ->
    Notify = #beamtalk_object{class = 'Actor', class_mod = none, pid = self()},
    {ok, Pid} = Module:start(#{executable => <<"/bin/cat">>, args => [], notify => Notify}),
    Pid.

write(Pid) ->
    spawn(fun() ->
        catch gen_server:call(Pid, {'writeLine:', [<<?SECRET>>]})
    end).

%% The write itself crashes the server: it is the report's last message.
crash_inside_write(Module) ->
    Capture = beamtalk_test_log:start_capture(error),
    Pid = start_cat(Module),
    MRef = monitor(process, Pid),
    try
        %% White-box: a broken waiter queue makes the write crash once sent.
        sys:replace_state(Pid, fun(State) -> State#{stdin_waiters => broken} end),
        write(Pid),
        ?awaitMessage({'DOWN', MRef, process, Pid, _}),
        assert_redacted(Pid)
    after
        beamtalk_test_log:stop_capture(Capture)
    end.

%% The server crashes on something else while the write waits in its mailbox.
crash_with_write_queued(Module) ->
    Capture = beamtalk_test_log:start_capture(error),
    Pid = start_cat(Module),
    MRef = monitor(process, Pid),
    try
        %% White-box: the port, to send the server a packet that crashes it.
        #{port := Port} = sys:get_state(Pid),
        true = erlang:suspend_process(Pid),
        Pid ! {Port, {data, <<"not a term">>}},
        Caller = write(Pid),
        beamtalk_test_wait:until(fun() ->
            {message_queue_len, Length} = process_info(Pid, message_queue_len),
            Length >= 2
        end),
        true = erlang:resume_process(Pid),
        ?awaitMessage({'DOWN', MRef, process, Pid, _}),
        assert_redacted(Pid),
        exit(Caller, kill)
    after
        beamtalk_test_log:stop_capture(Capture)
    end.

status_log(Module) ->
    Pid = start_cat(Module),
    try
        ok = sys:log(Pid, true),
        ?assertEqual(nil, gen_server:call(Pid, {'writeLine:', [<<?SECRET>>]})),
        {status, Pid, _, [_, _, _, _, Formatted]} = sys:get_status(Pid),
        Data = [Item || {data, Item} <- Formatted],
        ?assertNotEqual(nomatch, string:find(print(Data), "writeLine:")),
        ?assertEqual(nomatch, string:find(print(Data), ?SECRET))
    after
        gen_server:stop(Pid)
    end.

%% Both crash reports OTP writes: gen_server's and proc_lib's.
assert_redacted(Pid) ->
    Terminate = await_report(fun
        (#{label := {gen_server, terminate}, name := Name}) -> Name =:= Pid;
        (_) -> false
    end),
    ProcLib = await_report(fun
        (#{label := {proc_lib, crash}, report := [Info, _]}) ->
            proplists:get_value(pid, Info) =:= Pid;
        (_) ->
            false
    end),
    Text = print([Terminate, ProcLib]),
    ?assertNotEqual(nomatch, string:find(Text, "writeLine:")),
    ?assertEqual(nomatch, string:find(Text, ?SECRET)).

await_report(Matches) ->
    Event = fun
        (#{msg := {report, Report}}) -> Matches(Report);
        (_) -> false
    end,
    case beamtalk_test_log:await(Event, 5000) of
        {ok, #{msg := {report, Report}}} -> Report;
        timeout -> error(no_report)
    end.

%% Unlimited width, so the secret cannot be split across lines.
print(Term) ->
    lists:flatten(io_lib:format("~100000p", [Term])).
