%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Actor System Context

-module(beamtalk_subprocess_redaction_tests).
-moduledoc """
What a `writeLine:` writes never reaches a crash report or `sys:get_status`
(BT-6730): callers send secrets that way. Both subprocess servers are crashed
while a write is waiting.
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
                        {"last message is a writeLine:", fun last_message_redacted/1},
                        {"crash with writeLine: queued", fun crash_with_write_queued/1},
                        {"get_status log", fun status_log/1}
                    ]
                ]};
        {win32, _} ->
            []
    end.

%% A child that takes its input and prints nothing: an echo would be output,
%% which `Subprocess` keeps in its state until it is read.
start_sink(Module) ->
    Base = #{executable => <<"/bin/sh">>, args => [<<"-c">>, <<"exec cat >/dev/null">>]},
    %% `notify` is `ReactiveSubprocess`'s alone; `Subprocess` refuses it.
    Config =
        case Module of
            beamtalk_subprocess ->
                Base;
            beamtalk_reactive_subprocess ->
                Base#{
                    notify => #beamtalk_object{class = 'Actor', class_mod = none, pid = self()}
                }
        end,
    {ok, Pid} = Module:start(Config),
    Pid.

write(Pid) ->
    spawn(fun() ->
        %% The server dies under the call, so the caller's exit is expected.
        try
            gen_server:call(Pid, {'writeLine:', [<<?SECRET>>]})
        catch
            exit:_ -> ok
        end
    end).

%% When the write itself crashes the server it is the report's last message.
%% Nothing public makes a write crash, so this is the callback gen_server calls.
last_message_redacted(Module) ->
    Status = Module:format_status(#{
        message => {'writeLine:', [<<?SECRET>>]}, state => #{}, log => []
    }),
    ?assertMatch(#{message := {'writeLine:', <<"[redacted]">>}}, Status).

%% The server crashes on something else while the write waits in its mailbox.
crash_with_write_queued(Module) ->
    Capture = beamtalk_test_log:start_capture(error),
    Pid = start_sink(Module),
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
    Pid = start_sink(Module),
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
