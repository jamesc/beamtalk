#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%
%% ADR 0157 A2 gate (BT-5929), audit half: can an edit be issued from inside a
%% class process (a process-bound selector body such as `class new`), and what
%% happens today (after BT-5923) when it is? Boots the same workspace as
%% edit_bench.escript and evals each case with a 40 s limit.
-mode(compile).

main(_) ->
    Home = filename:join(os:getenv("BENCH_TMP", "/tmp"), "reentrancy_home_" ++ integer_to_list(erlang:unique_integer([positive]))),
    ok = filelib:ensure_path(Home),
    os:putenv("HOME", Home),
    {ok, _} = application:ensure_all_started(compiler),
    {ok, _} = application:ensure_all_started(beamtalk_runtime),
    {ok, _} = application:ensure_all_started(cowboy),
    {ok, _} = application:ensure_all_started(beamtalk_stdlib),
    catch beamtalk_stdlib:init(),
    timer:sleep(500),
    {ok, _} = beamtalk_workspace_sup:start_link(#{workspace_id => <<"probe">>, project_path => list_to_binary(Home),
        mode => workspace, tcp_port => 0, start_compiler => true}),
    timer:sleep(500),
    [def("Value subclass: " ++ N ++ "\n  v => 1") || N <- ["ProbeSelf", "ProbeOther", "ProbeVictim", "ProbeControl"]],
    %% A fun run by `sys:replace_state/3` executes INSIDE the class gen_server,
    %% the context a process-bound selector body (`new`, `spawn`, ...) runs in.
    [case_run(N, Cls, Fun) || {N, Cls, Fun} <- [
        {"control: no edit from the class process", 'ProbeControl', fun() -> ok end},
        {"class process edits ANOTHER class (removeFromSystem)", 'ProbeOther',
            fun() -> beamtalk_behaviour_intrinsics:classRemoveFromSystemByName('ProbeVictim') end},
        {"class process edits ITS OWN class (removeFromSystem)", 'ProbeSelf',
            fun() -> beamtalk_behaviour_intrinsics:classRemoveFromSystemByName('ProbeSelf') end}]],
    file:del_dir_r(Home),
    halt(0).

def(Src) ->
    {ok, _, _, _, _} = beamtalk_repl_eval:do_eval(Src, beamtalk_repl_state:new(undefined, 0)).

case_run(Name, Cls, Fun) ->
    ClassPid = beamtalk_class_registry:whereis_class(Cls),
    Self = self(),
    T0 = erlang:monotonic_time(millisecond),
    {Pid, Ref} = spawn_monitor(fun() ->
        Self ! {res, catch sys:replace_state(ClassPid, fun(St) -> Fun(), St end, 40000)}
    end),
    R = receive
        {res, V} -> V;
        {'DOWN', Ref, _, _, Why} -> {down, Why}
    after 45000 -> exit(Pid, kill), timeout
    end,
    io:format("~-56s ~6w ms  ~P~n", [Name, erlang:monotonic_time(millisecond) - T0, R, 10]).
