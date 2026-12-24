%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_project_load_wait_tests).

-moduledoc """
BT-6801: a project load waits once, for all its modules together, for processes
that still run old code, and names each process it ends.

The loads run on the edit executor, as in a workspace, so each class is loaded in
a process of its own.
""".

-include_lib("eunit/include/eunit.hrl").

%% Called from the classes of the project.
-export([await/1]).

-define(CLASSES, 10).
%% One wait is half a second. Eleven modules that each wait take over 5 seconds.
-define(FEW_WAITS_MS, 2500).

project_load_test_() ->
    [
        {Name,
            {setup, fun() -> setup(Kind) end, fun cleanup/1, fun(Project) ->
                {timeout, 60, fun() -> waits_once_and_names_everyone(Project) end}
            end}}
     || {Name, Kind} <- [{"without a session", stateless}, {"in a session", session}]
    ].

%% A stuck process in the old code of each class and of the native module: all are
%% ended after one wait. One more process, in the class that is loaded last, leaves
%% its old code during that wait and survives.
waits_once_and_names_everyone(Project) ->
    ok = load(Project, 1),
    Native = start_waiting(fun(Test) -> bt6801_native:wait(Test) end),
    Stuck = [start_waiting_in(N) || N <- lists:seq(1, ?CLASSES)],
    {LeavingPid, LeavingMon} = start_waiting_in(?CLASSES),
    %% Nobody runs older code yet, so this load does not wait.
    {QuickMs, []} = timed_load(Project, 2),
    _ = erlang:send_after(200, LeavingPid, {release, 41}),
    {Ms, Warnings} = timed_load(Project, 3),
    ?assert(Ms - QuickMs < ?FEW_WAITS_MS, {Ms, QuickMs}),
    receive
        {'DOWN', LeavingMon, process, LeavingPid, Reason} -> ?assertEqual({answered, 42}, Reason)
    end,
    lists:foreach(
        fun({Pid, Mon}) ->
            receive
                {'DOWN', Mon, process, Pid, Why} -> ?assertEqual(killed, Why)
            end
        end,
        [Native | Stuck]
    ),
    ?assertEqual(?CLASSES + 1, length(Warnings)),
    {NativePid, _} = Native,
    lists:foreach(
        fun({Name, Pid}) ->
            Start = iolist_to_binary(["Loading ", Name, " ended 1 process(es) "]),
            ?assertMatch(
                [_],
                [
                    W
                 || W <- Warnings,
                    string:prefix(W, Start) =/= nomatch,
                    string:find(W, pid_to_list(Pid)) =/= nomatch
                ],
                {Name, Warnings}
            )
        end,
        [
            {"bt6801_native", NativePid}
            | [{class_name(N), Pid} || {N, {Pid, _}} <- lists:enumerate(Stuck)]
        ]
    ).

%% A native module writes no class row, so the load itself moves the code mark
%% (`Beamtalk codeMark`, BT-6758).
native_module_load_moves_the_code_mark_test() ->
    {Mod, Binary} = native_module(bt6758_native, 1),
    Mark = beamtalk_class_derived_cache:generation(),
    try
        {module, Mod} = beamtalk_repl_loader_support:load_module_binary(Mod, "", Binary),
        ?assertNotEqual(Mark, beamtalk_class_derived_cache:generation()),
        %% A failed load may have ended processes already.
        Before = beamtalk_class_derived_cache:generation(),
        {error, _} = beamtalk_repl_loader_support:load_module_binary(Mod, "", <<"not a beam">>),
        ?assertNotEqual(Before, beamtalk_class_derived_cache:generation())
    after
        beamtalk_test_module:unload(Mod)
    end.

%% A module loaded twice by one project load: the processes in the code its first
%% load replaced get their time from that load on, even when the shared wait is over.
module_loaded_again_gets_a_wait_of_its_own_test() ->
    {Stuck, StuckBinary} = native_module(bt6801_again_stuck, 1),
    {Mod, Binary} = native_module(bt6801_again, 1),
    Wait = beamtalk_repl_loader_support:new_load_wait(),
    Load = fun(Module, Beam) ->
        beamtalk_refactor_support:collect_changelog_warnings(fun() ->
            beamtalk_repl_loader_support:with_load_wait(Wait, fun() ->
                beamtalk_repl_loader_support:load_module_binary(Module, "", Beam)
            end)
        end)
    end,
    try
        ok = beamtalk_test_module:load_binary(Stuck, StuckBinary),
        ok = beamtalk_test_module:load_binary(Mod, Binary),
        {StuckPid, StuckMon} = start_waiting(fun Stuck:wait/1),
        {Pid, Mon} = start_waiting(fun Mod:wait/1),
        ok = beamtalk_test_module:load_binary(Stuck, StuckBinary),
        %% Uses up the shared wait.
        {{module, Stuck}, [_]} = Load(Stuck, StuckBinary),
        receive
            {'DOWN', StuckMon, process, StuckPid, killed} -> ok
        end,
        ?assertEqual({{module, Mod}, []}, Load(Mod, Binary)),
        ?assert(erlang:check_process_code(Pid, Mod)),
        _ = erlang:send_after(100, Pid, {release, 41}),
        ?assertEqual({{module, Mod}, []}, Load(Mod, Binary)),
        receive
            {'DOWN', Mon, process, Pid, Reason} -> ?assertEqual({answered, 42}, Reason)
        end
    after
        ok = beamtalk_repl_loader_support:end_load_wait(Wait),
        beamtalk_test_module:unload(Stuck),
        beamtalk_test_module:unload(Mod)
    end.

%%% Helpers

setup(Kind) ->
    ok = beamtalk_test_recheck_fixtures:setup(fixture_opts()),
    stop_executor(),
    {ok, _} = beamtalk_workspace_install_job_sup:start_link(),
    {ok, _} = beamtalk_workspace_edit_executor:start_link(),
    Dir = filename:absname(beamtalk_test_fs:tmp_dir("bt6801")),
    ok = filelib:ensure_path(filename:join(Dir, "src")),
    ok = filelib:ensure_path(filename:join(Dir, "native")),
    ok = file:write_file(
        filename:join(Dir, "beamtalk.toml"), "[package]\nname = \"bt6801\"\nversion = \"0.1.0\"\n"
    ),
    Session =
        case Kind of
            stateless ->
                undefined;
            session ->
                {ok, Pid} = beamtalk_repl_shell:start_link(<<"bt6801-session">>),
                Pid
        end,
    {Dir, Session}.

cleanup({Dir, Session}) ->
    case Session of
        undefined -> ok;
        _ -> beamtalk_repl_shell:stop(Session)
    end,
    stop_executor(),
    lists:foreach(
        fun(N) ->
            Name = list_to_atom(class_name(N)),
            Module = class_module(Name),
            beamtalk_test_class:stop(Name),
            beamtalk_test_module:unload(Module)
        end,
        lists:seq(1, ?CLASSES)
    ),
    beamtalk_test_module:unload(bt6801_native),
    beamtalk_test_recheck_fixtures:teardown(fixture_opts()),
    beamtalk_test_fs:rm_rf(Dir).

fixture_opts() ->
    #{workspace_id => <<"project_load_wait_test_ws">>}.

stop_executor() ->
    beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_install_job_sup).

load(Project, Version) ->
    {_, []} = timed_load(Project, Version),
    ok.

%% Write every module as `Version` and load the project: how long the load took,
%% and its warnings.
timed_load({Dir, Session}, Version) ->
    lists:foreach(
        fun(N) ->
            ok = file:write_file(
                filename:join([Dir, "src", class_name(N) ++ ".bt"]), class_source(N, Version)
            )
        end,
        lists:seq(1, ?CLASSES)
    ),
    ok = file:write_file(
        filename:join([Dir, "native", "bt6801_native.erl"]), native_source(bt6801_native, Version)
    ),
    Start = erlang:monotonic_time(millisecond),
    {load_project, Classes, Errors, _, Warnings} = beamtalk_repl_ops_load:handle_term(
        <<"load-project">>,
        #{<<"path">> => list_to_binary(Dir), <<"force">> => true},
        undefined,
        Session
    ),
    Ms = erlang:monotonic_time(millisecond) - Start,
    ?assertEqual([], Errors),
    ?assertEqual(?CLASSES, length(Classes)),
    {Ms, Warnings}.

class_name(N) -> "Bt6801Waiter" ++ integer_to_list(N).

class_module(Name) ->
    {ok, Module} = beamtalk_class_metadata:lookup_module(Name),
    Module.

%% The `+ 1` keeps the method on the stack of the process that waits in it.
class_source(N, Version) ->
    io_lib:format(
        "Object subclass: ~s\n\n"
        "  class wait: test => (Erlang ~s await: test) + 1\n\n"
        "  class version => ~b\n",
        [class_name(N), ?MODULE, Version]
    ).

native_source(Module, Version) ->
    io_lib:format(
        "-module(~s).\n-export([wait/1, version/0]).\nversion() -> ~b.\n"
        "wait(Test) -> ~s:await(Test) + 1.\n",
        [Module, Version, ?MODULE]
    ).

native_module(Module, Version) ->
    beamtalk_test_module:compile(lists:flatten(native_source(Module, Version))).

start_waiting_in(N) ->
    Name = list_to_atom(class_name(N)),
    Class = beamtalk_class_object:new(Name),
    start_waiting(fun(Test) -> beamtalk_message_dispatch:send(Class, 'wait:', [Test]) end).

%% A process that waits in `await/1` below `Wait` and exits with what `Wait` answers.
start_waiting(Wait) ->
    Test = self(),
    {Pid, Mon} = spawn_monitor(fun() -> exit({answered, Wait(Test)}) end),
    receive
        {waiting, Pid} -> {Pid, Mon};
        {'DOWN', Mon, process, Pid, Reason} -> error({not_waiting, Reason})
    end.

await(Test) ->
    Test ! {waiting, self()},
    receive
        {release, Answer} -> Answer
    end.
