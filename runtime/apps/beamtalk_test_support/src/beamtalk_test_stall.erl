%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_stall).

%%% **DDD Context:** Runtime Context (test support)

-moduledoc """
Say what a slow test waits for, before EUnit ends it (BT-7468).

EUnit names only the call the test process was in when its time was up. If that is a call to
another process, the cause is in that one, and it is gone by the time anybody looks. `watch/2`
runs a test and, if it takes too long, writes this to `user`, and so to the node's log:

- how long each part of the test took (`Phase(Name)` starts a part),
- how much CPU time the node got meanwhile, and its run queues, which tell a wait from a busy machine,
- the stack of each process that runs, has messages waiting or is inside Beamtalk's own code.

It changes nothing about the test and its time limit.
""".

-export([watch/2, report/2]).

-define(MAX_PROCESSES, 40).
-define(MAX_FRAMES, 8).

-type phases() :: [{atom(), integer()}].

-doc """
Run `Fun(Phase)`, and write a report once it has taken `Ms`. `Phase(Name)` says that the part
`Name` starts. Answers what `Fun` answers.
""".
-spec watch(pos_integer(), fun((fun((atom()) -> ok)) -> Result)) -> Result.
watch(Ms, Fun) ->
    Test = self(),
    Ref = make_ref(),
    Start = now_ms(),
    {Cpu, _} = statistics(runtime),
    Watcher = spawn(fun() ->
        Mon = erlang:monitor(process, Test),
        case phases(Ref, Mon, Start + Ms, []) of
            done ->
                ok;
            Phases ->
                {CpuNow, _} = statistics(runtime),
                io:format(user, "~ts", [
                    report(Test, #{phases => Phases, cpu => CpuNow - Cpu, start => Start})
                ])
        end
    end),
    try
        Fun(fun(Name) ->
            Watcher ! {Ref, Name, now_ms()},
            ok
        end)
    after
        Watcher ! {Ref, done}
    end.

%% The parts so far, the latest first, or `done` if the test ended in time.
-spec phases(reference(), reference(), integer(), phases()) -> done | phases().
phases(Ref, Mon, Deadline, Phases) ->
    receive
        {Ref, done} -> done;
        {'DOWN', Mon, process, _, _} -> done;
        {Ref, Name, At} -> phases(Ref, Mon, Deadline, [{Name, At} | Phases])
    after max(0, Deadline - now_ms()) -> Phases
    end.

-doc "The report on the process `Test`, as `watch/2` writes it.".
-spec report(pid(), #{phases := phases(), cpu := integer(), start := integer()}) -> iolist().
report(Test, #{phases := Phases, cpu := Cpu, start := Start}) ->
    Now = now_ms(),
    %% The test first, then what runs or has messages waiting, then the latest: what the test
    %% started. A node that ran other suites has many idle servers.
    Busy = lists:sort([
        {{P =/= Test, is_idle(Info), -Nr}, P, Info}
     || {Nr, P} <- lists:enumerate(processes()), P =/= self(), Info <- busy(P, P =:= Test)
    ]),
    [
        io_lib:format("~n--- slow test ~tp: ~b ms so far, ~b ms of CPU time in the node~n", [
            Test, Now - Start, Cpu
        ]),
        io_lib:format("run queues: ~w, processes: ~b~n", [
            statistics(run_queue_lengths), length(processes())
        ]),
        [io_lib:format("~ts: ~b ms~n", [Name, Took]) || {Name, Took} <- durations(Phases, Now)],
        [describe(P, Info) || {_, P, Info} <- lists:sublist(Busy, ?MAX_PROCESSES)],
        [
            io_lib:format("... and ~b more~n", [length(Busy) - ?MAX_PROCESSES])
         || length(Busy) > ?MAX_PROCESSES
        ],
        "--- end of the slow test's report\n"
    ].

%% `Phases` is latest first, and its head is still running. Answers them in the order they ran.
-spec durations(phases(), integer()) -> [{atom(), integer()}].
durations(Phases, Now) ->
    {Parts, _} = lists:mapfoldl(fun({Name, At}, End) -> {{Name, End - At}, At} end, Now, Phases),
    lists:reverse(Parts).

-spec busy(pid(), boolean()) -> [[{atom(), term()}]].
busy(Pid, IsTest) ->
    Items = [registered_name, status, message_queue_len, current_stacktrace],
    case erlang:process_info(Pid, Items) of
        undefined ->
            [];
        [_, {_, Status}, {_, Queued}, {_, Stack}] = Info ->
            Works =
                IsTest orelse Status =/= waiting orelse Queued > 0 orelse
                    lists:any(fun({M, _, _, _}) -> is_beamtalk(M) end, Stack),
            [Info || Works]
    end.

-spec is_idle([{atom(), term()}]) -> boolean().
is_idle([_, {_, Status}, {_, Queued}, _]) ->
    Status =:= waiting andalso Queued =:= 0.

-spec is_beamtalk(module()) -> boolean().
is_beamtalk(Module) ->
    lists:prefix("beamtalk", atom_to_list(Module)).

-spec describe(pid(), [{atom(), term()}]) -> iolist().
describe(Pid, [{_, Name}, {_, Status}, {_, Queued}, {_, Stack}]) ->
    [
        io_lib:format("~tp ~tp ~tp, ~b queued~n", [Pid, Name, Status, Queued]),
        [
            io_lib:format("    ~tp:~tp/~b line ~tp~n", [M, F, A, proplists:get_value(line, Where)])
         || {M, F, A, Where} <- lists:sublist(Stack, ?MAX_FRAMES)
        ]
    ].

-spec now_ms() -> integer().
now_ms() ->
    erlang:monotonic_time(millisecond).
