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
- where the test and the file server were, in samples of the whole test: what one look at its end
  shows may have started just then,
- the stack of each process that runs, has messages waiting or is inside Beamtalk's own code. Those
  with the same stack are one entry,
- how long the disk takes now, which every process of the node waits for that has a file.

It changes nothing about the test and its time limit.
""".

-export([watch/2, report/2, disk/0]).

-define(MAX_PROCESSES, 40).
-define(MAX_FRAMES, 8).
-define(SAMPLE_MS, 50).
-define(MAX_PLACES, 12).

-type phases() :: [{atom(), integer()}].
%% How often a process was seen at a place.
-type places() :: #{{test | file_server, string()} => pos_integer()}.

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
        case phases(Ref, {Test, Mon}, Start + Ms, [], #{}) of
            done ->
                ok;
            {Phases, Places} ->
                {CpuNow, _} = statistics(runtime),
                io:format(user, "~ts", [
                    report(Test, #{
                        phases => Phases, cpu => CpuNow - Cpu, start => Start, places => Places
                    })
                ]),
                %% By itself and last: a disk that is stuck must not hold back the stacks.
                io:format(user, "~ts--- end of the slow test's report~n", [disk()])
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
-spec phases(reference(), {pid(), reference()}, integer(), phases(), places()) ->
    done | {phases(), places()}.
phases(Ref, {Test, Mon} = Watched, Deadline, Phases, Places) ->
    receive
        {Ref, done} -> done;
        {'DOWN', Mon, process, _, _} -> done;
        {Ref, Name, At} -> phases(Ref, Watched, Deadline, [{Name, At} | Phases], Places)
    after min(?SAMPLE_MS, max(0, Deadline - now_ms())) ->
        Seen = lists:foldl(
            fun(Place, Acc) -> maps:update_with(Place, fun(N) -> N + 1 end, 1, Acc) end,
            Places,
            [{test, place(Test)}, {file_server, place(whereis(file_server_2))}]
        ),
        case now_ms() >= Deadline of
            true -> {Phases, Seen};
            false -> phases(Ref, Watched, Deadline, Phases, Seen)
        end
    end.

%% The innermost call of a process, and the innermost of Beamtalk's own code.
-spec place(pid() | undefined) -> string().
place(Pid) ->
    case is_pid(Pid) andalso erlang:process_info(Pid, current_stacktrace) of
        {current_stacktrace, [Top | _] = Stack} ->
            Own = [F || {M, _, _, _} = F <- Stack, is_beamtalk(M)],
            Shown = lists:uniq([Top | lists:sublist(Own, 1)]),
            lists:flatten(lists:join(" in ", [frame(F) || F <- Shown]));
        _ ->
            "gone"
    end.

-doc "The report on the process `Test`, as `watch/2` writes it, without the time of the disk.".
-spec report(pid(), #{
    phases := phases(), cpu := integer(), start := integer(), places := places()
}) -> iolist().
report(Test, #{phases := Phases, cpu := Cpu, start := Start, places := Places}) ->
    Now = now_ms(),
    %% The test first, then what runs or has messages waiting. A node that ran other suites has
    %% many idle processes at one place, and no order says which of all is new: a node that made
    %% many uses their numbers again.
    Busy = lists:sort([
        {{not lists:member(Test, Pids), is_idle(Info), length(Pids)}, Pids, Info}
     || Info := Pids <- maps:groups_from_list(
            fun({_, Info}) -> Info end,
            fun({P, _}) -> P end,
            [{P, Info} || P <- processes(), P =/= self(), Info <- busy(P, P =:= Test)]
        )
    ]),
    [
        io_lib:format("~n--- slow test ~tp: ~b ms so far, ~b ms of CPU time in the node~n", [
            Test, Now - Start, Cpu
        ]),
        io_lib:format("run queues: ~w, processes: ~b~n", [
            statistics(run_queue_lengths), length(processes())
        ]),
        [io_lib:format("~ts: ~b ms~n", [Name, Took]) || {Name, Took} <- durations(Phases, Now)],
        [
            io_lib:format("~b times ~tp at ~ts~n", [N, Who, Place])
         || {N, {Who, Place}} <- lists:sublist(
                lists:reverse(lists:sort([{N, Key} || Key := N <- Places])), ?MAX_PLACES
            )
        ],
        [describe(Pids, Info) || {_, Pids, Info} <- lists:sublist(Busy, ?MAX_PROCESSES)],
        [
            io_lib:format("... and ~b more places~n", [length(Busy) - ?MAX_PROCESSES])
         || length(Busy) > ?MAX_PROCESSES
        ]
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

-doc """
How long it takes to look at a file and to write one that is on the disk when it returns. Not by
the file server, which may be what is stuck.
""".
-spec disk() -> iolist().
disk() ->
    Path = filename:join(beamtalk_test_fs:base_dir(), "bt_stall_" ++ beamtalk_test_unique:id()),
    {Write, Written} = timer:tc(fun() ->
        maybe
            {ok, File} ?= file:open(Path, [write, raw]),
            ok ?= file:write(File, <<"stall">>),
            ok ?= file:sync(File),
            file:close(File)
        end
    end),
    {Look, _} = timer:tc(fun() -> file:read_file_info(Path, [raw]) end),
    _ = file:delete(Path, [raw]),
    io_lib:format("disk: ~b ms to look at a file, ~b ms to write one and sync it (~tp)~n", [
        Look div 1000, Write div 1000, Written
    ]).

-spec describe([pid()], [{atom(), term()}]) -> iolist().
describe([Pid | Others], [{_, Name}, {_, Status}, {_, Queued}, {_, Stack}]) ->
    [
        io_lib:format("~tp ~tp ~tp, ~b queued", [Pid, Name, Status, Queued]),
        [io_lib:format(", and ~b more like it", [length(Others)]) || Others =/= []],
        "\n",
        [["    ", frame(Frame), "\n"] || Frame <- lists:sublist(Stack, ?MAX_FRAMES)]
    ].

-spec frame({module(), atom(), arity() | [term()], [term()]}) -> iolist().
frame({M, F, Args, Where}) ->
    Arity =
        case is_list(Args) of
            true -> length(Args);
            false -> Args
        end,
    io_lib:format("~tp:~tp/~b line ~tp", [M, F, Arity, proplists:get_value(line, Where)]).

-spec now_ms() -> integer().
now_ms() ->
    erlang:monotonic_time(millisecond).
