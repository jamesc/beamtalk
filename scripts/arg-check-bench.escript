#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%! +S 1:1
%%
%% ADR 0160 hot-path benchmark (BT-6277): ns/call of the stdlib methods every
%% argument-check PR is held to ("more than 2 % slower on a row is a finding").
%%
%%   just arg-check-bench                         print a markdown table
%%   just arg-check-bench --save base.tsv         also write the figures to base.tsv
%%   just arg-check-bench --baseline base.tsv     add before / after / delta columns
%%   just arg-check-bench --rows 'List `at:`,Set'  only rows whose name contains one of these
%%
%% Method. Each row calls the generated stdlib function directly (for example
%% `bt@stdlib@list:'__method_at:'/2`), the same code `dispatch/3` reaches, from an
%% exported loop. The receiver and every argument are read out of a tuple at
%% a run-time index, so the BEAM type pass cannot prove an argument's type and
%% delete the guard (ADR 0160, "Caveat found in review"). Blocks are variables,
%% never literals. A sample is a batch of calls timed with the monotonic clock
%% in a fresh high-priority process; a few warm-up samples are discarded and the
%% reported figure is the fastest of the rest (noise on a shared machine only
%% adds time; this is timeit's estimator). `ns/call` includes the loop and the
%% opaque-argument read, which are the same before and after a change, so only
%% the delta between two runs is meaningful. The `noise` column is
%% median / best - 1 over the samples of one run: it says how far the machine
%% was from quiet.
%%
%% To measure a change: run this with `--save` on main's codegen, rebuild
%% (`just build-stdlib`) on the branch, run again with `--baseline`.
-mode(compile).
-export([main/1, loop/3]).

-define(SAMPLES, 61).
-define(WARMUP, 5).
%% Target wall time of one sample; the batch size per row is calibrated to it.
-define(TARGET_NS, 40000000).
-define(THRESHOLD_PCT, 2.0).

main(Args) ->
    Opts = parse(Args, #{save => none, baseline => none, rows => all}),
    setup_paths(repo_root()),
    Rows = select(rows(), maps:get(rows, Opts)),
    pin(),
    Results = measure_all(Rows),
    [Loop] = measure_all([{"(empty loop)", fun(T) -> element(1, T) end, {ok}}]),
    Base = case maps:get(baseline, Opts) of
        none -> #{};
        F -> read_tsv(F)
    end,
    print(Results, Loop, Base),
    case maps:get(save, Opts) of
        none -> ok;
        S -> write_tsv(S, Results)
    end.

%% ---------------------------------------------------------------- rows

%% {Name, Fun(OpaqueTuple), OpaqueTuple}. The fun reads its receiver and
%% arguments from the tuple, so they are not known at compile time.
rows() ->
    L = lists:seq(1, 10),
    Arr = beamtalk_array:from_list(L),
    Set = beamtalk_set:from_list(L),
    Interval = beamtalk_interval:from(1, 10, 1),
    Dict = #{a => 1, b => 2, c => 3},
    Id = fun(X) -> X end,
    Add = fun(A, X) -> A + X end,
    Zero = fun() -> 0 end,
    Miss = fun(X) -> X > 100 end,
    [
     {"List `at:`", fun(T) -> 'bt@stdlib@list':'__method_at:'(element(1, T), element(2, T)) end, {L, 5}},
     {"List `take:`", fun(T) -> 'bt@stdlib@list':'__method_take:'(element(1, T), element(2, T)) end, {L, 3}},
     {"List `++`", fun(T) -> 'bt@stdlib@list':'__method_++'(element(1, T), element(2, T)) end, {L, L}},
     {"List `collect:` (var block)", fun(T) -> 'bt@stdlib@list':'__method_collect:'(element(1, T), element(2, T)) end, {L, Id}},
     {"List `do:` (var block)", fun(T) -> 'bt@stdlib@list':'__method_do:'(element(1, T), element(2, T)) end, {L, Id}},
     {"List `inject:into:` (var block)",
      fun(T) -> 'bt@stdlib@list':'__method_inject:into:'(element(1, T), element(2, T), element(3, T)) end, {L, 0, Add}},
     {"List `withAll:`", fun(T) -> 'bt@stdlib@list':'class_withAll:'(element(1, T), element(2, T)) end, {'List class', L}},
     {"List `detect:ifNone:` (no match)",
      fun(T) -> 'bt@stdlib@list':'__method_detect:ifNone:'(element(1, T), element(2, T), element(3, T)) end, {L, Miss, Zero}},
     {"Array `at:`", fun(T) -> 'bt@stdlib@array':'__method_at:'(element(1, T), element(2, T)) end, {Arr, 5}},
     {"`detect:ifNone:` (Array, no match)",
      fun(T) -> 'bt@stdlib@collection':'__method_detect:ifNone:'(element(1, T), element(2, T), element(3, T)) end, {Arr, Miss, Zero}},
     {"Interval `collect:`", fun(T) -> 'bt@stdlib@interval':'__method_collect:'(element(1, T), element(2, T)) end, {Interval, Id}},
     {"Set `union:`", fun(T) -> 'bt@stdlib@set':'__method_union:'(element(1, T), element(2, T)) end, {Set, Set}},
     {"Dictionary `at:`", fun(T) -> 'bt@stdlib@dictionary':'__method_at:'(element(1, T), element(2, T)) end, {Dict, a}},
     {"Dictionary `at:put:`",
      fun(T) -> 'bt@stdlib@dictionary':'__method_at:put:'(element(1, T), element(2, T), element(3, T)) end, {Dict, z, 1}},
     {"Dictionary `at:ifAbsent:` (var block)",
      fun(T) -> 'bt@stdlib@dictionary':'__method_at:ifAbsent:'(element(1, T), element(2, T), element(3, T)) end, {Dict, z, Zero}},
     {"Dictionary `merge:`", fun(T) -> 'bt@stdlib@dictionary':'__method_merge:'(element(1, T), element(2, T)) end, {Dict, Dict}},
     {"Dictionary `collect:` (var block)",
      fun(T) -> 'bt@stdlib@dictionary':'__method_collect:'(element(1, T), element(2, T)) end, {Dict, Id}},
     {"`true and:` (var block)", fun(T) -> 'bt@stdlib@boolean':'__method_and:'(element(1, T), element(2, T)) end, {true, Zero}},
     {"`false or:` (var block)", fun(T) -> 'bt@stdlib@boolean':'__method_or:'(element(1, T), element(2, T)) end, {false, Zero}},
     {"`true xor:`", fun(T) -> 'bt@stdlib@boolean':'__method_xor:'(element(1, T), element(2, T)) end, {true, false}},
     {"Result `valueOrDo:` (error)",
      fun(T) -> 'bt@stdlib@result':'__method_valueOrDo:'(element(1, T), element(2, T)) end, {beamtalk_result:error(boom), Id}},
     {"Result `map:`", fun(T) -> 'bt@stdlib@result':'__method_map:'(element(1, T), element(2, T)) end, {beamtalk_result:ok(1), Id}}
    ].

%% ---------------------------------------------------------------- measuring

%% Samples are taken round-robin over the rows, not row by row: a slow phase of
%% the machine (a noisy neighbour, a migration) then lands on one sample of every
%% row instead of on every sample of one row, and the fastest sample still finds
%% the quiet moment.
measure_all(Rows) ->
    Cal = [{Name, Fun, Args, calibrate(Fun, Args)} || {Name, Fun, Args} <- Rows],
    Rounds = [[sample(Fun, Args, N) || {_, Fun, Args, N} <- Cal] || _ <- lists:seq(1, ?WARMUP + ?SAMPLES)],
    Kept = lists:nthtail(?WARMUP, Rounds),
    PerRow = transpose(Kept),
    [begin
         Sorted = lists:sort(Col),
         {Name, hd(Sorted), lists:nth((?SAMPLES + 1) div 2, Sorted)}
     end || {{Name, _, _, _}, Col} <- lists:zip(Cal, PerRow)].

transpose([[] | _]) -> [];
transpose(Rows) -> [[hd(R) || R <- Rows] | transpose([tl(R) || R <- Rows])].

%% Pin the VM to one CPU when `taskset` exists: a process that migrates between
%% a quiet and a busy core shows up as a 30-50 % step in one row.
pin() ->
    case os:find_executable("taskset") of
        false -> ok;
        Exe ->
            Cpu = max(0, erlang:system_info(logical_processors_available) - 1),
            _ = os:cmd(Exe ++ " -a -cp " ++ integer_to_list(Cpu) ++ " " ++ os:getpid() ++ " 2>&1"),
            ok
    end.

%% One timed batch of N calls, as ns per call.
sample(Fun, Args, N) ->
    Self = self(),
    Ref = make_ref(),
    {Pid, MRef} = spawn_opt(fun() ->
        erlang:garbage_collect(),
        T0 = erlang:monotonic_time(nanosecond),
        ?MODULE:loop(N, Fun, Args),
        T1 = erlang:monotonic_time(nanosecond),
        Self ! {Ref, (T1 - T0) / N}
    end, [monitor, {priority, high}]),
    receive
        {Ref, Ns} -> erlang:demonitor(MRef, [flush]), Ns;
        {'DOWN', MRef, process, Pid, Reason} -> error({row_crashed, Reason})
    end.

calibrate(Fun, Args) ->
    Probe = 20000,
    Ns = sample(Fun, Args, Probe),
    max(Probe, round(?TARGET_NS / max(Ns, 0.5))).

loop(0, _Fun, _Args) -> ok;
loop(N, Fun, Args) ->
    Fun(Args),
    loop(N - 1, Fun, Args).

%% ---------------------------------------------------------------- output

print(Results, {_, LoopNs, _}, Base) ->
    Commit = string:trim(os:cmd("git rev-parse --short HEAD 2>/dev/null")),
    io:format("<!-- arg-check-bench: commit ~s, OTP ~s, best of ~p samples per row after ~p warm-up -->~n",
              [Commit, erlang:system_info(otp_release), ?SAMPLES, ?WARMUP]),
    case maps:size(Base) of
        0 ->
            io:format("| Row | ns/call | median | noise |~n|---|---:|---:|---:|~n"),
            [io:format("| ~s | ~s | ~s | ~s |~n", [N, f1(Best), f1(Med), noise(Best, Med)])
             || {N, Best, Med} <- Results];
        _ ->
            io:format("| Row | before | after | delta | noise |~n|---|---:|---:|---:|---:|~n"),
            [row_with_base(R, Base) || R <- Results]
    end,
    io:format("~nns/call is the fastest sample (noise on shared hardware only adds time); it includes "
              "the loop and the opaque-argument read (empty loop: ~s ns). noise = median / best - 1. "
              "A row more than ~.1f % slower is a finding (ADR 0160, decision 10).~n",
              [f1(LoopNs), ?THRESHOLD_PCT]).

row_with_base({Name, Best, Med}, Base) ->
    case maps:find(Name, Base) of
        {ok, Before} ->
            D = (Best - Before) / Before * 100,
            Flag = case D > ?THRESHOLD_PCT of true -> " (!)"; false -> "" end,
            io:format("| ~s | ~s | ~s | ~s~s | ~s |~n", [Name, f1(Before), f1(Best), sign(D), Flag, noise(Best, Med)]);
        error ->
            io:format("| ~s | n/a | ~s | n/a | ~s |~n", [Name, f1(Best), noise(Best, Med)])
    end.

noise(Best, Med) -> pct((Med / Best - 1) * 100).
f1(X) -> io_lib:format("~.1f", [X]).
pct(X) -> io_lib:format("~.1f%", [X]).
sign(D) -> io_lib:format("~s~.1f%", [case D >= 0 of true -> "+"; false -> "" end, D]).

write_tsv(File, Results) ->
    Lines = [io_lib:format("~s\t~.3f~n", [N, Best]) || {N, Best, _} <- Results],
    ok = file:write_file(File, Lines),
    io:format(standard_error, "saved ~p rows to ~s~n", [length(Results), File]).

read_tsv(File) ->
    case file:read_file(File) of
        {ok, Bin} ->
            maps:from_list([begin
                [N, V] = string:split(binary_to_list(Line), "\t"),
                {N, list_to_float(V)}
            end || Line <- binary:split(Bin, <<"\n">>, [global, trim_all])]);
        {error, R} ->
            halt_with("cannot read baseline ~s: ~p", [File, R])
    end.

%% ---------------------------------------------------------------- plumbing

parse([], Opts) -> Opts;
parse(["--save", F | T], O) -> parse(T, O#{save := F});
parse(["--baseline", F | T], O) -> parse(T, O#{baseline := F});
parse(["--rows", R | T], O) -> parse(T, O#{rows := string:split(R, ",", all)});
parse(_, _) ->
    halt_with("usage: arg-check-bench [--save FILE] [--baseline FILE] [--rows 'Name,Name']", []).

select(Rows, all) -> Rows;
select(Rows, Names) ->
    Keep = [R || {N, _, _} = R <- Rows, lists:any(fun(S) -> string:find(N, S) =/= nomatch end, Names)],
    case Keep of
        [] -> halt_with("no row matches ~p", [Names]);
        _ -> Keep
    end.

repo_root() ->
    Script = filename:absname(escript:script_name()),
    filename:dirname(filename:dirname(Script)).

setup_paths(Root) ->
    Libs = filelib:wildcard(filename:join([Root, "runtime", "_build", "default", "lib", "*", "ebin"])),
    Stdlib = filename:join([Root, "runtime", "apps", "beamtalk_stdlib", "ebin"]),
    case filelib:is_file(filename:join(Stdlib, "bt@stdlib@list.beam")) andalso Libs =/= [] of
        true -> ok;
        false -> halt_with("the stdlib is not built: run `just build-stdlib` first", [])
    end,
    [code:add_pathz(P) || P <- Libs ++ [Stdlib]],
    {ok, _} = application:ensure_all_started(beamtalk_runtime),
    ok.

halt_with(Fmt, Args) ->
    io:format(standard_error, Fmt ++ "~n", Args),
    halt(2).
