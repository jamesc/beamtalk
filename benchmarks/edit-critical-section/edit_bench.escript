#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%
%% ADR 0157 A2 gate (BT-5929): measure the edit critical section with live
%% actors. Drives the real `save-method` op (`beamtalk_repl_ops:request/3`, the
%% entry LiveView, MCP and the IDE use) against a real `workspace`-mode
%% supervisor, so the class lock, the install job (BT-5923), the compiler port,
%% hot reload, the stored source and the ChangeLog all run as in production.
%% Production code is not modified.
%%
%%   edit_bench.escript run  OutFile [key=value ...]   one VM run, raw samples
%%   edit_bench.escript report OutFile... --        pool runs, print the report
%%
%% Keys for `run`: edits (per world size, default 300), warmup (30),
%% world (comma list of extra synthetic classes, default 0,400,800),
%% actors (live actor instances, default 50), generators (default 4),
%% editors (concurrent editors, default 4), conc_edits (per editor, default 75),
%% trace_edits (default 100), gen_sleep (ms between a generator's sweeps over its
%% actors; 1 = moderate load, 0 = saturated stress, default 1).

-mode(compile).

main(["run", Out | KV]) ->
    run(Out, kv(KV));
main(["report" | Files]) ->
    report(Files);
main(_) ->
    io:format("usage: edit_bench.escript run OutFile [k=v ...] | report OutFile...~n"),
    halt(2).

kv(L) ->
    lists:foldl(
        fun(S, Acc) ->
            [K, V] = string:split(S, "="),
            Acc#{list_to_atom(K) => V}
        end,
        #{},
        L
    ).

geti(K, M, D) -> list_to_integer(maps:get(K, M, integer_to_list(D))).

%%% ------------------------------------------------------------------ boot

boot() ->
    Home = filename:join(os:getenv("BENCH_TMP", "/tmp"), "edit_bench_home_" ++ integer_to_list(erlang:unique_integer([positive]))),
    ok = filelib:ensure_path(Home),
    os:putenv("HOME", Home),
    {ok, _} = application:ensure_all_started(compiler),
    {ok, _} = application:ensure_all_started(beamtalk_runtime),
    {ok, _} = application:ensure_all_started(cowboy),
    {ok, _} = application:ensure_all_started(beamtalk_stdlib),
    catch beamtalk_stdlib:init(),
    timer:sleep(500),
    {ok, _} = beamtalk_workspace_sup:start_link(#{
        workspace_id => <<"edit_bench">>,
        project_path => list_to_binary(Home),
        mode => workspace,
        tcp_port => 0,
        start_compiler => true
    }),
    timer:sleep(500),
    Home.

%%% ------------------------------------------------------------------ world

eval(Code) ->
    {ok, V, _, _, _} = beamtalk_repl_eval:do_eval(Code, beamtalk_repl_state:new(undefined, 0)),
    V.

define(Name, Kind, Body) ->
    Src = iolist_to_binary([Kind, " subclass: ", Name, "\n", Body]),
    eval(binary_to_list(Src)),
    ok = beamtalk_workspace_meta:set_class_source(iolist_to_binary(Name), Src).

define_value(Name) -> define(Name, "Value", "  v => 1").
define_actor(Name) -> define(Name, "Actor", "  state: n :: Integer = 0\n  tick => self.n := self.n + 1\n  work => 1").

grow_world(From, To) ->
    [define_value("BenchV" ++ integer_to_list(I)) || I <- lists:seq(From + 1, To)],
    ok.

loaded_classes() -> length(beamtalk_runtime_api:all_class_names()).

spawn_actors(Class, N) ->
    [eval(Class ++ " spawn") || _ <- lists:seq(1, N)].

%% Live load: each generator keeps sending to its share of the actors for the
%% whole run. Counts replies and failures so a hot reload that breaks an actor
%% shows up as a number.
start_generators(Actors, G, SleepMs) ->
    Parent = self(),
    Shares = split(Actors, G),
    [spawn_link(fun() -> gen_loop(Parent, S, SleepMs, 0, 0) end) || S <- Shares].

split(L, G) ->
    [[X || {I, X} <- lists:zip(lists:seq(0, length(L) - 1), L), I rem G =:= K] || K <- lists:seq(0, G - 1)].

gen_loop(Parent, Actors, Sleep, Ok, Err) ->
    receive
        {stop, From} -> From ! {gen_done, Ok, Err}
    after 0 ->
        {Ok2, Err2} = lists:foldl(
            fun(A, {O, E}) ->
                try beamtalk_message_dispatch:send(A, tick, []) of
                    _ -> {O + 1, E}
                catch
                    _:_ -> {O, E + 1}
                end
            end,
            {Ok, Err},
            Actors
        ),
        Sleep > 0 andalso timer:sleep(Sleep),
        gen_loop(Parent, Actors, Sleep, Ok2, Err2)
    end.

stop_generators(Gens) ->
    [G ! {stop, self()} || G <- Gens],
    lists:foldl(
        fun(_, {O, E}) ->
            receive
                {gen_done, O1, E1} -> {O + O1, E + E1}
            after 10000 -> {O, E}
            end
        end,
        {0, 0},
        Gens
    ).

%%% ------------------------------------------------------------------ edits

now_us() -> erlang:monotonic_time(microsecond).

save(Class, N) ->
    T0 = now_us(),
    R = beamtalk_repl_ops:request(
        <<"save-method">>,
        #{
            <<"class">> => list_to_binary(Class),
            <<"selector">> => <<"work">>,
            <<"source">> => integer_to_binary(N)
        },
        self()
    ),
    T1 = now_us(),
    case R of
        {value, _} -> ok;
        Other -> error({save_failed, Other})
    end,
    T1 - T0.

edits(Class, N, Warm) ->
    [save(Class, I) || I <- lists:seq(1, Warm)],
    [save(Class, Warm + I) || I <- lists:seq(1, N)].

%% N edits per editor, `Mode` = per_class (today's locks) | serial (a bench-side
%% mutex around the whole request: emulates one global writer).
concurrent(Classes, N, Mode, ThinkMs) ->
    Mutex = spawn_link(fun mutex_loop/0),
    Parent = self(),
    Pids = [
        spawn_link(fun() ->
            Lat = [
                begin
                    timer:sleep(ThinkMs),
                    T0 = now_us(),
                    case Mode of
                        serial ->
                            Mutex ! {acquire, self()},
                            receive granted -> ok end;
                        per_class ->
                            ok
                    end,
                    _ = save(C, I),
                    case Mode of
                        serial -> Mutex ! release;
                        per_class -> ok
                    end,
                    now_us() - T0
                end
             || I <- lists:seq(1, N)
            ],
            Parent ! {lat, self(), Lat}
        end)
     || C <- Classes
    ],
    W0 = now_us(),
    Lats = [
        receive
            {lat, P, L} -> L
        end
     || P <- Pids
    ],
    Wall = now_us() - W0,
    unlink(Mutex),
    exit(Mutex, kill),
    {lists:append(Lats), Wall}.

mutex_loop() ->
    receive
        {acquire, P} ->
            P ! granted,
            receive
                release -> ok
            end,
            mutex_loop()
    end.

%%% ------------------------------------------------------------------ index

time_n(Fun, N) ->
    [
        begin
            T0 = now_us(),
            _ = Fun(),
            now_us() - T0
        end
     || _ <- lists:seq(1, N)
    ].

%%% ------------------------------------------------------------------ trace

-define(POINTS, [
    {job, {beamtalk_workspace_install_job, job_main, 1}},
    {compile_front, {beamtalk_compiler_server, compile_method, 3}},
    {compile_beam, {beamtalk_compiler, compile_core_erlang, 1}},
    {load, {beamtalk_repl_loader_support, load_binary_retrying, 5}},
    {activate, {beamtalk_repl_loader_activate, activate_module, 4}},
    {store, {beamtalk_workspace_meta, set_class_source, 2}},
    {changelog, {beamtalk_workspace_changelog, append, 1}},
    {index_mod, {beamtalk_repl_compiler, build_class_module_index, 0}},
    {index_super, {beamtalk_repl_compiler, build_class_superclass_index, 0}}
]).

%% Per edit, per phase: the outermost span (first call to last return), in us.
%% Tracing adds overhead, so these are for the *shape* of the section, not for
%% the headline percentiles.
traced_edits(Class, N) ->
    Self = self(),
    Tracer = spawn_link(fun() -> tracer_loop(Self, []) end),
    [code:ensure_loaded(M) || {_, {M, _, _}} <- ?POINTS],
    [erlang:trace_pattern(MFA, [{'_', [], [{return_trace}]}], [local]) || {_, MFA} <- ?POINTS],
    erlang:trace(all, true, [call, timestamp, {tracer, Tracer}]),
    Spans = [
        begin
            S0 = erlang:system_time(microsecond),
            Wall = save(Class, 5000 + I),
            S1 = erlang:system_time(microsecond),
            timer:sleep(20),
            Tracer ! {take, self()},
            Ev = receive {events, E} -> E end,
            {Wall, spans(Ev, S0, S1)}
        end
     || I <- lists:seq(1, N)
    ],
    erlang:trace(all, false, [call]),
    [erlang:trace_pattern(MFA, false, [local]) || {_, MFA} <- ?POINTS],
    unlink(Tracer),
    exit(Tracer, kill),
    Spans.

tracer_loop(Owner, Acc) ->
    receive
        {take, From} -> From ! {events, lists:reverse(Acc)}, tracer_loop(Owner, []);
        {trace_ts, _Pid, call, MFA, TS} -> tracer_loop(Owner, [{call, MFA, ts(TS)} | Acc]);
        {trace_ts, _Pid, return_from, MFA, _R, TS} -> tracer_loop(Owner, [{ret, MFA, ts(TS)} | Acc]);
        _ -> tracer_loop(Owner, Acc)
    end.

ts({Mega, S, Mic}) -> (Mega * 1000000 + S) * 1000000 + Mic.

spans(Ev, S0, S1) ->
    Pts = [{Label, {M, F, A}} || {Label, {M, F, A}} <- ?POINTS],
    [
        {Label, span(Label, MFA, [E || E <- Ev, in_window(E, S0, S1)])}
     || {Label, MFA} <- Pts
    ].

in_window({_, _, T}, S0, S1) -> T >= S0 - 1000 andalso T =< S1 + 1000.

span(_Label, {M, F, A}, Ev) ->
    Calls = [T || {call, {M2, F2, A2}, T} <- Ev, M2 =:= M, F2 =:= F, arity(A2) =:= A],
    Rets = [T || {ret, {M2, F2, A2}, T} <- Ev, M2 =:= M, F2 =:= F, A2 =:= A],
    case {Calls, Rets} of
        {[], _} -> 0;
        {_, []} -> 0;
        _ -> lists:max(Rets) - lists:min(Calls)
    end.

arity(A) when is_integer(A) -> A;
arity(L) when is_list(L) -> length(L).

%%% ------------------------------------------------------------------ run

run(Out, Cfg) ->
    Edits = geti(edits, Cfg, 300),
    Warm = geti(warmup, Cfg, 30),
    Worlds = [list_to_integer(S) || S <- string:tokens(maps:get(world, Cfg, "0,400,800"), ",")],
    NActors = geti(actors, Cfg, 50),
    NGen = geti(generators, Cfg, 4),
    Editors = geti(editors, Cfg, 4),
    ConcEdits = geti(conc_edits, Cfg, 75),
    TraceN = geti(trace_edits, Cfg, 100),
    Home = boot(),
    Meta = #{
        otp => erlang:system_info(otp_release),
        schedulers => erlang:system_info(schedulers_online),
        compiler_port => os:getenv("BEAMTALK_COMPILER_PORT_BIN", "target/debug (default)"),
        cfg => Cfg
    },
    define_actor("BenchActor"),
    Actors = spawn_actors("BenchActor", NActors),
    ConcClasses = [begin N = "BenchC" ++ integer_to_list(I), define_actor(N), N end || I <- lists:seq(1, Editors)],
    ConcActors = lists:append([spawn_actors(C, 10) || C <- ConcClasses]),
    Gens = start_generators(Actors ++ ConcActors, NGen, geti(gen_sleep, Cfg, 1)),
    timer:sleep(500),
    {Results, _} = lists:foldl(
        fun(World, {Acc, Have}) ->
            grow_world(Have, World),
            Classes = loaded_classes(),
            io:format("world +~p synthetic (~p classes loaded)~n", [World, Classes]),
            Quiet = [],
            _ = Quiet,
            E = edits("BenchActor", Edits, Warm),
            IdxM = time_n(fun beamtalk_repl_compiler:build_class_module_index/0, 100),
            IdxS = time_n(fun beamtalk_repl_compiler:build_class_superclass_index/0, 100),
            Ser = concurrent(ConcClasses, ConcEdits, serial, 0),
            Per = concurrent(ConcClasses, ConcEdits, per_class, 0),
            SerT = concurrent(ConcClasses, ConcEdits, serial, 200),
            PerT = concurrent(ConcClasses, ConcEdits, per_class, 200),
            R = #{
                world => World, classes => Classes, edit_us => E, index_module_us => IdxM,
                index_super_us => IdxS, conc_serial => Ser, conc_per_class => Per,
                conc_serial_think200 => SerT, conc_per_class_think200 => PerT
            },
            {[R | Acc], World}
        end,
        {[], 0},
        Worlds
    ),
    Traced = traced_edits("BenchActor", TraceN),
    {Sent, Failed} = stop_generators(Gens),
    Alive = length([A || A <- Actors, is_actor_alive(A)]),
    file:write_file(Out, term_to_binary(#{
        meta => Meta, results => lists:reverse(Results), traced => Traced,
        live => #{actors => length(Actors) + length(ConcActors), alive_bench_actors => Alive,
                  messages_ok => Sent, messages_failed => Failed}})),
    file:del_dir_r(Home),
    io:format("wrote ~s~n", [Out]),
    halt(0).

is_actor_alive(A) ->
    try beamtalk_message_dispatch:send(A, work, []) of _ -> true catch _:_ -> false end.

%%% ------------------------------------------------------------------ report

report(Files) ->
    Runs = [begin {ok, B} = file:read_file(F), binary_to_term(B) end || F <- Files],
    [#{meta := M} | _] = Runs,
    io:format("runs: ~p   ~p~n", [length(Runs), M]),
    Worlds = [W || #{world := W} <- maps:get(results, hd(Runs))],
    [begin
        Per = [pick(Run, W) || Run <- Runs],
        io:format("~n== world +~p synthetic classes (~p loaded) ==~n", [W, maps:get(classes, hd(Per))]),
        line("edit end-to-end (save-method)", [maps:get(edit_us, P) || P <- Per]),
        line("index build: class->module", [maps:get(index_module_us, P) || P <- Per]),
        line("index build: class->superclass", [maps:get(index_super_us, P) || P <- Per]),
        line("4 editors, per-class locks, no think", [element(1, maps:get(conc_per_class, P)) || P <- Per]),
        line("4 editors, ONE writer (emulated), no think", [element(1, maps:get(conc_serial, P)) || P <- Per]),
        line("4 editors, per-class locks, 200ms think", [element(1, maps:get(conc_per_class_think200, P)) || P <- Per]),
        line("4 editors, ONE writer (emulated), 200ms think", [element(1, maps:get(conc_serial_think200, P)) || P <- Per]),
        wall("throughput per-class", [maps:get(conc_per_class, P) || P <- Per]),
        wall("throughput one-writer", [maps:get(conc_serial, P) || P <- Per]),
        gate(W, Per)
     end || W <- Worlds],
    io:format("~n== phase breakdown under trace (overhead-inflated; shape only) ==~n"),
    Traced = lists:append([maps:get(traced, R) || R <- Runs]),
    [begin
        Vs = [proplists:get_value(Label, Sp) || {_, Sp} <- Traced],
        io:format("~-14s p50 ~8.1f  p99 ~8.1f  max ~8.1f ms~n", [Label, ms(pct(Vs, 50)), ms(pct(Vs, 99)), ms(lists:max(Vs))])
     end || Label <- [job, compile_front, compile_beam, load, activate, store, changelog, index_mod, index_super]],
    Live = [maps:get(live, R) || R <- Runs],
    io:format("~nlive actors: ~p~n", [Live]).

%% The A2 pass target, fixed before the first measurement (see README.md):
%%   T1  p99 of one edit, end to end, one editor, live actors      <=  250 ms
%%   T2  p99 of an edit end to end with four editors sharing ONE
%%       writer and 200 ms think time (queue wait + section)      <= 1000 ms
%% Both must hold at every world size measured.
-define(T1_US, 250000).
-define(T2_US, 1000000).
gate(W, Per) ->
    T1 = pct(lists:append([maps:get(edit_us, P) || P <- Per]), 99),
    T2 = pct(lists:append([element(1, maps:get(conc_serial_think200, P)) || P <- Per]), 99),
    io:format("GATE world +~p: T1 p99 ~.1f ms (<= 250) ~s; T2 p99 ~.1f ms (<= 1000) ~s~n",
        [W, ms(T1), verdict(T1 =< ?T1_US), ms(T2), verdict(T2 =< ?T2_US)]).

verdict(true) -> "PASS";
verdict(false) -> "FAIL".

pick(Run, W) -> hd([R || #{world := W2} = R <- maps:get(results, Run), W2 =:= W]).

line(Label, Lists) ->
    All = lists:append(Lists),
    PerRun = [pct(L, 99) || L <- Lists],
    io:format("~-52s n=~5w p50 ~8.1f p95 ~8.1f p99 ~8.1f max ~8.1f ms | per-run p99 min/med/max ~.1f/~.1f/~.1f~n",
        [Label, length(All), ms(pct(All, 50)), ms(pct(All, 95)), ms(pct(All, 99)), ms(lists:max(All)),
         ms(lists:min(PerRun)), ms(pct(PerRun, 50)), ms(lists:max(PerRun))]).

wall(Label, Pairs) ->
    Rates = [length(L) / (W / 1.0e6) || {L, W} <- Pairs],
    io:format("~-52s ~.1f edits/s (per-run min ~.1f max ~.1f)~n", [Label, lists:sum(Rates) / length(Rates), lists:min(Rates), lists:max(Rates)]).

pct(L, P) ->
    S = lists:sort(L),
    N = length(S),
    lists:nth(max(1, min(N, ceil(P / 100 * N))), S).

ms(Us) -> Us / 1000.
