#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%
%% Copy of benchmarks/derived-cache/bench_fetch.escript (BT-4652) trimmed to the
%% current module only, for ADR 0158. The original also loads variant `map`
%% from git rev 7f38838, which is absent from shallow clones, so it fails there.
%%
%% Usage: benchmarks/class-row-store/bench_fetch.escript [Iterations]
%% (run `cd runtime && rebar3 compile` first; ebin dirs are found under
%% runtime/_build/default/lib). Reports ns per fetch/3 hit for a warmed key in
%% a process holding 1..4096 other memo keys.
main(Args) ->
    Iters = case Args of [I] -> list_to_integer(I); _ -> 1000000 end,
    Root = filename:dirname(filename:dirname(filename:dirname(escript:script_name()))),
    Root1 = case filelib:is_dir(filename:join(Root, "runtime")) of
        true -> Root;
        false -> element(2, file:get_cwd())
    end,
    [code:add_path(P) || P <- filelib:wildcard(filename:join(Root1, "runtime/_build/*/lib/*/ebin"))],
    Src = "runtime/apps/beamtalk_runtime/src/beamtalk_class_derived_cache.erl",
    Variants = [
        {ets, load(ets, file(Root1, Src))}
    ],
    io:format("iterations per cell: ~p; ns per fetch/3 hit (allocation cost subtracted) (best of 5)~n", [Iters]),
    io:format("~-10s ~10s ~10s ~10s ~10s~n", ["variant", "1 key", "50 keys", "500 keys", "4000 keys"]),
    [begin
         Cells = [bench(Mod, N, Iters) || N <- [1, 50, 500, 4000]],
         io:format("~-10s ~10.1f ~10.1f ~10.1f ~10.1f~n", [atom_to_list(Name) | Cells])
     end || {Name, Mod} <- Variants],
    ok.

file(Root, Path) ->
    {ok, B} = file:read_file(filename:join(Root, Path)),
    B.

%% Compile the module source under a unique module + ETS table name.
load(Tag, Bin) ->
    Name = list_to_atom("bench_derived_cache_" ++ atom_to_list(Tag)),
    S0 = Bin,
    S1 = re:replace(S0, "-module\\(beamtalk_class_derived_cache\\)",
                    "-module(" ++ atom_to_list(Name) ++ ")", [{return, binary}]),
    S2 = re:replace(S1, "-define\\(TABLE, beamtalk_class_derived_cache\\)",
                    "-define(TABLE, " ++ atom_to_list(Name) ++ ")", [{return, binary}]),
    Tmp = filename:join(os:getenv("TMPDIR", "."), atom_to_list(Name) ++ ".erl"),
    ok = file:write_file(Tmp, S2),
    {ok, Name, Beam} = compile:file(Tmp, [binary, return_errors, nowarn_unused_function]),
    {module, Name} = code:load_binary(Name, Tmp, Beam),
    ok = Name:new(),
    Name.

bench(Mod, NKeys, Iters) ->
    Self = self(),
    spawn_link(fun() -> Self ! {done, run(Mod, NKeys, Iters)} end),
    receive {done, R} -> R end.

%% Keys have the shape of the hot dispatch keys ({class_method_owner, Pid,
%% Sel}); the hot loop allocates a few dozen words per iteration (like a real
%% send does) so minor GCs happen and a big live term in the process
%% dictionary has to be traced. The cost of the allocation alone is measured
%% in the same process and subtracted.
run(Mod, NKeys, Iters) ->
    Pid = self(),
    Hot = {class_method_owner, Pid, hot_selector},
    [Mod:fetch({class_method_owner, Pid, list_to_atom("sel" ++ integer_to_list(N))},
               fun() -> {cache, {owner, N}} end) || N <- lists:seq(1, NKeys)],
    Mod:fetch(Hot, fun() -> {cache, {owner, hot}} end),
    Compute = fun() -> error(miss) end,
    MissC = fun() -> {nocache, v} end,
    MissKey = {class_method_owner, Pid, absent_selector},
    MissF = lists:min([element(1, timer:tc(fun() -> loopm(Mod, MissKey, MissC, Iters) end)) || _ <- lists:seq(1, 5)]),
    io:format("  miss(nocache) ~p keys: ~.1f ns~n", [NKeys, (MissF - lists:min([element(1, timer:tc(fun() -> loop_base(Iters) end)) || _ <- lists:seq(1, 5)])) * 1000 / Iters]),
    Valid = fun(_) -> true end,
    Base = lists:min([element(1, timer:tc(fun() -> loop_base(Iters) end)) || _ <- lists:seq(1, 5)]),
    Full = lists:min([element(1, timer:tc(fun() -> loop(Mod, Hot, Compute, Valid, Iters) end))
                      || _ <- lists:seq(1, 5)]),
    (Full - Base) * 1000 / Iters.

loop_base(0) -> ok;
loop_base(N) -> _ = garbage(N), loop_base(N - 1).

loop(_, _, _, _, 0) -> ok;
loop(Mod, K, C, V, N) ->
    _ = garbage(N),
    {owner, hot} = Mod:fetch(K, C, V),
    loop(Mod, K, C, V, N - 1).

garbage(N) -> {N, [N, N + 1, N + 2, N + 3], #{a => N, b => {N, N}}, <<N:64>>}.

loopm(_,_,_,0)->ok;
loopm(M,K,C,N)->_=garbage(N), v=M:fetch(K,C), loopm(M,K,C,N-1).
