%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%% Which mixes of module and runtime generations work while code is loaded hot
%% (ADR 0170). `today` is the module as compiled now, `after` as rewrite.py emits it.
-module(ctor_compat).

-export([run/1]).

-define(BENCH, 'bt@constructors@cb_bench').
-define(POINT, 'bt@constructors@cb_point').
-define(POINT3, 'bt@constructors@cb_point3').
-define(COUNTER, 'bt@constructors@cb_counter').
-define(P3(X, Y, Z), #{'$beamtalk_class' := 'CbPoint3', x := X, y := Y, z := Z}).
-define(P(X, Y), #{'$beamtalk_class' := 'CbPoint', x := X, y := Y}).

%% Today: the ebin of today's modules. After: the ebin of the new ones. Runtime:
%% `stock`, or `patched` when run.sh put the one-line runtime change in front.
run([Today, After, Runtime]) ->
    ctor_bench:boot(),
    io:format("## runtime: ~s~n~n", [Runtime]),
    Both = [{caller, Today}, {point, Today}, {point3, Today}, {counter, Today}],
    [scenario(Name, lists:foldl(fun({K, V}, A) -> lists:keystore(K, 1, A, {K, V}) end, Both, Change))
     || {Name, Change} <- [
            {"all today", []},
            {"classes reloaded after the change, caller compiled before", [{point, After}, {point3, After}, {counter, After}]},
            {"only the parent class after the change", [{point, After}]},
            {"only the subclass after the change", [{point3, After}]},
            {"classes put back to before the change, new call sites", [{caller, filename:dirname(After)}]}
        ]],
    Runtime =:= "patched" andalso entry_cost(Today, After),
    ok.

scenario(Name, Modules) ->
    io:format("### ~s~n~n", [Name]),
    [load(M, proplists:get_value(K, Modules)) || {K, M} <- [{caller, ?BENCH}, {point, ?POINT}, {point3, ?POINT3}, {counter, ?COUNTER}]],
    Self = beamtalk_class_registry:resolve_class_object('CbBench'),
    Point = beamtalk_class_registry:resolve_class_object('CbPoint'),
    Counter = beamtalk_class_registry:resolve_class_object('CbCounter'),
    check("CbPoint new", fun() -> ?BENCH:'class_newLiteral:'(Self, 3) end, fun(?P(0, 0)) -> true end),
    check("CbPoint new, new call site", fun() -> ?BENCH:'class_protoNewLiteral:'(Self, 3) end, fun(?P(0, 0)) -> true end),
    check("CbPoint new: #{..}", fun() -> ?BENCH:'class_newWithLiteral:'(Self, 3) end, fun(?P(1, 2)) -> true end),
    check("c new", fun() -> ?BENCH:'class_newVariable:c:'(Self, 3, Point) end, fun(?P(0, 0)) -> true end),
    check("c new: #{..}", fun() -> ?BENCH:'class_newWithVariable:c:'(Self, 3, Point) end, fun(?P(1, 2)) -> true end),
    Point3 = beamtalk_class_registry:resolve_class_object('CbPoint3'),
    check("subclass: CbPoint3 new", fun() -> ?BENCH:'class_newSubLiteral:'(Self, 3) end, fun(?P3(0, 0, 0)) -> true end),
    check("subclass: c new", fun() -> ?BENCH:'class_newVariable:c:'(Self, 3, Point3) end, fun(?P3(0, 0, 0)) -> true end),
    check("subclass: c new: #{..}", fun() -> ?BENCH:'class_newWithVariable:c:'(Self, 3, Point3) end, fun(?P3(1, 2, 0)) -> true end),
    check("CbCounter spawn stop", fun() -> ?BENCH:'class_spawnLiteral:'(Self, 3) end, fun(nil) -> true end),
    check("c spawn stop", fun() -> ?BENCH:'class_spawnVariable:c:'(Self, 3, Counter) end, fun(nil) -> true end),
    check("Erlang point:new()", fun() -> ?POINT:new() end, fun(?P(0, 0)) -> true end),
    check("Erlang point:new(#{..})", fun() -> ?POINT:new(#{x => 1, y => 2}) end, fun(?P(1, 2)) -> true end),
    check("Erlang counter:spawn()", fun() -> stop(?COUNTER:spawn()) end, fun(ok) -> true end),
    check("Erlang counter:spawn(#{..})", fun() -> stop(?COUNTER:spawn(#{count => 1})) end, fun(ok) -> true end),
    io:format("~n").

stop({beamtalk_object, 'CbCounter', ?COUNTER, Pid}) -> gen_server:stop(Pid).

load(Module, Dir) ->
    code:purge(Module),
    {ok, Beam} = file:read_file(filename:join(Dir, atom_to_list(Module) ++ ".beam")),
    {module, Module} = code:load_binary(Module, "ctor_compat", Beam).

check(Label, Fun, Ok) ->
    Result = try {value, Fun()} catch C:R -> {C, R} end,
    Verdict =
        try
            {value, V} = Result,
            true = Ok(V),
            "ok"
        catch
            _:_ -> io_lib:format("WRONG ~0P", [Result, 25])
        end,
    io:format("* ~ts: ~ts~n", [Label, Verdict]).

%% What a direct Erlang call costs when the function is gone and the hook answers it.
entry_cost(Today, After) ->
    N = 100000,
    Time = fun(F) ->
        lists:min([element(1, timer:tc(fun() -> [F() || _ <- lists:seq(1, N)] end)) || _ <- lists:seq(1, 7)]) * 1000 / N
    end,
    load(?POINT, Today),
    A = Time(fun() -> ?POINT:new() end),
    load(?POINT, After),
    B = Time(fun() -> ?POINT:new() end),
    io:format("Erlang `point:new()`: ~.1f ns generated, ~.1f ns through the undefined-function hook (best of 7)~n", [A, B]).
