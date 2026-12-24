%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%% Which mixes of module and runtime generations work while code is loaded hot
%% (ADR 0170). `today` is the module as compiled now; `after` comes from rewrite.py or from another toolchain
%% (compat.sh). Loading a module here is a hot reload: it registers the class again.
-module(ctor_compat).

-export([run/1]).

-define(BENCH, 'bt@constructors@cb_bench').
-define(POINT, 'bt@constructors@cb_point').
-define(POINT3, 'bt@constructors@cb_point3').
-define(COUNTER, 'bt@constructors@cb_counter').
-define(MIXES, 'bt@constructors@cb_mixes').
-define(P3(X, Y, Z), #{'$beamtalk_class' := 'CbPoint3', x := X, y := Y, z := Z}).
-define(SQUARE(Side), #{'$beamtalk_class' := 'CbSquare', edge := 4, side := Side}).
-define(CLASS(Name), {'$beamtalk_class', Name}).
-define(P(X, Y), #{'$beamtalk_class' := 'CbPoint', x := X, y := Y}).

run([Today, After]) ->
    ctor_bench:boot(),
    Parts = [caller, point, point3, counter, parents, subclasses],
    Both = [{Part, Today} || Part <- Parts],
    [scenario(Name, lists:foldl(fun({K, V}, A) -> lists:keystore(K, 1, A, {K, V}) end, Both, Change))
     || {Name, Change} <- [
            {"all today", []},
            {"classes reloaded after the change, caller compiled before", [{Part, After} || Part <- Parts, Part =/= caller]},
            {"only the parent class after the change", [{point, After}, {parents, After}]},
            {"only the subclass after the change", [{point3, After}, {subclasses, After}]},
            {"new call sites, classes from before the change", [{caller, After}]},
            {"everything after the change", [{Part, After} || Part <- Parts]}
        ]],
    entry_cost(Today, After),
    ok.

scenario(Name, Modules) ->
    io:format("### ~s~n~n", [Name]),
    [load(M, proplists:get_value(K, Modules)) || {K, M} <- modules()],
    Self = beamtalk_class_registry:resolve_class_object('CbBench'),
    Point = beamtalk_class_registry:resolve_class_object('CbPoint'),
    Counter = beamtalk_class_registry:resolve_class_object('CbCounter'),
    check("CbPoint new", fun() -> ?BENCH:'class_newLiteral:'(Self, 3) end, fun(?P(0, 0)) -> true end),
    check("CbPoint new: #{..}", fun() -> ?BENCH:'class_newWithLiteral:'(Self, 3) end, fun(?P(1, 2)) -> true end),
    check("c new", fun() -> ?BENCH:'class_newVariable:c:'(Self, 3, Point) end, fun(?P(0, 0)) -> true end),
    check("c new: #{..}", fun() -> ?BENCH:'class_newWithVariable:c:'(Self, 3, Point) end, fun(?P(1, 2)) -> true end),
    Point3 = beamtalk_class_registry:resolve_class_object('CbPoint3'),
    check("subclass: CbPoint3 new", fun() -> ?BENCH:'class_newSubLiteral:'(Self, 3) end, fun(?P3(0, 0, 0)) -> true end),
    check("subclass: c new", fun() -> ?BENCH:'class_newVariable:c:'(Self, 3, Point3) end, fun(?P3(0, 0, 0)) -> true end),
    check("subclass: c new: #{..}", fun() -> ?BENCH:'class_newWithVariable:c:'(Self, 3, Point3) end, fun(?P3(1, 2, 0)) -> true end),
    %% Inherited and own constructors: every route twice, cold and warm.
    Send = fun(Selector, Args) -> apply(?MIXES, Selector, [beamtalk_class_registry:resolve_class_object('CbMixes') | Args]) end,
    Class = fun beamtalk_class_registry:resolve_class_object/1,
    [
        check(Label, fun() -> Cold = Fun(), Cold = Fun() end, Ok)
     || {Label, Fun, Ok} <- [
            {"abstract parent: CbSquare new", fun() -> Send(class_square, []) end, fun(?SQUARE(1)) -> true end},
            {"abstract parent: CbSquare new: #{..}", fun() -> Send(class_squareWith, []) end, fun(?SQUARE(2)) -> true end},
            {"abstract parent: c new", fun() -> Send('class_variable:', [Class('CbSquare')]) end, fun(?SQUARE(1)) -> true end},
            {"abstract parent: c new: #{..}", fun() -> Send('class_variable:with:', [Class('CbSquare'), #{side => 2}]) end, fun(?SQUARE(2)) -> true end},
            {"abstract class refused: c new", fun() -> refused(fun() -> Send('class_variable:', [Class('CbShape')]) end) end, fun(instantiation_error) -> true end},
            {"abstract class refused: c new: #{..}", fun() -> refused(fun() -> Send('class_variable:with:', [Class('CbShape'), #{}]) end) end, fun(instantiation_error) -> true end},
            {"stdlib parent: CbAnnouncer new", fun() -> class_of(Send(class_announcer, [])) end, fun('CbAnnouncer') -> true end},
            {"stdlib parent: c new", fun() -> class_of(Send('class_variable:', [Class('CbAnnouncer')])) end, fun('CbAnnouncer') -> true end},
            {"keyword constructor", fun() -> Send(class_keyword, []) end, fun(?P(1, 2)) -> true end},
            {"own class new: CbOwn new", fun() -> Send(class_own, []) end, fun([own, ?CLASS('CbOwn')]) -> true end},
            {"own class new: c new", fun() -> Send('class_variable:', [Class('CbOwn')]) end, fun([own, ?CLASS('CbOwn')]) -> true end},
            {"inherited class new: CbOwnSub new", fun() -> Send(class_ownSub, []) end, fun([own, ?CLASS('CbOwnSub')]) -> true end},
            {"inherited class new: c new", fun() -> Send('class_variable:', [Class('CbOwnSub')]) end, fun([own, ?CLASS('CbOwnSub')]) -> true end},
            {"native class: Queue new: #{} refused", fun() -> refused(fun() -> Send('class_variable:with:', [Class('Queue'), #{}]) end) end, fun(instantiation_error) -> true end}
        ]
    ],
    check("CbCounter spawn stop", fun() -> ?BENCH:'class_spawnLiteral:'(Self, 3) end, fun(nil) -> true end),
    check("c spawn stop", fun() -> ?BENCH:'class_spawnVariable:c:'(Self, 3, Counter) end, fun(nil) -> true end),
    check("Erlang point:new()", fun() -> ?POINT:new() end, fun(?P(0, 0)) -> true end),
    check("Erlang point:new(#{..})", fun() -> ?POINT:new(#{x => 1, y => 2}) end, fun(?P(1, 2)) -> true end),
    check("Erlang counter:spawn()", fun() -> stop(?COUNTER:spawn()) end, fun(ok) -> true end),
    check("Erlang counter:spawn(#{..})", fun() -> stop(?COUNTER:spawn(#{count => 1})) end, fun(ok) -> true end),
    [
        check("Erlang counter:" ++ atom_to_list(F) ++ "/" ++ integer_to_list(length(A)), fun() -> stop(apply(?COUNTER, F, A)) end, fun(ok) -> true end)
     || F <- [spawn_monitored, spawn_monitored_async], A <- [[], [#{count => 1}]]
    ],
    io:format("~n").

%% `caller`, `parents` and `subclasses` are more than one module.
modules() ->
    [{caller, ?BENCH}, {caller, ?MIXES}, {point, ?POINT}, {point3, ?POINT3}, {counter, ?COUNTER}] ++
        [{parents, 'bt@constructors@cb_shape'}, {parents, 'bt@constructors@cb_own'}] ++
        [{subclasses, 'bt@constructors@cb_square'}, {subclasses, 'bt@constructors@cb_own_sub'}] ++
        [{subclasses, 'bt@constructors@cb_announcer'}].

class_of(Value) -> beamtalk_primitive:class_of(Value).

%% The kind of the error that the send raises.
refused(Send) ->
    try Send() of
        Value -> {answered, Value}
    catch
        error:#{error := Error} -> element(2, Error)
    end.

stop({Object, Ref}) when is_reference(Ref) ->
    erlang:demonitor(Ref, [flush]),
    stop(Object);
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

%% What a direct Erlang call costs with today's function and with the thin one.
entry_cost(Today, After) ->
    N = 100000,
    Time = fun(F) ->
        lists:min([element(1, timer:tc(fun() -> [F() || _ <- lists:seq(1, N)] end)) || _ <- lists:seq(1, 7)]) * 1000 / N
    end,
    Rows = [
        {"point:new()", ?POINT, N, fun() -> ?POINT:new() end},
        {"point:new(#{..})", ?POINT, N, fun() -> ?POINT:new(#{x => 1, y => 2}) end}
    ],
    [
        begin
            load(Module, Today),
            A = Time(F),
            load(Module, After),
            io:format("Erlang `~ts`: ~.1f ns today, ~.1f ns after (best of 7)~n", [Label, A, Time(F)])
        end
     || {Label, Module, _, F} <- Rows
    ].
