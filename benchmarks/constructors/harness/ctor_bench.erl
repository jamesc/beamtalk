%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%% Time and reductions of constructor and spawn sends (BT-7018, ADR 0170).
%% See ../README.md. Each row runs one class method of `CbBench` in a fresh process;
%% rounds are interleaved, and the `baseline` loop is subtracted.
-module(ctor_bench).

-export([time/1, boot/0]).

-define(BT, 'bt@constructors@cb_bench').

%% {Label, N, class method, arguments}
rows() ->
    [
        {"baseline", 200000, 'class_baseline:', []},
        {"Foo new, literal class", 200000, 'class_newLiteral:', []},
        {"Foo new, literal class, again (noise)", 200000, 'class_newLiteral:', []},
        {"Foo new, class in a variable", 100000, 'class_newVariable:c:', [point]},
        {"Foo new, class in a variable: as an ordinary class method", 100000, 'class_makeVariable:c:', [proto]},
        {"Foo new, literal class: ordinary class method, no direct build", 100000, 'class_makeLiteral:', []},
        {"Foo new, literal class, two user Values deep", 200000, 'class_newSubLiteral:', []},
        {"Foo new: #{..}, literal class", 100000, 'class_newWithLiteral:', []},
        {"Foo new: #{..}, class in a variable", 100000, 'class_newWithVariable:c:', [point]},
        {"Foo new: #{..}, class in a variable: as an ordinary class method", 100000, 'class_makeWithVariable:c:', [proto]},
        {"Foo x: 1 y: 2, literal class", 200000, 'class_keywordLiteral:', []},
        {"Set new (own class new), literal class", 100000, 'class_setLiteral:', []},
        {"Set new (own class new), class in a variable", 100000, 'class_newVariable:c:', [set]},
        {"Announcer new (own class new), literal class", 50000, 'class_announcerLiteral:', []},
        {"Announcer new (own class new), class in a variable", 50000, 'class_newVariable:c:', [announcer]},
        {"Dictionary new: #{..}, literal class", 100000, 'class_dictionaryWithLiteral:', []},
        {"Dictionary new: #{..}, class in a variable", 100000, 'class_newWithVariable:c:', [dictionary]},
        {"self new, through a class method", 100000, 'class_selfNew:', []},
        {"self new: #{..}, through a class method", 100000, 'class_selfNewWith:', []},
        {"spawn + stop, literal class: today", 8000, 'class_spawnLiteral:', []},
        {"spawn + stop, literal class: today, again (noise)", 8000, 'class_spawnLiteral:', []},
        {"spawn + stop, literal class: ADR, thin spawn/0", 8000, 'class_protoSpawnThin:', []},
        {"spawn + stop, literal class: ADR, module at the call site", 8000, 'class_protoSpawnByModule:', []},
        {"spawn + stop, literal class: ADR, class at the call site", 8000, 'class_protoSpawnByClass:', []},
        {"spawn + stop, class in a variable: today", 8000, 'class_spawnVariable:c:', [counter]},
        {"spawnWith: + stop, literal class: today", 8000, 'class_spawnWithLiteral:', []},
        {"spawnWith: + stop, class in a variable: today", 8000, 'class_spawnWithVariable:c:', [counter]}
    ].

time([Rounds0 | Only]) ->
    Rounds = list_to_integer(Rounds0),
    boot(),
    [Base | Others] = rows(),
    Rows = [Base | [R || {L, _, _, _} = R <- Others, Only =:= [] orelse string:find(L, hd(Only)) =/= nomatch]],
    %% A first pass warms the call-site caches and is thrown away.
    _ = [measure(R) || R <- Rows],
    Samples = [{L, measure(R)} || I <- lists:seq(1, Rounds), {L, _, _, _} = R <- order(I, Rows)],
    {BaseMed, BaseMin, BaseRed} = summary("baseline", Samples),
    [
        begin
            {Med, Min, Red} = summary(L, Samples),
            io:format("| ~ts | ~.1f | ~.1f | ~.1f |~n", [L, Med - BaseMed, Min - BaseMin, Red - BaseRed])
        end
     || {L, _, _, _} <- tl(Rows)
    ],
    ok.

order(I, Rows) when I rem 2 =:= 0 -> lists:reverse(Rows);
order(_, Rows) -> Rows.

summary(Label, Samples) ->
    {Ns, Reds} = lists:unzip([S || {L, S} <- Samples, L =:= Label]),
    {median(Ns), lists:min(Ns), median(Reds)}.

median(Xs) -> lists:nth((length(Xs) + 1) div 2, lists:sort(Xs)).

measure({_, N, Fun, Args0}) ->
    Self = class('CbBench'),
    Args = [fixture(A) || A <- Args0],
    Parent = self(),
    Pid = spawn_link(fun() ->
        erlang:garbage_collect(),
        {reductions, R0} = process_info(self(), reductions),
        T0 = erlang:monotonic_time(nanosecond),
        _ = erlang:apply(?BT, Fun, [Self, N | Args]),
        T1 = erlang:monotonic_time(nanosecond),
        {reductions, R1} = process_info(self(), reductions),
        Parent ! {self(), {(T1 - T0) / N, (R1 - R0) / N}}
    end),
    receive {Pid, Sample} -> Sample end.

fixture(point) -> class('CbPoint');
fixture(set) -> class('Set');
fixture(announcer) -> class('Announcer');
fixture(dictionary) -> class('Dictionary');
fixture(proto) -> class('CbProto');
fixture(counter) -> class('CbCounter').

class(Name) -> beamtalk_class_registry:resolve_class_object(Name).

boot() ->
    {ok, _} = application:ensure_all_started(beamtalk_runtime),
    ok = logger:set_primary_config(level, error),
    lists:foreach(
        fun(Pattern) ->
            [
                {module, _} = code:ensure_loaded(list_to_atom(filename:basename(F, ".beam")))
             || Dir <- code:get_path(), F <- filelib:wildcard(filename:join(Dir, Pattern))
            ]
        end,
        ["bt@stdlib@*.beam", "bt@constructors@*.beam"]
    ).
