%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%
%% THROWAWAY (ADR 0163 phase 0, BT-6449). Never merged. A minimal
%% choice-sequence property engine with the five Minithesis-style shrink
%% passes and an optional span pass, to measure shrink quality and cost.
-module(bt_prop).

-export([
    int/2, integer/0, list/3, oneOf/1, elements/1, tuple/1,
    map/2, bind/2, filter/2, constant/1,
    check/4, sample/3
]).

%% ---------------------------------------------------------------- generators
int(Lo, Hi) -> {int, Lo, Hi}.
integer() -> {integer}.
list(G, Min, Max) -> {list, G, Min, Max}.
oneOf(Gs) -> {one_of, list_of(Gs)}.
elements(Xs) -> {elements, list_of(Xs)}.
tuple(Gs) -> {tuple, list_of(Gs)}.
map(G, F) -> {map, G, F}.
bind(G, F) -> {bind, G, F}.
filter(G, F) -> {filter, G, F}.
constant(V) -> {constant, V}.

list_of(T) when is_tuple(T) -> tuple_to_list(T);
list_of(L) when is_list(L) -> L.

%% ------------------------------------------------------------------- PRNG
-define(M64, 16#FFFFFFFFFFFFFFFF).

splitmix(S0) ->
    S = (S0 + 16#9E3779B97F4A7C15) band ?M64,
    Z1 = ((S bxor (S bsr 30)) * 16#BF58476D1CE4E5B9) band ?M64,
    Z2 = ((Z1 bxor (Z1 bsr 27)) * 16#94D049BB133111EB) band ?M64,
    {Z2 bxor (Z2 bsr 31), S}.

%% Rejection sampling over W 64-bit words, W enough to cover N.
bounded(N, S0) ->
    W = words(N, 1),
    Range = 1 bsl (64 * W),
    Limit = Range - (Range rem N),
    {X, S1} = word_n(W, S0, 0),
    case X < Limit of
        true -> {X rem N, S1};
        false -> bounded(N, S1)
    end.

words(N, W) when N =< (1 bsl (64 * W)) -> W;
words(N, W) -> words(N, W + 1).

word_n(0, S, Acc) -> {Acc, S};
word_n(W, S0, Acc) ->
    {X, S1} = splitmix(S0),
    word_n(W - 1, S1, (Acc bsl 64) bor X).

case_seed(Base, Class, Sel, K, I) ->
    <<Seed:64, _/binary>> = crypto:hash(
        sha256,
        <<"bt-prop-v1", Base:64, Class/binary, 0, Sel/binary, 0, K:32, I:32>>
    ),
    Seed.

%% ------------------------------------------------- choice source (pdict, worker-local)
%% Mode: {fresh, PrngState} | {replay, Choices}. Recorded choices are kept reversed.
draw(N) when N >= 1 ->
    Pos = get(pos),
    C = case get(mode) of
        {fresh, S0} ->
            {V, S1} = bounded(N, S0),
            put(mode, {fresh, S1}),
            V;
        {replay, Tuple} ->
            case Pos < tuple_size(Tuple) of
                true ->
                    V = element(Pos + 1, Tuple),
                    case V < N of
                        true -> V;
                        false -> throw(bt_prop_invalid)
                    end;
                false -> 0
            end
    end,
    put(pos, Pos + 1),
    put(rec, [C | get(rec)]),
    case Pos > 20000 of true -> throw(bt_prop_invalid); false -> ok end,
    C.

span(Fun) ->
    Start = get(pos),
    V = Fun(),
    End = get(pos),
    case End > Start of
        true -> put(spans, [{Start, End} | get(spans)]);
        false -> ok
    end,
    V.

gen(G) -> span(fun() -> gen1(G) end).

gen1({int, Lo, Hi}) when Lo >= 0 -> Lo + draw(Hi - Lo + 1);
gen1({int, Lo, Hi}) when Hi =< 0 -> Hi - draw(Hi - Lo + 1);
gen1({int, Lo, Hi}) ->
    M = max(-Lo, Hi),
    V = zigzag(draw(2 * M + 1)),
    case V >= Lo andalso V =< Hi of
        true -> V;
        false -> throw(bt_prop_invalid)
    end;
gen1({integer}) ->
    K = draw(16),
    Bits = if K < 12 -> 7; K < 15 -> 16; true -> 64 end,
    zigzag(draw(2 * (1 bsl Bits) + 1));
gen1({list, G, Min, Max}) -> gen_list(G, Min, Max, 0, []);
gen1({one_of, Gs}) -> gen(lists:nth(draw(length(Gs)) + 1, Gs));
gen1({elements, Xs}) -> lists:nth(draw(length(Xs)) + 1, Xs);
gen1({tuple, Gs}) -> list_to_tuple([gen(G) || G <- Gs]);
gen1({map, G, F}) -> F(gen(G));
gen1({bind, G, F}) -> gen(F(gen(G)));
gen1({filter, G, P}) -> gen_filter(G, P, 3);
gen1({constant, V}) -> V.

gen_list(_G, _Min, Max, N, Acc) when N >= Max -> lists:reverse(Acc);
gen_list(G, Min, Max, N, Acc) when N < Min ->
    gen_list(G, Min, Max, N + 1, [gen(G) | Acc]);
gen_list(G, Min, Max, N, Acc) ->
    %% The element's span starts at its "continue" flag.
    case span(fun() ->
        case draw(5) of
            0 -> stop;
            _ -> {more, gen(G)}
        end
    end) of
        stop -> lists:reverse(Acc);
        {more, V} -> gen_list(G, Min, Max, N + 1, [V | Acc])
    end.

gen_filter(_G, _P, 0) -> throw(bt_prop_invalid);
gen_filter(G, P, N) ->
    V = gen(G),
    case P(V) of
        true -> V;
        _ -> gen_filter(G, P, N - 1)
    end.

zigzag(0) -> 0;
zigzag(C) when C rem 2 =:= 1 -> (C + 1) div 2;
zigzag(C) -> -(C div 2).

%% ------------------------------------------------------------- evaluation
%% One evaluation in a fresh process. Answers
%% {Outcome, Choices :: [integer()], Spans, Value}
%% Outcome :: pass | invalid | {fail, Sig, Text}.
eval(Gen, Check, Mode, TimeoutMs) ->
    Parent = self(),
    Ref = make_ref(),
    {Pid, MRef} = spawn_monitor(fun() ->
        put(mode, Mode), put(pos, 0), put(rec, []), put(spans, []),
        R = try
            V = gen(Gen),
            put(value, V),
            case Check(V) of
                false -> {fail, false, <<"answered false">>};
                _ -> pass
            end
        catch
            throw:bt_prop_invalid -> invalid;
            Class:Reason:St -> {fail, sig(Class, Reason), text(Class, Reason, St)}
        end,
        Parent ! {Ref, R, lists:reverse(get(rec)), get(spans), get(value)}
    end),
    receive
        {Ref, R, Rec, Spans, Value} ->
            erlang:demonitor(MRef, [flush]),
            exit(Pid, kill),
            {R, Rec, Spans, Value};
        {'DOWN', MRef, process, Pid, Why} ->
            {{fail, {died, head(Why)}, iolist_to_binary(io_lib:format("~p", [Why]))}, [], [], undefined}
    after TimeoutMs ->
        exit(Pid, kill),
        erlang:demonitor(MRef, [flush]),
        {{fail, timeout, <<"case limit">>}, [], [], undefined}
    end.

sig(error, R) when is_tuple(R), element(1, R) =:= beamtalk_error -> {error, element(2, R)};
sig(error, #{error := E}) when is_tuple(E), element(1, E) =:= beamtalk_error -> {error, element(2, E)};
sig(Class, R) -> {Class, head(R)}.

head(R) when is_tuple(R), tuple_size(R) > 0 -> element(1, R);
head(R) when is_map(R) -> map;
head(R) -> R.

text(Class, R, _St) ->
    iolist_to_binary(io_lib:format("~p:~0P", [Class, R, 30])).

%% ------------------------------------------------------------------ check
%% Name = {ClassBin, SelBin}. Opts (map, atom keys):
%%   cases (100), base (0), spans (false), budget (2000), out (file to append to).
check(Gen, Check, Name, Opts0) ->
    Opts = maps:merge(env_opts(), norm_opts(Opts0)),
    {Class, Sel} = Name,
    ClassB = to_bin(Class), SelB = to_bin(Sel),
    Cases = maps:get(cases, Opts, 100),
    Base = maps:get(base, Opts, 0),
    T0 = erlang:monotonic_time(microsecond),
    Res = case os:getenv("BT_PROP_REPLAY") of
        false -> run_cases(Gen, Check, ClassB, SelB, Base, 1, Cases, Opts, 0);
        RS ->
            Seq = [list_to_integer(X) || X <- string:tokens(RS, ",")],
            {O, Rc, _, V} = eval(Gen, Check, {replay, list_to_tuple(Seq)}, 1000),
            #{result => replay, outcome => O, choices => Rc, value => fmt(V)}
    end,
    T1 = erlang:monotonic_time(microsecond),
    Report = Res#{name => <<ClassB/binary, ">>", SelB/binary>>,
                  base => Base, cases => Cases,
                  spans => maps:get(spans, Opts, false),
                  total_us => T1 - T0},
    case maps:get(out, Opts, undefined) of
        undefined -> ok;
        Out -> ok = file:write_file(to_bin(Out), io_lib:format("~p.~n", [Report]), [append])
    end,
    Report.

run_cases(_Gen, _Check, _C, _S, _Base, I, Cases, _Opts, Disc) when I > Cases ->
    #{result => passed, discarded => Disc};
run_cases(Gen, Check, C, S, Base, I, Cases, Opts, Disc) ->
    Seed = case_seed(Base, C, S, 1, I),
    case eval(Gen, Check, {fresh, Seed}, 1000) of
        {pass, _, _, _} -> run_cases(Gen, Check, C, S, Base, I + 1, Cases, Opts, Disc);
        {invalid, _, _, _} -> run_cases(Gen, Check, C, S, Base, I + 1, Cases, Opts, Disc + 1);
        {{fail, Sig, Text}, Rec, Spans, Value} ->
            Ts = erlang:monotonic_time(microsecond),
            {Best, BestVal, BestText, Evals, Steps, Stop} =
                shrink(Gen, Check, Sig, Rec, Spans, Value, Text, Opts),
            Te = erlang:monotonic_time(microsecond),
            #{result => failed, failing_case => I, discarded => Disc,
              signature => Sig,
              original_value => fmt(Value), original_len => length(Rec),
              original_text => Text,
              shrunk_value => fmt(BestVal), shrunk_choices => Best,
              shrunk_text => BestText,
              shrink_evals => Evals, shrink_steps => Steps,
              shrink_stop => Stop, shrink_us => Te - Ts}
    end.

fmt(V) -> iolist_to_binary(io_lib:format("~0p", [V])).

%% ----------------------------------------------------------------- shrink
-record(sh, {gen, check, sig, best, spans, value, text,
             evals = 0, steps = 0, budget, deadline, use_spans}).

shrink(Gen, Check, Sig, Rec, Spans, Value, Text, Opts) ->
    St0 = #sh{gen = Gen, check = Check, sig = Sig, best = Rec, spans = Spans,
              value = Value, text = Text,
              budget = maps:get(budget, Opts, 2000),
              deadline = erlang:monotonic_time(millisecond) + 10000,
              use_spans = maps:get(spans, Opts, false)},
    St = loop(St0),
    Stop = case exhausted(St) of true -> limit; false -> fixpoint end,
    {St#sh.best, St#sh.value, St#sh.text, St#sh.evals, St#sh.steps, Stop}.

exhausted(#sh{evals = E, budget = B, deadline = D}) ->
    E >= B orelse erlang:monotonic_time(millisecond) >= D.

loop(St0) ->
    Before = St0#sh.best,
    St1 = case St0#sh.use_spans of
        true -> pass_spans(St0);
        false -> St0
    end,
    St2 = pass_delete(St1),
    St3 = pass_zero(St2),
    St4 = pass_minimise(St3),
    St5 = pass_decrement(St4),
    St6 = pass_sort(St5),
    case St6#sh.best =:= Before orelse exhausted(St6) of
        true -> St6;
        false -> loop(St6)
    end.

%% Try a candidate. Answers {true, St'} if accepted.
try_seq(Cand, St) ->
    case exhausted(St) orelse not shortlex_lt(Cand, St#sh.best) of
        true -> {false, St};
        false ->
            St1 = St#sh{evals = St#sh.evals + 1},
            case eval(St#sh.gen, St#sh.check, {replay, list_to_tuple(Cand)}, 1000) of
                {{fail, Sig, Text}, Rec, Spans, Value} when Sig =:= St#sh.sig ->
                    case shortlex_lt(Rec, St#sh.best) of
                        true ->
                            {true, St1#sh{best = Rec, spans = Spans, value = Value,
                                          text = Text, steps = St1#sh.steps + 1}};
                        false -> {false, St1}
                    end;
                _ -> {false, St1}
            end
    end.

shortlex_lt(A, B) ->
    LA = length(A), LB = length(B),
    LA < LB orelse (LA =:= LB andalso A < B).

%% Pass 1: delete blocks of k at every position (from the end).
pass_delete(St) -> lists:foldl(fun(K, S) -> del_k(K, length(S#sh.best) - K, S) end, St, [8, 4, 2, 1]).
del_k(_K, I, St) when I < 0 -> St;
del_k(K, I, St) ->
    B = St#sh.best,
    case I + K =< length(B) of
        false -> del_k(K, I - 1, St);
        true ->
            {_, St1} = try_seq(delete(B, I, K), St),
            del_k(K, min(I - 1, length(St1#sh.best) - K), St1)
    end.

%% Pass 2: zero blocks.
pass_zero(St) -> lists:foldl(fun(K, S) -> zero_k(K, length(S#sh.best) - K, S) end, St, [8, 4, 2, 1]).
zero_k(_K, I, St) when I < 0 -> St;
zero_k(K, I, St) ->
    B = St#sh.best,
    case I + K =< length(B) of
        false -> zero_k(K, I - 1, St);
        true ->
            Blk = lists:sublist(B, I + 1, K),
            St1 = case lists:all(fun(X) -> X =:= 0 end, Blk) of
                true -> St;
                false -> element(2, try_seq(replace(B, I, lists:duplicate(K, 0)), St))
            end,
            zero_k(K, min(I - 1, length(St1#sh.best) - K), St1)
    end.

%% Pass 3: binary search each choice towards 0.
pass_minimise(St) -> min_i(length(St#sh.best) - 1, St).
min_i(I, St) when I < 0 -> St;
min_i(I, St) ->
    B = St#sh.best,
    case I < length(B) of
        false -> min_i(I - 1, St);
        true ->
            V = lists:nth(I + 1, B),
            St1 = case V > 0 of
                true -> bisect(I, V, St);
                false -> St
            end,
            min_i(I - 1, St1)
    end.

bisect(I, V, St) ->
    case try_seq(set(St#sh.best, I, 0), St) of
        {true, St1} -> St1;
        {false, St1} -> bisect(I, 0, V, St1)
    end.
%% Invariant: Lo does not fail (as far as we know), Hi is the current value.
bisect(I, Lo, Hi, St) when Lo + 1 >= Hi -> St;
bisect(I, Lo, Hi, St) ->
    case I < length(St#sh.best) andalso lists:nth(I + 1, St#sh.best) =:= Hi of
        false -> St;
        true ->
            Mid = (Lo + Hi) div 2,
            case try_seq(set(St#sh.best, I, Mid), St) of
                {true, St1} -> bisect(I, Lo, Mid, St1);
                {false, St1} -> bisect(I, Mid, Hi, St1)
            end
    end.

%% Pass 4: decrement a choice and delete k after it.
pass_decrement(St) -> lists:foldl(fun(K, S) -> dec_k(K, length(S#sh.best) - 1, S) end, St, [8, 4, 2, 1]).
dec_k(_K, I, St) when I < 0 -> St;
dec_k(K, I, St) ->
    B = St#sh.best,
    St1 = case I < length(B) andalso lists:nth(I + 1, B) > 0 of
        true ->
            B1 = set(B, I, lists:nth(I + 1, B) - 1),
            Cand = case I + 1 + K =< length(B1) of
                true -> delete(B1, I + 1, K);
                false -> lists:sublist(B1, I + 1)
            end,
            element(2, try_seq(Cand, St));
        false -> St
    end,
    dec_k(K, min(I - 1, length(St1#sh.best) - 1), St1).

%% Pass 5: sort blocks.
pass_sort(St) -> lists:foldl(fun(K, S) -> sort_k(K, length(S#sh.best) - K, S) end, St, [8, 4, 2]).
sort_k(_K, I, St) when I < 0 -> St;
sort_k(K, I, St) ->
    B = St#sh.best,
    St1 = case I + K =< length(B) of
        true -> element(2, try_seq(replace(B, I, lists:sort(lists:sublist(B, I + 1, K))), St));
        false -> St
    end,
    sort_k(K, min(I - 1, length(St1#sh.best) - K), St1).

%% Pass 6 (optional): delete, then zero, whole spans, largest first.
pass_spans(St0) ->
    St1 = span_each(fun(S, E, B) -> delete(B, S, E - S) end, St0),
    span_each(fun(S, E, B) -> replace(B, S, lists:duplicate(E - S, 0)) end, St1).

span_each(Edit, St) ->
    Spans = lists:usort(fun({S1, E1}, {S2, E2}) -> {E1 - S1, -S1} >= {E2 - S2, -S2} end,
                        St#sh.spans),
    span_each(Edit, Spans, St#sh.best, St).
span_each(_Edit, [], _Orig, St) -> St;
span_each(Edit, [{S, E} | Rest], Orig, St) ->
    case St#sh.best =/= Orig of
        true -> span_each(Edit, St);  % spans changed: recompute
        false ->
            case E =< length(Orig) of
                true ->
                    {_, St1} = try_seq(Edit(S, E, Orig), St),
                    case exhausted(St1) of
                        true -> St1;
                        false -> span_each(Edit, Rest, Orig, St1)
                    end;
                false -> span_each(Edit, Rest, Orig, St)
            end
    end.

delete(L, I, K) -> lists:sublist(L, I) ++ lists:nthtail(min(length(L), I + K), L).
replace(L, I, New) -> lists:sublist(L, I) ++ New ++ lists:nthtail(min(length(L), I + length(New)), L).
set(L, I, V) -> replace(L, I, [V]).

%% ------------------------------------------------------------------ misc
sample(Gen, N, Seed) ->
    [begin
         {_, _, _, V} = eval(Gen, fun(_) -> true end, {fresh, case_seed(Seed, <<"sample">>, <<>>, 1, I)}, 1000),
         V
     end || I <- lists:seq(1, N)].

env_opts() ->
    E = fun(K) -> os:getenv(K) end,
    M0 = #{},
    M1 = case E("BT_PROP_SPANS") of "1" -> M0#{spans => true}; _ -> M0 end,
    M2 = case E("BT_PROP_BASE") of false -> M1; B -> M1#{base => list_to_integer(B)} end,
    M3 = case E("BT_PROP_BUDGET") of false -> M2; Bu -> M2#{budget => list_to_integer(Bu)} end,
    case E("BT_PROP_OUT") of false -> M3; O -> M3#{out => list_to_binary(O)} end.

norm_opts(M) when is_map(M) ->
    maps:from_list([{to_atom(K), unwrap(V)} || {K, V} <- maps:to_list(M)]).

to_atom(K) when is_atom(K) -> K;
to_atom({beamtalk_string, B}) -> binary_to_atom(B);
to_atom(K) when is_binary(K) -> binary_to_atom(K).

unwrap({beamtalk_string, B}) -> B;
unwrap(V) -> V.

to_bin({beamtalk_string, B}) -> B;
to_bin(B) when is_binary(B) -> B;
to_bin(A) when is_atom(A) -> atom_to_binary(A);
to_bin(L) when is_list(L) -> iolist_to_binary(L).
