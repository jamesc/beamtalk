#!/usr/bin/env escript
exp() -> #{<<"Phase0>>T1">> => [1,101,0], <<"Phase0>>T2">> => [1,0,1,0,0], <<"Phase0>>T3">> => [0,201],
  <<"Phase0>>T4">> => [1,0,0,1,0,0,1,0,0,0], <<"Phase0>>T5">> => [5,1,5,0], <<"Phase0>>T6">> => [50],
  <<"Phase0>>T7">> => [0,5], <<"Phase0>>T8">> => [0,10], <<"Phase0>>T9">> => [1,0,1,1,0],
  <<"Phase0>>T10">> => [1,0,0,0,1,255,0,0]}.
main(Files) ->
    Rs = lists:append([parse(F) || F <- Files]),
    Tab = lists:foldl(fun(R, Acc) ->
        N = maps:get(name, R), S = maps:get(spans, R),
        case maps:find(N, exp()) of
            error -> Acc;
            {ok, E} ->
                Key = {N, S},
                {H, F, M, Ev, Misses} = maps:get(Key, Acc, {0, 0, 0, [], []}),
                case maps:get(result, R) of
                    passed -> Acc#{Key => {H, F + 1, M, Ev, Misses}};
                    failed ->
                        C = maps:get(shrunk_choices, R), E2 = [maps:get(shrink_evals, R) | Ev],
                        case C =:= E of
                            true -> Acc#{Key => {H + 1, F, M, E2, Misses}};
                            false -> Acc#{Key => {H, F, M + 1, E2, [{maps:get(base, R), maps:get(shrunk_value, R)} | Misses]}}
                        end
                end
        end end, #{}, Rs),
    [io:format("~s spans=~p hit ~p notfound ~p miss ~p evals(max) ~p misses ~s~n",
               [N, S, H, F, M, lists:max([0|Ev]), fmt_m(Ms)]) || {{N, S}, {H, F, M, Ev, Ms}} <- lists:sort(maps:to_list(Tab))],
    ok.
fmt_m(Ms) -> string:join([io_lib:format("b~p:~s", [B, V]) || {B, V} <- lists:sort(Ms)], "; ").
parse(F) -> {ok, B} = file:read_file(F), p(binary_to_list(B)).
p(S) -> case erl_scan:tokens([], S, 1) of
        {done, {ok, Toks, _}, Rest} -> {ok, T} = erl_parse:parse_term(Toks), [T | p(Rest)];
        _ -> [] end.
