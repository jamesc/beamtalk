#!/usr/bin/env escript
exp() -> #{"A" => {<<"Phase0>>P2">>, [1,0,1,0,0,0,0,0,1,1,0,0]},
           "B" => {<<"Phase0>>P2">>, [1,1,0,1,0,1,0,0,0,0,0,0]},
           "C" => {<<"Phase0>>P1">>, [1,1,0,0,0,1,0,0,0,0]}}.
main(Fs) ->
  Rows = lists:append([begin
     Bug = string:slice(filename:basename(F), 0, 1),
     {P, E} = maps:get(Bug, exp()),
     {ok, B} = file:read_file(F),
     [{Bug, maps:get(spans, R), maps:get(base, R), maps:get(result, R), maps:get(failing_case, R, none),
       maps:get(shrunk_choices, R, []) =:= E, length(maps:get(shrunk_choices, R, [])), maps:get(shrink_evals, R, 0), maps:get(shrunk_value, R, <<>>),
       maps:get(other, R, [])}
      || R <- p(binary_to_list(B)), maps:get(name, R) =:= P]
   end || F <- Fs]),
  [begin
     Sel = [R || R = {B2, S2, _, _, _, _, _, _, _, _} <- Rows, B2 =:= Bug, S2 =:= S],
     Found = [R || R = {_, _, _, failed, _, _, _, _, _, _} <- Sel],
     Hits = [R || R = {_, _, _, _, _, true, _, _, _, _} <- Sel],
     Cases = [C || {_, _, _, failed, C, _, _, _, _, _} <- Found],
     io:format("bug ~s spans=~p runs ~p found ~p (max failing case ~p) hits ~p shrunk-len ~w evals-max ~p~n",
       [Bug, S, length(Sel), length(Found), lists:max([0|Cases]), length(Hits),
        lists:sort([L || {_, _, _, failed, _, _, L, _, _, _} <- Found]), lists:max([0|[Ev || {_,_,_,_,_,_,_,Ev,_,_} <- Sel]])])
   end || Bug <- ["A", "B", "C"], S <- [false, true]],
  [io:format("  miss ~s spans=~p base ~p: ~s~n", [Bug, S, Base, V]) || {Bug, S, Base, failed, _, false, _, _, V, _} <- Rows, Bug =/= "B"],
  ok.
p(S) -> case erl_scan:tokens([], S, 1) of {done,{ok,T,_},R} -> {ok,X}=erl_parse:parse_term(T),[X|p(R)]; _ -> [] end.
