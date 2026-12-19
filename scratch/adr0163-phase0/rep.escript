#!/usr/bin/env escript
main(Fs) -> [begin {ok,B}=file:read_file(F), [case maps:get(name,R) of
   N when N =:= <<"Phase0>>P1">>; N =:= <<"Phase0>>P2">> ->
     io:format("~s ~s: ~0P~n    value ~s~n",[filename:basename(F), N, maps:get(outcome,R), 12, maps:get(value,R)]);
   _ -> ok end || R <- p(binary_to_list(B))] end || F <- Fs], ok.
p(S) -> case erl_scan:tokens([], S, 1) of {done,{ok,T,_},R} -> {ok,X}=erl_parse:parse_term(T),[X|p(R)]; _ -> [] end.
