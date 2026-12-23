%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(bench).
-compile(export_all).
t(F, N) -> % ns per call, best of 7 in fresh-ish loop
  erlang:garbage_collect(),
  lists:min([begin T0=erlang:monotonic_time(nanosecond), loop(F,N), (erlang:monotonic_time(nanosecond)-T0)/N end || _ <- lists:seq(1,7)]).
loop(_,0)->ok; loop(F,N)->F(),loop(F,N-1).
shuffle(L) -> [X || {_,X} <- lists:sort([{rand:uniform(),X}||X<-L])].
elems(int,N)->shuffle(lists:seq(1,N));
elems(atom,N)->shuffle([list_to_atom("sel_"++integer_to_list(I)) || I<-lists:seq(1,N)]);
elems(str,N)->shuffle([{beamtalk_string,<<"name-",(integer_to_binary(I))/binary>>} || I<-lists:seq(1,N)]).
ops(old)-> {beamtalk_set,#{from=>from_list,do=>do,list=>as_list,inc=>includes,add=>add,'rem'=>remove,u=>union,i=>intersection,d=>difference,s=>is_subset_of}};
ops(new)-> {proto,#{from=>from_list,do=>do,list=>as_list,inc=>includes,add=>add,'rem'=>remove,u=>union,i=>inter,d=>diff2,s=>usub}}.
main() ->
  rand:seed(exsss,{1,2,3}),
  [ run(K,N) || K<-[int,atom,str], N<-[3,10,30,100,1000,10000,100000]].
run(K,N) ->
  E=elems(K,N), E2 = lists:nthtail(N div 2,E) ++ [{x,I}||I<-lists:seq(1,N)], B=lists:sublist(E2,N),
  Q=lists:sublist(E,min(N,16)),
  R=max(1,min(100000,300000 div N)), Miss=zzz_missing,
  Rs=[begin {M,O}=ops(V), S=M:(maps:get(from,O))(E), S1=M:(maps:get(from,O))(B), S0=M:(maps:get(from,O))(E),
     G=fun(F)->t(F,R) end, A=fun(X)->maps:get(X,O) end, Nop=fun(_)->ok end,
     Coll=fun()-> M:(A(from))([ {X} || X <- M:(A(list))(S)]) end,
     {IncF,AddF,RemF,UF,IF,DF,SF,DoF,LF}={A(inc),A(add),A('rem'),A(u),A(i),A(d),A(s),A(do),A(list)},
     [{inc,G(fun()->[M:IncF(S,X)||X<-Q] end)/length(Q)},{add,G(fun()->M:AddF(S,Miss) end)},{'rem',G(fun()->M:RemF(S,hd(Q)) end)},
      {from,G(fun()->M:(from_list)(E) end)},{do,G(fun()->M:DoF(S,Nop) end)},{collect,G(Coll)},{list,G(fun()->M:LF(S) end)},
      {union,G(fun()->M:UF(S,S1) end)},{inter,G(fun()->M:IF(S,S1) end)},{diff,G(fun()->M:DF(S,S1) end)},{subset,G(fun()->M:SF(S,S0) end)},
      {eq,G(fun()->S=:=S0 end)},{words,erts_debug:flat_size(S)-erts_debug:flat_size(E)+2*N}] end || V<-[old,new]],
  [Old,New]=Rs,
  io:format("~n~s n=~p~n",[K,N]),
  [io:format("  ~-8s ~12.1f ~12.1f  x~.2f~n",[X,a(O),a(W),a(W)/max(a(O),0.01)]) || {{X,O},{X,W}}<-lists:zip(Old,New)].
a(X)->float(X).
