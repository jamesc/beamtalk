%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(grow).
%% Builds a set by adding one element after the other, each in a fresh process.
-compile(export_all). -compile(nowarn_export_all).
main(N,Ms)->rand:seed(exsss,{4,5,6}),
 [begin Sh=bench:shuffle(b3:el(K,N)),So=lists:sort(Sh),
  [io:format("~6w ~4w ~-9s ~-12w ~10.1f ms~n",[N,K,O,M,lists:nth(2,lists:sort([one(M,L)||_<-[1,2,3]]))/1000])||{O,L}<-[{"shuffled",Sh},{"ascending",So}],M<-Ms] end||K<-[atom,str,tup]].
one(M,L)->Me=self(),spawn_link(fun()->{T,S}=timer:tc(fun()->lists:foldl(fun(E,A)->M:add(A,E) end,M:from_list([]),L) end),true=M:size(S)=:=length(L),Me!{t,T} end),receive {t,T}->T end.
%% One run per cell, for the large size.
once(K,N,Ms)->rand:seed(exsss,{4,5,6}),Sh=bench:shuffle(b3:el(K,N)),
 [io:format("~6w ~4w ~-9s ~-12w ~10.1f ms (one run)~n",[N,K,O,M,one(M,L)/1000])||{O,L}<-[{"shuffled",Sh},{"ascending",lists:sort(Sh)}],M<-Ms].
