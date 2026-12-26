#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% A plain load on a node with more exports and modules, without Beamtalk.
us(F)->T0=erlang:monotonic_time(nanosecond),F(),(erlang:monotonic_time(nanosecond)-T0)/1000.
med(L)->lists:nth((length(L)+1) div 2,lists:sort(L)).
mod(M,K)->Ns=[list_to_atom("f"++integer_to_list(I))||I<-lists:seq(1,K)],{ok,M,B}=compile:forms([{attribute,1,module,M},{attribute,1,export,[{N,0}||N<-Ns]}]++[{function,1,N,0,[{clause,1,[],[],[{atom,1,a}]}]}||N<-Ns],[]),B.
main(_)->P=[{list_to_atom("p"++integer_to_list(I)),mod(list_to_atom("p"++integer_to_list(I)),1)}||I<-lists:seq(1,450)],
 T=fun(K,Tag)->io:format("~s: plain load ~.1f us~n",[Tag,med([us(fun()->code:load_binary(M,"x",B) end)||{M,B}<-lists:sublist(P,K*50+1,50)])]) end,
 T(0,"plain node"),
 [begin M=list_to_atom("big"++integer_to_list(I)),code:load_binary(M,"x",mod(M,5000)) end||I<-lists:seq(1,6)],T(1,"+ 6 modules with 30,000 exports"),
 Sm=[{list_to_atom("s"++integer_to_list(I)),mod(list_to_atom("s"++integer_to_list(I)),1)}||I<-lists:seq(1,4000)],ok=code:atomic_load([{M,"x",B}||{M,B}<-Sm]),T(2,"+ 4,000 modules with 12,000 exports").
