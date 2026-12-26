%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% Load of an empty module, plain and with an on_load hook, while the package grows.
-module(ct).
-export([main/0]).
us(F)->T0=erlang:monotonic_time(nanosecond),F(),(erlang:monotonic_time(nanosecond)-T0)/1000.
med(L)->lists:nth((length(L)+1) div 2,lists:sort(L)).
mk(I,Extra)->M=list_to_atom("ctx"++integer_to_list(I)++Extra),
  Fs=[{attribute,1,module,M},{attribute,1,export,[{f,0}]}]++[{attribute,1,on_load,{ol,0}}||Extra=:="ol"]++[{function,1,f,0,[{clause,1,[],[],[{atom,1,false}]}]}]++[{function,1,ol,0,[{clause,1,[],[],[{atom,1,ok}]}]}||Extra=:="ol"],
  {ok,M,B}=compile:forms(Fs,[]),{M,B}.
main()->[E,NS]=init:get_plain_arguments(),N=list_to_integer(NS),code:add_patha(E),logger:set_primary_config(level,critical),
 {ok,_}=application:ensure_all_started(beamtalk_stdlib),_=application:load(pk),
 A=[mk(I,"")||I<-lists:seq(1,300)],O=[mk(I,"ol")||I<-lists:seq(1,300)],
 lists:foldl(fun(K,Done)->[code:ensure_loaded(list_to_atom("bt@pk@pk"++integer_to_list(I)))||I<-lists:seq(Done,K-1)],
   J=case K of 0->0;_->round(math:log2(K/max(1,N div 8)))+1 end,
   PL=lists:sublist(A,J*50+1,50),OL=lists:sublist(O,J*50+1,50),
   io:format("~5b classes ~6b modules: plain ~.1f us  with on_load ~.1f us~n",[K,length(code:all_loaded()),med([us(fun()->{module,_}=code:load_binary(M,"x",B) end)||{M,B}<-PL]),med([us(fun()->{module,_}=code:load_binary(M,"x",B) end)||{M,B}<-OL])]),K end,0,[0,N div 8,N div 4,N div 2,N]),halt().
