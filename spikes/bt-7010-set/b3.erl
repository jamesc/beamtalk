%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(b3).
-compile(export_all).
%% ns per call: calibrate to ~2ms, best of 5
t(F)->garbage_collect(),F(),T0=erlang:monotonic_time(nanosecond),F(),D=max(50,erlang:monotonic_time(nanosecond)-T0),R=max(1,min(40000,2000000 div D)),
 lists:min([begin S=erlang:monotonic_time(nanosecond),lp(F,R),(erlang:monotonic_time(nanosecond)-S)/R end||_<-lists:seq(1,5)]).
lp(_,0)->ok;lp(F,N)->F(),lp(F,N-1).
el(atom,N)->[list_to_atom("sel_"++integer_to_list(I))||I<-lists:seq(1,N)];
el(str,N)->[{beamtalk_string,<<"name-",(integer_to_binary(I))/binary>>}||I<-lists:seq(1,N)];
el(tup,N)->[{list_to_atom("sel_"++integer_to_list(I rem 50)),I}||I<-lists:seq(1,N)].
main(Run,Ns)->[one(Run,K,N)||K<-[atom,str,tup],N<-Ns].
one(Run,K,N)->rand:seed(exsss,{1,2,3}),All=bench:shuffle(el(K,N+N div 2)),E=lists:sublist(All,N),E2=lists:nthtail(N div 2,All),
 H=N div 2,Q=lists:sublist(E,8)++lists:sublist(E2,length(E2)-7,8),Srt=lists:sort(E),
 Nop=fun(_)->ok end,Work=fun(X)->erlang:iolist_size(io_lib:write(X)) end,Ad=lists:last(E2),Rm=hd(E),
 [begin A=M:from_list(E),B=M:from_list(E2),C=M:from_list(E),
  R=[{do,t(fun()->M:do(A,Nop) end)},{dowork,t(fun()->M:do(A,Work) end)},{includes,t(fun()->[M:includes(A,X)||X<-Q] end)/16},
   {add,t(fun()->M:add(A,Ad) end)},{remove,t(fun()->M:remove(A,Rm) end)},{withAll,t(fun()->M:from_list(E) end)},{withAllSorted,t(fun()->M:from_list(Srt) end)},
   {union,t(fun()->M:union(A,B) end)},{inter,t(fun()->M:intersection(A,B) end)},{diff,t(fun()->M:difference(A,B) end)},{subset,t(fun()->M:is_subset_of(A,C) end)},{asList,t(fun()->M:as_list(A) end)},
   {eq,t(fun()->A=:=C end)},{size,t(fun()->M:size(A) end)},{words,erts_debug:flat_size(A)-erts_debug:flat_size(E)+2*N}],
  [io:format("~w ~w ~w ~w ~w ~.1f~n",[Run,K,N,M,O,float(V)])||{O,V}<-R] end||M<-[beamtalk_set,hyb_0,hyb_32,hyb_128,treap_s,treap_r,lt32,tup32]],H.
