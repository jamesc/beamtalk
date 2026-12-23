%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(small).
%% Small sets: ns per call, averaged over every place an element can have in the
%% order, because today's `add:` stops at that place. Best of 7, versions in turn.
-compile(export_all). -compile(nowarn_export_all).
%% `add:` of a new string to 10 elements, by its place (0 = before all others), and the
%% one element that b3.erl adds (last line).
places()->Srt=lists:sort(b3:el(str,21)),{In,Out}=split(Srt,[],[]),
 io:format("~nplace ~8s ~8s ~8s~n",[today,tup32,tupf]),
 [pl(I,In,X)||{I,X}<-lists:zip(lists:seq(0,10),Out)],
 rand:seed(exsss,{1,2,3}),All=bench:shuffle(b3:el(str,15)),
 E=lists:sublist(All,10),Ad=lists:last(All),pl(length([X||X<-E,X<Ad]),E,Ad).
pl(I,In,X)->Ms=[beamtalk_set,tup32,tupf],Fs=[begin A=M:from_list(In),fun()->M:add(A,X) end end||M<-Ms],
 Rs=[[t(G)||G<-Fs]||_<-lists:seq(1,7)],
 io:format("~5w ~8.1f ~8.1f ~8.1f~n",[I|[lists:min([lists:nth(K,R)||R<-Rs])||K<-[1,2,3]]]).
main()->io:format("~-4s ~4s ~-14s ~8s ~8s ~8s~n",[kind,n,op,today,tup32,tupf]),
 [one(K,N)||K<-[atom,str,tup],N<-[1,3,10,20,31,33,50,100]],
 places().
one(K,N)->Srt=lists:sort(b3:el(K,2*N+1)),
 {In,Out}=split(Srt,[],[]),rand:seed(exsss,{1,2,3}),Sh=bench:shuffle(In),Half=lists:sublist(Srt,N),
 Ms=[beamtalk_set,tup32,tupf],
 Ss=[{M,M:from_list(In),M:from_list(In),M:from_list(Half)}||M<-Ms],
 Ops=[{add_new,fun(M,A,_,_)->[M:add(A,X)||X<-Out] end,N+1},{add_present,fun(M,A,_,_)->[M:add(A,X)||X<-In] end,N},
  {remove,fun(M,A,_,_)->[M:remove(A,X)||X<-In] end,N},{remove_abs,fun(M,A,_,_)->[M:remove(A,X)||X<-Out] end,N+1},
  {includes,fun(M,A,_,_)->[M:includes(A,X)||X<-In] end,N},{inc_absent,fun(M,A,_,_)->[M:includes(A,X)||X<-Out] end,N+1},
  {withAll,fun(M,_,_,_)->M:from_list(Sh) end,1},{do,fun(M,A,_,_)->M:do(A,fun(_)->ok end) end,1},
  {union,fun(M,A,_,B)->M:union(A,B) end,1},{inter,fun(M,A,_,B)->M:intersection(A,B) end,1},
  {diff,fun(M,A,_,B)->M:difference(A,B) end,1},{subset,fun(M,A,C,_)->M:is_subset_of(A,C) end,1}],
 [begin Fs=[fun()->F(M,A,C,B) end||{M,A,C,B}<-Ss],
   Rs=[[t(G)/D||G<-Fs]||_<-lists:seq(1,7)],
   [T,P,Q]=[lists:min([lists:nth(I,R)||R<-Rs])||I<-[1,2,3]],
   io:format("~-4w ~4w ~-14w ~8.1f ~8.1f ~8.1f  x~.2f x~.2f~n",[K,N,O,T,P,Q,P/T,Q/T]) end||{O,F,D}<-Ops].
split([A,B|T],I,O)->split(T,[B|I],[A|O]); split([A],I,O)->{lists:reverse(I),lists:reverse([A|O])}.
t(F)->b3:lp(F,20),T0=erlang:monotonic_time(nanosecond),b3:lp(F,20),D=max(100,erlang:monotonic_time(nanosecond)-T0) div 20,
 R=max(5,min(30000,3000000 div max(1,D))),garbage_collect(),S=erlang:monotonic_time(nanosecond),b3:lp(F,R),(erlang:monotonic_time(nanosecond)-S)/R.
