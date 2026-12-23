%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(check).
-compile(export_all).
g()->case rand:uniform(6) of 1->rand:uniform(12);2->float(rand:uniform(12));3->{rand:uniform(3),1.0*rand:uniform(2)};4->{rand:uniform(3),rand:uniform(2)};5->[rand:uniform(5)];6->list_to_atom("a"++integer_to_list(rand:uniform(60))) end.
main()->[begin rand:seed(exsss,{7,7,I}),one(M,I) end||M<-[tupf,tup32,lt32,treap_s,treap_r,treap_bad,hyb_0,hyb_32,hyb_128],I<-lists:seq(1,1500)],io:format("model check ok~n").
ls(M,L)->M:from_list(L).
one(M,I)-> L=[g()||_<-lists:seq(1,rand:uniform(1+I rem 160))],K=[g()||_<-lists:seq(1,rand:uniform(1+I rem 160))],E=g(),
 A=ls(M,L),B=ls(M,K),Sh=[X||{_,X}<-lists:sort([{rand:uniform(),X}||X<-L])],
 A=lists:foldl(fun(X,S)->M:add(S,X) end,ls(M,[]),Sh),
 Ref=treap_s:usort(L),Ref=M:as_list(A),true=length(Ref)=:=M:size(A),
 %% same order as today, up to the ties
 true=lists:map(fun num/1,Ref)==lists:map(fun num/1,beamtalk_set:as_list(beamtalk_set:from_list(L))),
 put(d,[]),M:do(A,fun(X)->put(d,[X|get(d)]) end),Ref=lists:reverse(get(d)),
 eq(M:union(A,B),ls(M,L++K)),eq(M:intersection(A,B),ls(M,[X||X<-L,lists:member(X,K)])),eq(M:difference(A,B),ls(M,[X||X<-L,not lists:member(X,K)])),
 eq(M:remove(A,E),ls(M,[X||X<-L,X=/=E])),true=M:includes(A,E)=:=lists:member(E,L),
 true=M:is_subset_of(A,B)=:=lists:all(fun(X)->lists:member(X,K) end,L),true=M:is_subset_of(M:intersection(A,B),A).
eq(X,X)->ok.
num(X)->X.
