%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(lt32).
-compile(export_all). -compile(nowarn_export_all).
-define(T,32).
-define(R,treap_r).
-define(L,hyb_32).
e(#{elements:=X})->X.
isl(S)->is_list(e(S)).
nl(S,L)->S#{elements:=L}.
%% normal form: a list up to 32, a tree above
norm(#{elements:={N,_}}=S) when N > ?T->S; norm(S)->nl(S,?R:as_list(S)).
up(S)->case e(S) of L when is_list(L)->nl(S,{length(L),?R:build(L)}); _->S end.
from_list(L)->U=?R:usort(L),N=length(U),#{'$beamtalk_class'=>'Set',elements=>if N > ?T->{N,?R:build(U)};true->U end}.
as_list(S)->case e(S) of L when is_list(L)->L;_->?R:as_list(S) end.
do(S,F)->case e(S) of L when is_list(L)->lists:foreach(F,L),nil;_->?R:do(S,F) end.
includes(S,E)->case e(S) of L when is_list(L)->lists:member(E,L);_->?R:includes(S,E) end.
size(S)->case e(S) of L when is_list(L)->length(L);{N,_}->N end.
add(S,E)->case e(S) of L when is_list(L)->case lists:member(E,L) of true->S;false->L1=?L:in(E,L),case length(L)<?T of true->nl(S,L1);false->nl(S,{?T+1,?R:build(L1)}) end end;_->?R:add(S,E) end.
remove(S,E)->case e(S) of L when is_list(L)->case lists:member(E,L) of true->nl(S,?L:rm(E,L));false->S end;_->norm(?R:remove(S,E)) end.
union(A,B)->case {e(A),e(B)} of {X,Y} when is_list(X),is_list(Y)->U=?L:mg(X,Y),case length(U) of N when N > ?T->nl(A,{N,?R:build(U)});_->nl(A,U) end;_->?R:union(up(A),up(B)) end.
intersection(A,B)->case {e(A),e(B)} of {X,_} when is_list(X)->nl(A,[E||E<-X,includes(B,E)]);{_,Y} when is_list(Y)->nl(B,[E||E<-Y,includes(A,E)]);_->norm(?R:intersection(A,B)) end.
difference(A,B)->case e(A) of X when is_list(X)->nl(A,[E||E<-X,not includes(B,E)]);_->norm(?R:difference(A,up(B))) end.
is_subset_of(A,B)->?R:sub(as_list(A),as_list(B)).
