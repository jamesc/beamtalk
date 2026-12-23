%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(tup32).
%% Option 6: sorted list up to 32, sorted tuple with binary search above
-compile(export_all). -compile(nowarn_export_all).
-include("exact.hrl").
-define(T,32).
e(#{elements:=X})->X.
nl(S,X)->S#{elements:=X}.
form(L)->case length(L) > ?T of true->list_to_tuple(L); false->L end.
from_list(L)->#{'$beamtalk_class'=>'Set',elements=>form(usort(L))}.
as_list(S)->case e(S) of L when is_list(L)->L; T->tuple_to_list(T) end.
size(S)->case e(S) of L when is_list(L)->length(L); T->tuple_size(T) end.
do(S,F)->case e(S) of L when is_list(L)->lists:foreach(F,L); T->each(1,tuple_size(T),T,F) end,nil.
each(I,N,_,_) when I > N->ok; each(I,N,T,F)->F(element(I,T)),each(I+1,N,T,F).
%% index of E, or the negated index where it would go
find(E,T)->find(E,T,1,tuple_size(T)).
find(_,_,Lo,Hi) when Lo > Hi-> -Lo;
find(E,T,Lo,Hi)->M=(Lo+Hi) bsr 1,X=element(M,T),
 if E < X->find(E,T,Lo,M-1); E > X->find(E,T,M+1,Hi); E =:= X->M;
    true->case tie_lt(E,X) of true->find(E,T,Lo,M-1); false->find(E,T,M+1,Hi) end end.
includes(S,E)->case e(S) of L when is_list(L)->lists:member(E,L); T->find(E,T) > 0 end.
add(S,E)->case e(S) of
 L when is_list(L)->case lists:member(E,L) of true->S; false->nl(S,form(in(E,L))) end;
 T->case find(E,T) of I when I > 0->S; I->nl(S,erlang:insert_element(-I,T,E)) end end.
in(E,[H|T]=L)->case lt(E,H) of true->[E|L];false->[H|in(E,T)] end; in(E,[])->[E].
remove(S,E)->case e(S) of
 L when is_list(L)->case lists:member(E,L) of true->nl(S,rm(E,L)); false->S end;
 T->case find(E,T) of I when I < 0->S; I->T1=erlang:delete_element(I,T),nl(S,case tuple_size(T1) > ?T of true->T1; false->tuple_to_list(T1) end) end end.
rm(E,[H|T]) when E=:=H->T; rm(E,[H|T])->[H|rm(E,T)].
union(A,B)->nl(A,form(mg(as_list(A),as_list(B)))).
mg([],Y)->Y; mg(X,[])->X;
mg([A|T],[B|U]) when A=:=B->[A|mg(T,U)];
mg([A|T]=X,[B|U]=Y)->case lt(A,B) of true->[A|mg(T,Y)];false->[B|mg(X,U)] end.
intersection(A,B)->nl(A,form(it(as_list(A),as_list(B)))).
it([],_)->[]; it(_,[])->[];
it([A|T],[B|U]) when A=:=B->[A|it(T,U)];
it([A|T]=X,[B|U]=Y)->case lt(A,B) of true->it(T,Y);false->it(X,U) end.
difference(A,B)->nl(A,form(df(as_list(A),as_list(B)))).
df([],_)->[]; df(X,[])->X;
df([A|T],[B|U]) when A=:=B->df(T,U);
df([A|T]=X,[B|U]=Y)->case lt(A,B) of true->[A|df(T,Y)];false->df(X,U) end.
is_subset_of(A,B)->?MODULE:size(A) =< ?MODULE:size(B) andalso sub(as_list(A),as_list(B)).
sub([],_)->true; sub(_,[])->false;
sub([A|T],[B|U]) when A=:=B->sub(T,U);
sub([A|_]=X,[B|U])->case lt(B,A) of true->sub(X,U);false->false end.
