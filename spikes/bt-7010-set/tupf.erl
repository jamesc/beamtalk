%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(tupf).
%% Option 6 again, with the short-list paths tuned (see small.erl):
%% `add:` and `remove:` find the place first and stop there, then copy without comparing;
%% the walks over two lists compare in the order today's code does.
%% no export_all: the compiler then knows the types in the local walks
-export([from_list/1,as_list/1,size/1,do/2,includes/2,add/2,remove/2,union/2,intersection/2,difference/2,is_subset_of/2]).
-compile({no_auto_import,[size/1]}).
-compile({inline,[nl/2,form/1,as_list/1]}).
-include("exact.hrl").
-define(T,32).
e(#{elements:=X})->X.
%% a new map costs less than updating the old one
nl(_,X)->#{'$beamtalk_class'=>'Set',elements=>X}.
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
 L when is_list(L)->case pos(E,L,0) of found->S; I->nl(S,form(put_at(I,E,L))) end;
 T->case find(E,T) of I when I > 0->S; I->nl(S,erlang:insert_element(-I,T,E)) end end.
%% `found`, or how many elements stay before E
pos(E,[H|T],I) when H < E->pos(E,T,I+1);
pos(E,[H|_],I) when E < H->I;
pos(E,[H|_],_) when E =:= H->found;
pos(E,[H|T],I)->case tie_lt(E,H) of true->I; false->pos(E,T,I+1) end;
pos(_,[],I)->I.
put_at(0,E,L)->[E|L]; put_at(I,E,[H|T])->[H|put_at(I-1,E,T)].
remove(S,E)->case e(S) of
 L when is_list(L)->case lists:member(E,L) of true->nl(S,rm(E,L)); false->S end;
 T->case find(E,T) of I when I < 0->S; I->T1=erlang:delete_element(I,T),nl(S,case tuple_size(T1) > ?T of true->T1; false->tuple_to_list(T1) end) end end.
rm(E,[H|T]) when E=:=H->T; rm(E,[H|T])->[H|rm(E,T)].
union(A,B)->nl(A,form(mg(as_list(A),as_list(B)))).
mg([],Y)->Y; mg(X,[])->X;
mg([A|T],[B|U]) when A=:=B->[A|mg(T,U)];
mg([A|T],[B|_]=Y) when A < B->[A|mg(T,Y)];
mg([A|_]=X,[B|U]) when A > B->[B|mg(X,U)];
mg([A|T]=X,[B|U]=Y)->case tie_lt(A,B) of true->[A|mg(T,Y)];false->[B|mg(X,U)] end.
intersection(A,B)->nl(A,form(it(as_list(A),as_list(B)))).
it([],_)->[]; it(_,[])->[];
it([A|T]=X,[B|U]=Y)->if A =:= B->[A|it(T,U)];
 A == B->case tie_lt(A,B) of true->it(T,Y);false->it(X,U) end;
 A < B->it(T,Y); true->it(X,U) end.
difference(A,B)->nl(A,form(df(as_list(A),as_list(B)))).
df([],_)->[]; df(X,[])->X;
df([A|T]=X,[B|U]=Y)->if A =:= B->df(T,U);
 A == B->case tie_lt(A,B) of true->[A|df(T,Y)];false->df(X,U) end;
 A < B->[A|df(T,Y)]; true->df(X,U) end.
is_subset_of(#{elements:=A},#{elements:=B})->subs(A,B).
subs(A,B) when is_list(A),is_list(B)->sub(A,B);
subs(A,B) when is_list(A)->sub(A,tuple_to_list(B));
subs(_,B) when is_list(B)->false;
subs(A,B)->tuple_size(A) =< tuple_size(B) andalso sub(tuple_to_list(A),tuple_to_list(B)).
sub([],_)->true; sub(_,[])->false;
sub([A|T]=X,[B|U])->if A =:= B->sub(T,U);
 A == B->case tie_lt(A,B) of true->false;false->sub(X,U) end;
 A < B->false; true->sub(X,U) end.
