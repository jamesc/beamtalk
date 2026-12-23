%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%% exact total order: term order, ties (1 vs 1.0) by the exact key order
-compile({inline,[lt/2]}).
lt(A,B) -> if A < B -> true; A == B -> tie_lt(A,B); true -> false end.
tie_lt(A,B) when A =:= B -> false;
tie_lt(A,B) -> [{K,_}|_] = maps:to_list(maps:iterator(#{A=>[],B=>[]},ordered)), K =:= A.
%% sorted, exact, unique
usort(L) -> uniq(lists:sort(L)).
uniq([A|[B|_]=T]) when A == B -> run(T,A,[A]);
uniq([A|T]) -> [A|uniq(T)];
uniq([]) -> [].
run([B|T],A,Acc) when A == B -> run(T,A,[B|Acc]);
run(T,_,Acc) -> [K||{K,_}<-maps:to_list(maps:iterator(maps:from_keys(Acc,[]),ordered))]++uniq(T).
