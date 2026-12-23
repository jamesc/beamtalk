%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(proto).
-compile(export_all).
from_list(L) -> #{'$beamtalk_class' => 'Set', elements => maps:from_keys(L, [])}.
as_list(#{'$beamtalk_class' := 'Set', elements := M}) when is_map(M) -> ordered(lists:sort(maps:keys(M))).
ordered(S) -> case ties(S) of false -> S; true -> fix(S) end.
ties([A | [B | _] = T]) -> A == B orelse ties(T);
ties(_) -> false.
fix(S) -> S.
do(S, F) -> lists:foreach(F, as_list(S)), nil.
includes(#{'$beamtalk_class' := 'Set', elements := M}, E) when is_map(M) -> is_map_key(E, M).
add(#{'$beamtalk_class' := 'Set', elements := M}=S, E) when is_map(M) -> S#{elements := M#{E => []}}.
remove(#{'$beamtalk_class' := 'Set', elements := M}=S, E) when is_map(M) -> S#{elements := maps:remove(E, M)}.
union(#{elements := A}=S, #{elements := B}) -> S#{elements := maps:merge(A, B)}.
inter(#{elements := A}=S, #{elements := B}) -> S#{elements := maps:intersect(A, B)}.
inter2(#{elements := A}=S, #{elements := B}) -> S#{elements := maps:with(maps:keys(A), B)}.
diff(#{elements := A}=S, #{elements := B}) -> S#{elements := maps:without(maps:keys(B), A)}.
diff2(#{elements := A}=S, #{elements := B}) -> S#{elements := #{K => [] || K := _ <- A, not is_map_key(K, B)}}.
usub(#{elements := A}, #{elements := B}) -> map_size(A) =< map_size(B) andalso sub(maps:next(maps:iterator(A)), B).
sub(none,_)->true; sub({K,_,I},B)-> is_map_key(K,B) andalso sub(maps:next(I),B).
