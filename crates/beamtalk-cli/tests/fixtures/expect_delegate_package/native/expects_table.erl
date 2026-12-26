%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(expects_table).
-moduledoc "Backs Table.".
-export([new/0, double/1, triple/1, add/2]).
-doc "Makes the table.".
-spec new() -> map().
new() ->
    #{'$beamtalk_class' => 'Table', '__class_mod__' => 'bt@expects@table', tab => ets:new(expects_table, [public])}.
-doc "Doubles.".
-spec double(integer()) -> integer().
double(N) -> 2 * N.
-doc "Triples.".
-spec triple(integer()) -> integer().
triple(N) -> 3 * N.
-doc "Adds to the table's sum.".
-spec add(map(), integer()) -> integer().
add(#{tab := Tab}, N) -> ets:update_counter(Tab, sum, N, {sum, 0}).
