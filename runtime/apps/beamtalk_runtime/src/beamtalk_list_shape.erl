%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_list_shape).

%%% **DDD Context:** Object System Context

-moduledoc """
The one place that knows a Beamtalk `List` may be an improper Erlang list.

An improper list (`[1 | 2]`, or the `[alias | Ref]` `from` of an aliased
`gen_server:call`) is ordinary OTP data and passes every `is_list/1` guard, so
a comprehension or `lists:` call over it raises `bad_generator` or
`function_clause`. Every renderer walks lists through this leaf module, and so
prints the tail with the cons-literal spelling, `#(1 | 2)` (BT-6740).
""".

-export([is_proper/1, split/2, render/2, render/3, render_elements/3, shrink/2]).

%% Bytes a caller can still show. `infinity`, an atom, is greater than any number.
-type limit() :: integer() | infinity.
-export_type([limit/0]).

-doc "True only for a proper (nil-terminated) list.".
-spec is_proper(term()) -> boolean().
is_proper(List) when length(List) >= 0 -> true;
is_proper(_) -> false.

-doc """
At most `Max` elements from the front of a list, and what follows them: `[]`
when that was the whole of a proper list, a non-empty list when `Max` cut it
short, otherwise the tail of an improper list. Walks no further than `Max`.
""".
-spec split(maybe_improper_list(), non_neg_integer()) -> {list(), term()}.
split(List, Max) ->
    split(List, Max, []).

split([H | T], Max, Acc) when Max > 0 -> split(T, Max - 1, [H | Acc]);
split(Rest, _Max, Acc) -> {lists:reverse(Acc), Rest}.

-doc """
Render `#(a, b)`, or `#(a, b | tail)` for an improper list, with `Fun`
rendering each element and the tail. One pass, elements rendered in order.
""".
-spec render(maybe_improper_list(), fun((term()) -> iodata())) -> iodata().
render(List, Fun) ->
    render(List, fun(Element, infinity) -> iolist_to_binary(Fun(Element)) end, infinity).

-doc """
`render/2` for a caller that shows only the first `Max` bytes: the whole text
if it has at most `Max` bytes, else a longer text with the same first `Max`
bytes. `Fun` gets each element with the bytes left for it, and keeps the same
contract. No element is rendered once `Max` is spent (BT-6818).
""".
-spec render(maybe_improper_list(), fun((term(), limit()) -> binary()), limit()) -> iodata().
render(List, Fun, Max) ->
    [<<"#(">>, render_elements(List, Fun, shrink(Max, 2)), <<")">>].

-doc "The elements of `render/3`, separated by `, `, without the brackets.".
-spec render_elements(maybe_improper_list(), fun((term(), limit()) -> binary()), limit()) ->
    iodata().
render_elements([], _Fun, _Max) ->
    [];
render_elements(_List, _Fun, Max) when Max < 0 ->
    [];
render_elements([H], Fun, Max) ->
    [Fun(H, Max)];
render_elements([H | T], Fun, Max) when is_list(T) ->
    Text = Fun(H, Max),
    [Text, <<", ">> | render_elements(T, Fun, shrink(Max, byte_size(Text) + 2))];
render_elements([H | Tail], Fun, Max) ->
    Text = Fun(H, Max),
    [Text, <<" | ">> | render_elements([Tail], Fun, shrink(Max, byte_size(Text) + 3))].

-doc "What is left of `Max` after `Used` bytes; below 0 once it is overrun.".
-spec shrink(limit(), non_neg_integer()) -> limit().
shrink(infinity, _Used) -> infinity;
shrink(Max, Used) -> Max - Used.
