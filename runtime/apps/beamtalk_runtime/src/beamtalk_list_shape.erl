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

-export([is_proper/1, split/1, render/2]).

-doc "True only for a proper (nil-terminated) list.".
-spec is_proper(term()) -> boolean().
is_proper(List) when length(List) >= 0 -> true;
is_proper(_) -> false.

-doc """
The elements of a list and its final tail, which is `[]` for a proper list.
""".
-spec split(maybe_improper_list()) -> {list(), term()}.
split(List) ->
    split(List, []).

split([H | T], Acc) -> split(T, [H | Acc]);
split(Tail, Acc) -> {lists:reverse(Acc), Tail}.

-doc """
Render `#(a, b)`, or `#(a, b | tail)` for an improper list, with `Fun`
rendering each element and the tail. One pass, elements rendered in order.
""".
-spec render(maybe_improper_list(), fun((term()) -> iodata())) -> iodata().
render(List, Fun) ->
    [<<"#(">>, render_elements(List, Fun), <<")">>].

render_elements([], _Fun) ->
    [];
render_elements([H], Fun) ->
    [Fun(H)];
render_elements([H | T], Fun) when is_list(T) ->
    Doc = Fun(H),
    [Doc, <<", ">> | render_elements(T, Fun)];
render_elements([H | Tail], Fun) ->
    Doc = Fun(H),
    [Doc, <<" | ">>, Fun(Tail)].
