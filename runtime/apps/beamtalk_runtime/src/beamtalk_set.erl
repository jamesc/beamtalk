%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_set).

%%% **DDD Context:** Object System Context

-moduledoc """
The storage of `Set`, and its operations. The only module that knows how a Set
keeps its elements: every other one asks here, so the form can be replaced.

A Set is a tagged map `#{'$beamtalk_class' => 'Set', elements => Elements}`:

- up to 32 elements, `Elements` is a sorted list;
- above that, a sorted tuple, searched by halves. It is never a longer list.

## Element identity is `=:=` (ADR 0002)

`1` and `1.0` are two elements, as they are two `Dictionary` keys.

## Equal sets are equal terms

`=:=`, `hash` and a `Dictionary` key compare a Set as a term, inside the VM. So
the elements are in one fixed order, whatever the order they were added in:
Erlang's term order, and where that calls two terms equal (`1` and `1.0`, also
inside a tuple or a list), the order of `maps:iterator(_, ordered)`, which tells
them apart. The order is no promise to users.

## Sets in the old form

Before 0.10.0 `Elements` was always a list, with `1` and `1.0` in the order in
which they were added. Such a term can still come from `term_to_binary/1` data,
from an older node, or from a process that lived through a hot upgrade.

- `upgrade/1` brings a whole term up to date, from the inside out. The wire codec
  and `Binary deserialize:` call it on what they decoded.
- Every operation here also answers correctly for a Set that did not go through
  it, and a new Set made from one is in the current form if it is large. What cannot
  work without `upgrade/1` is `=:=` (and `hash`, and use as a `Dictionary` key or
  as an element) between an old and a current form of the same Set.
- `portable/1` is the way back, for an older node (ADR 0125: a rolling upgrade).
""".

-include("beamtalk.hrl").

-export([
    new/0,
    from_list/1,
    size/1,
    is_empty/1,
    includes/2,
    add/2,
    remove/2,
    union/2,
    intersection/2,
    difference/2,
    is_subset_of/2,
    as_list/1,
    do/2
]).
-export([elements/1, upgrade/1, portable/1]).
-ifdef(TEST).
-export([check_size/3]).
-endif.

-compile({no_auto_import, [size/1]}).
-compile({inline, [set/1, tie_before/2]}).

%% Up to here a sorted list is as fast as anything, and it is small.
-define(MAX_LIST, 32).

%% The largest tuple the VM can make (2^24 - 1 elements).
-define(MAX_SIZE, 16_777_215).

-define(SET(Elements), #{?BT_CLASS_TAG_KEY := 'Set', elements := Elements}).

%% False for a map that only has the tag. `length/1` fails on an improper list.
-define(IS_ELEMENTS(Term), length(Term) >= 0; is_tuple(Term)).

-type elements() :: [term()] | tuple().
-type t() :: map().
-export_type([t/0]).

%%% ============================================================================
%%% Creation
%%% ============================================================================

-spec set(elements()) -> t().
set(Elements) ->
    #{?BT_CLASS_TAG_KEY => 'Set', elements => Elements}.

-doc "The empty Set.".
-spec new() -> t().
new() ->
    set([]).

-doc "Create a Set from a list of elements, in any order and with duplicates.".
-spec from_list(list()) -> t().
from_list(List) when is_list(List) ->
    set(store(in_order(lists:sort(List)), 'withAll:')).

%% The stored form of a list that is in order and has no duplicates.
-spec store([term()], atom()) -> elements().
store(List, Selector) ->
    case length(List) of
        Size when Size =< ?MAX_LIST -> List;
        Size ->
            ok = check_size(Size, ?MAX_SIZE, Selector),
            list_to_tuple(List)
    end.

-spec check_size(non_neg_integer(), pos_integer(), atom()) -> ok.
check_size(Size, Max, _Selector) when Size =< Max ->
    ok;
check_size(Size, Max, Selector) ->
    Message = beamtalk_error:format_text(
        "a Set holds at most ~b elements, this one would hold ~b", [Max, Size]
    ),
    Error = beamtalk_error:with_message(
        beamtalk_error:new(resource_error, 'Set', Selector), Message
    ),
    beamtalk_error:raise(
        beamtalk_error:with_hint(Error, <<"Keep that many elements in an Ets table">>)
    ).

%%% ============================================================================
%%% Order
%%% ============================================================================

%% Whether A comes before B, for two terms that are `==` but not `=:=`. Asked for
%% these only, which are rare: it builds a map.
-spec tie_before(term(), term()) -> boolean().
tie_before(A, B) ->
    hd(sort_tied([A, B])) =:= A.

%% Terms that are all `==`, in order and without duplicates.
-spec sort_tied([term()]) -> [term()].
sort_tied(Tied) ->
    [K || {K, _} <- maps:to_list(maps:iterator(maps:from_keys(Tied, []), ordered))].

%% A list that `lists:sort/1` made, or that was one in the old form, in order and
%% without duplicates.
-spec in_order([term()]) -> [term()].
in_order([A | [B | _] = Rest]) when A == B ->
    {Tied, Rest1} = split_tied(A, Rest),
    case Tied of
        %% The common duplicate.
        [A] -> in_order([A | Rest1]);
        _ -> sort_tied([A | Tied]) ++ in_order(Rest1)
    end;
in_order([A | Rest]) ->
    [A | in_order(Rest)];
in_order([]) ->
    [].

%% The elements at the front of a sorted list that are `==` to A, and the others.
-spec split_tied(term(), [term()]) -> {[term()], [term()]}.
split_tied(A, List) ->
    lists:splitwith(fun(X) -> X == A end, List).

%% The elements in order as a list, for a result that will be stored as a tuple.
%% A tuple is always in order. A list may be in the old form.
-spec ordered_list(elements()) -> [term()].
ordered_list(Tuple) when is_tuple(Tuple) -> tuple_to_list(Tuple);
ordered_list(List) -> in_order(List).

%%% ============================================================================
%%% Accessors
%%% ============================================================================

-doc "Return the number of elements in the Set.".
-spec size(t()) -> non_neg_integer().
size(?SET(Elements)) ->
    count(Elements).

-spec count(elements()) -> non_neg_integer().
count(List) when is_list(List) -> length(List);
count(Tuple) -> tuple_size(Tuple).

-doc "Return true if the Set has no elements.".
-spec is_empty(t()) -> boolean().
is_empty(?SET(Elements)) ->
    Elements =:= [].

-doc "Return true if the Set contains the given element.".
-spec includes(t(), term()) -> boolean().
includes(?SET(Elements), Element) ->
    holds(Element, Elements).

-spec holds(term(), elements()) -> boolean().
holds(Element, List) when is_list(List) -> lists:member(Element, List);
holds(Element, Tuple) -> find(Element, Tuple, 1, tuple_size(Tuple)) > 0.

%% The index of Element, or the negated index at which it would be inserted.
-spec find(term(), tuple(), pos_integer(), non_neg_integer()) -> integer().
find(_Element, _Tuple, Low, High) when Low > High ->
    -Low;
find(Element, Tuple, Low, High) ->
    Middle = (Low + High) bsr 1,
    At = element(Middle, Tuple),
    if
        Element < At ->
            find(Element, Tuple, Low, Middle - 1);
        Element > At ->
            find(Element, Tuple, Middle + 1, High);
        Element =:= At ->
            Middle;
        true ->
            case tie_before(Element, At) of
                true -> find(Element, Tuple, Low, Middle - 1);
                false -> find(Element, Tuple, Middle + 1, High)
            end
    end.

%%% ============================================================================
%%% Modification (returns new Set)
%%% ============================================================================

-doc """
Add an element to the Set, returning a new Set.

Copies the elements. To build a large Set, collect a list and use `from_list/1`.
""".
-spec add(t(), term()) -> t().
add(?SET(List) = Set, Element) when is_list(List) ->
    case place(Element, List, 0) of
        found ->
            Set;
        Before ->
            Added = insert(Before, Element, List),
            case length(Added) of
                Size when Size =< ?MAX_LIST -> set(Added);
                _ -> set(store(in_order(Added), 'add:'))
            end
    end;
add(?SET(Tuple) = Set, Element) ->
    Size = tuple_size(Tuple),
    case find(Element, Tuple, 1, Size) of
        Index when Index > 0 ->
            Set;
        Index ->
            ok = check_size(Size + 1, ?MAX_SIZE, 'add:'),
            set(erlang:insert_element(-Index, Tuple, Element))
    end.

%% `found`, or how many elements stay before Element. Finding the place first and
%% then copying up to it compares each element once.
-spec place(term(), [term()], non_neg_integer()) -> found | non_neg_integer().
place(Element, [H | T], N) when H < Element ->
    place(Element, T, N + 1);
place(Element, [H | _], N) when Element < H ->
    N;
place(Element, [H | _], _N) when Element =:= H ->
    found;
place(Element, [H | T], N) ->
    %% Look at all tied elements: they can be in the old order.
    case lists:member(Element, T) of
        true ->
            found;
        false ->
            case tie_before(Element, H) of
                true -> N;
                false -> place(Element, T, N + 1)
            end
    end;
place(_Element, [], N) ->
    N.

-spec insert(non_neg_integer(), term(), [term()]) -> [term()].
insert(0, Element, List) -> [Element | List];
insert(N, Element, [H | T]) -> [H | insert(N - 1, Element, T)].

-doc "Remove an element from the Set, returning a new Set.".
-spec remove(t(), term()) -> t().
remove(?SET(List), Element) when is_list(List) ->
    set(filtered(delete(Element, List)));
remove(?SET(Tuple) = Set, Element) ->
    case find(Element, Tuple, 1, tuple_size(Tuple)) of
        Index when Index < 0 ->
            Set;
        Index ->
            Removed = erlang:delete_element(Index, Tuple),
            case tuple_size(Removed) of
                ?MAX_LIST -> set(tuple_to_list(Removed));
                _ -> set(Removed)
            end
    end.

%% Stops where the element would be, unlike `lists:delete/2`.
-spec delete(term(), [term()]) -> [term()].
delete(Element, [H | T]) when H =:= Element -> T;
delete(Element, [H | T]) when H =< Element -> [H | delete(Element, T)];
delete(_Element, Rest) -> Rest.

%% The stored form of a list taken out of a list: small, unless that one was in
%% the old form.
-spec filtered([term()]) -> elements().
filtered(List) ->
    case length(List) of
        Size when Size =< ?MAX_LIST -> List;
        _ -> list_to_tuple(in_order(List))
    end.

%%% ============================================================================
%%% Set Operations (returns new Set)
%%% ============================================================================
%%%
%%% Two sorted lists are walked in step. At a tie (`==` but not `=:=`) neither list
%%% can be advanced alone: all tied elements of both are taken and compared at
%%% once, which also makes their order irrelevant. If one side is a small list and
%%% the other a tuple, each element of the list is looked up instead.

-doc "Return the union of two Sets.".
-spec union(t(), t()) -> t().
union(?SET(List1), ?SET(List2)) when is_list(List1), is_list(List2) ->
    Merged = merge(List1, List2),
    case length(Merged) of
        Size when Size =< ?MAX_LIST -> set(Merged);
        _ -> set(store(in_order(Merged), 'union:'))
    end;
union(?SET(Elements1), ?SET(Elements2)) ->
    set(store(merge(ordered_list(Elements1), ordered_list(Elements2)), 'union:'));
union(_, Other) ->
    bad_set_argument('union:', Other).

-spec merge([term()], [term()]) -> [term()].
merge([], List2) ->
    List2;
merge(List1, []) ->
    List1;
merge([H1 | T1] = List1, [H2 | T2] = List2) ->
    if
        H1 =:= H2 ->
            [H1 | merge(T1, T2)];
        H1 == H2 ->
            {Tied1, Rest1} = split_tied(H1, List1),
            {Tied2, Rest2} = split_tied(H1, List2),
            sort_tied(Tied1 ++ Tied2) ++ merge(Rest1, Rest2);
        H1 < H2 ->
            [H1 | merge(T1, List2)];
        true ->
            [H2 | merge(List1, T2)]
    end.

-doc "Return the intersection of two Sets.".
-spec intersection(t(), t()) -> t().
intersection(?SET(List1), ?SET(List2)) when is_list(List1), is_list(List2) ->
    set(filtered(common(List1, List2)));
intersection(?SET(List), ?SET(Tuple)) when is_list(List) ->
    set(filtered([E || E <- List, holds(E, Tuple)]));
intersection(?SET(Tuple), ?SET(List)) when is_list(List) ->
    set(filtered([E || E <- List, holds(E, Tuple)]));
intersection(?SET(Tuple1), ?SET(Tuple2)) ->
    set(filtered_tuple(common(tuple_to_list(Tuple1), tuple_to_list(Tuple2))));
intersection(_, Other) ->
    bad_set_argument('intersection:', Other).

-spec common([term()], [term()]) -> [term()].
common([], _List2) ->
    [];
common(_List1, []) ->
    [];
common([H1 | T1] = List1, [H2 | T2] = List2) ->
    if
        H1 =:= H2 ->
            [H1 | common(T1, T2)];
        H1 == H2 ->
            {Tied1, Rest1} = split_tied(H1, List1),
            {Tied2, Rest2} = split_tied(H1, List2),
            [E || E <- Tied1, lists:member(E, Tied2)] ++ common(Rest1, Rest2);
        H1 < H2 ->
            common(T1, List2);
        true ->
            common(List1, T2)
    end.

%% The stored form of a list taken out of a tuple, so in order.
-spec filtered_tuple([term()]) -> elements().
filtered_tuple(List) ->
    case length(List) of
        Size when Size =< ?MAX_LIST -> List;
        _ -> list_to_tuple(List)
    end.

-doc "Return the difference of two Sets (elements in self but not other).".
-spec difference(t(), t()) -> t().
difference(?SET(List1), ?SET(List2)) when is_list(List1), is_list(List2) ->
    set(filtered(without(List1, List2)));
difference(?SET(List), ?SET(Tuple)) when is_list(List) ->
    set(filtered([E || E <- List, not holds(E, Tuple)]));
difference(?SET(Tuple), ?SET(Elements2)) ->
    set(filtered_tuple(without(tuple_to_list(Tuple), to_list(Elements2))));
difference(_, Other) ->
    bad_set_argument('difference:', Other).

-spec without([term()], [term()]) -> [term()].
without([], _List2) ->
    [];
without(List1, []) ->
    List1;
without([H1 | T1] = List1, [H2 | T2] = List2) ->
    if
        H1 =:= H2 ->
            without(T1, T2);
        H1 == H2 ->
            {Tied1, Rest1} = split_tied(H1, List1),
            {Tied2, Rest2} = split_tied(H1, List2),
            [E || E <- Tied1, not lists:member(E, Tied2)] ++ without(Rest1, Rest2);
        H1 < H2 ->
            [H1 | without(T1, List2)];
        true ->
            without(List1, T2)
    end.

%%% ============================================================================
%%% Predicates
%%% ============================================================================

-doc "Return true if self is a subset of other.".
-spec is_subset_of(t(), t()) -> boolean().
is_subset_of(?SET(List1), ?SET(List2)) when is_list(List1), is_list(List2) ->
    all_in(List1, List2);
is_subset_of(?SET(List), ?SET(Tuple)) when is_list(List) ->
    lists:all(fun(E) -> holds(E, Tuple) end, List);
is_subset_of(?SET(Tuple), ?SET(Elements2)) ->
    tuple_size(Tuple) =< count(Elements2) andalso
        all_in(tuple_to_list(Tuple), to_list(Elements2));
is_subset_of(_, Other) ->
    bad_set_argument('isSubsetOf:', Other).

-spec all_in([term()], [term()]) -> boolean().
all_in([], _List2) ->
    true;
all_in(_List1, []) ->
    false;
all_in([H1 | T1] = List1, [H2 | T2] = List2) ->
    if
        H1 =:= H2 ->
            all_in(T1, T2);
        H1 == H2 ->
            {Tied1, Rest1} = split_tied(H1, List1),
            {Tied2, Rest2} = split_tied(H1, List2),
            lists:all(fun(E) -> lists:member(E, Tied2) end, Tied1) andalso all_in(Rest1, Rest2);
        H1 < H2 ->
            false;
        true ->
            all_in(List1, T2)
    end.

%%% ============================================================================
%%% Conversion and iteration
%%% ============================================================================

-doc "Return the elements as a plain list.".
-spec as_list(t()) -> list().
as_list(?SET(Elements)) ->
    to_list(Elements).

-spec to_list(elements()) -> [term()].
to_list(List) when is_list(List) -> List;
to_list(Tuple) -> tuple_to_list(Tuple).

-doc """
`as_list/1` for showing a term that may not be a real Set: `[]` for a map that
only has the tag, and the marker as the only element if redaction replaced the
elements as a whole.
""".
-spec elements(map()) -> list().
elements(?SET(Elements)) when is_list(Elements); is_tuple(Elements) -> to_list(Elements);
elements(?SET(?BT_REDACTED)) -> [?BT_REDACTED];
elements(_Forged) -> [].

-doc "Apply a block to each element of the Set.".
-spec do(t(), fun((term()) -> term())) -> 'nil'.
do(?SET(Elements), Block) when is_function(Block, 1) ->
    lists:foreach(Block, to_list(Elements)),
    nil;
do(#{?BT_CLASS_TAG_KEY := 'Set'}, Block) ->
    beamtalk_error:raise_type_error('Set', 'do:', <<"Block must be a unary function">>, #{
        got => Block
    }).

%%% ============================================================================
%%% Old and new form
%%% ============================================================================

-doc """
`Term` with every Set in it in the current form, at any depth, in map keys and in
other Sets too. Answers `Term` itself if there is nothing to do.

For a term that something else than this runtime version may have built: what
`binary_to_term/1` answers, or a message from another node.
""".
-spec upgrade(term()) -> term().
upgrade(Term) ->
    convert(Term, fun is_current/1, fun from_list/1).

-doc """
`Term` with every Set in it in the form that a node before 0.10.0 can read, at any
depth: the elements as a sorted list. `upgrade/1` turns it back.

Sorts again, because a Set in the other form compares differently as an element of
another one: by its size as a tuple, element by element as a list.
""".
-spec portable(term()) -> term().
portable(Term) ->
    convert(Term, fun is_list/1, fun(Elements) -> set(in_order(lists:sort(Elements))) end).

-spec is_current(elements()) -> boolean().
is_current(List) when is_list(List) ->
    length(List) =< ?MAX_LIST andalso is_in_order(List);
is_current(Tuple) ->
    %% A tuple can have the wrong order too, if its elements changed on the way.
    tuple_size(Tuple) > ?MAX_LIST andalso is_in_order(tuple_to_list(Tuple)).

-spec is_in_order([term()]) -> boolean().
is_in_order([A | [B | _] = Rest]) ->
    if
        A < B -> is_in_order(Rest);
        A > B -> false;
        A =:= B -> false;
        true -> tie_before(A, B) andalso is_in_order(Rest)
    end;
is_in_order(_) ->
    true.

%% Two passes, so that a term without such a Set is not copied.
-spec convert(term(), fun((elements()) -> boolean()), fun(([term()]) -> t())) -> term().
convert(Term, IsDone, Build) ->
    case is_done(Term, IsDone) of
        true -> Term;
        false -> rebuild(Term, Build)
    end.

-spec is_done(term(), fun((elements()) -> boolean())) -> boolean().
is_done([H | T], IsDone) ->
    is_done(H, IsDone) andalso is_done(T, IsDone);
is_done({beamtalk_string, Bin}, _IsDone) when is_binary(Bin) ->
    true;
is_done(Tuple, IsDone) when is_tuple(Tuple) ->
    is_done(tuple_to_list(Tuple), IsDone);
is_done(?SET(Elements), IsDone) when ?IS_ELEMENTS(Elements) ->
    is_done(to_list(Elements), IsDone) andalso IsDone(Elements);
is_done(Map, IsDone) when is_map(Map) ->
    is_done_map(maps:next(maps:iterator(Map)), IsDone);
is_done(_Leaf, _IsDone) ->
    true.

-spec is_done_map(none | {term(), term(), maps:iterator()}, fun((elements()) -> boolean())) ->
    boolean().
is_done_map({Key, Value, Next}, IsDone) ->
    is_done(Key, IsDone) andalso is_done(Value, IsDone) andalso
        is_done_map(maps:next(Next), IsDone);
is_done_map(none, _IsDone) ->
    true.

-spec rebuild(term(), fun(([term()]) -> t())) -> term().
rebuild([H | T], Build) ->
    [rebuild(H, Build) | rebuild(T, Build)];
rebuild({beamtalk_string, Bin} = String, _Build) when is_binary(Bin) ->
    String;
rebuild(Tuple, Build) when is_tuple(Tuple) ->
    list_to_tuple(rebuild(tuple_to_list(Tuple), Build));
rebuild(?SET(Elements), Build) when ?IS_ELEMENTS(Elements) ->
    Build(rebuild(to_list(Elements), Build));
rebuild(Map, Build) when is_map(Map) ->
    #{rebuild(K, Build) => rebuild(V, Build) || K := V <- Map};
rebuild(Leaf, _Build) ->
    Leaf.

%%% ============================================================================
%%% Argument errors
%%% ============================================================================

%% The one wording (ADR 0160 decision 4): a parameter declared `Set` gets no
%% generated check (a tagged map has no entry in the v1 table, decision 3), so
%% these four set-algebra selectors raise it by hand, naming the selector the
%% user called.
-spec bad_set_argument(atom(), term()) -> no_return().
bad_set_argument(Selector, Other) ->
    beamtalk_error:raise_arg_type('Set', Selector, 1, other, 'Set', Other).
