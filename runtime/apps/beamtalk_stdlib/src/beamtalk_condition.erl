%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_condition).

%%% **DDD Context:** Object System Context

-moduledoc """
Loops over a list with a condition block, and the error for a condition that
answers something other than `true` or `false` (BT-7072).

The functions do what those of the same name in `lists` do. Those raise
`{bad_filter, V}`, `badarg` or `{case_clause, V}` for another answer, which
reach the user as an internal error, and `Block(E) =:= true` takes it for
`false`. Here each loop has a clause of its own for it, which a Boolean never
reaches, so it costs nothing.

`Class` and `Selector` name the message the error reports.
""".

-export([
    filter/4,
    reject/4,
    count/4,
    any/4,
    all/4,
    takewhile/4,
    dropwhile/4,
    partition/4,
    detect/4,
    sort/4,
    not_boolean/3
]).

-type condition() :: fun((term()) -> boolean()).

-doc "The elements for which `Block` answers `true`.".
-spec filter(condition(), [E], atom(), atom()) -> [E].
filter(Block, [H | T], Class, Selector) ->
    case Block(H) of
        true -> [H | filter(Block, T, Class, Selector)];
        false -> filter(Block, T, Class, Selector);
        Other -> error(not_boolean(Class, Selector, Other))
    end;
filter(_Block, [], _Class, _Selector) ->
    [].

-doc "The elements for which `Block` answers `false`.".
-spec reject(condition(), [E], atom(), atom()) -> [E].
reject(Block, [H | T], Class, Selector) ->
    case Block(H) of
        true -> reject(Block, T, Class, Selector);
        false -> [H | reject(Block, T, Class, Selector)];
        Other -> error(not_boolean(Class, Selector, Other))
    end;
reject(_Block, [], _Class, _Selector) ->
    [].

-doc "The number of elements for which `Block` answers `true`.".
-spec count(condition(), [term()], atom(), atom()) -> non_neg_integer().
count(Block, List, Class, Selector) ->
    length(filter(Block, List, Class, Selector)).

-doc "Whether `Block` answers `true` for an element; stops at the first.".
-spec any(condition(), [term()], atom(), atom()) -> boolean().
any(Block, [H | T], Class, Selector) ->
    case Block(H) of
        true -> true;
        false -> any(Block, T, Class, Selector);
        Other -> error(not_boolean(Class, Selector, Other))
    end;
any(_Block, [], _Class, _Selector) ->
    false.

-doc "Whether `Block` answers `true` for every element; stops at the first `false`.".
-spec all(condition(), [term()], atom(), atom()) -> boolean().
all(Block, [H | T], Class, Selector) ->
    case Block(H) of
        true -> all(Block, T, Class, Selector);
        false -> false;
        Other -> error(not_boolean(Class, Selector, Other))
    end;
all(_Block, [], _Class, _Selector) ->
    true.

-doc "The leading elements for which `Block` answers `true`.".
-spec takewhile(condition(), [E], atom(), atom()) -> [E].
takewhile(Block, [H | T], Class, Selector) ->
    case Block(H) of
        true -> [H | takewhile(Block, T, Class, Selector)];
        false -> [];
        Other -> error(not_boolean(Class, Selector, Other))
    end;
takewhile(_Block, [], _Class, _Selector) ->
    [].

-doc "What is left after `takewhile/4`.".
-spec dropwhile(condition(), [E], atom(), atom()) -> [E].
dropwhile(Block, [H | T] = List, Class, Selector) ->
    case Block(H) of
        true -> dropwhile(Block, T, Class, Selector);
        false -> List;
        Other -> error(not_boolean(Class, Selector, Other))
    end;
dropwhile(_Block, [], _Class, _Selector) ->
    [].

-doc "The elements for which `Block` answers `true`, and the others.".
-spec partition(condition(), [E], atom(), atom()) -> {[E], [E]}.
partition(Block, List, Class, Selector) ->
    partition(Block, List, Class, Selector, [], []).

partition(Block, [H | T], Class, Selector, Yes, No) ->
    case Block(H) of
        true -> partition(Block, T, Class, Selector, [H | Yes], No);
        false -> partition(Block, T, Class, Selector, Yes, [H | No]);
        Other -> error(not_boolean(Class, Selector, Other))
    end;
partition(_Block, [], _Class, _Selector, Yes, No) ->
    {lists:reverse(Yes), lists:reverse(No)}.

-doc "The first element for which `Block` answers `true`.".
-spec detect(condition(), [E], atom(), atom()) -> {ok, E} | not_found.
detect(Block, [H | T], Class, Selector) ->
    case Block(H) of
        true -> {ok, H};
        false -> detect(Block, T, Class, Selector);
        Other -> error(not_boolean(Class, Selector, Other))
    end;
detect(_Block, [], _Class, _Selector) ->
    not_found.

-doc """
`lists:sort/2`. Its own `case` over an answer of `Block` that is no Boolean
fails in `lists`, so that failure is translated: checking each answer first
would cost a call per comparison.
""".
-spec sort(fun((E, E) -> boolean()), [E], atom(), atom()) -> [E].
sort(Block, List, Class, Selector) ->
    try
        lists:sort(Block, List)
    catch
        error:{case_clause, Other} = Reason:Stack when not is_boolean(Other) ->
            case Stack of
                [{lists, _, _, _} | _] -> error(not_boolean(Class, Selector, Other));
                _ -> erlang:raise(error, Reason, Stack)
            end
    end.

-doc """
The exception for a condition of `Selector` that answered `Value`. Answers it
rather than raising it: compiled code calls `erlang:error/1` itself, which the
Erlang compiler knows not to return, so a loop's `case` keeps its type.
""".
-spec not_boolean(atom(), atom(), term()) -> map().
not_boolean(Class, Selector, Value) ->
    Actual = beamtalk_primitive:class_of(Value),
    Error = beamtalk_error:with_message(
        beamtalk_error:new(type_error, Class, Selector),
        iolist_to_binary([
            "The condition of '",
            atom_to_binary(Selector, utf8),
            "' must answer true or false, got ",
            value_text(Value, atom_to_binary(Actual, utf8))
        ])
    ),
    beamtalk_exception_handler:wrap(
        beamtalk_error:with_details(Error, #{
            expected => 'Boolean', actual => Actual, value => Value
        })
    ).

%% The value itself where its text is short and can't fail; else its class.
-spec value_text(term(), binary()) -> iodata().
value_text(Value, ClassName) when is_number(Value); is_atom(Value) ->
    [beamtalk_primitive:print_string(Value), " (", ClassName, ")"];
value_text(_Value, ClassName) ->
    ClassName.
