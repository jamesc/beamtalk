%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_container_print).

%%% **DDD Context:** Object System Context

-moduledoc """
The `printString` of the stdlib containers whose text is not the structural
one, `Result` and `Bag`, under the contract of
`beamtalk_primitive:print_string/2`: with a finite `Max`, only the first `Max`
bytes have to be right, and the text is longer than `Max` if the whole one is
(BT-6832).

Their Beamtalk `printString` methods call this with `infinity`; the structural
printer calls it with what is left of its own limit, so a value nested through
one of them is not rendered in full only to be cut.
""".

-include("beamtalk.hrl").

-export([result/1, result/2, bag/1, bag/2, text/3, containers/0]).

-doc "The classes `text/3` renders: the ones that declare these `printString`s.".
-spec containers() -> [atom()].
containers() -> ['Result', 'Bag'].

-doc "`text/3` by the class that declares the `printString` the value answers with.".
-spec text(atom(), map(), beamtalk_list_shape:limit()) -> binary().
text('Result', Result, Max) -> result_text(Result, Max);
text('Bag', Bag, Max) -> bag_text(Bag, Max).

-doc "`Result>>printString`.".
-spec result(term()) -> beamtalk_string:t().
result(Result) -> result(Result, infinity).

-spec result(map(), beamtalk_list_shape:limit()) -> beamtalk_string:t().
result(Result, Max) ->
    beamtalk_primitive:string_from_binary(result_text(Result, Max)).

-doc "`Bag>>printString`.".
-spec bag(term()) -> beamtalk_string:t().
bag(Bag) -> bag(Bag, infinity).

-spec bag(map(), beamtalk_list_shape:limit()) -> beamtalk_string:t().
bag(Bag, Max) ->
    beamtalk_primitive:string_from_binary(bag_text(Bag, Max)).

-spec result_text(map(), beamtalk_list_shape:limit()) -> binary().
result_text(#{'isOk' := IsOk} = Result, Max) ->
    {Label, Value} =
        case IsOk of
            true -> {<<"Result ok: ">>, maps:get('okValue', Result)};
            false -> {<<"Result error: ">>, maps:get('errReason', Result)}
        end,
    case beamtalk_list_shape:shrink(Max, byte_size(Label)) of
        %% The label alone overruns `Max`: the value would only be cut.
        Left when Left < 0 -> Label;
        Left -> <<Label/binary, (element_text(Value, Left))/binary>>
    end.

%% Each distinct element once, `element x count` when the count is above one.
-spec bag_text(map(), beamtalk_list_shape:limit()) -> binary().
bag_text(#{'counts' := Counts}, Max) ->
    %% The pairs, not a lookup for each key: hashing a key walks all of it.
    Each = fun({Element, Count}, Left) ->
        Text = element_text(Element, Left),
        case Count of
            1 -> Text;
            _ -> <<Text/binary, " x ", (integer_to_binary(Count))/binary>>
        end
    end,
    Left = beamtalk_list_shape:shrink(Max, 4),
    Elements = beamtalk_list_shape:render_elements(maps:to_list(Counts), Each, Left),
    iolist_to_binary([<<"Bag(">>, Elements, <<")">>]).

%% What `printString` answers for `Value`. With no limit it is sent the message.
%% With one, the values the structural printer renders as their `printString`
%% does are given what is left, and the others are sent it under the bounds of
%% `beamtalk_value_print`.
-spec element_text(term(), beamtalk_list_shape:limit()) -> binary().
element_text(Value, infinity) ->
    beamtalk_text:to_binary(beamtalk_primitive:send(Value, 'printString', []));
element_text(Value, Max) ->
    case takes_limit(Value) of
        true -> beamtalk_primitive:print_string(Value, Max);
        false -> beamtalk_value_print:send_print_string(Value)
    end.

-spec takes_limit(term()) -> boolean().
takes_limit(Value) when is_list(Value) ->
    true;
takes_limit(#beamtalk_object{}) ->
    false;
takes_limit({Tag, _, _, _}) when Tag =:= beamtalk_supervisor ->
    false;
takes_limit(Value) when is_tuple(Value) ->
    not lists:member(tuple_tag(Value), [beamtalk_string, beamtalk_future]) andalso
        not (?IS_CLASS_OBJECT(Value) orelse ?IS_METACLASS_OBJECT(Value));
takes_limit(Value) when is_map(Value) ->
    case beamtalk_tagged_map:class_of(Value) of
        undefined ->
            true;
        Class when Class =:= 'Set'; Class =:= 'Array' ->
            true;
        Class ->
            case beamtalk_dispatch:method_owner(Class, 'printString') of
                {ok, Owner, _Module} -> lists:member(Owner, ['Value' | containers()]);
                none -> false
            end
    end;
takes_limit(_Value) ->
    false.

-spec tuple_tag(tuple()) -> term().
tuple_tag(Tuple) when tuple_size(Tuple) > 0 -> element(1, Tuple);
tuple_tag(_Tuple) -> none.
