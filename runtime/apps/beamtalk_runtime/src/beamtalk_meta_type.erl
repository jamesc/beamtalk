%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_meta_type).

%%% **DDD Context:** Object System Context

-moduledoc """
The type terms of `__beamtalk_meta/0` (ADR 0068): `return_type` and
`param_types` in `method_info` / `class_method_info`, and the values of
`field_types`.

The compiler emits them (`MetaTypeRepr` in
`crates/beamtalk-codegen/src/core_erlang/class_meta.rs`). Composite types are
tagged tuples, so a type of any length fits Erlang's 255-character atom limit. A
module compiled before BT-6772 holds a whole field type, and a whole `&` or `\`
type, as one atom of its text (`'List(Integer)'`). Every function here accepts
both forms and answers the same for them.

Nothing here creates an atom.
""".

-export([to_binary/1, member_classes/1]).

-export_type([repr/0]).

-type repr() ::
    atom()
    | {type_param, Name :: atom(), Index :: integer()}
    | {generic, Base :: atom(), Params :: [repr()]}
    | {union, Members :: [repr()]}
    | {singleton, Name :: atom()}
    | {intersection, Left :: repr(), Right :: repr()}
    | {difference, Base :: repr(), Excluded :: repr()}.

-doc """
Render a type term as the text the compiler prints for the same type
(`TypeAnnotation::type_name`), `none` (no annotation) as `<<"Dynamic">>`. So a
type read from `__beamtalk_meta/0` compares equal to a freshly compiled one when
nothing changed, whichever compiler version built the module.

`meta_type_conformance.json` holds the terms and texts both sides must agree on.
""".
-spec to_binary(repr() | term()) -> binary().
to_binary(none) ->
    <<"Dynamic">>;
to_binary(Atom) when is_atom(Atom) ->
    atom_to_binary(Atom, utf8);
to_binary({type_param, Name, _Index}) when is_atom(Name) ->
    atom_to_binary(Name, utf8);
to_binary({generic, Base, Params}) when is_atom(Base), is_list(Params) ->
    iolist_to_binary([atom_to_binary(Base, utf8), "(", join(", ", Params), ")"]);
to_binary({union, Members}) when is_list(Members) ->
    iolist_to_binary(join(" | ", Members));
to_binary({singleton, Name}) when is_atom(Name) ->
    <<"#", (atom_to_binary(Name, utf8))/binary>>;
to_binary({intersection, Left, Right}) ->
    iolist_to_binary([
        operand(Left, [union, difference]),
        " & ",
        operand(Right, [union, difference, intersection])
    ]);
to_binary({difference, Base, Excluded}) ->
    iolist_to_binary([
        operand(Base, [union, intersection]),
        " \\ ",
        operand(Excluded, [union, intersection, difference])
    ]);
to_binary(Other) ->
    %% A shape this module does not know (a newer compiler): never crash a
    %% reader over a rendering gap.
    beamtalk_error:chars_to_binary(io_lib:format("~tp", [Other])).

-spec join(string(), [repr()]) -> iolist().
join(Separator, Types) ->
    lists:join(Separator, [to_binary(T) || T <- Types]).

%% `&` and `\` share one left-associative tier that binds tighter than `|`: an
%% operand whose tag is in `Grouped` needs parentheses to read back the same.
-spec operand(repr(), [atom()]) -> iolist().
operand(Type, Grouped) when is_tuple(Type) ->
    case lists:member(element(1, Type), Grouped) of
        true -> ["(", to_binary(Type), ")"];
        false -> to_binary(Type)
    end;
operand(Type, _Grouped) ->
    to_binary(Type).

-doc """
The classes a value of this type may be an instance of: each member of a union
or intersection, the base of a difference, and the head of any other type
(`List(Port)` is a `List`; type arguments are not members). A name with no
existing atom is left out.
""".
-spec member_classes(repr()) -> [atom()].
member_classes({union, Members}) when is_list(Members) ->
    lists:flatmap(fun member_classes/1, Members);
member_classes({intersection, Left, Right}) ->
    member_classes(Left) ++ member_classes(Right);
member_classes({difference, Base, _Excluded}) ->
    member_classes(Base);
member_classes(Type) ->
    %% One class, or the flat text of a whole type (before BT-6772).
    [
        Class
     || Member <- split_union(to_binary(Type), 0, <<>>, []),
        [Head | _] <- [binary:split(Member, <<"(">>)],
        {ok, Class} <- [beamtalk_text:to_existing_atom(Head)]
    ].

%% The members of a type's text, split at each `|` outside parentheses.
-spec split_union(binary(), non_neg_integer(), binary(), [binary()]) -> [binary()].
split_union(<<>>, _Depth, Current, Done) ->
    lists:reverse([string:trim(Current) | Done]);
split_union(<<"|", Rest/binary>>, 0, Current, Done) ->
    split_union(Rest, 0, <<>>, [string:trim(Current) | Done]);
split_union(<<Char, Rest/binary>>, Depth, Current, Done) ->
    NewDepth =
        case Char of
            $( -> Depth + 1;
            $) -> max(Depth - 1, 0);
            _ -> Depth
        end,
    split_union(Rest, NewDepth, <<Current/binary, Char>>, Done).
