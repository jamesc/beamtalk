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

-export([to_binary/1, member_classes/1, mentions/2]).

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
    beamtalk_error:format_text("~tp", [Other]).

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
    text_classes(to_binary(Type)).

-doc """
Whether `Name`, of a class or a type alias, is written anywhere in the type: also
as a type argument or behind `\\`. The symbol `#Name` is not the name.
""".
-spec mentions(repr() | term(), atom()) -> boolean().
mentions(none, _Name) ->
    false;
mentions(Name, Name) ->
    true;
mentions(Type, Name) when is_atom(Type) ->
    %% The flat text of a whole type (before BT-6772).
    Words = "#?[[:alnum:]_]+",
    case re:run(atom_to_binary(Type), Words, [global, unicode, {capture, all, binary}]) of
        {match, Found} -> lists:member([atom_to_binary(Name)], Found);
        nomatch -> false
    end;
mentions({generic, Base, Params}, Name) when is_list(Params) ->
    lists:any(fun(Type) -> mentions(Type, Name) end, [Base | Params]);
mentions({union, Members}, Name) when is_list(Members) ->
    lists:any(fun(Type) -> mentions(Type, Name) end, Members);
mentions({Operator, Left, Right}, Name) when Operator =:= intersection; Operator =:= difference ->
    mentions(Left, Name) orelse mentions(Right, Name);
mentions(_SingletonOrTypeParam, _Name) ->
    false.

%% `member_classes/1` for a type's text: `|` and `&` join members, `\` excludes
%% what follows it, and a whole operand may be parenthesised.
-spec text_classes(binary()) -> [atom()].
text_classes(Text) ->
    case split_outside_parens(Text, [<<"|">>, <<"&">>]) of
        [Member] ->
            [Base | _] = split_outside_parens(Member, [<<"\\">>]),
            case Base of
                <<"(", Grouped/binary>> ->
                    text_classes(binary:part(Grouped, 0, max(byte_size(Grouped) - 1, 0)));
                _ ->
                    [Head | _] = binary:split(Base, <<"(">>),
                    case beamtalk_text:to_existing_atom(Head) of
                        {ok, Class} -> [Class];
                        error -> []
                    end
            end;
        Members ->
            lists:flatmap(fun text_classes/1, Members)
    end.

%% The trimmed parts of a type's text, split at each of `Operators` that is
%% outside parentheses.
-spec split_outside_parens(binary(), [binary()]) -> [binary()].
split_outside_parens(Text, Operators) ->
    split_outside_parens(Text, Operators, 0, <<>>, []).

-spec split_outside_parens(binary(), [binary()], non_neg_integer(), binary(), [binary()]) ->
    [binary()].
split_outside_parens(<<>>, _Operators, _Depth, Current, Done) ->
    lists:reverse([string:trim(Current) | Done]);
split_outside_parens(<<Char, Rest/binary>>, Operators, Depth, Current, Done) ->
    case Depth =:= 0 andalso lists:member(<<Char>>, Operators) of
        true ->
            split_outside_parens(Rest, Operators, 0, <<>>, [string:trim(Current) | Done]);
        false ->
            NewDepth =
                case Char of
                    $( -> Depth + 1;
                    $) -> max(Depth - 1, 0);
                    _ -> Depth
                end,
            split_outside_parens(Rest, Operators, NewDepth, <<Current/binary, Char>>, Done)
    end.
