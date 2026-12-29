%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_near_names).

%%% **DDD Context:** Object System Context

-moduledoc """
The names near a misspelt one, for the "Did you mean" of an error (BT-7377).

`beamtalk_error:format/1` asks this when an error is shown, never when it is raised:
a program that catches the error in a loop pays nothing for it.

The compiler has the same rule and the same words in `near_names.rs`, for a mistake
that it sees before the code runs. `near_names_conformance.json` holds both sides to
them.
""".

-include("beamtalk.hrl").
-include("beamtalk_sentinel_tags.hrl").

-export([near/2, find/1, name/1, with_near/2]).

-export_type([query/0]).

%% A message gives at most this many names.
-define(MAX_NAMES, 3).

%% `both` for a question that looks on the instance side and then on the class side.
-type query() ::
    {class, atom() | binary()}
    | {selector, Class :: atom(), instance | class | both, atom() | binary()}.

-doc """
The names that the misspelt one of `Query` is probably a slip of, among the classes
of this node or the methods the class has. `[]` when none is really near, and when
they can't be read: this is for error texts, so it never raises.
""".
-spec find(query()) -> [binary()].
find(Query) ->
    try
        search(Query)
    catch
        _:_ -> []
    end.

-doc "The misspelt name of `Query`.".
-spec name(query()) -> binary().
name({class, Name}) -> text(Name);
name({selector, _Class, _Side, Selector}) -> text(Selector).

-spec search(query()) -> [binary()].
search({class, Name}) ->
    near(text(Name), [
        atom_to_binary(Class)
     || {Class, _Module} <- beamtalk_class_registry:live_class_entries()
    ]);
search({selector, Class, instance, Selector}) ->
    near(text(Selector), selectors(beamtalk_class_object:new(Class)));
search({selector, Class, class, Selector}) ->
    near(text(Selector), selectors(beamtalk_class_object:new_meta(Class)));
search({selector, Class, both, Selector}) ->
    Instance = selectors(beamtalk_class_object:new(Class)),
    Meta = selectors(beamtalk_class_object:new_meta(Class)),
    near(text(Selector), Instance ++ Meta).

%% The selectors of the class, or of its class side for a metaclass object, with the
%% inherited ones.
-spec selectors(term()) -> [binary()].
selectors(Receiver) ->
    [atom_to_binary(S) || S <- beamtalk_behaviour_intrinsics:classMethods(Receiver)].

-spec text(atom() | binary()) -> binary().
text(Name) when is_atom(Name) -> atom_to_binary(Name);
text(Name) when is_binary(Name) -> Name.

-doc """
The names of `Candidates` that `Target` is probably a slip of: those with the fewest
typing mistakes between them, at most three, in alphabetical order.

A mistake is a letter too many, missing or wrong, or two letters swapped. A name of 3
to 5 characters may have one, one of 6 to 8 two, and a longer one three. A forgotten or
extra `:` counts as one mistake in a name of any length.
""".
-spec near(binary(), [binary()]) -> [binary()].
near(Target, Candidates) ->
    case starts_with_letter(Target) of
        false ->
            [];
        true ->
            Chars = unicode:characters_to_list(Target),
            Allowed = allowed_mistakes(length(Chars)),
            Plain = without_colons(Target),
            Found = [
                {Distance, Name}
             || Name <- Candidates,
                Name =/= Target,
                starts_with_letter(Name),
                Distance <- distance(Chars, Plain, Name, Allowed)
            ],
            fewest(lists:usort(Found))
    end.

-spec fewest([{pos_integer(), binary()}]) -> [binary()].
fewest([]) ->
    [];
fewest([{Fewest, _} | _] = Sorted) ->
    lists:sublist([Name || {Distance, Name} <- Sorted, Distance =:= Fewest], ?MAX_NAMES).

%% `[]` when there are more mistakes than allowed.
-spec distance(string(), binary(), binary(), non_neg_integer()) -> [pos_integer()].
distance(Chars, Plain, Name, Allowed) ->
    case without_colons(Name) =:= Plain of
        true ->
            [1];
        false when Allowed =:= 0 ->
            [];
        false ->
            NameChars = unicode:characters_to_list(Name),
            case abs(length(NameChars) - length(Chars)) =< Allowed of
                false ->
                    [];
                true ->
                    [D || D <- [mistakes(Chars, NameChars)], D =< Allowed]
            end
    end.

-spec allowed_mistakes(non_neg_integer()) -> 0..3.
allowed_mistakes(Length) when Length < 3 -> 0;
allowed_mistakes(Length) when Length < 6 -> 1;
allowed_mistakes(Length) when Length < 9 -> 2;
allowed_mistakes(_) -> 3.

-spec without_colons(binary()) -> binary().
without_colons(Name) ->
    binary:replace(Name, <<":">>, <<>>, [global]).

-spec starts_with_letter(binary()) -> boolean().
starts_with_letter(<<C/utf8, _/binary>>) ->
    (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z) orelse
        (C > 127 andalso string:uppercase([C]) =/= string:lowercase([C]));
starts_with_letter(_) ->
    false.

%% The optimal string alignment distance: insertions, deletions, substitutions and
%% swaps of neighbours, a row of the table for each character of `A`.
-spec mistakes(string(), string()) -> non_neg_integer().
mistakes(A, B) ->
    First = lists:seq(0, length(B)),
    mistakes(A, none, B, First, First, 1).

mistakes([], _, _, _Before, Previous, _) ->
    lists:last(Previous);
mistakes([Char | Rest], CharBefore, B, Before, Previous, I) ->
    Row = row(B, none, {Char, CharBefore}, none, Before, Previous, I, [I]),
    mistakes(Rest, Char, B, Previous, Row, I + 1).

%% `Skipped` is the cell of the row before the previous one that is two columns back.
row([], _, _, _, _, _, _, Acc) ->
    lists:reverse(Acc);
row([C | Cs], CBefore, {Char, CharBefore} = Chars, Skipped, [B0 | Bs], [P0, P1 | Ps], Left, Acc) ->
    Changed =
        case C of
            Char -> P0;
            _ -> P0 + 1
        end,
    Least = lists:min([Left + 1, P1 + 1, Changed]),
    Cell =
        case Skipped =/= none andalso C =:= CharBefore andalso CBefore =:= Char of
            true -> min(Least, Skipped + 1);
            false -> Least
        end,
    row(Cs, C, Chars, B0, Bs, [P1 | Ps], Cell, [Cell | Acc]).

-doc "`Message`, with the question that gives the near names when there are any.".
-spec with_near(binary(), [binary()]) -> binary().
with_near(Message, []) ->
    Message;
with_near(Message, [Name]) ->
    <<Message/binary, " Did you mean `", Name/binary, "`?">>;
with_near(Message, Names) ->
    {Others, [Last]} = lists:split(length(Names) - 1, Names),
    iolist_to_binary([
        Message, <<" Did you mean `">>, lists:join(<<"`, `">>, Others), <<"` or `">>, Last, <<"`?">>
    ]).
