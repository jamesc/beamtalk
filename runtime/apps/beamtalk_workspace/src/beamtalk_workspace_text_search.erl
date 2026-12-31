%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_text_search).

%%% **DDD Context:** Workspace Context

-moduledoc """
Finds words in the text of the loaded code: in the source of the methods, which their comments
belong to, and in the comments of the classes (BT-7505). It answers `nav-query` `text`.

`SystemNavigation methodsMatching:` finds methods by a pattern. This is for a person who types
words, so it answers with the line, looks in the comments of the classes too, and is quick enough
to be asked again with every pause: one pass over the stored records. With 1,050 classes and
19,600 methods it takes about 0.05 s, 0.3 s for a word that half of the methods have, and
`methodsMatching:` 0.4 s.

The words stand on one line in the order given, whatever their case, with only spaces and signs
between them: `ends with ?` finds `ends with '?'`. Each method and each class counts once, with
the first line that fits. `line` counts from the first line of the method's text, comment
included: a method that was changed here may have no line in a file.
""".

-export([search/2, words/1]).

-type site() :: #{binary() => binary() | boolean() | non_neg_integer() | null}.
-type hit() :: {Text :: binary(), LineBreaks :: non_neg_integer(), pos_integer(), pos_integer()}.

-doc """
The first `Limit` places with the words of `Text`, and how many there are in all. The project's
own code stands first, then that of its dependencies, then the standard library.
""".
-spec search(binary(), pos_integer()) -> #{sites := [site()], total := non_neg_integer()}.
search(Text, Limit) ->
    Pattern = pattern(Text),
    %% Where a class comes from takes longer to find out than whether it has the words.
    Classes = lists:sort(
        [
            {place(Origin), Class, [Site#{<<"source_origin">> => Origin} || Site <- Sites]}
         || Class <- beamtalk_runtime_api:all_class_names(),
            [_ | _] = Sites <- [in_class(Class, Pattern)],
            Origin <- [beamtalk_repl_row:source_origin_of(Class)]
        ]
    ),
    Found = lists:append([Sites || {_, _, Sites} <- Classes]),
    #{sites => lists:sublist(Found, Limit), total => length(Found)}.

-spec place(binary()) -> 0..2.
place(<<"project">>) -> 0;
place(<<"dependency">>) -> 1;
place(_) -> 2.

-doc "What `search/2` looks for one after the other. `Text` must have one at least.".
-spec words(binary()) -> [binary()].
words(Text) ->
    string:lexemes(Text, [$\s, $\t, $\n, $\r, "\r\n"]).

%% Each character as its number, so that none has a meaning of its own.
-spec pattern(binary()) -> re:mp().
pattern(Text) ->
    Words = [
        <<<<"\\x{", (integer_to_binary(C, 16))/binary, "}">> || <<C/utf8>> <= Word>>
     || Word <- words(Text)
    ],
    {ok, Pattern} = re:compile(lists:join(<<"[^\\w\\n]+">>, Words), [unicode, ucp, caseless]),
    Pattern.

-spec in_class(atom(), re:mp()) -> [site()].
in_class(Class, Pattern) ->
    Row = #{
        <<"class">> => atom_to_binary(Class, utf8),
        <<"class_side">> => false,
        <<"method">> => null,
        <<"line">> => null
    },
    Comment =
        case beamtalk_class_metadata:lookup_class_doc(Class) of
            {ok, Doc} -> hit(Doc, Pattern);
            not_found -> none
        end,
    [site(Row#{<<"comment">> => true}, Comment) || Comment =/= none] ++
        [
            in_method(Row#{<<"class_side">> := Side =:= class}, Selector, Hit)
         || Side <- [class, instance],
            {Selector, #{source := Source}} <- lists:sort(
                maps:to_list(beamtalk_class_metadata:lookup_method_records(Class, Side))
            ),
            Hit <- [hit(Source, Pattern)],
            Hit =/= none
        ].

-spec in_method(site(), atom(), hit()) -> site().
in_method(Row, Selector, {Text, LineBreaks, _, _} = Hit) ->
    site(
        Row#{
            <<"method">> := atom_to_binary(Selector, utf8),
            <<"line">> := LineBreaks + 1,
            <<"comment">> => string:prefix(Text, "//") =/= nomatch
        },
        Hit
    ).

%% `from` and `to` (exclusive) are the words in `text`, in bytes from 0.
-spec site(site(), hit()) -> site().
site(Row, {Text, _, From, To}) ->
    Row#{
        <<"text">> => Text,
        <<"from">> => From,
        <<"to">> => To
    }.

%% The first line of `Text` with the words, without its indent.
-spec hit(term(), re:mp()) -> hit() | none.
hit(Text, Pattern) when is_binary(Text) ->
    try re:run(Text, Pattern, [{capture, first, index}]) of
        {match, [{At, Length}]} ->
            <<Before:At/binary, Rest/binary>> = Text,
            Above = binary:split(Before, <<"\n">>, [global]),
            Indented = lists:last(Above),
            [Tail | _] = binary:split(Rest, <<"\n">>),
            Whole = <<Indented/binary, Tail/binary>>,
            Line = string:trim(Whole, leading, [$\s, $\t]),
            From = byte_size(Indented) - (byte_size(Whole) - byte_size(Line)),
            {Line, length(Above) - 1, From, From + Length};
        nomatch ->
            none
    catch
        %% The text is no UTF-8.
        error:badarg -> none
    end;
hit(_None, _Pattern) ->
    none.
