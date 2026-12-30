%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_doc_see).

%%% **DDD Context:** Object System Context

-moduledoc """
The `@see` lines of a doc comment, which are shown as one list at its end (BT-7492).

`beamtalk_interface` (`:help`, `Beamtalk help:`) shows a comment with `text/1`, and
`beamtalk_repl_docs` (the editor's hover of a class) the list with `format/1`. `beamtalk doc`
(`crates/beamtalk-cli/src/commands/doc/see.rs`) and the IDE (`BtAttach.DocFormat.See`)
have the same rules; `doc_see_cases.json` has the cases all three are tested with.
""".

-export([split/1, text/1, format/1]).

-export_type([see/0]).

-doc """
A class or method as a terminal shows it (`Actor`, `Actor >> stop`), or any other
text; and the text after it: that in brackets (`about`), or any other (`then`).
""".
-type see() :: {binary(), none | {about, binary()} | {then, binary()}}.

%% The start of a block, which ends a paragraph. `until/1` finds the others.
-define(BLOCK, <<"^( {0,3}(>|<!--|[-*+] |[0-9]{1,9}[.)] |#{1,6}( |$)))">>).

-define(IS_SPACE(C), (C =:= $\s orelse (C >= $\t andalso C =< $\r))).

%% The class, ` class` if the method is on the class side, and the selector. A
%% name that goes on, such as `Actor.md` or `Actor/x`, is none.
-define(TARGET, <<
    "^([A-Z][A-Za-z0-9_]*+)(?:( class)?#("
    "(?:[A-Za-z_][A-Za-z0-9_]*+:)++(?![A-Za-z0-9_:])|"
    "[A-Za-z_][A-Za-z0-9_]*+(?!:)|"
    "[-+*/\\\\~<>=%&|?,!@^]++)|(?! class#))"
    "(?![A-Za-z0-9_/#]|[.:][A-Za-z0-9_])(.*)$"
>>).

-doc "The comment with its `@see` lines as a list at the end.".
-spec text(binary()) -> binary().
text(Doc) ->
    case split(Doc) of
        {_, []} -> Doc;
        {<<>>, Sees} -> format(Sees);
        {Body, Sees} -> <<Body/binary, "\n\n", (format(Sees))/binary>>
    end.

-doc "The list, with its title.".
-spec format([see()]) -> binary().
format(Sees) ->
    iolist_to_binary([<<"See also:">> | [[<<"\n  ">>, line(See)] || See <- Sees]]).

-spec line(see()) -> iodata().
line({Name, none}) ->
    Name;
line({Name, {about, About}}) ->
    [Name, <<" - ">>, About];
line({Name, {then, <<C, _/binary>> = Then}}) when C =:= $.; C =:= $,; C =:= $:; C =:= $; ->
    [Name, Then];
line({Name, {then, Then}}) ->
    [Name, <<" ">>, Then].

-doc """
The comment without its `@see` lines, and what they say.

Such a line starts with `@see` and goes on to a blank line, another `@see` or the
start of another block. One in a list, in code or in an HTML comment is text like
any other.
""".
-spec split(binary()) -> {binary(), [see()]}.
split(Doc) ->
    case binary:match(Doc, <<"@see">>) of
        nomatch ->
            {Doc, []};
        _ ->
            Lines = re:split(Doc, <<"\r?\n">>, [{return, binary}]),
            {Body, Sees} = split(Lines, none, false, [], []),
            {trim_end(iolist_to_binary(lists:join($\n, Body))), [
                parse(iolist_to_binary(lists:join($\s, lists:reverse(See))))
             || See <- Sees
            ]}
    end.

%% `Until` tells the end of the block that the lines are in, when that is one whose
%% text is not looked at. `InSee` is whether the line before is of an `@see`.
split([], _Until, _InSee, Body, Sees) ->
    {lists:reverse(Body), lists:reverse(Sees)};
split([Line | Rest], none, InSee, Body, Sees) ->
    Until = until(Line),
    case Until =:= none andalso re:run(Line, <<"^ {0,3}@see\\s+(\\S.*)$">>, [captured()]) of
        {match, [Text]} ->
            split(Rest, none, true, Body, [[trim(Text)] | Sees]);
        _ when not InSee; Until =/= none ->
            split(Rest, Until, false, [Line | Body], Sees);
        _ ->
            case {trim(Line), re:run(Line, ?BLOCK, [{capture, none}])} of
                {<<>>, _} ->
                    split(Rest, none, false, blank(Line, Body), Sees);
                {_, match} ->
                    split(Rest, none, false, [Line | Body], Sees);
                {Text, nomatch} ->
                    [See | Before] = Sees,
                    split(Rest, none, true, Body, [[Text | See] | Before])
            end
    end;
split([Line | Rest], Until, _InSee, Body, Sees) ->
    Next =
        case re:run(Line, Until, [{capture, none}]) of
            match -> none;
            nomatch -> Until
        end,
    split(Rest, Next, false, [Line | Body], Sees).

%% No second blank line where the `@see` lines were.
blank(Line, Body) ->
    case Body =:= [] orelse trim(hd(Body)) =:= <<>> of
        true -> Body;
        false -> [Line | Body]
    end.

%% What ends the block that this line starts: a fence at least as long, or `-->`.
until(Line) ->
    case re:run(Line, <<"^\\s*(`{3,}(?=[^`]*$)|~{3,}|<!--(?!.*-->))">>, [captured()]) of
        {match, [<<"<!--">>]} ->
            <<"-->">>;
        {match, [<<Mark, _/binary>> = Fence]} ->
            iolist_to_binary(io_lib:format("^\\s*~c{~b,}\\s*$", [Mark, byte_size(Fence)]));
        nomatch ->
            none
    end.

parse(Text) ->
    case re:run(Text, ?TARGET, [captured()]) of
        {match, [Class, <<>>, <<>>, After]} ->
            {Class, parse_after(trim(After))};
        {match, [Class, Side, Selector, After]} ->
            {<<Class/binary, Side/binary, " >> ", Selector/binary>>, parse_after(trim(After))};
        nomatch ->
            {Text, none}
    end.

parse_after(<<>>) ->
    none;
parse_after(Text) ->
    %% One pair of brackets holds all of it.
    case re:run(Text, <<"^(\\((?:[^()]++|(?1))*+\\))$">>, [{capture, none}]) of
        match -> {about, trim(binary:part(Text, 1, byte_size(Text) - 2))};
        _ -> {then, Text}
    end.

%% `string:trim/1` fails on a text that is not UTF-8.
trim(<<C, Rest/binary>>) when ?IS_SPACE(C) -> trim(Rest);
trim(Text) -> trim_end(Text).

trim_end(<<>>) ->
    <<>>;
trim_end(Text) ->
    case binary:last(Text) of
        C when ?IS_SPACE(C) -> trim_end(binary:part(Text, 0, byte_size(Text) - 1));
        _ -> Text
    end.

captured() -> {capture, all_but_first, binary}.
