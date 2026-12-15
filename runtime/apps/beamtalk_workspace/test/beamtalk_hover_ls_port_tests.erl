%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** REPL
-module(beamtalk_hover_ls_port_tests).
-moduledoc """
BT-6287 spike: compare the language-service hover lookup (`beamtalk_compiler:hover_ls_send/3`)
with the Erlang scanner (`beamtalk_repl_editor_context:keyword_send_at/3`).

`differences/0` lists every case where the two answers differ; the test pins
that list so a change on either side shows up.
""".

-include_lib("eunit/include/eunit.hrl").

%% Windows that start inside a string, a comment or an interpolation, plus the
%% fixtures' keyword-send cases (beamtalk_repl_ops_dev_tests, `keyword_send_*`).
cases() ->
    [
        {fixture, <<>>, <<"Fetcher fetch:">>, <<" \"https://example.com\" options: #()">>},
        {fixture, <<"Fetcher fetch: \"https://example.com\" options:">>, <<>>, <<" #()">>},
        {fixture, <<"  3 max: 4. Integer max:">>, <<>>, <<" 7">>},
        {fixture, <<"3 max:">>, <<>>, <<" 4">>},
        {fixture, <<"\"a b\" includes:">>, <<>>, <<" \"b\"">>},
        {fixture, <<"d at:">>, <<>>, <<" (e at: 1) put: [:x | x foo: 2]">>},
        {fixture, <<"d at: (e at: 1) put:">>, <<>>, <<" #(a: b:) , #foo:bar:">>},
        {fixture, <<"x := (d at:">>, <<>>, <<" 1 put: 2) size">>},
        {fixture, <<"d at: (e at:">>, <<>>, <<" 1) put: 2">>},
        {fixture, <<"^ Foo bar:">>, <<>>, <<" 1">>},
        {fixture, <<"[:x | y bar:">>, <<>>, <<" x]">>},
        {fixture, <<"t show:">>, <<>>, <<" \"a. b: (\" with: $) // c: d">>},
        {fixture, <<"t show: \"a. b: (\" with:">>, <<>>, <<" $) // c: d">>},
        {fixture, <<"Fetcher new fetch:">>, <<>>, <<" 1">>},
        {fixture, <<"x > 0 ifTrue:">>, <<>>, <<" [1]">>},
        {fixture, <<"t show: 1; show:">>, <<>>, <<" 2">>},
        {fixture, <<"t show: \"{x with:">>, <<>>, <<" 1">>},
        {fixture, <<"Transcript show: \"Hi {name}\" with:">>, <<>>, <<" x">>},
        {fixture, <<"Transcript show:">>, <<>>, <<" \"Hi {name}\" with: x">>},
        {fixture, <<"t show:">>, <<>>, <<" \"a {b at: \"k: \"} {c}\" with: 1">>},
        {fixture, <<"x := \"{y}\".\nd at:">>, <<>>, <<" 1 put: 2">>},
        {fixture, <<"t show: \"{x} a:">>, <<>>, <<" b\"">>},
        {fixture, <<"Integer">>, <<>>, <<>>},
        {fixture, <<"42 factorial">>, <<>>, <<" + 1">>},
        {fixture, <<"\"{x}\" size">>, <<>>, <<>>},
        {fixture, <<"x">>, <<>>, <<" := 1">>},
        {fixture, <<"x">>, <<>>, <<":= 1">>},
        {fixture, <<"x">>, <<>>, <<":: Integer">>},
        {fixture, <<"#at:put:">>, <<>>, <<>>},
        {fixture, <<"#at:put">>, <<>>, <<>>},
        {fixture, <<>>, <<>>, <<>>},
        {fixture, <<"Fetcher fetch:">>, <<>>, <<" url\n    options: o\nx := 1">>},
        {fixture, <<"y := 0.\nFetcher fetch: url\n">>, <<"    options:">>, <<" o\nx := 1">>},
        {fixture, <<"d at: 1\n\n  // value\n">>, <<"  put:">>, <<" 2">>},
        {fixture, <<"d at:">>, <<>>, <<" 1\ne put: 2">>},
        {fixture, <<"d at: 1\n">>, <<"e put:">>, <<" 2">>},
        {fixture, <<"self.count max:">>, <<>>, <<" 3">>},
        {fixture, <<"a. b max:">>, <<>>, <<" 3">>},
        {fixture, <<"flag | other foo:">>, <<>>, <<" 1">>},
        {fixture, <<"[:a :b | y bar:">>, <<>>, <<" a]">>},
        {fixture, <<"x := \"Fetcher fetch:">>, <<>>, <<" u\"">>},
        {fixture, <<"// Foo bar:">>, <<>>, <<" x">>},
        {fixture, <<"/* Foo bar:">>, <<>>, <<" x">>},
        %% Windows that start inside a string.
        {in_string, <<"inside a string a: b\" with: 1. d at:">>, <<>>, <<" 1 put: 2">>},
        {in_string, <<"tail of string\".\nd at:">>, <<>>, <<" 1 put: 2">>},
        {in_string, <<"tail of string\" Foo bar:">>, <<>>, <<" 1">>},
        {in_string, <<"one: \"two\" three:">>, <<>>, <<" 3">>},
        %% Windows that start inside a comment.
        {in_comment, <<"rest of a comment: x\nd at:">>, <<>>, <<" 1 put: 2">>},
        {in_comment, <<"rest of a comment with \"quote\nd at:">>, <<>>, <<" 1 put: 2">>},
        {in_comment, <<"rest of a comment foo: bar:">>, <<>>, <<" 1">>},
        %% Windows that start inside an interpolation.
        {in_interp, <<"b at: 1} tail\" with:">>, <<>>, <<" 2">>},
        {in_interp, <<"x} and {y}\".\nd at:">>, <<>>, <<" 1 put: 2">>},
        {in_interp, <<"k: \"} {c}\" with:">>, <<>>, <<" 1">>},
        %% Windows that end inside one.
        {end_in_string, <<"t show: \"abc ">>, <<"with:">>, <<" def\" x: 1">>},
        {end_in_comment, <<"d at:">>, <<>>, <<" 1 // put: 2\nx foo: 1">>},
        {end_in_interp, <<"t show: \"Hi {n at:">>, <<>>, <<" 1} there\" with: 2">>},
        {end_in_interp, <<"t show: \"Hi {n at: 1} there\" with:">>, <<>>, <<" \"{x">>},
        %% Header recovery (BT-5726): an unterminated string before a class header.
        {header, <<"Object subclass: Foo\n  bar => \"oops\n  baz: x => 1\nd at:">>, <<>>,
            <<" 1 put: 2">>},
        {header, <<"x := \"open\nObject subclass: Foo\n  go => d at:">>, <<>>, <<" 1 put: 2">>},
        %% Misc lexing.
        {misc, <<"d at: $\" put:">>, <<>>, <<" 2">>},
        {misc, <<"d at: #'a b:' put:">>, <<>>, <<" 2">>},
        {misc, <<"d at: 16rFF put:">>, <<>>, <<" 2">>},
        {misc, <<"d at: -1 put:">>, <<>>, <<" 2">>},
        {misc, <<"d at: 1.5e3 put:">>, <<>>, <<" 2">>},
        {misc, <<"d at: #{a => 1} put:">>, <<>>, <<" 2">>},
        {misc, <<"d at: {1, 2} put:">>, <<>>, <<" 2">>},
        {misc, <<"d at: x::y put:">>, <<>>, <<" 2">>},
        {misc, <<"d at: 1 |> foo put:">>, <<>>, <<" 2">>},
        {misc, <<"d at: x foo! put:">>, <<>>, <<" 2">>},
        {misc, <<"d at: (<<1, 2>>) put:">>, <<>>, <<" 2">>},
        {misc, <<"p::Foo at:">>, <<>>, <<" 2">>},
        {misc, <<"json@Parser parse:">>, <<>>, <<" 2">>},
        {misc, <<"a := b at:">>, <<>>, <<" 2. c := 3">>},
        {misc, <<"x foo: 1.\ny bar:">>, <<>>, <<" 2">>},
        {misc, <<"é at:"/utf8>>, <<>>, <<" 2">>},
        {misc, <<"\"é\" at:"/utf8>>, <<>>, <<" 2">>},
        {misc, <<"d at: \"a\\\"b\" put:">>, <<>>, <<" 2">>},
        {misc, <<"d at: \"a\"\"b\" put:">>, <<>>, <<" 2">>},
        {misc, <<"d at: \"a {{b}} c\" put:">>, <<>>, <<" 2">>},
        {misc, <<"d at:">>, <<>>, <<"\r\n  put: 2">>},
        {misc, <<"d at: 1 /// doc \"x\nput:">>, <<>>, <<" 2">>},
        {misc, <<"d at: 1 // \"x\n  put:">>, <<>>, <<" 2">>},
        {misc, <<"d at: #[1 2] put:">>, <<>>, <<" 2">>},
        {misc, <<"d at: #(1 #(a: b:)) put:">>, <<>>, <<" 2">>},
        {misc, <<"d at: a +// b put:">>, <<>>, <<" 2">>},
        {misc, <<"d at: 1 -> 2 put:">>, <<>>, <<" 2">>},
        {misc, <<"d at:put:">>, <<>>, <<" 2">>},
        {misc, <<"d at:">>, <<"put:">>, <<" 2">>},
        {misc, <<"foo ifTrue: [^ d at:">>, <<>>, <<" 1 put: 2]">>},
        {misc, <<"d at: 1 put: 2; at:">>, <<>>, <<" 3 put: 4">>},
        {misc, <<"d at: 1 put: 2 !\ne at:">>, <<>>, <<" 3">>},
        {misc, <<"a := d at:">>, <<>>, <<" 1. b := e at: 2">>},
        {misc, <<"x :: Integer := d at:">>, <<>>, <<" 1">>},
        {misc, <<"state: x :: Integer = 0\n  go => d at:">>, <<>>, <<" 1">>}
    ] ++ corpus_cases() ++ window_cuts().

%% Every window cut of a few programs, around each keyword part: start at every
%% offset (so the window opens inside whatever lexeme is there) and end at every
%% offset.
window_cuts() ->
    Programs = [
        <<"Transcript show: \"Hi {name at: \"k: \"} there\" with: x. // c: d\nd at: 1 put: 2">>,
        <<"x := \"a: b\" , 'c: d' , $\" , #'e: f'.\ny foo: (z bar: 1) baz: [:a | a qux: 2]">>,
        <<"// note: \"quoted\"\nObject subclass: Foo\n  go => self.count max: \"{n}\"\n  stop => d at:\n    1 put: 2">>
    ],
    lists:flatmap(fun window_cuts/1, Programs).

window_cuts(Src) ->
    Size = byte_size(Src),
    {match, Matches} = re:run(Src, <<"[A-Za-z_][A-Za-z0-9_]*:(?![=:])">>, [global]),
    [
        {
            cut_group(Src, From),
            binary:part(Src, From, Pos - From),
            binary:part(Src, Pos, Len),
            binary:part(Src, Pos + Len, To - Pos - Len)
        }
     || [{Pos, Len}] <- Matches,
        From <- lists:seq(0, Pos),
        To <- [Size, Pos + Len]
    ].

%% The client's window starts at a line start (`Before` is empty or ends in a
%% newline); a cut anywhere else is outside that contract.
cut_group(_Src, 0) ->
    cut_line;
cut_group(Src, From) ->
    case binary:at(Src, From - 1) of
        $\n -> cut_line;
        _ -> cut_mid
    end.

%% Every string / character / comment corpus source, spliced into a send, so the
%% Rust lexer reads the same lexemes the Erlang skippers are tested against.
corpus_cases() ->
    Load = fun(Name) ->
        beamtalk_test_corpus:load_json_fixture([
            "runtime", "apps", "beamtalk_workspace", "test", "fixtures", Name
        ])
    end,
    Sources =
        [S || #{<<"source">> := S} <- Load("string_and_character_literal_span_corpus.json")] ++
            [S || #{<<"source">> := S} <- Load("comment_span_corpus.json")],
    lists:flatmap(
        fun(S) ->
            [
                {corpus, <<"t show: ", S/binary, "\nd at:">>, <<>>, <<" 1 put: 2">>},
                {corpus, <<"t show: ", S/binary, " with:">>, <<>>, <<" 1">>},
                {corpus, S, <<>>, <<"\nd at: 1 put:">>}
            ]
        end,
        Sources
    ).

erlang_answer(Before, Code, Suffix) ->
    case beamtalk_repl_editor_context:keyword_send_at(Before, Code, Suffix) of
        {ok, R, S} -> {send, R, S};
        Other -> Other
    end.

rust_answer(Before, Code, Suffix) ->
    case beamtalk_compiler:hover_ls_send(Before, Code, Suffix) of
        {ok, Answer} -> Answer;
        Err -> Err
    end.

%% The case is a hover at the end of `Before ++ Code` when `Code` is empty the
%% hovered token is the last token of `Before`; the client passes the token as
%% `Code`, so split a trailing keyword off `Before`.
normalise(Before, <<>>, Suffix) ->
    case re:run(Before, <<"([A-Za-z_][A-Za-z0-9_]*:)$">>, [{capture, [1], binary}]) of
        {match, [Kw]} ->
            {binary:part(Before, 0, byte_size(Before) - byte_size(Kw)), Kw, Suffix};
        nomatch ->
            {Before, <<>>, Suffix}
    end;
normalise(Before, Code, Suffix) ->
    {Before, Code, Suffix}.

differences() ->
    _ = beamtalk_test_boot:registry(),
    _ = beamtalk_test_boot:compiler(),
    lists:filtermap(
        fun({Group, B0, C0, S0}) ->
            {B, C, S} = normalise(B0, C0, S0),
            E = erlang_answer(B, C, S),
            R = rust_answer(B, C, S),
            case E =:= R of
                true -> false;
                false -> {true, {Group, B, C, S, E, R}}
            end
        end,
        cases()
    ).

%% Every difference falls in one class; `Group` is the case's group. A class is a
%% known property of the window or of the tolerant parse, so a change on either
%% side shows up as a count change.
classify({Group, B, C, S, _E, _R}) ->
    T = <<B/binary, C/binary, S/binary>>,
    Has = fun(Sub) -> binary:match(T, Sub) =/= nomatch end,
    InText = fun(Subs) -> lists:any(Has, Subs) end,
    StringLike = [in_string, in_comment, in_interp, header, end_in_interp, corpus],
    IsHeader = re:run(B, <<"^(//.*\\n)?Object $">>) =/= nomatch andalso C =:= <<"subclass:">>,
    NoArg = binary:replace(S, [<<" ">>, <<"\n">>], <<>>, [global]) =:= <<>>,
    if
        Group =:= cut_mid ->
            mid_line;
        true ->
            case Has(<<"'">>) of
                true ->
                    single_quote;
                false when IsHeader -> class_header;
                false ->
                    case lists:member(Group, StringLike) of
                        true -> string_comment_interp;
                        false -> classify_rest(Group, T, S, InText, NoArg)
                    end
            end
    end.

classify_rest(misc, T, S, InText, _NoArg) ->
    case {InText([<<"@">>]), not is_ascii(T)} of
        {true, _} ->
            package_qualified;
        {_, true} ->
            non_ascii_identifier;
        _ ->
            case InText([<<"::">>, <<"|>">>, <<"foo!">>, <<"at:put:">>]) of
                true ->
                    invalid_syntax;
                false ->
                    case InText([<<"#(">>]) of
                        true ->
                            literal_array;
                        false ->
                            case binary:match(S, <<"\n">>) of
                                nomatch -> unclassified;
                                _ -> no_argument
                            end
                    end
            end
    end;
classify_rest(cut_line, _T, _S, _InText, true) ->
    no_argument;
classify_rest(cut_line, _T, _S, _InText, false) ->
    mid_method;
classify_rest(_Group, _T, _S, _InText, _NoArg) ->
    unclassified.

is_ascii(Bin) -> lists:all(fun(X) -> X < 128 end, binary_to_list(Bin)).

differences_test() ->
    begin
        Diffs = differences(),
        Classes = [classify(D) || D <- Diffs],
        ?assertEqual([], [D || {D, unclassified} <- lists:zip(Diffs, Classes)]),
        Counts = maps:to_list(
            lists:foldl(
                fun(K, M) -> maps:update_with(K, fun(N) -> N + 1 end, 1, M) end, #{}, Classes
            )
        ),
        ?assertEqual(
            [
                {class_header, 4},
                {invalid_syntax, 5},
                {literal_array, 1},
                {mid_line, 773},
                {mid_method, 8},
                {no_argument, 11},
                {non_ascii_identifier, 1},
                {package_qualified, 1},
                {single_quote, 10},
                {string_comment_interp, 26}
            ],
            lists:sort(Counts)
        ),
        ?assert(length(cases()) > 1900)
    end.

%% BT-6286: `a +// b put: 1` is `(a +// b) put: 1` to the parser, so `put:` has no
%% single-token receiver: the language service and the Erlang scanner both answer
%% `none` (the token walker in BT-6275 answered `{send, b, put:}`, wrong).
bt_6286_test() ->
    _ = beamtalk_test_boot:registry(),
    _ = beamtalk_test_boot:compiler(),
    ?assertEqual(none, rust_answer(<<"a +// b ">>, <<"put:">>, <<" 1">>)),
    ?assertEqual(none, erlang_answer(<<"a +// b ">>, <<"put:">>, <<" 1">>)).
