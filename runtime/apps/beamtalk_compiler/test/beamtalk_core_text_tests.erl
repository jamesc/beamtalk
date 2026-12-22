%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_core_text_tests).

%%% **DDD Context:** Compilation Context

-moduledoc """
`beamtalk_core_text:parse/1` answers what `core_scan` and `core_parse` answer
for the whole text, and needs far less memory for it (BT-6764).
""".

-include_lib("eunit/include/eunit.hrl").

same_tree_as_a_whole_text_scan_test_() ->
    [
        {Name, ?_assertEqual(whole(Text), beamtalk_core_text:parse(Text))}
     || {Name, Text} <- [
            {"plain", module(<<"'ok'">>)},
            {"comment", module(<<"%% it's a \"comment\"\n 'ok'">>)},
            {"annotation lines", module(<<"( 'ok'\n -| [3, {'file', \"a.bt\"}] )">>)},
            {"escapes", module(<<"\"a\\n\\\"\\303\\251\\\\\"">>)},
            %% The tokens that can run past a newline.
            {"string over two lines", module(<<"\"a\nb\"">>)},
            {"atom over two lines", module(<<"'a\nb'">>)},
            {"escaped newline", module(<<"\"a\\\nb\"">>)},
            {"newline character", module(<<"[$\n|$a]">>)},
            {"quotes that pair up over two lines", module(<<"{\"a\nb\", 'c\nd'}">>)}
        ]
    ].

errors_test_() ->
    [
        ?_assertMatch(
            {error, {core_scan_error, {2, core_scan, _}}},
            beamtalk_core_text:parse(<<"module 'x' []\n'open">>)
        ),
        ?_assertMatch(
            {error, {core_parse_error, {2, core_parse, _}}},
            beamtalk_core_text:parse(<<"module 'x' ['a'/0]\nmodule">>)
        ),
        ?_assertMatch({error, {core_parse_error, _}}, beamtalk_core_text:parse(<<>>))
    ].

%% 2 MB of code text. The character lists of a whole-text scan do not fit in
%% this heap; the tokens do.
heap_test() ->
    Row = <<"    'element_of_a_long_list_with_a_name_much_longer_than_the_token_it_makes',\n">>,
    Text = module(<<"[", (binary:copy(Row, 27000))/binary, "'last']">>),
    ?assert(byte_size(Text) > 2_000_000),
    ?assertEqual(killed, in_heap(48, fun() -> whole(Text) end)),
    ?assertEqual(done, in_heap(48, fun() -> beamtalk_core_text:parse(Text) end)).

%% `leaf::embedded_text' writes a text as this call and counts on erlc to fold
%% it: a folded call answers the same literal each time, a call left in the
%% module builds a new binary.
embedded_text_is_folded_to_a_literal_test_() ->
    [
        {Name, fun() ->
            Body =
                <<"~{'doc'=>~{'source'=>call 'erlang':'list_to_binary'(\"", Chars/binary,
                    "\")}~}~">>,
            {ok, Core} = beamtalk_core_text:parse(module(Body)),
            {ok, m, Beam} = compile:forms(Core, [from_core, binary, debug_info]),
            {module, m} = code:load_binary(m, "m", Beam),
            try
                ?assertEqual(#{doc => #{source => Expected}}, m:f()),
                ?assert(erts_debug:same(m:f(), m:f()))
            after
                code:purge(m),
                code:delete(m),
                code:purge(m)
            end
        end}
     || {Name, Chars, Expected} <- [
            {"plain", <<"x => 1">>, <<"x => 1">>},
            {"empty", <<>>, <<>>},
            {"escapes and UTF-8", <<"q\\\"\\\\\\n\\303\\251\\0009\\177">>,
                <<"q\"\\\né"/utf8, 0, "9", 127>>}
        ]
    ].

%%% Helpers

module(Body) ->
    <<"module 'm' ['f'/0]\n  attributes []\n'f'/0 = fun () ->\n", Body/binary, "\nend\n">>.

whole(Text) ->
    {ok, Tokens, _} = core_scan:string(binary_to_list(Text)),
    core_parse:parse(Tokens).

in_heap(Mb, Fun) ->
    {_, Ref} = spawn_opt(
        fun() ->
            {ok, _} = Fun(),
            exit(done)
        end,
        [
            monitor,
            {max_heap_size, #{
                size => Mb * 1024 * 1024 div erlang:system_info(wordsize),
                kill => true,
                error_logger => false
            }}
        ]
    ),
    receive
        {'DOWN', Ref, process, _, Reason} -> Reason
    end.
