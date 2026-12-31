%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_doc_see_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
The cases of `doc_see_cases.json`, which `beamtalk doc` and the IDE are tested with
too, and how `:help` writes the list.
""".

-include_lib("eunit/include/eunit.hrl").

conformance_test_() ->
    #{<<"cases">> := [_ | _] = Cases} = beamtalk_test_corpus:load_json_fixture([
        "crates", "beamtalk-cli", "tests", "fixtures", "doc_see_cases.json"
    ]),
    [
        {unicode:characters_to_list(Name), ?_assertEqual({Body, expected(See)}, split(Doc))}
     || #{<<"name">> := Name, <<"doc">> := Doc, <<"body">> := Body, <<"see">> := See} <- Cases
    ].

split(Doc) -> beamtalk_doc_see:split(Doc).

expected(See) -> [{terminal(Name), after_name(Line)} || #{<<"name">> := Name} = Line <- See].

terminal(Name) -> binary:replace(Name, <<"»"/utf8>>, <<">>">>).

after_name(#{<<"about">> := About}) -> {about, About};
after_name(#{<<"then">> := Then}) -> {then, Then};
after_name(_) -> none.

text_test() ->
    ?assertEqual(
        <<
            "Text.\n\n## Examples\n\n"
            "See also:\n  Actor - for processes\n  Actor >> withTimeout:\n  Object, too"
        >>,
        beamtalk_doc_see:text(<<
            "Text.\n\n@see Actor (for\nprocesses)\n@see Actor#withTimeout:\n"
            "@see Object, too\n\n## Examples"
        >>)
    ),
    ?assertEqual(<<"See also:\n  Actor">>, beamtalk_doc_see:text(<<"@see Actor">>)),
    ?assertEqual(<<"No line. \n">>, beamtalk_doc_see:text(<<"No line. \n">>)).

not_utf8_test() ->
    ?assertEqual({<<"a">>, [{<<16#FF, "x">>, none}]}, split(<<"a\n@see ", 16#FF, "x">>)).
