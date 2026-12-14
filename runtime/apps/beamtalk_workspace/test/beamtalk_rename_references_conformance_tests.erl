%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_rename_references_conformance_tests).

-moduledoc """
The rename corpus shared with Rust (BT-6233).

`renameTo:` and `renameSelector:to:` take their reference positions from the
compiler port (`find_class_reference_spans`, `find_selector_send_spans`), not
from a text match, so a name in a string literal, a comment or a symbol is not
rewritten. `rename_references_conformance.json` holds the cases; the Rust
side (`rename_matches_the_shared_conformance_corpus` in
`crates/beamtalk-language-service/src/tests/rename.rs`) runs the same file
through the span functions and the LSP planner. Edit the JSON only: both
sides pick it up.
""".

-include_lib("eunit/include/eunit.hrl").

rename_references_conformance_test_() ->
    {setup, fun() -> beamtalk_test_boot:compiler() end, fun(_) -> ok end, fun(_) ->
        Cases = beamtalk_test_corpus:load_json_fixture([
            "runtime",
            "apps",
            "beamtalk_runtime",
            "test",
            "fixtures",
            "rename_references_conformance.json"
        ]),
        ?assert(length(Cases) > 5),
        [
            {unicode:characters_to_list(Name), fun() -> run_case(Case) end}
         || #{<<"name">> := Name} = Case <- Cases
        ]
    end}.

run_case(#{
    <<"kind">> := <<"class">>,
    <<"old">> := Old,
    <<"new">> := New,
    <<"method">> := Method,
    <<"expected">> := Expected
}) ->
    {ok, Spans} = beamtalk_compiler:find_class_reference_spans(Method, Old),
    Edits = [{S, E, New} || #{start := S, 'end' := E} <- Spans],
    ?assertEqual(Expected, splice(Method, Edits));
run_case(#{
    <<"kind">> := <<"selector">>,
    <<"old">> := Old,
    <<"new">> := New,
    <<"method">> := Method,
    <<"expected">> := Expected
}) ->
    {ok, Occurrences} = beamtalk_compiler:find_selector_send_spans(Method, Old, New),
    Edits = [
        {S, E, Text}
     || Spans <- Occurrences, #{start := S, 'end' := E, new_text := Text} <- Spans
    ],
    ?assertEqual(Expected, splice(Method, Edits)).

%% Apply `{Start, End, NewText}` byte-span edits, last first.
splice(Text, Edits) ->
    lists:foldl(
        fun({S, E, New}, Acc) ->
            <<Before:S/binary, _:(E - S)/binary, After/binary>> = Acc,
            <<Before/binary, New/binary, After/binary>>
        end,
        Text,
        lists:reverse(lists:keysort(1, Edits))
    ).
