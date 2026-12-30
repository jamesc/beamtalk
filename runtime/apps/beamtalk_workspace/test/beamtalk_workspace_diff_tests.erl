%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_diff_tests).

-moduledoc "Unit tests for beamtalk_workspace_diff (ADR 0082).".

-include_lib("eunit/include/eunit.hrl").

%% A single changed line reads as a delete of the old then an insert of the new,
%% with the surrounding lines kept as context.
changed_line_test() ->
    Old = <<"inc =>\n  self.v := self.v + 1">>,
    New = <<"inc =>\n  self.v := self.v + 2">>,
    Diff = beamtalk_workspace_diff:unified(Old, New),
    ?assertEqual(
        <<"  inc =>\n", "- ", "  self.v := self.v + 1\n", "+ ", "  self.v := self.v + 2\n">>,
        Diff
    ).

%% A brand-new method (no on-disk body) is all additions.
all_added_test() ->
    Diff = beamtalk_workspace_diff:unified(<<>>, <<"doubled =>\n  self.v * 2">>),
    ?assertEqual(<<"+ doubled =>\n+   self.v * 2\n">>, Diff).

%% A pure deletion (every line removed) is all deletions.
all_removed_test() ->
    Diff = beamtalk_workspace_diff:unified(<<"a\nb">>, <<>>),
    ?assertEqual(<<"- a\n- b\n">>, Diff).

%% Identical bodies produce only context lines (callers normally skip these).
identical_test() ->
    Diff = beamtalk_workspace_diff:unified(<<"a\nb">>, <<"a\nb">>),
    ?assertEqual(<<"  a\n  b\n">>, Diff).

%% A trailing newline is a line terminator, not an extra blank line — so a body
%% that differs only by a trailing newline diffs as identical.
trailing_newline_is_not_a_line_test() ->
    ?assertEqual(
        beamtalk_workspace_diff:ops(<<"a\nb">>, <<"a\nb">>),
        beamtalk_workspace_diff:ops(<<"a\nb\n">>, <<"a\nb">>)
    ).

%% An added line in the middle keeps the unchanged lines as context around it.
inserted_middle_line_test() ->
    Ops = beamtalk_workspace_diff:ops(<<"a\nc">>, <<"a\nb\nc">>),
    ?assertEqual([{eq, <<"a">>}, {ins, <<"b">>}, {eq, <<"c">>}], Ops).

%% A long text is not aligned line by line: a table for 30,000 lines on each side
%% would take the node down (BT-7490). The same lines at both ends are kept.
long_texts_test() ->
    Middle = fun(Word) -> lists:duplicate(30000, [Word, <<"\n">>]) end,
    Text = fun(Word) -> iolist_to_binary([<<"a\nb\n">>, Middle(Word), <<"z">>]) end,
    Ops = beamtalk_workspace_diff:ops(Text(<<"old">>), Text(<<"new">>)),
    ?assertEqual(
        [{eq, <<"a">>}, {eq, <<"b">>}] ++
            lists:duplicate(30000, {del, <<"old">>}) ++
            lists:duplicate(30000, {ins, <<"new">>}) ++
            [{eq, <<"z">>}],
        Ops
    ).

%% Only added lines, at the end and in the middle: no line counts twice.
long_text_with_added_lines_test() ->
    Lines = [integer_to_binary(N) || N <- lists:seq(1, 600)],
    Text = fun(Of) -> iolist_to_binary(lists:join(<<"\n">>, Of)) end,
    Kept = [{eq, Line} || Line <- Lines],
    ?assertEqual(
        Kept ++ [{ins, <<"600">>}],
        beamtalk_workspace_diff:ops(Text(Lines), Text(Lines ++ [<<"600">>]))
    ),
    {Start, End} = lists:split(300, Lines),
    ?assertEqual(
        lists:sublist(Kept, 300) ++ [{ins, <<"x">>}] ++ lists:nthtail(300, Kept),
        beamtalk_workspace_diff:ops(Text(Lines), Text(Start ++ [<<"x">>] ++ End))
    ).

%% The person has to know that something of a long change isn't shown (BT-7490).
changed_lines_of_a_long_text_test() ->
    Text = fun(Count, Line) -> iolist_to_binary(lists:duplicate(Count, [Line, <<"\n">>])) end,
    Last = fun(New) ->
        Lines = binary:split(
            beamtalk_workspace_diff:changed_lines(<<>>, New), <<"\n">>, [global, trim]
        ),
        {length(Lines), lists:last(Lines)}
    end,
    ?assertEqual({2000, <<"+ a">>}, Last(Text(2000, <<"a">>))),
    ?assertEqual({2001, <<"@@ 1 more line is not shown @@">>}, Last(Text(2001, <<"a">>))),
    ?assertEqual({2001, <<"@@ 1000 more lines are not shown @@">>}, Last(Text(3000, <<"a">>))),
    ?assertEqual(
        {1, <<"@@ 1 more line is not shown @@">>}, Last(binary:copy(<<"a">>, 1000000))
    ).

%% Lines that are the same at both ends need no table, and are left out.
changed_lines_in_a_long_text_test() ->
    Text = fun(Middle) ->
        Side = fun(From) -> [[integer_to_binary(N), $\n] || N <- lists:seq(From, From + 5000)] end,
        iolist_to_binary([Side(1), Middle, Side(6000)])
    end,
    ?assertEqual(
        <<
            "@@ line 4999 @@\n  4999\n  5000\n  5001\n- a\n  b\n+ c\n"
            "  6000\n  6001\n  6002\n"
        >>,
        beamtalk_workspace_diff:changed_lines(Text(<<"a\nb\n">>), Text(<<"b\nc\n">>))
    ).
