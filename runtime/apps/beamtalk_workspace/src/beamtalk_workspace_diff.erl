%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_diff).

%%% **DDD Context:** Workspace Context

-moduledoc """
Line-oriented unified diff for ChangeLog method bodies (ADR 0082 Phase 5+).

`unified/2` renders the net change between two method-body snapshots (the
current on-disk body vs the installed in-memory body) as a compact, surface-
agnostic text diff: each line is prefixed with `"  "` (unchanged), `"- "`
(removed / on disk) or `"+ "` (added / in memory). Generating the diff here —
not per surface — keeps `Workspace changes` byte-identical across REPL, MCP, and
the LiveView IDE (surface parity).

Alignment uses a longest-common-subsequence over lines. Method bodies are small
(tens of lines), so the O(n·m) table is fine and avoids pulling in a diff
dependency. A comment of a class can have thousands (BT-7490): above `?MAX_CELLS`
only the lines at the start and at the end that are the same count as kept, and
what is between them is all removed, then all added.
""".

-export([unified/2, changed_lines/2, ops/2, text_version/1]).

-export_type([op/0]).

%% The most entries of the table, one for each pair of an old and a new line.
-define(MAX_CELLS, 250000).
%% Of those for a file: a list of changes can have many, and is asked for often.
-define(MAX_FILE_CELLS, 40000).
%% What `changed_lines/2` shows.
-define(CONTEXT_LINES, 3).
-define(MAX_DIFF_LINES, 2000).
-define(MAX_DIFF_BYTES, 200000).

%% One aligned line: kept (in both), deleted (only on disk), inserted (only in
%% the in-memory body).
-type op() :: {eq | del | ins, binary()}.

-doc """
Render the line diff from `Old` (on-disk body) to `New` (in-memory body) as a
unified-style text binary. Returns `<<>>` when both sides are byte-equal after
line splitting (callers normally only diff known-different bodies). A trailing
newline on either side is treated as a line terminator, not an extra blank line.
""".
-spec unified(binary(), binary()) -> binary().
unified(Old, New) ->
    render(ops(Old, New)).

-doc """
`unified/2` with only the changed lines and three around them, for the text of a whole
file. `@@ line 12 @@` stands where lines are left out, with the number that the next line has
in the new text. What is longer than `?MAX_DIFF_LINES` lines or `?MAX_DIFF_BYTES` ends with the number of
lines that are left out.
""".
-spec changed_lines(binary(), binary()) -> binary().
changed_lines(Old, New) ->
    {Shown, Rest} = room_for(near_changes(ops_between(Old, New)), ?MAX_DIFF_LINES, ?MAX_DIFF_BYTES),
    iolist_to_binary([Shown, left_out(length(Rest)), last_line_break(Old, New)]).

-spec room_for([iolist()], non_neg_integer(), integer()) -> {[iolist()], [iolist()]}.
room_for([Line | Rest] = Lines, Count, Bytes) ->
    case Bytes - iolist_size(Line) of
        Left when Count > 0, Left >= 0 ->
            {Shown, LeftOut} = room_for(Rest, Count - 1, Left),
            {[Line | Shown], LeftOut};
        _ ->
            {[], Lines}
    end;
room_for([], _Count, _Bytes) ->
    {[], []}.

-spec left_out(non_neg_integer()) -> iolist().
left_out(0) -> [];
left_out(1) -> [<<"@@ 1 more line is not shown @@\n">>];
left_out(More) -> [<<"@@ ">>, integer_to_binary(More), <<" more lines are not shown @@\n">>].

%% `ops/2` with a table for only what is between the first and the last change: a file is
%% long, and most edits are small.
-spec ops_between(binary(), binary()) -> [op()].
ops_between(Old, New) ->
    {Start, OldRest, NewRest} = common(split_lines(Old), split_lines(New), []),
    {EndReversed, OldMiddle, NewMiddle} =
        common(lists:reverse(OldRest), lists:reverse(NewRest), []),
    lists:append([
        [{eq, Line} || Line <- Start],
        line_ops(lists:reverse(OldMiddle), lists:reverse(NewMiddle), ?MAX_FILE_CELLS),
        [{eq, Line} || Line <- lists:reverse(EndReversed)]
    ]).

%% `ops/2` says nothing of the line break at the end, and it can be all that changed.
-spec last_line_break(binary(), binary()) -> binary().
last_line_break(Old, New) when Old =:= <<>>; New =:= <<>> ->
    <<>>;
last_line_break(Old, New) ->
    case {binary:last(Old), binary:last(New)} of
        {$\n, $\n} -> <<>>;
        {$\n, _} -> <<"@@ the line break at the end is gone @@\n">>;
        {_, $\n} -> <<"@@ the line break at the end is new @@\n">>;
        _ -> <<>>
    end.

-spec near_changes([op()]) -> [iolist()].
near_changes(Ops) ->
    Numbered = numbered(Ops, 1),
    Forward = near(Numbered, 0),
    Near = lists:reverse(near(lists:reverse(Numbered), 0)),
    Kept = [
        {Number, Op}
     || {{Number, Op}, A, B} <- lists:zip3(Numbered, Forward, Near), A orelse B
    ],
    with_gaps(Kept, 1).

%% Each line with its number in the new text; a removed one has that of the next line.
-spec numbered([op()], pos_integer()) -> [{pos_integer(), op()}].
numbered([], _Number) -> [];
numbered([{del, _} = Op | Rest], Number) -> [{Number, Op} | numbered(Rest, Number)];
numbered([Op | Rest], Number) -> [{Number, Op} | numbered(Rest, Number + 1)].

%% Whether each line is a changed one, or one of the three after it.
-spec near([{pos_integer(), op()}], non_neg_integer()) -> [boolean()].
near([], _Left) -> [];
near([{_, {eq, _}} | Rest], 0) -> [false | near(Rest, 0)];
near([{_, {eq, _}} | Rest], Left) -> [true | near(Rest, Left - 1)];
near([_ | Rest], _Left) -> [true | near(Rest, ?CONTEXT_LINES)].

-spec with_gaps([{pos_integer(), op()}], pos_integer()) -> [iolist()].
with_gaps([], _Expected) ->
    [];
with_gaps([{Number, Op} | Rest], Expected) when Number > Expected ->
    Gap = [<<"@@ line ">>, integer_to_binary(Number), <<" @@\n">>],
    [Gap | with_gaps([{Number, Op} | Rest], Number)];
with_gaps([{Number, {del, _} = Op} | Rest], _Expected) ->
    [render_op(Op) | with_gaps(Rest, Number)];
with_gaps([{Number, Op} | Rest], _Expected) ->
    [render_op(Op) | with_gaps(Rest, Number + 1)].

-doc "A short name for exactly this text, by which an edit says what it started from.".
-spec text_version(binary()) -> binary().
text_version(Text) ->
    <<Prefix:8/binary, _/binary>> = crypto:hash(sha256, Text),
    binary:encode_hex(Prefix, lowercase).

-doc """
Compute the aligned line operations from `Old` to `New` (exposed for tests and
for callers that want to render the diff differently). Oldest-to-newest order.
""".
-spec ops(binary(), binary()) -> [op()].
ops(Old, New) ->
    line_ops(split_lines(Old), split_lines(New), ?MAX_CELLS).

-spec line_ops([binary()], [binary()], pos_integer()) -> [op()].
line_ops(OldLines, NewLines, MaxCells) ->
    case length(OldLines) * length(NewLines) > MaxCells of
        true ->
            coarse(OldLines, NewLines);
        false ->
            OldT = list_to_tuple(OldLines),
            NewT = list_to_tuple(NewLines),
            Table = lcs_table(OldT, NewT),
            backtrack(OldT, NewT, tuple_size(OldT), tuple_size(NewT), Table, [])
    end.

%%% ----------------------------------------------------------------------------
%%% Internals
%%% ----------------------------------------------------------------------------

-spec coarse([binary()], [binary()]) -> [op()].
coarse(Old, New) ->
    {Start, OldRest, NewRest} = common(Old, New, []),
    {EndReversed, OldMiddle, NewMiddle} =
        common(lists:reverse(OldRest), lists:reverse(NewRest), []),
    lists:append([
        [{eq, Line} || Line <- Start],
        [{del, Line} || Line <- lists:reverse(OldMiddle)],
        [{ins, Line} || Line <- lists:reverse(NewMiddle)],
        [{eq, Line} || Line <- lists:reverse(EndReversed)]
    ]).

%% The lines that both begin with, and the rest of each.
-spec common([binary()], [binary()], [binary()]) -> {[binary()], [binary()], [binary()]}.
common([Line | Old], [Line | New], Acc) -> common(Old, New, [Line | Acc]);
common(Old, New, Acc) -> {lists:reverse(Acc), Old, New}.

%% Split on newlines, dropping exactly one trailing empty element so that a body
%% with a trailing newline is not reported as ending in a spurious blank line.
-spec split_lines(binary()) -> [binary()].
split_lines(Bin) ->
    drop_trailing_empty(binary:split(Bin, <<"\n">>, [global])).

-spec drop_trailing_empty([binary()]) -> [binary()].
drop_trailing_empty(Lines) ->
    case lists:reverse(Lines) of
        [<<>> | Rest] -> lists:reverse(Rest);
        _ -> Lines
    end.

%% LCS length table keyed `{I, J}` → length of the LCS of Old[1..I], New[1..J].
%% Missing keys (any index 0) are treated as 0 by lcs_at/3.
-spec lcs_table(tuple(), tuple()) -> #{{non_neg_integer(), non_neg_integer()} => non_neg_integer()}.
lcs_table(OldT, NewT) ->
    N = tuple_size(OldT),
    M = tuple_size(NewT),
    lists:foldl(
        fun(I, AccI) ->
            lists:foldl(
                fun(J, AccJ) ->
                    Val =
                        case element(I, OldT) =:= element(J, NewT) of
                            true -> lcs_at(AccJ, I - 1, J - 1) + 1;
                            false -> max(lcs_at(AccJ, I - 1, J), lcs_at(AccJ, I, J - 1))
                        end,
                    AccJ#{{I, J} => Val}
                end,
                AccI,
                lists:seq(1, M)
            )
        end,
        #{},
        lists:seq(1, N)
    ).

-spec lcs_at(map(), non_neg_integer(), non_neg_integer()) -> non_neg_integer().
lcs_at(_Table, 0, _J) -> 0;
lcs_at(_Table, _I, 0) -> 0;
lcs_at(Table, I, J) -> maps:get({I, J}, Table, 0).

%% Walk the table back to front, emitting ops in forward order. On a tie prefer
%% the insertion *step* here, which (because ops are prepended during the
%% backtrack) renders a replaced line as "- old" then "+ new".
-spec backtrack(tuple(), tuple(), non_neg_integer(), non_neg_integer(), map(), [op()]) -> [op()].
backtrack(_OldT, _NewT, 0, 0, _Table, Acc) ->
    Acc;
backtrack(OldT, NewT, I, J, Table, Acc) when I > 0, J > 0 ->
    case element(I, OldT) =:= element(J, NewT) of
        true ->
            backtrack(OldT, NewT, I - 1, J - 1, Table, [{eq, element(I, OldT)} | Acc]);
        false ->
            case lcs_at(Table, I - 1, J) > lcs_at(Table, I, J - 1) of
                true -> backtrack(OldT, NewT, I - 1, J, Table, [{del, element(I, OldT)} | Acc]);
                false -> backtrack(OldT, NewT, I, J - 1, Table, [{ins, element(J, NewT)} | Acc])
            end
    end;
backtrack(OldT, NewT, I, 0, Table, Acc) when I > 0 ->
    backtrack(OldT, NewT, I - 1, 0, Table, [{del, element(I, OldT)} | Acc]);
backtrack(OldT, NewT, 0, J, Table, Acc) when J > 0 ->
    backtrack(OldT, NewT, 0, J - 1, Table, [{ins, element(J, NewT)} | Acc]).

-spec render([op()]) -> binary().
render(Ops) ->
    iolist_to_binary([render_op(Op) || Op <- Ops]).

-spec render_op(op()) -> iolist().
render_op({eq, Line}) -> [<<"  ">>, Line, <<"\n">>];
render_op({del, Line}) -> [<<"- ">>, Line, <<"\n">>];
render_op({ins, Line}) -> [<<"+ ">>, Line, <<"\n">>].
