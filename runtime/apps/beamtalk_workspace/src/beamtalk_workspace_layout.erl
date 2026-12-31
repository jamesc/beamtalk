%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_layout).

%%% **DDD Context:** Workspace Context

-moduledoc """
The layout of the source that a live edit records or writes (BT-7486).

There is one formatter, that of `beamtalk fmt`, and it runs at the line length of the
project of the file. What someone types is laid out when it is recorded, so the IDE,
`Workspace changes` and the file show the same text. A file is laid out again when a flush
writes it, because taking a method out or changing a name also moves what stands around it.

Two rules:

  - A file that was not formatted before keeps its text outside the edit.
  - A text that the formatter refuses is kept as it was typed, and the person is told why.
    It is never lost and never held back.
""".

-include_lib("kernel/include/logger.hrl").

-export([
    file_text/4,
    live_text/2,
    planned_text/2,
    is_same_definition/2,
    is_same_method/2,
    typed/2,
    note_refused/3,
    log_kept_as_typed/2,
    recorded/2,
    recorded_note/3
]).

-define(CHANGELOG, beamtalk_workspace_changelog).

-doc """
`Source`, the text of a class or its definition as someone typed it for `File`, laid out.
`{refused, Source, Why}` when the formatter has no place for something in it.

A text with syntax errors comes back as it is, and without a word: the compiler says what
is wrong with it, at the lines that were typed.
""".
-spec typed(binary(), binary() | undefined) -> {ok, binary()} | {refused, binary(), binary()}.
typed(Source, File) ->
    lay_out(Source, File, undefined).

-doc """
Tell the person that `What` is kept as it was typed, and why: a warning in the reply to the
operation, or in the log when nobody collects those.
""".
-spec note_refused(binary(), binary(), binary() | undefined) -> ok.
note_refused(What, Why, File) ->
    ?LOG_WARNING(
        "Source is kept as it was typed: the formatter refused it",
        #{what => What, reason => Why, file => File, domain => [beamtalk, runtime]}
    ),
    beamtalk_refactor_support:note_warnings([
        <<What/binary, " is not laid out as `beamtalk fmt` does: ", Why/binary>>
    ]).

-doc "Log a method whose body is recorded as it was typed; the compiler's warning tells the person.".
-spec log_kept_as_typed(binary(), binary()) -> ok.
log_kept_as_typed(Class, Selector) ->
    ?LOG_WARNING("A method is recorded as it was typed, not laid out", #{
        domain => [beamtalk, runtime],
        class => Class,
        selector => Selector
    }),
    ok.

-doc """
The part of an answer to an edit that says how `Sent` was recorded: `source`, the recorded
text, when it isn't the text that was sent. A client goes on with that one.
""".
-spec recorded(binary(), binary() | undefined) -> #{binary() => binary()}.
recorded(Sent, Recorded) ->
    case is_as_sent(Sent, Recorded) of
        true -> #{};
        false -> #{<<"source">> => Recorded}
    end.

-doc """
The same for code whose answer is a value (`evaluate`, `try-method`): a note for an agent,
whose next edit starts from the text it knows. A person gets none.
""".
-spec recorded_note(binary(), binary() | undefined, beamtalk_refactor_support:author()) ->
    [binary()].
recorded_note(_Sent, _Recorded, {_, human}) ->
    [];
recorded_note(Sent, Recorded, {_, agent}) ->
    case is_as_sent(Sent, Recorded) of
        true ->
            [];
        false ->
            [<<"The recorded text is laid out differently:\n", (string:trim(Recorded))/binary>>]
    end.

%% `Sent` may have more around the text (`Counter >> `), or be the body of a unary method only.
-spec is_as_sent(binary(), binary() | undefined) -> boolean().
is_as_sent(_Sent, undefined) ->
    true;
is_as_sent(Sent, Recorded) ->
    Text = string:trim(Recorded),
    binary:match(Sent, Text) =/= nomatch orelse
        case binary:split(Text, <<" => ">>) of
            [Header, Body] ->
                Body =:= string:trim(Sent) andalso binary:match(Header, <<"\n">>) =:= nomatch;
            _ ->
                false
        end.

-doc """
The text to write to `File`, which has `Was` now and gets `New` from `Entries`.

A rename can break a line in two. Another pending rename that isn't written now has its
places in the lines as they are, so then the file is left as it is and the person is told.
""".
-spec file_text(binary(), binary(), binary(), [term()]) -> binary().
file_text(_File, Was, Was, _Entries) ->
    Was;
file_text(File, Was, New, Entries) ->
    case is_rename_left_out(File, Entries) of
        true ->
            case lay_out(New, File, Was) of
                {ok, New} ->
                    New;
                {refused, New, _} ->
                    New;
                {ok, _} ->
                    note_refused(
                        File, <<"another rename in this file is still pending">>, File
                    ),
                    New
            end;
        false ->
            case lay_out(New, File, Was) of
                {ok, Text} ->
                    Text;
                {refused, New, Why} ->
                    note_refused(File, Why, File),
                    New
            end
    end.

-doc """
`New`, the text that `File` has in the workspace, as a flush of everything would lay it out.
Tells nobody when the formatter refuses it: the flush does.
""".
-spec planned_text(binary(), binary()) -> binary().
planned_text(File, New) ->
    case ?CHANGELOG:current_source(File) of
        {ok, New} ->
            New;
        {ok, Was} ->
            case lay_out(New, File, Was) of
                {ok, Text} -> Text;
                {refused, New, _Why} -> New
            end;
        {error, _} ->
            New
    end.

-doc """
The text that `Class` runs, laid out for `File`: what a formatted file has once everything is
written to it. `none` when the text isn't known or the formatter refuses it.
""".
-spec live_text(binary(), binary()) -> {ok, binary()} | none.
live_text(Class, File) ->
    maybe
        Live = beamtalk_workspace_class_source:text(Class),
        true ?= is_binary(Live),
        {ok, Text} ?= lay_out(Live, File, undefined),
        {ok, Text}
    else
        _ -> none
    end.

%% Whether `Entries` has a rename and a later rename of the same file stays pending.
-spec is_rename_left_out(binary(), [term()]) -> boolean().
is_rename_left_out(File, Entries) ->
    Renames = [?CHANGELOG:entry_seq(E) || E <- Entries, is_rename(E)],
    Files = [
        File
        | [Old || E <- Entries, is_rename(E), Old <- [?CHANGELOG:entry_old_path(E)], is_binary(Old)]
    ],
    Renames =/= [] andalso
        lists:any(
            fun(E) -> not lists:member(?CHANGELOG:entry_seq(E), Renames) end,
            lists:append([
                beamtalk_workspace_renamed_text:renames_in(F, ?CHANGELOG:durable_pending())
             || F <- Files
            ])
        ).

-spec is_rename(term()) -> boolean().
is_rename(Entry) ->
    beamtalk_workspace_kinds:rename(?CHANGELOG:entry_kind(Entry)) =/= none.

-doc "Whether two texts of a method differ in nothing but their layout.".
-spec is_same_method(binary(), binary()) -> boolean().
is_same_method(A, B) ->
    is_same(A, B, fun(Text) ->
        beamtalk_compiler:reshape_method_source(Text, <<>>, undefined)
    end).

-doc "Whether two texts of a class definition differ in nothing but their layout.".
-spec is_same_definition(binary(), binary()) -> boolean().
is_same_definition(A, B) ->
    is_same(A, B, fun(Text) -> beamtalk_compiler:format_source(Text, undefined, undefined) end).

-spec is_same(binary(), binary(), fun((binary()) -> {ok, binary()} | {error, atom(), binary()})) ->
    boolean().
is_same(A, B, Format) ->
    string:trim(A) =:= string:trim(B) orelse
        case {Format(A), Format(B)} of
            {{ok, Text}, {ok, Other}} -> string:trim(Text) =:= string:trim(Other);
            _ -> false
        end.

-spec lay_out(binary(), binary() | undefined, binary() | undefined) ->
    {ok, binary()} | {refused, binary(), binary()}.
lay_out(Source, File, Was) ->
    case beamtalk_compiler:format_source(Source, File, Was) of
        {ok, Text} -> {ok, Text};
        {error, parse_errors, _} -> {ok, Source};
        {error, _Reason, Why} -> {refused, Source, Why}
    end.
