%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_renamed_text).

%%% **DDD Context:** Workspace Context

-moduledoc """
The text of a file with pending method renames (ADR 0114), and the edits made
before and after them, applied (BT-6910).

An ordinary edit is recorded against the file on disk. That is wrong for an edit
made while a rename is pending and that touches what the rename changed: a patch of
the renamed method, of a method whose sends were rewritten, or a new method under
the old name. The file then has to be read as the rename will leave it.

`apply_entries/3` gives that text. The recording of an edit (`edit_base/4`) and the
flush (`beamtalk_workspace_flush_rename`) both use it, so what an edit was recorded
against is what it is written into.

Entries are applied in the order they were made. Each finds its place by class,
side and selector, not by its recorded byte offset, which holds only for the text it
was taken from. The recorded previous text is still compared, so an external edit is
a conflict as everywhere else in a flush.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([apply_entries/3, edit_base/4, renames_in/2]).

-define(LOG, beamtalk_workspace_changelog).
-define(SUPPORT, beamtalk_workspace_flush_support).

-type entry() :: beamtalk_workspace_changelog:entry().
-type side() :: beamtalk_workspace_changelog:side().
-type outcome() :: {ok, binary()} | {conflict, map()} | {error, #beamtalk_error{}}.

%%% ----------------------------------------------------------------------------
%%% Recording
%%% ----------------------------------------------------------------------------

-doc """
What an edit of `Class >> Selector`, made now, applies to:

  - `file`: the text of `File` on disk. No pending rename changed this method.
  - `{after_rename, Text, Seq}`: `Text`, the file as the pending renames leave it;
    `Seq` is the newest one that changed the method, which has to be written first.
  - `unknown`: a pending rename changed this method, but its text cannot be worked
    out, because the file was edited externally since.

Whether a rename changed the method is read from the rename's sites, not by
comparing texts: after `a` -> `b` -> `a` the text is the same as before, but an edit
of `a` or `b` written first would get in the way of both renames.
""".
-spec edit_base(binary(), binary(), binary(), side()) ->
    file | {after_rename, binary(), non_neg_integer()} | unknown.
edit_base(File, Class, Selector, Side) ->
    Pending = newest(?LOG:flushable_pending()),
    Renames = renames_in(File, Pending ++ ?LOG:unflushable_pending()),
    case [R || R <- Renames, changes_method(R, Class, Selector, Side)] of
        [] ->
            file;
        Changing ->
            Seq = ?LOG:entry_seq(lists:last(Changing)),
            Made =
                [R || R <- Renames, ?LOG:entry_seq(R) =< Seq] ++
                    [
                        E
                     || E <- Pending,
                        is_edit(E),
                        ?LOG:entry_source_file(E) =:= File,
                        ?LOG:entry_seq(E) < Seq
                    ],
            maybe
                {ok, Disk} ?= ?LOG:current_source(File),
                {ok, Text} ?= apply_entries(File, Disk, Made),
                {after_rename, Text, Seq}
            else
                _ -> unknown
            end
    end.

%% Whether `Rename` took the method away, made it, or rewrote a send in it.
-spec changes_method(entry(), binary(), binary(), side()) -> boolean().
changes_method(Rename, Class, Selector, Side) ->
    Old = ?LOG:entry_old_selector(Rename),
    New = ?LOG:entry_selector(Rename),
    Changed =
        [{?LOG:entry_class(Rename), Old, ?LOG:entry_side(Rename)}] ++
            [{C, S, Sd} || #{method := #{class := C, selector := S, side := Sd}} <- sites(Rename)],
    lists:member({Class, Selector, Side}, Changed) orelse
        (Selector =:= New andalso lists:member({Class, Old, Side}, Changed)).

%% The newest entry of each target: the one a flush writes.
-spec newest([entry()]) -> [entry()].
newest(Entries) ->
    maps:values(maps:from_list([{?LOG:shadow_key(E), E} || E <- by_seq(Entries)])).

-spec by_seq([entry()]) -> [entry()].
by_seq(Entries) ->
    lists:sort(fun(A, B) -> ?LOG:entry_seq(A) =< ?LOG:entry_seq(B) end, Entries).

-doc "The method renames among `Entries` that rewrite something in `File`, oldest first.".
-spec renames_in(binary(), [entry()]) -> [entry()].
renames_in(File, Entries) ->
    by_seq([
        E
     || E <- Entries,
        beamtalk_workspace_kinds:rename(?LOG:entry_kind(E)) =:= method,
        sites_in(File, E) =/= []
    ]).

-spec sites_in(binary(), entry()) -> [beamtalk_workspace_changelog:site()].
sites_in(File, Rename) ->
    [S || #{source_file := F} = S <- sites(Rename), F =:= File].

-spec sites(entry()) -> [beamtalk_workspace_changelog:site() | undefined].
sites(Rename) ->
    case ?LOG:entry_sites(Rename) of
        undefined -> [];
        Sites -> Sites
    end.

%% Whether `apply_entries/3` can apply `Entry` as an edit of one method or class header.
-spec is_edit(entry()) -> boolean().
is_edit(Entry) ->
    lists:member(?LOG:entry_kind(Entry), [instance, class, 'remove-method', 'class-def']).

%%% ----------------------------------------------------------------------------
%%% Applying entries
%%% ----------------------------------------------------------------------------

-doc """
`Text`, the contents of `File`, with `Entries` applied in the order they were made:
method renames (only their sites in `File`) and edits (`is_edit/1`).
""".
-spec apply_entries(binary(), binary(), [entry()]) -> outcome().
apply_entries(File, Text, Entries) ->
    lists:foldl(
        fun
            (Entry, {ok, Acc}) -> apply_entry(File, Acc, Entry);
            (_Entry, Failed) -> Failed
        end,
        {ok, Text},
        by_seq(Entries)
    ).

-spec apply_entry(binary(), binary(), entry()) -> outcome().
apply_entry(File, Text, Entry) ->
    case ?LOG:entry_kind(Entry) of
        'rename-method' -> apply_rename(File, Text, Entry);
        Kind -> apply_edit(File, Text, Entry, Kind)
    end.

-spec apply_edit(binary(), binary(), entry(), atom()) -> outcome().
apply_edit(File, Text, Entry, Kind) ->
    Class = ?LOG:entry_class(Entry),
    Found =
        case Kind of
            'class-def' ->
                beamtalk_compiler:resolve_class_span(Text, Class);
            _ ->
                beamtalk_compiler:resolve_method_span(
                    Text, Class, ?LOG:entry_selector(Entry), ?LOG:entry_side(Entry)
                )
        end,
    maybe
        {ok, Prev} ?= previous_text(File, Entry),
        {ok, New} ?= new_text(File, Entry, Kind),
        case Found of
            {ok, Span, Prev} ->
                {ok, beamtalk_workspace_span:splice(Text, Span, New)};
            {error, selector_not_found, _} when Prev =:= none ->
                insert(File, Text, Entry, New);
            {error, Reason, Message} when
                Reason =/= selector_not_found, Reason =/= class_not_found, Reason =/= ambiguous
            ->
                {error, ?SUPPORT:compiler_error(File, Reason, Message)};
            _ ->
                {conflict, external_edit(File, Entry)}
        end
    end.

-spec insert(binary(), binary(), entry(), binary()) -> outcome().
insert(File, Text, Entry, New) ->
    case beamtalk_compiler:resolve_method_insertion(Text, ?LOG:entry_class(Entry)) of
        {ok, Offset} -> {ok, beamtalk_workspace_reshape:insert_method(Text, Offset, New)};
        {error, Reason, Message} -> {error, ?SUPPORT:compiler_error(File, Reason, Message)}
    end.

%% The text the edit replaces, or `none` for a method that was not there.
-spec previous_text(binary(), entry()) -> {ok, binary() | none} | {error, #beamtalk_error{}}.
previous_text(File, Entry) ->
    case ?LOG:entry_span(Entry) of
        undefined ->
            {ok, none};
        _ ->
            case ?LOG:read_prev_source_body(Entry) of
                {ok, Prev} -> {ok, Prev};
                {error, Reason} -> {error, ?SUPPORT:prev_source_error(File, Reason)}
            end
    end.

-spec new_text(binary(), entry(), atom()) -> {ok, binary()} | {error, #beamtalk_error{}}.
new_text(_File, _Entry, 'remove-method') ->
    {ok, <<>>};
new_text(File, Entry, _Kind) ->
    case ?LOG:read_source_body(Entry) of
        {ok, New} -> {ok, New};
        {error, Reason} -> {error, ?SUPPORT:source_body_error(File, Reason)}
    end.

%% A rename's sites, grouped by the method that holds them. A site without a method
%% has only its offset in the file; those go first, while the offsets hold.
-spec apply_rename(binary(), binary(), entry()) -> outcome().
apply_rename(File, Text, Rename) ->
    {InMethods, ByOffset} = lists:partition(
        fun(Site) -> is_map_key(method, Site) end, sites_in(File, Rename)
    ),
    Groups = maps:groups_from_list(fun(#{method := M}) -> M end, InMethods),
    maps:fold(
        fun
            (Method, Sites, {ok, Acc}) -> apply_method_sites(File, Acc, Rename, Method, Sites);
            (_Method, _Sites, Failed) -> Failed
        end,
        beamtalk_workspace_flush_sites:apply_site_units(Text, [{S, Rename} || S <- ByOffset]),
        Groups
    ).

-spec apply_method_sites(
    binary(),
    binary(),
    entry(),
    beamtalk_workspace_changelog:site_method(),
    [beamtalk_workspace_changelog:site()]
) -> outcome().
apply_method_sites(File, Text, Rename, #{start := Start} = Method, Sites) ->
    case method_start(Text, Rename, Method) of
        {ok, Now} ->
            Units = [{move_site(S, Now - Start), Rename} || S <- Sites],
            case beamtalk_workspace_flush_sites:apply_site_units(Text, Units) of
                {conflict, _} = Conflict ->
                    %% Several sites in one method, all rewritten by a flush that
                    %% failed later: each has moved by those before it.
                    case beamtalk_workspace_flush_sites:all_units_already_applied(Text, Units) of
                        true -> {ok, Text};
                        false -> Conflict
                    end;
                Applied ->
                    Applied
            end;
        {error, Reason, _Message} when
            Reason =:= selector_not_found; Reason =:= class_not_found; Reason =:= ambiguous
        ->
            {conflict, external_edit(File, Rename)};
        {error, Reason, Message} ->
            {error, ?SUPPORT:compiler_error(File, Reason, Message)}
    end.

%% Where the method starts in `Text`. A flush that is tried again after it failed
%% halfway finds the definition under its new name already.
-spec method_start(binary(), entry(), beamtalk_workspace_changelog:site_method()) ->
    {ok, non_neg_integer()} | {error, atom(), binary()}.
method_start(Text, Rename, #{class := Class, selector := Selector, side := Side}) ->
    Old = ?LOG:entry_old_selector(Rename),
    case beamtalk_compiler:resolve_method_span(Text, Class, Selector, Side) of
        {ok, #{start := Start}, _} ->
            {ok, Start};
        {error, selector_not_found, _} when Selector =:= Old ->
            case
                beamtalk_compiler:resolve_method_span(
                    Text, Class, ?LOG:entry_selector(Rename), Side
                )
            of
                {ok, #{start := Start}, _} -> {ok, Start};
                {error, _, _} = Err -> Err
            end;
        {error, _, _} = Err ->
            Err
    end.

-spec move_site(beamtalk_workspace_changelog:site(), integer()) ->
    beamtalk_workspace_changelog:site().
move_site(#{span := #{start := Start, 'end' := End}} = Site, By) ->
    Site#{span := #{start => Start + By, 'end' => End + By}}.

-spec external_edit(binary(), entry()) -> map().
external_edit(File, Entry) ->
    beamtalk_workspace_flush_sites:span_conflict(
        File, external_edit, Entry, <<"the entry's recorded prev_source">>
    ).
