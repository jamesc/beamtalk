%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_flush_sites).

%%% **DDD Context:** Workspace Context

-moduledoc """
The flush splice and site-unit engine: reads a file's bytes, applies each
entry's byte-span patch (or inserts a brand-new method at the end of its class), and resolves multi-site
rename units against the on-disk body, reporting span conflicts and
already-applied detection. Moved verbatim out of `beamtalk_workspace_flush`
(BT-4907); the orchestrator and `beamtalk_workspace_flush_rename` call it.
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include("beamtalk_workspace_flush.hrl").

-export([
    all_units_already_applied/2,
    apply_site_units/2,
    apply_splices/2,
    multi_site_entry_fully_committed/3,
    prepare_splice/2,
    span_conflict/4
]).

%% Apply every `{Site, OwnerEntry}` unit's splice to `Body`, rightmost-span-
%% first (mirrors `apply_splices/2`/`beamtalk_repl_loader:apply_site_splices/2`'s
%% identical tie-break: a later, higher-offset splice must land before an
%% earlier one so a length-changing replacement never invalidates a
%% not-yet-applied earlier span's recorded byte offsets).
-spec apply_site_units(binary(), [{beamtalk_workspace_changelog:site(), term()}]) ->
    {ok, binary()} | {conflict, map()} | {error, #beamtalk_error{}}.
apply_site_units(Body, Units) ->
    Sorted = lists:sort(
        fun(
            {#{span := #{start := A, 'end' := AEnd}}, _},
            {#{span := #{start := B, 'end' := BEnd}}, _}
        ) ->
            {A, AEnd} >= {B, BEnd}
        end,
        Units
    ),
    apply_site_units_loop(Body, Sorted).

apply_site_units_loop(Body, []) ->
    {ok, Body};
apply_site_units_loop(Body, [Unit | Rest]) ->
    case resolve_site_unit(Body, Unit) of
        {ok, NewBody} -> apply_site_units_loop(NewBody, Rest);
        Other -> Other
    end.

-doc """
Idempotent three-way splice check for one rewrite site (ADR 0114 §
"Atomicity (class rename)"): the recorded span either still holds the prior
text (splice normally), already holds the new text (a previously-committed
site from a partially-failed flush attempt — a no-op, not a conflict), or
neither (a genuine external edit or invalid span). The middle case is what
lets a re-issued destructive flush retry only the sites that never
committed instead of permanently misreporting an already-correct site as an
external edit.
""".
-spec resolve_site_unit(binary(), {beamtalk_workspace_changelog:site(), term()}) ->
    {ok, binary()} | {conflict, map()} | {error, #beamtalk_error{}}.
resolve_site_unit(Body, {Site, OwnerEntry}) ->
    #{source_file := File, span := #{start := Start, 'end' := End}} = Site,
    NewRef = maps:get(source_ref, Site, undefined),
    PrevRef = maps:get(prev_source_ref, Site, undefined),
    case beamtalk_workspace_changelog:read_site_body(NewRef) of
        {ok, NewText} ->
            case beamtalk_workspace_changelog:read_site_body(PrevRef) of
                {ok, PrevText} ->
                    resolve_site_unit_2(Body, File, Start, End, PrevText, NewText, OwnerEntry);
                {error, Reason} ->
                    {error, beamtalk_workspace_flush_support:prev_source_error(File, Reason)}
            end;
        {error, Reason} ->
            {error, beamtalk_workspace_flush_support:source_body_error(File, Reason)}
    end.

resolve_site_unit_2(Body, File, Start, End, PrevText, NewText, OwnerEntry) ->
    HasNew = beamtalk_workspace_span:matches_at(Body, Start, NewText),
    case beamtalk_workspace_span:check_span(Body, {Start, End}, PrevText) of
        ok when HasNew, byte_size(NewText) > byte_size(PrevText) ->
            %% `size` -> `sizes`, already written: the new name starts with the old
            %% one, and rewriting it again would give `sizess` (BT-6910).
            {ok, Body};
        ok ->
            {ok, beamtalk_workspace_span:splice(Body, {Start, End}, NewText)};
        {conflict, external_edit = Reason} ->
            case HasNew of
                true ->
                    {ok, Body};
                false ->
                    {conflict,
                        span_conflict(File, Reason, OwnerEntry, <<
                            "the rewrite's recorded prev_source, and do not already carry "
                            "the rewritten text either"
                        >>)}
            end;
        {conflict, Reason} ->
            {conflict, span_conflict(File, Reason, OwnerEntry, <<>>)}
    end.

-doc """
Build the flush conflict for a failed `beamtalk_workspace_span:check_span/3`
(shared by method splices and rewrite-site splices). `Expected` describes what
the span was expected to hold, for the `external_edit` detail text (unused
for `span_out_of_range`).
""".
-spec span_conflict(
    binary() | undefined,
    beamtalk_workspace_span:conflict_reason(),
    term(),
    binary()
) -> map().
span_conflict(File, {span_out_of_range, Start, End, Size}, Entry, _Expected) ->
    beamtalk_workspace_flush_support:conflict_map(
        File,
        <<"span_out_of_range">>,
        [Entry],
        iolist_to_binary([
            <<"Recorded byte span ">>,
            integer_to_binary(Start),
            <<"..">>,
            integer_to_binary(End),
            <<" is outside the current ">>,
            integer_to_binary(Size),
            <<"-byte file; the file changed externally">>
        ])
    );
span_conflict(File, external_edit, Entry, Expected) ->
    beamtalk_workspace_flush_support:conflict_map(
        File,
        <<"external_edit">>,
        [Entry],
        <<
            "External edit detected: the bytes at the recorded span no longer match ",
            Expected/binary,
            ". Re-flush after reconciling, or use `Workspace changes clear` to "
            "discard the pending entries"
        >>
    ).

-doc """
Verify every unit's expected new text already sits at its correct position
in `Body` — the "old_path already gone" recovery check `resolve_missing_
rename_source/4` uses to tell a genuinely completed move apart from an
unresolvable conflict.

**Cannot just check each unit's own RECORDED `span.start` against `Body`**
(review round 5 on PR #3526): that offset is relative to the ORIGINAL,
pre-splice source — valid input to `apply_site_units/2`'s own progressive,
rightmost-first application (each not-yet-applied lower-offset unit's
recorded start is still correct at the moment ITS splice runs, since only
content strictly after it has shifted so far), but NOT valid as a direct
lookup into the FINAL, fully-spliced `Body` this function is handed instead
— there is no original body to progressively splice against here (`old_path`
is gone, which is the whole reason this recovery path exists). Once `move_
sites/1` has more than one unit in the same file (a declaration plus a
same-file self-reference, `rename_class_self_reference_folds_into_move/1`'s
own fixture shape) and the rename changes the class name's byte length (the
overwhelmingly common case), every unit at a HIGHER original offset than an
earlier one has shifted in the final body by that earlier unit's own
length delta — checking its stale, unshifted offset misses genuinely
correct content and reports a live, working rename as an unresolvable
`rename_target_mismatch`, contradicting this PR's whole idempotent-retry
guarantee (fails safe, not silently, but still wrong).

Fixed by walking units in ascending original-offset order and threading a
running `Shift` — the sum of `byte_size(NewText) - byte_size(PrevText)`
for every unit already processed (all of which sit at LOWER original
offsets, hence entirely before this one in the file) — added to each
unit's own recorded `start` before checking. This mirrors, in reverse
order, exactly how `apply_site_units/2`'s rightmost-first application
would have shifted this unit's true position, without needing the
original pre-splice body at all — every input it needs (`prev_source_ref`
alongside the already-used `source_ref`) is already recorded on the
site.
""".
-spec all_units_already_applied(binary(), [{beamtalk_workspace_changelog:site(), term()}]) ->
    boolean().
all_units_already_applied(Body, Units) ->
    Sorted = lists:sort(
        fun(
            {#{span := #{start := A, 'end' := AEnd}}, _},
            {#{span := #{start := B, 'end' := BEnd}}, _}
        ) ->
            {A, AEnd} =< {B, BEnd}
        end,
        Units
    ),
    all_units_already_applied_loop(Body, Sorted, 0).

-spec all_units_already_applied_loop(
    binary(), [{beamtalk_workspace_changelog:site(), term()}], integer()
) -> boolean().
all_units_already_applied_loop(_Body, [], _Shift) ->
    true;
all_units_already_applied_loop(Body, [{Site, _Entry} | Rest], Shift) ->
    #{span := #{start := Start}} = Site,
    NewRef = maps:get(source_ref, Site, undefined),
    PrevRef = maps:get(prev_source_ref, Site, undefined),
    case
        {
            beamtalk_workspace_changelog:read_site_body(NewRef),
            beamtalk_workspace_changelog:read_site_body(PrevRef)
        }
    of
        {{ok, NewText}, {ok, PrevText}} ->
            case beamtalk_workspace_span:matches_at(Body, Start + Shift, NewText) of
                true ->
                    NextShift = Shift + (byte_size(NewText) - byte_size(PrevText)),
                    all_units_already_applied_loop(Body, Rest, NextShift);
                false ->
                    false
            end;
        _ ->
            false
    end.

%% A `'rename-class'`/`'rename-method'` entry is only considered fully
%% flushed once EVERY file it still had to write (`RenameExpectedFiles`, by seq:
%% `beamtalk_workspace_flush_rename:rename_expected_files_map/1`) has committed in the
%% SAME Phase B pass — every
%% other kind targets exactly one file, so it trivially satisfies this the
%% moment it appears in `Committed` at all.
-spec multi_site_entry_fully_committed(
    term(), #{non_neg_integer() => sets:set(binary())}, sets:set(binary())
) -> boolean().
multi_site_entry_fully_committed(Entry, RenameExpectedFiles, CommittedFilesSet) ->
    case beamtalk_workspace_changelog:entry_kind(Entry) of
        Kind when Kind =:= 'rename-class'; Kind =:= 'rename-method' ->
            Seq = beamtalk_workspace_changelog:entry_seq(Entry),
            Expected = maps:get(Seq, RenameExpectedFiles, sets:new([{version, 2}])),
            sets:is_subset(Expected, CommittedFilesSet);
        _ ->
            true
    end.

%%% ----------------------------------------------------------------------------
%%% Method splice
%%% ----------------------------------------------------------------------------

prepare_splice(File, Entries) ->
    AbsPath = beamtalk_native_text:to_native(File),
    case file:read_file(AbsPath) of
        {ok, Disk} ->
            case apply_edits(File, Disk, Entries) of
                {ok, Edited} ->
                    NewBody = beamtalk_workspace_layout:file_text(File, Disk, Edited, Entries),
                    case beamtalk_workspace_flush_support:stage(File, Disk, NewBody, Entries) of
                        {ok, Tmp} ->
                            {ok, #prepared{
                                file = File,
                                tmp = Tmp,
                                entries = Entries,
                                pre_existing = true
                            }};
                        NotStaged ->
                            NotStaged
                    end;
                {conflict, ConflictMap} ->
                    {conflict, ConflictMap};
                {error, _} = Err ->
                    Err
            end;
        {error, Reason} ->
            {conflict, unreadable_file_conflict(File, Entries, Reason)}
    end.

%% An edit made after a rename was recorded against the file as that rename left it,
%% with the other edits pending then. Its offset can be off once the rename alone is
%% written, so it is placed by name (BT-6910).
-spec apply_edits(binary(), binary(), [term()]) ->
    {ok, binary()} | {conflict, map()} | {error, #beamtalk_error{}}.
apply_edits(File, Disk, Entries) ->
    {AfterRename, Others} = lists:partition(
        fun(E) -> beamtalk_workspace_changelog:entry_after_rename(E) =/= undefined end, Entries
    ),
    case apply_splices(Disk, Others) of
        {ok, Body} -> beamtalk_workspace_renamed_text:apply_entries(File, Body, AfterRename);
        Other -> Other
    end.

%% No file to splice into. When its class is new and was left out of this flush
%% (a filter picked only the method edits), say so: the edits need it first.
-spec unreadable_file_conflict(binary(), [term()], atom()) -> map().
unreadable_file_conflict(File, Entries, Reason) ->
    case beamtalk_workspace_changelog:pending_new_class_source(File) of
        {ok, _} when Reason =:= enoent ->
            beamtalk_workspace_flush_support:conflict_map(
                File,
                <<"new_class_not_flushed">>,
                Entries,
                <<
                    "The class is new and has no file yet; flush the class itself "
                    "first, or everything at once"
                >>
            );
        _ ->
            beamtalk_workspace_flush_support:conflict_map(
                File,
                <<"source_file_unreadable">>,
                Entries,
                iolist_to_binary([
                    <<"Could not read source file: ">>, atom_to_binary(Reason, utf8)
                ])
            )
    end.

-doc """
Apply each entry's splice to `Body`. An external-edit conflict on any entry
short-circuits with `{conflict, ...}`.

All positions are offsets in `Body`, so the splices go from the end of the file to
its start: each leaves the offsets before it as they were.
""".
-spec apply_splices(binary(), [term()]) ->
    {ok, binary()} | {conflict, map()} | {error, #beamtalk_error{}}.
apply_splices(Body, Entries) ->
    case place_entries(Body, Entries, []) of
        {ok, Placed} -> apply_splices_loop(Body, lists:reverse(lists:sort(Placed)));
        Other -> Other
    end.

%% Where an entry goes. New methods share one offset, the end of the class body, and
%% the later ones are inserted first, so the file has them in the order of
%% their latest edits. An extension can start at that offset too; it is replaced before anything
%% is inserted in front of it, hence `insert < {replace, _}`.
%% `replace` comes with the end of the text that goes.
-type placed() :: {
    non_neg_integer(), insert | {replace, non_neg_integer()}, Seq :: non_neg_integer(), term()
}.

-spec place_entries(binary(), [term()], [placed()]) ->
    {ok, [placed()]} | {conflict, map()} | {error, #beamtalk_error{}}.
place_entries(_Body, [], Placed) ->
    {ok, Placed};
place_entries(Body, [Entry | Rest], Placed) ->
    Seq = beamtalk_workspace_changelog:entry_seq(Entry),
    case beamtalk_workspace_changelog:entry_span(Entry) of
        #{} = Span ->
            #{start := Start, 'end' := End} = place_of_edit(Body, Entry, Span),
            place_entries(Body, Rest, [{Start, {replace, End}, Seq, Entry} | Placed]);
        undefined ->
            case place_of_new_method(Body, Entry) of
                {ok, Offset} -> place_entries(Body, Rest, [{Offset, insert, Seq, Entry} | Placed]);
                in_file -> place_entries(Body, Rest, Placed);
                Other -> Other
            end
    end.

%% Where the text is that `Entry` replaces. A flush of another edit of the file can have moved
%% it since `Entry` was made (BT-7486): then it is found by name, and only when it is byte
%% for byte what the entry replaces. Otherwise the recorded place stands, where
%% `splice_with_prev/5` finds the conflict.
-spec place_of_edit(binary(), term(), beamtalk_workspace_changelog:span()) ->
    beamtalk_workspace_changelog:span().
place_of_edit(Body, Entry, Span) ->
    maybe
        {ok, Prev} ?= beamtalk_workspace_changelog:read_prev_source_body(Entry),
        {conflict, _} ?= beamtalk_workspace_span:check_span(Body, Span, Prev),
        {ok, Moved, Prev} ?= find_by_name(Body, Entry),
        Moved
    else
        _ -> Span
    end.

-spec find_by_name(binary(), term()) ->
    {ok, beamtalk_workspace_changelog:span(), binary()}
    | {error, atom(), binary()}
    | {error, term()}.
find_by_name(Body, Entry) ->
    Class = beamtalk_workspace_changelog:entry_class(Entry),
    case beamtalk_workspace_changelog:entry_kind(Entry) of
        'class-def' ->
            maybe
                {ok, New} ?= beamtalk_workspace_changelog:read_source_body(Entry),
                {ok, #{span := Span, prev_source := Found}} ?=
                    beamtalk_compiler:replace_class_definition(Body, Class, New),
                {ok, Span, Found}
            end;
        _ ->
            beamtalk_compiler:resolve_method_span(
                Body,
                Class,
                beamtalk_workspace_changelog:entry_selector(Entry),
                beamtalk_workspace_changelog:entry_side(Entry)
            )
    end.

%% Where a method goes that the file did not have when it was added. Someone may have put one
%% of that name in the file since (BT-7192): `in_file` when it says the same, and nothing is
%% left to write; else the file would have two.
-spec place_of_new_method(binary(), term()) ->
    {ok, non_neg_integer()} | in_file | {conflict, map()} | {error, #beamtalk_error{}}.
place_of_new_method(Body, Entry) ->
    Class = beamtalk_workspace_changelog:entry_class(Entry),
    Selector = beamtalk_workspace_changelog:entry_selector(Entry),
    Side = beamtalk_workspace_changelog:entry_side(Entry),
    maybe
        {error, selector_not_found, _} ?=
            beamtalk_compiler:resolve_method_span(Body, Class, Selector, Side),
        {ok, _Offset} ?= beamtalk_compiler:resolve_method_insertion(Body, Class)
    else
        {ok, _Span, InFile} ->
            New = beamtalk_workspace_changelog:read_source_body(Entry),
            case is_same_text(InFile, New) of
                true -> in_file;
                false -> {conflict, added_in_file_conflict(Entry)}
            end;
        {error, Reason, Message} when Reason =:= class_not_found; Reason =:= ambiguous ->
            {conflict, no_place_conflict(Entry, Message)};
        {error, Reason, Message} ->
            {error,
                beamtalk_workspace_flush_support:compiler_error(
                    beamtalk_workspace_changelog:entry_source_file(Entry), Reason, Message
                )}
    end.

-spec is_same_text(binary(), {ok, binary()} | {error, term()}) -> boolean().
is_same_text(InFile, {ok, New}) ->
    beamtalk_workspace_changelog_views:is_same_body(InFile, New);
is_same_text(_InFile, {error, _}) ->
    false.

-spec added_in_file_conflict(term()) -> map().
added_in_file_conflict(Entry) ->
    beamtalk_workspace_flush_support:conflict_map(
        beamtalk_workspace_changelog:entry_source_file(Entry),
        <<"external_edit">>,
        [Entry],
        <<
            "External edit detected: the file has a method ",
            (beamtalk_workspace_changelog:entry_name(Entry))/binary,
            " now, with another text than the one added here. Load the file and make the edit "
            "again, or take the method out of the file"
        >>
    ).

-spec no_place_conflict(term(), binary()) -> map().
no_place_conflict(Entry, Message) ->
    beamtalk_workspace_flush_support:conflict_map(
        beamtalk_workspace_changelog:entry_source_file(Entry),
        <<"external_edit">>,
        [Entry],
        <<
            "The new method has no place in the file (",
            Message/binary,
            "); the file changed externally"
        >>
    ).

-spec apply_splices_loop(binary(), [placed()]) ->
    {ok, binary()} | {conflict, map()} | {error, #beamtalk_error{}}.
apply_splices_loop(Body, []) ->
    {ok, Body};
apply_splices_loop(Body, [Placed | Rest]) ->
    case splice_one(Body, Placed) of
        {ok, NewBody} -> apply_splices_loop(NewBody, Rest);
        Other -> Other
    end.

-spec splice_one(binary(), placed()) ->
    {ok, binary()} | {conflict, map()} | {error, #beamtalk_error{}}.
splice_one(Body, {Offset, insert, _Seq, Entry}) ->
    case beamtalk_workspace_changelog:read_source_body(Entry) of
        {ok, NewSrc} ->
            {ok, beamtalk_workspace_reshape:insert_method(Body, Offset, NewSrc)};
        {error, Reason} ->
            {error,
                beamtalk_workspace_flush_support:source_body_error(
                    beamtalk_workspace_changelog:entry_source_file(Entry), Reason
                )}
    end;
splice_one(Body, {Start, {replace, End}, _Seq, Entry}) ->
    case beamtalk_workspace_changelog:read_prev_source_body(Entry) of
        {ok, PrevBody} ->
            splice_with_prev(Body, Entry, Start, End, PrevBody);
        {error, Reason} ->
            {error,
                beamtalk_workspace_flush_support:prev_source_error(
                    beamtalk_workspace_changelog:entry_source_file(Entry), Reason
                )}
    end.

splice_with_prev(Body, Entry, Start, End, PrevBody) ->
    File = beamtalk_workspace_changelog:entry_source_file(Entry),
    case beamtalk_workspace_span:check_span(Body, {Start, End}, PrevBody) of
        ok ->
            replacement_for(Entry, Body, Start, End, File);
        {conflict, Reason} ->
            {conflict, span_conflict(File, Reason, Entry, <<"the patch's recorded prev_source">>)}
    end.

%% The bytes to splice into `{Start, End}` once the external-edit check has
%% passed. A `'remove-method'` entry (ADR 0113 Phase 2: Tier 1, no gate — see
%% module doc) has no `source_ref` — nothing replaces the excised text, so the
%% replacement is empty, mechanically identical to a patch whose new body
%% happens to be `<<>>`. Every other kind reads its recorded `source_ref`.
-spec replacement_for(term(), binary(), non_neg_integer(), non_neg_integer(), binary() | undefined) ->
    {ok, binary()} | {error, #beamtalk_error{}}.
replacement_for(Entry, Body, Start, End, File) ->
    case beamtalk_workspace_changelog:entry_kind(Entry) of
        'remove-method' ->
            {ok, beamtalk_workspace_span:splice(Body, {Start, End}, <<>>)};
        _ ->
            case beamtalk_workspace_changelog:read_source_body(Entry) of
                {ok, NewSrc} ->
                    %% The stored `source` is already the on-disk
                    %% byte-span shape (`source_ref == disk[span]` by
                    %% construction — the install hook reshaped the
                    %% compiler's canonical body to the replaced
                    %% definition via `reshape_method_source`). The splice
                    %% is a verbatim byte replacement; no reshaping here.
                    {ok, beamtalk_workspace_span:splice(Body, {Start, End}, NewSrc)};
                {error, Reason} ->
                    {error, beamtalk_workspace_flush_support:source_body_error(File, Reason)}
            end
    end.
