%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_renamed_text).

%%% **DDD Context:** Workspace Context

-moduledoc """
The text of a file with pending renames of methods and classes (ADR 0114), and the
edits made before and after them, applied (BT-6910, BT-6963).

An ordinary edit is recorded against the file on disk. That is wrong for an edit
made while a rename is pending and that touches what the rename changed: a patch of
the renamed method, of a method whose sends were rewritten, or a new method under
the old name; and, after a class rename, any edit in the file of that class, which
the rename also moves. The file then has to be read as the rename will leave it.
An entry keeps the path the file has now; a flush writes it where the rename goes.

`apply_entries/3` gives that text. The recording of an edit (`text_after/3`) and the
flush (`beamtalk_workspace_flush_rename`) both use it, so what an edit was recorded
against is what it is written into.

Entries are applied in the order they were made. Each finds its place by class,
side and selector, not by its recorded byte offset, which holds only for the text it
was taken from. The recorded previous text is still compared, so an external edit is
a conflict as everywhere else in a flush.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([
    apply_entries/3,
    last_rename/4,
    moves/2,
    newest/1,
    pending_text/1,
    renames_after/2,
    renames_before/2,
    renames_in/2,
    text_after/3
]).
-export_type([outcome/0]).

-define(LOG, beamtalk_workspace_changelog).
-define(SUPPORT, beamtalk_workspace_flush_support).

-type entry() :: beamtalk_workspace_changelog:entry().
-type side() :: beamtalk_workspace_changelog:side().
-type outcome() :: {ok, binary()} | {conflict, map()} | {error, #beamtalk_error{}}.

%%% ----------------------------------------------------------------------------
%%% Recording
%%% ----------------------------------------------------------------------------

-doc """
The pending rename that an edit of `Class >> Selector`, or of the header of `Class` when
`Selector` is `undefined`, made now, comes after: the newest one that changed the method
or header, or moves `File`, which has to be written first. `undefined` when no pending
rename did; the edit then applies to the file as it is.

Whether a rename changed the method is read from the rename's sites, not by
comparing texts: after `a` -> `b` -> `a` the text is the same as before, but an edit
of `a` or `b` written first would get in the way of both renames.
""".
-spec last_rename(binary(), binary(), binary() | undefined, side() | undefined) ->
    non_neg_integer() | undefined.
last_rename(File, Class, Selector, Side) ->
    case renames_up_to_change(File, Class, Selector, Side, ?LOG:durable_pending()) of
        [] -> undefined;
        Renames -> ?LOG:entry_seq(lists:last(Renames))
    end.

-doc """
`Disk`, the contents of `File`, as the pending renames up to `Seq` will leave it, with the
edits made before them. That is what an edit made after the rename `Seq` applies to. It
cannot be worked out when the file was edited externally since.
""".
-spec text_after(binary(), binary(), non_neg_integer()) -> outcome().
text_after(File, Disk, Seq) ->
    UpTo = fun(Entries) -> [E || E <- Entries, ?LOG:entry_seq(E) =< Seq] end,
    Edits = [
        E
     || E <- UpTo(newest(?LOG:flushable_pending())),
        is_edit(E),
        ?LOG:entry_source_file(E) =:= File
    ],
    apply_entries(File, Disk, renames_in(File, UpTo(?LOG:durable_pending())) ++ Edits).

-doc """
The renames among `Entries` that have to be written before `Edit`, oldest first: those
it was made after, up to the newest that changed its method (or moves its file) and is
not written in its file yet. Without any, the edit applies to the file like one made
after no rename.

This is the rule of `last_rename/4` for an edit made earlier. Everything that asks whether
a rename is still in front of an edit has to use it: the edit's target
(`shadow_key/1`), the flush and the undo of a rename.
""".
-spec renames_before(entry(), [entry()]) -> [entry()].
renames_before(Edit, Entries) ->
    case {?LOG:entry_after_rename(Edit), ?LOG:entry_source_file(Edit)} of
        {Newest, File} when is_integer(Newest), is_binary(File) ->
            renames_up_to_change(
                File,
                ?LOG:entry_class(Edit),
                ?LOG:entry_selector(Edit),
                ?LOG:entry_side(Edit),
                [E || E <- Entries, ?LOG:entry_seq(E) =< Newest]
            );
        _ ->
            []
    end.

%% The renames in `File` up to the newest one that moves it or changed the method (or the
%% class header), oldest first.
-spec renames_up_to_change(
    binary(), binary(), binary() | undefined, side() | undefined, [entry()]
) -> [entry()].
renames_up_to_change(File, Class, Selector, Side, Entries) ->
    lists:reverse(
        lists:dropwhile(
            fun(R) -> not (moves(File, R) orelse changes(R, Class, Selector, Side)) end,
            lists:reverse(renames_in(File, Entries))
        )
    ).

-doc """
The text of `File` with every pending rename and edit that a flush can write applied:
what a flush of everything but class removals would leave.
""".
-spec pending_text(binary()) -> outcome() | {error, term()}.
pending_text(File) ->
    Pending = newest(?LOG:flushable_pending()),
    Edits = [E || E <- Pending, is_edit(E), ?LOG:entry_source_file(E) =:= File],
    maybe
        {ok, Disk} ?= ?LOG:current_source(File),
        apply_entries(File, Disk, renames_in(File, Pending) ++ Edits)
    end.

-doc """
The renames among `Entries` made after `Edit`, an edit of a method or of the header of a
class, that took that method away or rewrote something in it, oldest first.
""".
-spec renames_after(entry(), [entry()]) -> [entry()].
renames_after(Edit, Entries) ->
    Class = ?LOG:entry_class(Edit),
    Selector = ?LOG:entry_selector(Edit),
    Side = ?LOG:entry_side(Edit),
    by_seq([
        E
     || E <- Entries,
        kind(E) =/= none,
        ?LOG:entry_seq(E) > ?LOG:entry_seq(Edit),
        changes(E, Class, Selector, Side)
    ]).

%% Whether `Rename` took the method away, made it, or rewrote something in it (or in
%% the class header).
-spec changes(entry(), binary(), binary() | undefined, side() | undefined) -> boolean().
changes(Rename, Class, Selector, Side) ->
    Rewritten = [
        {C, S, Sd}
     || #{method := #{class := C, selector := S, side := Sd}} <- sites(Rename)
    ],
    case kind(Rename) of
        class ->
            lists:member({Class, Selector, Side}, Rewritten);
        method ->
            Old = ?LOG:entry_old_selector(Rename),
            Changed = [{?LOG:entry_class(Rename), Old, ?LOG:entry_side(Rename)} | Rewritten],
            lists:member({Class, Selector, Side}, Changed) orelse
                (Selector =/= undefined andalso Selector =:= ?LOG:entry_selector(Rename) andalso
                    lists:member({Class, Old, Side}, Changed))
    end.

-spec kind(entry()) -> none | class | method.
kind(Entry) ->
    beamtalk_workspace_kinds:rename(?LOG:entry_kind(Entry)).

-doc """
Whether `Entry` renames the class whose file is `File`, and a flush still has to move
that file.
""".
-spec moves(binary(), entry()) -> boolean().
moves(File, Entry) ->
    kind(Entry) =:= class andalso
        ?LOG:entry_old_path(Entry) =:= File andalso
        (sites_in(File, Entry) =/= [] orelse
            [S || #{source_file := F} = S <- all_sites(Entry), F =:= File] =:= []).

-spec all_sites(entry()) -> [beamtalk_workspace_changelog:site() | undefined].
all_sites(Rename) ->
    case ?LOG:entry_sites(Rename) of
        undefined -> [];
        Sites -> Sites
    end.

-doc "The newest entry of each target: the one a flush writes.".
-spec newest([entry()]) -> [entry()].
newest(Entries) ->
    maps:values(maps:from_list(?LOG:with_shadow_keys(by_seq(Entries)))).

-spec by_seq([entry()]) -> [entry()].
by_seq(Entries) ->
    lists:sort(fun(A, B) -> ?LOG:entry_seq(A) =< ?LOG:entry_seq(B) end, Entries).

-doc "The renames among `Entries` that rewrite something in `File` or move it, oldest first.".
-spec renames_in(binary(), [entry()]) -> [entry()].
renames_in(File, Entries) ->
    by_seq([
        E
     || E <- Entries,
        kind(E) =/= none,
        sites_in(File, E) =/= [] orelse moves(File, E)
    ]).

-spec sites_in(binary(), entry()) -> [beamtalk_workspace_changelog:site()].
sites_in(File, Rename) ->
    [S || #{source_file := F} = S <- sites(Rename), F =:= File].

%% Without the files that already hold the rename.
-spec sites(entry()) -> [beamtalk_workspace_changelog:site()].
sites(Rename) ->
    ?LOG:entry_open_sites(Rename).

%% Whether `apply_entries/3` can apply `Entry` as an edit of one method or class header.
-spec is_edit(entry()) -> boolean().
is_edit(Entry) ->
    lists:member(?LOG:entry_kind(Entry), [instance, class, 'remove-method', 'class-def']).

%%% ----------------------------------------------------------------------------
%%% Applying entries
%%% ----------------------------------------------------------------------------

-doc """
`Text`, the contents of `File`, with `Entries` applied in the order they were made:
renames (only their sites in `File`) and edits (`is_edit/1`).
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
    case kind(Entry) of
        none -> apply_edit(File, Text, Entry, ?LOG:entry_kind(Entry));
        _ -> apply_rename(File, Text, Entry)
    end.

-spec apply_edit(binary(), binary(), entry(), atom()) -> outcome().
apply_edit(File, Text, Entry, Kind) ->
    maybe
        {ok, Prev} ?= previous_text(File, Entry),
        {ok, New} ?= new_text(File, Entry, Kind),
        case find_replaced(Text, Entry, Kind, New) of
            {ok, Span, Prev} ->
                {ok, beamtalk_workspace_span:splice(Text, Span, New)};
            {ok, Span, Found} when is_binary(Prev) ->
                %% The flush that wrote the rename can have laid the method out anew.
                case is_same_text(Kind, Found, Prev) of
                    true -> {ok, splice_moved(Text, Span, Found, New)};
                    false -> {conflict, external_edit(File, Entry)}
                end;
            {ok, _Span, Found} when Prev =:= none ->
                %% Someone put a method of that name in the file too (BT-7192).
                case beamtalk_workspace_changelog_views:is_same_body(Found, New) of
                    true -> {ok, Text};
                    false -> {conflict, external_edit(File, Entry)}
                end;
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

-spec is_same_text(atom(), binary(), binary()) -> boolean().
is_same_text('class-def', Found, Prev) ->
    beamtalk_workspace_layout:is_same_definition(Found, Prev);
is_same_text(_Kind, Found, Prev) ->
    beamtalk_workspace_layout:is_same_method(Found, Prev).

%% Put `New` where `Found` is, which is what the edit replaces but for the space around it.
%% The edit was recorded against the file as the rename left it, without the edits made
%% in between. One of those can have given a method that shared its line a line of its own
%% (BT-7156). The method keeps the indentation and the line end that it has there.
-spec splice_moved(binary(), beamtalk_workspace_changelog:span(), binary(), binary()) -> binary().
splice_moved(Text, #{start := Start} = Span, Found, New) ->
    Method = string:trim(Found),
    case string:trim(New) of
        Edited when Edited =/= <<>>, Method =/= Found ->
            {At, Size} = binary:match(Found, Method),
            Own = #{start => Start + At, 'end' => Start + At + Size},
            case is_first_on_its_line(Text, Start + At) of
                true -> beamtalk_workspace_span:splice(Text, Own, Edited);
                false -> beamtalk_workspace_span:splice(Text, Span, New)
            end;
        _ ->
            beamtalk_workspace_span:splice(Text, Span, New)
    end.

-spec is_first_on_its_line(binary(), non_neg_integer()) -> boolean().
is_first_on_its_line(Text, At) ->
    Line = lists:last(binary:split(binary:part(Text, 0, At), <<"\n">>, [global])),
    string:trim(Line) =:= <<>>.

%% Where the text that the edit replaces stands, and that text.
-spec find_replaced(binary(), entry(), atom(), binary()) ->
    {ok, beamtalk_workspace_changelog:span(), binary()} | {error, atom(), binary()}.
find_replaced(Text, Entry, 'class-def', New) ->
    %% The same question as when the entry was made: the `///` comment is replaced only
    %% when the new definition has one.
    case beamtalk_compiler:replace_class_definition(Text, ?LOG:entry_class(Entry), New) of
        {ok, #{span := Span, prev_source := Prev}} -> {ok, Span, Prev};
        {error, _, _} = Error -> Error
    end;
find_replaced(Text, Entry, _Kind, _New) ->
    beamtalk_compiler:resolve_method_span(
        Text, ?LOG:entry_class(Entry), ?LOG:entry_selector(Entry), ?LOG:entry_side(Entry)
    ).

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

%% A rename's sites, grouped by the method or class header that holds them. The last
%% group in the file goes first, so the others stay where they were found. A site that
%% does not say what holds it has only its offset; those go before all others, while
%% the offsets hold.
-spec apply_rename(binary(), binary(), entry()) -> outcome().
apply_rename(File, Text, Rename) ->
    {Held, ByOffset} = lists:partition(
        fun(Site) -> is_map_key(method, Site) end, sites_in(File, Rename)
    ),
    Groups = maps:to_list(maps:groups_from_list(fun(#{method := M}) -> M end, Held)),
    maybe
        {ok, Acc} ?=
            beamtalk_workspace_flush_sites:apply_site_units(Text, [{S, Rename} || S <- ByOffset]),
        {ok, Placed} ?= place_groups(File, Acc, Rename, Groups),
        lists:foldl(
            fun
                ({_Now, Units}, {ok, T}) -> apply_group(File, T, Units);
                (_Group, Failed) -> Failed
            end,
            {ok, Acc},
            lists:reverse(lists:keysort(1, Placed))
        )
    end.

%% Where the span of a method or class header starts, and the indentation it begins with.
-type place() :: {non_neg_integer(), non_neg_integer()}.
-type units() :: [{beamtalk_workspace_changelog:site(), entry()}].

-spec place_groups(binary(), binary(), entry(), [
    {beamtalk_workspace_changelog:site_method(), [beamtalk_workspace_changelog:site()]}
]) ->
    {ok, [{non_neg_integer(), units()}]} | {conflict, map()} | {error, #beamtalk_error{}}.
place_groups(_File, _Text, _Rename, []) ->
    {ok, []};
place_groups(File, Text, Rename, [{Method, Sites} | Rest]) ->
    case site_start(Text, Rename, Method) of
        {ok, Now} ->
            maybe
                {ok, Placed} ?= place_groups(File, Text, Rename, Rest),
                {ok, place_sites(Text, Rename, Method, Now, Sites) ++ Placed}
            end;
        both_defined ->
            {conflict, both_defined(File, Rename)};
        {error, Reason, _Message} when
            Reason =:= selector_not_found; Reason =:= class_not_found; Reason =:= ambiguous
        ->
            {conflict, external_edit(File, Rename)};
        {error, Reason, Message} ->
            {error, ?SUPPORT:compiler_error(File, Reason, Message)}
    end.

%% How far a method or class header, which is now at `Now`, has moved since the rename. The
%% text is compared, not the span, because an edit of the others on its line can give a
%% method the line to itself, and with it the indentation (BT-7154). An entry from before
%% that has no `indent`.
-spec moved_by(beamtalk_workspace_changelog:site_method(), place()) -> integer().
moved_by(#{start := Start, indent := Indent}, {Now, NowIndent}) ->
    Now + NowIndent - Start - Indent;
moved_by(#{start := Start}, {Now, _NowIndent}) ->
    Now - Start.

%% The sites of one method or class header, which is now at `Now`.
%%
%% A class can declare a field after a method, so an edit of the method moves some of the
%% uses in the declaration and not others (BT-7028). They are looked up again in `Text`,
%% each a group of its own, because a method can stand between them. When there are not
%% as many as the rename changed, `Text` was edited outside: then they go where the start
%% of the class puts them, and the flush compares the text there. So does the class's own
%% name, which stands before every method.
-spec place_sites(
    binary(),
    entry(),
    beamtalk_workspace_changelog:site_method(),
    place(),
    [beamtalk_workspace_changelog:site()]
) -> [{non_neg_integer(), units()}].
place_sites(Text, Rename, #{selector := Selector} = Method, {Start, _} = Now, Sites) ->
    By = moved_by(Method, Now),
    [Definition | _] = ?LOG:entry_sites(Rename),
    {OwnName, Uses} = lists:partition(fun(Site) -> Site =:= Definition end, Sites),
    case Selector =:= undefined andalso declaration_uses(Text, Rename, Method, length(Uses)) of
        {ok, Starts} ->
            [place_site(Rename, S, By) || S <- OwnName] ++
                lists:zipwith(
                    fun(At, #{span := #{start := Recorded}} = Site) ->
                        place_site(Rename, Site, At - Recorded)
                    end,
                    Starts,
                    sites_by_start(Uses)
                );
        _ ->
            [{Start, [{move_site(S, By), Rename} || S <- Sites]}]
    end.

-spec place_site(entry(), beamtalk_workspace_changelog:site(), integer()) ->
    {non_neg_integer(), units()}.
place_site(Rename, Site, By) ->
    #{span := #{start := Start}} = Moved = move_site(Site, By),
    {Start, [{Moved, Rename}]}.

%% Where the class that a rename renamed is used in the declaration of the class of
%% `Method`, by its old name, or by its new one when a flush has written the file already.
-spec declaration_uses(
    binary(), entry(), beamtalk_workspace_changelog:site_method(), non_neg_integer()
) -> {ok, [non_neg_integer()]} | none.
declaration_uses(_Text, _Rename, _Method, 0) ->
    none;
declaration_uses(Text, Rename, #{class := Class}, Count) ->
    Old = ?LOG:entry_old_class(Rename),
    New = ?LOG:entry_class(Rename),
    Found = [
        lists:sort([Start || #{start := Start} <- Spans])
     || Name <- [Old, New],
        Owner <- [Class | [New || Class =:= Old]],
        {ok, #{spans := Spans}} <- [
            beamtalk_compiler:find_declaration_uses(Text, Owner, Name, class)
        ],
        length(Spans) =:= Count
    ],
    case Found of
        [Starts | _] -> {ok, Starts};
        [] -> none
    end.

-spec sites_by_start([beamtalk_workspace_changelog:site()]) ->
    [beamtalk_workspace_changelog:site()].
sites_by_start(Sites) ->
    lists:sort(fun(#{span := #{start := A}}, #{span := #{start := B}}) -> A =< B end, Sites).

-spec apply_group(binary(), binary(), units()) -> outcome().
apply_group(File, Text, Units) ->
    case is_live_method(File, Text, Units) of
        true -> {ok, Text};
        false -> apply_units(Text, Units)
    end.

%% Whether the method of `Units` in `Text` is the one that runs, new names included: then a flush
%% wrote it and could not record it. Asked before anything is spliced, since the layout of that
%% flush can have moved the names, and a recorded place can then hold something else (BT-7515).
-spec is_live_method(binary(), binary(), units()) -> boolean().
is_live_method(
    File, Text, [{#{method := #{selector := Selector} = Method}, Rename} | _] = Units
) when
    Selector =/= undefined
->
    {Class, Now, Side} = name_now(Rename, Method),
    maybe
        {ok, _, InFile} ?= beamtalk_compiler:resolve_method_span(Text, Class, Now, Side),
        true ?= has_new_names(InFile, Units),
        {ok, Live} ?= beamtalk_workspace_layout:live_text(Class, File),
        {ok, _, Running} ?= beamtalk_compiler:resolve_method_span(Live, Class, Now, Side),
        string:trim(InFile) =:= string:trim(Running)
    else
        _ -> false
    end;
is_live_method(_File, _Text, _Units) ->
    false.

%% The class and the selector of `Method` once `Rename` is written.
-spec name_now(entry(), beamtalk_workspace_changelog:site_method()) ->
    {binary(), binary(), side() | undefined}.
name_now(Rename, #{class := Class, selector := Selector, side := Side}) ->
    case {kind(Rename), ?LOG:entry_old_class(Rename), ?LOG:entry_old_selector(Rename)} of
        {class, Class, _} ->
            {?LOG:entry_class(Rename), Selector, Side};
        {method, _, Selector} ->
            case ?LOG:entry_side(Rename) of
                Side -> {Class, ?LOG:entry_selector(Rename), Side};
                _ -> {Class, Selector, Side}
            end;
        _ ->
            {Class, Selector, Side}
    end.

%% Whether `Text` can have the new name of every one of `Units`. A file that the rename still has
%% to change seldom does, so the class is not laid out for it.
-spec has_new_names(binary(), units()) -> boolean().
has_new_names(Text, Units) ->
    New = [?LOG:read_site_body(maps:get(source_ref, Site, undefined)) || {Site, _} <- Units],
    lists:all(
        fun
            ({ok, Name}) ->
                length(binary:matches(Text, Name)) >= length([N || N <- New, N =:= {ok, Name}]);
            (_) ->
                false
        end,
        lists:usort(New)
    ).

-spec apply_units(binary(), units()) -> outcome().
apply_units(Text, Units) ->
    case beamtalk_workspace_flush_sites:apply_site_units(Text, Units) of
        {conflict, _} = Conflict ->
            %% Several sites in one method, all written by a flush that could not
            %% record it: each has moved by those before it.
            case beamtalk_workspace_flush_sites:all_units_already_applied(Text, Units) of
                true -> {ok, Text};
                false -> Conflict
            end;
        Applied ->
            Applied
    end.

%% Where the method or class header starts in `Text`.
-spec site_start(binary(), entry(), beamtalk_workspace_changelog:site_method()) ->
    {ok, place()} | both_defined | {error, atom(), binary()}.
site_start(Text, Rename, Method) ->
    case kind(Rename) of
        class -> renamed_class_start(Text, Rename, Method);
        method -> method_start(Text, Rename, Method)
    end.

%% The class can have its new name already, when a flush wrote the file and could not
%% record it.
-spec renamed_class_start(binary(), entry(), beamtalk_workspace_changelog:site_method()) ->
    {ok, place()} | {error, atom(), binary()}.
renamed_class_start(Text, Rename, #{class := Class, selector := Selector, side := Side}) ->
    case start_of(Text, Class, Selector, Side) of
        {error, class_not_found, _} = NotFound ->
            case ?LOG:entry_old_class(Rename) of
                Class -> start_of(Text, ?LOG:entry_class(Rename), Selector, Side);
                _ -> NotFound
            end;
        Found ->
            Found
    end.

%% Where the method starts in `Text`. A renamed method (the definition, or an override
%% of it: they are renamed together) can have its new name already,
%% when a flush wrote the file and could not record it. With both names there, one of
%% them belongs to another method: which one cannot be told, and writing the rename
%% would give two methods one name.
-spec method_start(binary(), entry(), beamtalk_workspace_changelog:site_method()) ->
    {ok, place()} | both_defined | {error, atom(), binary()}.
method_start(Text, Rename, #{class := Class, selector := Selector, side := Side}) ->
    Found = start_of(Text, Class, Selector, Side),
    case {?LOG:entry_old_selector(Rename), ?LOG:entry_side(Rename)} of
        {Selector, Side} ->
            case {Found, start_of(Text, Class, ?LOG:entry_selector(Rename), Side)} of
                {{ok, _}, {ok, _}} -> both_defined;
                {{error, selector_not_found, _}, Renamed} -> Renamed;
                {_, {error, selector_not_found, _}} -> Found;
                {_, Failed} -> Failed
            end;
        _ ->
            Found
    end.

-spec start_of(binary(), binary(), binary() | undefined, side() | undefined) ->
    {ok, place()} | {error, atom(), binary()}.
start_of(Text, Class, undefined, _Side) ->
    case beamtalk_compiler:resolve_class_span(Text, Class) of
        {ok, #{start := Start}, _} -> {ok, {Start, 0}};
        {error, _, _} = Err -> Err
    end;
start_of(Text, Class, Selector, Side) ->
    case beamtalk_compiler:resolve_method_span(Text, Class, Selector, Side) of
        {ok, #{start := Start}, Method} ->
            {ok, {Start, beamtalk_refactor_support:indentation(Method)}};
        {error, _, _} = Err ->
            Err
    end.

-spec both_defined(binary(), entry()) -> map().
both_defined(File, Rename) ->
    Old = ?LOG:entry_old_selector(Rename),
    New = ?LOG:entry_selector(Rename),
    ?SUPPORT:conflict_map(
        File,
        <<"renamed_method_exists">>,
        [Rename],
        <<
            "The file already has a method ",
            New/binary,
            " next to ",
            Old/binary,
            ", so the rename would give two methods one name. Flush a pending removal of ",
            New/binary,
            " first, or edit the file by hand"
        >>
    ).

-spec move_site(beamtalk_workspace_changelog:site(), integer()) ->
    beamtalk_workspace_changelog:site().
move_site(#{span := #{start := Start, 'end' := End}} = Site, By) ->
    Site#{span := #{start => Start + By, 'end' => End + By}}.

-spec external_edit(binary(), entry()) -> map().
external_edit(File, Entry) ->
    beamtalk_workspace_flush_sites:span_conflict(
        File, external_edit, Entry, <<"the entry's recorded prev_source">>
    ).
