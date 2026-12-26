%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_loader_renamed).

%%% **DDD Context:** Workspace Context

-moduledoc """
A class whose text still says the old name of a renamed class (BT-7146).

A class that is loaded after a rename can name the renamed class by its old name, because
files keep that name until the rename is flushed. The class then belongs to the renamed
one. Its text has to say so too: the text is compiled again with every edit of a method,
and by then another class can have the old name.

So where a text comes in, its declaration (the superclass and the uses in fields) gets the
new names, and that is the text the workspace keeps. A class loaded from a project file also
gets a ChangeLog entry, unless the pending renames write the new names in that file anyway.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([after_load/2, after_undone_removal/2, restore_records/0, with_new_names/2]).

-define(ENTRIES, beamtalk_repl_loader_changelog_entries).
-define(LOG, beamtalk_workspace_changelog).
-define(SUPPORT, beamtalk_repl_loader_support).

-doc """
Have the old names of renamed classes lead to these again, where no class has the name now
(BT-7189). A class that takes an old name ends that, and so does the removal of the renamed
class. To be called once any of these is taken back, and when the class that took the name
loses it by a rename or a removal: a file that was not written since the first rename still
means the class that had the name then.
""".
-spec restore_records() -> ok.
restore_records() ->
    lists:foreach(
        fun({Old, New}) ->
            maybe
                {ok, OldName} ?= beamtalk_repl_errors:safe_to_existing_atom(Old),
                {ok, NewName} ?= beamtalk_repl_errors:safe_to_existing_atom(New),
                {error, Reason} ?= beamtalk_runtime_api:restore_class_rename(OldName, NewName),
                ?LOG_ERROR(
                    "The old name of a renamed class could not be restored",
                    #{class => New, old => Old, reason => Reason, domain => [beamtalk, runtime]}
                )
            else
                _ -> ok
            end
        end,
        ?LOG:renamed_classes()
    ).

-doc """
`Source` with the new names of renamed classes in the declarations of `Classes`. An old name
that a new class has taken stays, also when that class is one of `Classes`: it means that
class. To be called inside the edit that installs the classes, so that no rename lands between.
""".
-spec with_new_names(binary(), [binary()]) -> binary().
with_new_names(Source, Classes) ->
    lists:foldl(
        fun({Old, New}, Text) ->
            case binary:match(Text, Old) of
                nomatch -> Text;
                _ -> lists:foldl(fun(Class, T) -> replace(T, Class, Old, New) end, Text, Classes)
            end
        end,
        Source,
        [
            {atom_to_binary(Old), atom_to_binary(New)}
         || {Old, New} <- beamtalk_runtime_api:renamed_class_names(),
            %% A new class of the old name, which may not be registered yet.
            not lists:member(atom_to_binary(Old), Classes)
        ]
    ).

-spec replace(binary(), binary(), binary(), binary()) -> binary().
replace(Source, Class, Old, New) ->
    case beamtalk_compiler:find_declaration_uses(Source, Class, Old, class) of
        {ok, #{spans := Spans}} ->
            lists:foldr(
                fun({Start, End}, Text) ->
                    beamtalk_workspace_span:splice(Text, {Start, End}, New)
                end,
                Source,
                lists:usort([{Start, End} || #{start := Start, 'end' := End} <- Spans])
            );
        {error, _, _} ->
            Source
    end.

-doc """
Give the kept text of `Classes`, which were just loaded from one file, the new names. To be
called inside the edit that loads the file.
""".
-spec after_load([binary()], beamtalk_refactor_support:author()) -> ok.
after_load(Classes, Author) ->
    maybe
        [First | _] ?= Classes,
        Kept = beamtalk_workspace_meta:get_class_source(First),
        true ?= Kept =/= undefined,
        Source = ?SUPPORT:encode_source(Kept),
        New = with_new_names(Source, Classes),
        true ?= New =/= Source,
        [?SUPPORT:store_class_source(Class, ?SUPPORT:source_text(New)) || Class <- Classes],
        [log(Class, Source, New, Author) || Class <- Classes],
        ok
    else
        _ -> ok
    end.

-doc """
The same for a class whose removal was undone (BT-7189). A rename since the removal did not
change it: the class was not there. Its file still says the old name, and nothing that is
pending writes the new one. To be called inside the edit that undoes the removal.
""".
-spec after_undone_removal(binary(), beamtalk_refactor_support:author()) -> ok.
after_undone_removal(Class, Author) ->
    maybe
        Kept = beamtalk_workspace_meta:get_class_source(Class),
        true ?= Kept =/= undefined,
        Source = ?SUPPORT:encode_source(Kept),
        New = with_new_names(Source, [Class]),
        New =:= Source orelse ?SUPPORT:store_class_source(Class, ?SUPPORT:source_text(New)),
        File = ?ENTRIES:class_source_file(Class),
        true ?= is_binary(File),
        {ok, OnDisk} ?= file:read_file(beamtalk_native_text:to_native(File)),
        true ?= with_new_names(OnDisk, [Class]) =/= OnDisk,
        log(Class, OnDisk, New, Author)
    else
        _ -> ok
    end.

%% The file has an old name. When the pending entries leave it there, this is an edit of the
%% declaration like any other.
-spec log(binary(), binary(), binary(), beamtalk_refactor_support:author()) -> ok.
log(Class, Source, New, Author) ->
    File = ?ENTRIES:class_source_file(Class),
    maybe
        {flushable, _} ?= ?ENTRIES:classify_source_file(File),
        false ?= is_written_by_pending(File, Class),
        {ok, _, Definition} ?= beamtalk_compiler:resolve_class_span(New, Class),
        {ok, #{previous := Previous, current := Current} = Change} ?=
            beamtalk_compiler:replace_class_definition(Source, Class, Definition),
        true ?= Previous =/= Current,
        #{source := Text} =
            Entry = ?ENTRIES:class_def_entry(
                Class, renamed_so_far(File, Class, Source), Change, Author
            ),
        %% Another load of a file that is not flushed yet.
        false ?= is_pending(Class, Text),
        ok = beamtalk_refactor_support:note_changelog_result(?ENTRIES:emit_class_def_entry(Entry)),
        beamtalk_refactor_support:note_warnings([
            iolist_to_binary([
                <<"The definition of ">>,
                Class,
                <<" in ">>,
                File,
                <<" uses the old name of a renamed class. The new name is an unsaved edit now">>
            ])
            | ?ENTRIES:class_def_warnings(Entry)
        ])
    else
        _ -> ok
    end.

%% Whether a flush of what is pending leaves no old name in the declaration of `Class`. A
%% rename can have some of the uses and not all, when one was added in an editor since.
-spec is_written_by_pending(binary(), binary()) -> boolean().
is_written_by_pending(File, Class) ->
    case beamtalk_workspace_renamed_text:pending_text(File) of
        {ok, Text} -> with_new_names(Text, [Class]) =:= Text;
        _ -> false
    end.

%% `Source`, which `File` says now, as the entry finds it: after the pending renames that
%% are written before it. They can have changed some of the uses.
-spec renamed_so_far(binary(), binary(), binary()) -> binary().
renamed_so_far(File, Class, Source) ->
    maybe
        Seq = beamtalk_workspace_renamed_text:last_rename(File, Class, undefined, undefined),
        true ?= is_integer(Seq),
        {ok, Text} ?= beamtalk_workspace_renamed_text:text_after(File, Source, Seq),
        Text
    else
        _ -> Source
    end.

-spec is_pending(binary(), binary()) -> boolean().
is_pending(Class, Text) ->
    Definitions = [
        E
     || E <- ?LOG:active_entries(),
        ?LOG:is_of_class(E, Class),
        ?LOG:entry_kind(E) =:= 'class-def'
    ],
    Definitions =/= [] andalso
        ?LOG:read_source_body(lists:last(Definitions)) =:= {ok, Text}.
