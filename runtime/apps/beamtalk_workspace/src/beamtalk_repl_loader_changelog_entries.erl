%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_loader_changelog_entries).

%%% **DDD Context:** REPL Session Context

-moduledoc """
ChangeLog entry construction for live REPL mutations (ADR 0082 and its
extensions: ADR 0112 method removal, ADR 0113 class removal, ADR 0114
multi-site rewrites).

Extracted from `beamtalk_repl_loader` (BT-4683). The loader installs a change
in memory first and then calls one of the `emit_*` functions here; each one
builds the entry and appends it to `beamtalk_workspace_changelog`. Appending
is best effort: a failure is logged and never raised by
`append_entry/3`, because the change is already live and a
ChangeLog write must never undo it.

Flushability (does the entry name an in-project `.bt` file and a resolvable
on-disk span that a later `Workspace flush` can splice into?) is decided by
`resolve_flushability/4`. It owns the shared steps: classify the class's
source file, read it from disk, and downgrade to memory-only when the read
fails. Each entry kind passes its own span resolver as a fun.
""".

-export([
    %% Entry emitters (best effort; return `ok` or `{warning, Text}`, never raise).
    class_def_entry/4,
    class_def_warnings/1,
    emit_replaced_class_entry/4,
    emit_class_def_entry/1,
    emit_rewrite_change_entry/2,
    emit_new_class_entry/3,
    emit_new_class_entry/4,
    emit_change_entry/1,
    emit_remove_change_entry/6,
    removal_log/4,
    method_text_before/3,
    has_project_file/1,
    method_text_before/4,
    capture_class_removal_snapshot/1,
    emit_remove_class_change_entry/4,
    %% Flushability classification, reused by the loader's own write paths
    %% and by `beamtalk_repl_ops_load` / `beamtalk_repl_ops_browse` (through
    %% the loader's exports).
    class_source_file/1,
    classify_source_file/1,
    loading_from_file/3,
    no_source_reason/1,
    class_module/1,
    %% Shared helpers the loader also uses outside ChangeLog emission.
    method_selector_binary/1,
    method_source_binary/1,
    patch_side/1,
    drop_in/5,
    sibling_method_indent/1,
    sibling_method_indent/2
]).

%% Exported for tests only (BT-4903): no production caller.
-ifdef(TEST).
-export([
    span_error_entry/3
]).
-endif.

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% Outcome of recording one ChangeLog entry: `ok`, or a user-visible warning
%% when the live change was not recorded.
-type emit_result() :: ok | {warning, binary()}.
%% `method_text_before/3`.
-type before() :: #{prev_source => binary(), prev_absent => true}.
%% The source, file and module of a class before an install replaced it.
-type prev_class() :: {string(), binary() | nil, binary() | undefined}.
-export_type([emit_result/0, prev_class/0, before/0]).

%% An entry kind's span resolver for `resolve_flushability/4`: given the entry so
%% far, the in-project `SourceFile` and the text the edit applies to, return the
%% finished entry (flushable with a span, or downgraded with a reason).
-type span_resolver() :: fun((Base :: map(), SourceFile :: binary(), Text :: binary()) -> map()).

%%% ----------------------------------------------------------------------------
%%% Shared skeletons
%%% ----------------------------------------------------------------------------

-doc """
Build a ChangeLog entry with `BuildFun` and append it, reporting whether the entry
was recorded. Every `emit_*` function runs after its change is already live in
memory (ADR 0082: "install is authoritative, log is best effort"), so a failure
must never raise to the caller, but it is never silent either (BT-5084).

Returns `ok` when the entry was appended, or `{warning, Text}` when it was not
(the build raised, or `beamtalk_workspace_changelog:append/1` returned
`{error, _}`, e.g. a full or read-only changes directory). The failure is
always logged (ERROR for an `{error, _}` return, WARNING for a raise); callers
whose reply can carry warnings add `Text` to it, so a live edit that has no
ChangeLog entry (and would be missing from the next flush) is visible to the
user instead of silent.
""".
-spec append_entry(string(), map(), fun(() -> map())) -> emit_result().
append_entry(Label, Meta, BuildFun) ->
    %% The append stays in the try body (not an `of` clause): a `noproc` exit
    %% while the ChangeLog server restarts must be caught too.
    try
        case append_or_cancel(BuildFun()) of
            {ok, _SeqOrCancelled} ->
                ok;
            {error, AppendReason} ->
                ?LOG_ERROR(Label, Meta#{
                    reason => AppendReason,
                    domain => [beamtalk, runtime]
                }),
                {warning, append_failure_warning(AppendReason, Meta)}
        end
    catch
        Class:Reason:Stack ->
            ?LOG_WARNING(Label, Meta#{
                error_class => Class,
                reason => Reason,
                stack => Stack,
                domain => [beamtalk, runtime]
            }),
            {warning, unrecorded_warning(Meta)}
    end.

%% Removing a method that never reached its file cancels the pending entries that
%% added it; everything else is appended.
-spec append_or_cancel(map()) -> {ok, term()} | {error, term()}.
append_or_cancel(#{kind := 'remove-method', not_flushable_reason := <<"not_on_disk">>} = Entry) ->
    beamtalk_workspace_changelog:retire_added_method_or_append(Entry);
append_or_cancel(Entry) ->
    beamtalk_workspace_changelog:append(Entry).

%% BT-5136: a timed-out append is unconfirmed, not failed: the server still
%% completes every append it received, so the entry may be recorded after all.
-spec append_failure_warning(term(), map()) -> binary().
append_failure_warning(#beamtalk_error{details = #{reason := timeout}}, _Meta) ->
    <<
        "The change is live, but the ChangeLog write timed out and is unconfirmed: "
        "the entry may still be recorded. Check `Workspace changes` before repeating "
        "the change, or the entry may be recorded twice."
    >>;
append_failure_warning(_Reason, Meta) ->
    unrecorded_warning(Meta).

-spec unrecorded_warning(map()) -> binary().
unrecorded_warning(_Meta) ->
    <<
        "The change is live but could not be recorded in the ChangeLog, so a later "
        "`Workspace flush` will not include it. Check that the workspace changes/ "
        "directory is writable; see the workspace log for details."
    >>.

-doc """
Decide whether an entry for `ClassNameBin` can be flushed, and add the
flushability keys to `Base`.

Owns the steps every span-carrying entry kind shares:

  1. No backing `.bt` file (`class_source_file/1` is `nil`): `flushable =>
     false` with `no_source_reason/1` (`"stdlib"` / `"dynamic"`).
  2. A file outside the project (`classify_source_file/1`): `flushable =>
     false` with the `"dependency:<path>"` reason.
  3. An in-project file: read it from disk. A read failure logs
     `ReadFailedMsg` and downgrades to memory-only
     (`not_flushable_reason => <<"disk_read_failed">>`); a successful read
     calls `ResolveFun(Base, SourceFile, Text)`, which resolves the entry
     kind's own span and returns the finished entry.

`Text` is what the edit applies to: the file, or, when a pending rename changed the
method or class header, or moves the file, the file as the rename will leave it
(BT-6910, BT-6963). The entry then says which
rename it was made after (`after_rename`), and a flush does not write it before that
one. That is part of the edit's target, so it is set before anything that can fail:
an edit that cannot be flushed still replaces the older ones of its method.
""".
-spec resolve_flushability(map(), binary(), string(), span_resolver()) -> map().
resolve_flushability(Base, ClassNameBin, ReadFailedMsg, ResolveFun) ->
    case class_source_file(ClassNameBin) of
        nil ->
            Base#{flushable => false, not_flushable_reason => no_source_reason(ClassNameBin)};
        SourceFile when is_binary(SourceFile) ->
            case classify_source_file(SourceFile) of
                {flushable, _AbsPath} ->
                    read_and_resolve(
                        put_after_rename(Base, SourceFile), SourceFile, ReadFailedMsg, ResolveFun
                    );
                {not_flushable, Reason} ->
                    Base#{flushable => false, not_flushable_reason => Reason}
            end
    end.

%% Say which pending rename an edit is made after, with the file, which is needed
%% to tell whether the rename is still in front of it.
-spec put_after_rename(map(), binary()) -> map().
put_after_rename(#{class := Class, kind := Kind} = Base, SourceFile) ->
    {Selector, Side} =
        case Kind of
            'class-def' -> {undefined, undefined};
            _ -> {maps:get(selector, Base), maps:get(side, Base, Kind)}
        end,
    case beamtalk_workspace_renamed_text:last_rename(SourceFile, Class, Selector, Side) of
        undefined -> Base;
        Seq -> Base#{after_rename => Seq, source_file => SourceFile}
    end.

%% Read the current on-disk file and hand it to the entry kind's span
%% resolver. For a new class that is not flushed yet there is no file: its
%% pending source stands in, because a flush writes that first and splices the
%% later edits into it. Any other unreadable file downgrades to memory-only
%% rather than blocking the install that already happened.
-spec read_and_resolve(map(), binary(), string(), span_resolver()) -> map().
read_and_resolve(Base, SourceFile, ReadFailedMsg, ResolveFun) ->
    case beamtalk_workspace_changelog:current_source(SourceFile) of
        {ok, DiskSource} ->
            case text_to_edit(Base, SourceFile, DiskSource) of
                {ok, Text} ->
                    ResolveFun(Base, SourceFile, Text);
                _ ->
                    Base#{
                        flushable => false,
                        not_flushable_reason => <<"renamed_method_unresolved">>
                    }
            end;
        {error, ReadReason} ->
            ?LOG_WARNING(
                ReadFailedMsg,
                #{
                    source_file => SourceFile,
                    reason => ReadReason,
                    domain => [beamtalk, runtime]
                }
            ),
            Base#{flushable => false, not_flushable_reason => <<"disk_read_failed">>}
    end.

-spec text_to_edit(map(), binary(), binary()) ->
    beamtalk_workspace_renamed_text:outcome().
text_to_edit(#{after_rename := Seq}, SourceFile, DiskSource) ->
    beamtalk_workspace_renamed_text:text_after(SourceFile, DiskSource, Seq);
text_to_edit(_Base, _SourceFile, DiskSource) ->
    {ok, DiskSource}.

%% Emit the durable `new-class` ChangeEntry for a freshly created class. Best
%% effort: a ChangeLog write must never fail or undo the in-memory install (the
%% class is already live), mirroring emit_change_entry/1's contract.
%% Test-only convenience: reads the author from the calling process. Code that runs
%% inside an install job must use `emit_new_class_entry/4` (ADR 0157).
-spec emit_new_class_entry(binary(), binary(), binary()) -> emit_result().
emit_new_class_entry(ClassNameBin, Source, SourceFile) ->
    emit_new_class_entry(
        ClassNameBin, Source, SourceFile, beamtalk_refactor_support:current_author_context()
    ).

%% As `emit_new_class_entry/3` for an author the caller already holds, which
%% is what an entry written inside an install job must use (ADR 0157).
-spec emit_new_class_entry(binary(), binary(), binary(), beamtalk_refactor_support:author()) ->
    emit_result().
emit_new_class_entry(ClassNameBin, Source, SourceFile, {Author, AuthorKind}) ->
    append_entry(
        "Failed to emit ChangeLog entry for new class (class still installed)",
        #{class_name => ClassNameBin},
        fun() ->
            #{
                class => ClassNameBin,
                kind => 'new-class',
                source => Source,
                %% Explicit per ADR 0082 contract: new-class entries carry no
                %% prior disk body and no byte span (the file does not yet
                %% exist).
                prev_source => undefined,
                span => undefined,
                intent => durable,
                flushable => true,
                source_file => SourceFile,
                author => Author,
                author_kind => AuthorKind
            }
        end
    ).

%% Emit a ChangeLog entry for a live in-memory method patch (ADR 0082 Phase 1).
%%
%% Called from load_recompiled_method/7 *after* the patched class is installed in
%% memory. Captures (per the ADR's "Method patch flow"):
%%   - `kind' (`instance' / `class') from the patch side,
%%   - `intent' (`durable' for `>>' / `compile:source:'; `ephemeral' for
%%     `tryCompile:source:'),
%%   - `author_kind' (`human' / `agent') from the eval submission metadata,
%%   - `flushable' + `sourceFile' + `span' + `prev_source' when the class is
%%     backed by an in-project `.bt' file whose method span resolves cleanly.
%%
%% Non-flushable classes (stdlib / dynamic / dependency — `sourceFile' nil or
%% out-of-project) still log an entry, with `flushable: false' and a reason, so
%% the audit trail stays exhaustive ("every in-memory method mutation produces a
%% ChangeEntry"). A disk-read or span-resolution failure downgrades the entry to
%% non-flushable rather than failing the install.
%%
%% Best-effort: every failure path is logged and never raised; the caller gets
%% `{warning, Text}` to put on the reply (BT-5013). The method is already
%% live; a ChangeLog write must not undo or block that (the all-or-nothing rule
%% only requires that the entry is emitted *after* a successful install — if
%% emission itself fails, the patch still stands).
-spec emit_change_entry(map()) -> emit_result().
emit_change_entry(MethodInfo) ->
    append_entry(
        "Failed to emit ChangeLog entry for live patch (patch still installed)",
        #{method_info => maps:with([class_name, selector], MethodInfo)},
        fun() -> change_entry(MethodInfo) end
    ).

-spec change_entry(map()) -> map().
change_entry(MethodInfo) ->
    ClassNameBin = maps:get(class_name, MethodInfo),
    SelectorBin = maps:get(selector, MethodInfo),
    IsClassMethod = maps:get(is_class_method, MethodInfo, false),
    %% `>>' and `compile:source:' are durable; `tryCompile:source:' is ephemeral.
    Intent = maps:get(intent, MethodInfo, durable),
    %% MCP-issued patches tag `agent'; REPL / `>>' default to `human'.
    AuthorKind = maps:get(author_kind, MethodInfo, human),
    Author = maps:get(author, MethodInfo, <<"repl">>),
    Source = method_source_binary(MethodInfo),
    Kind = patch_side(IsClassMethod),
    Side = patch_side(IsClassMethod),
    Base = #{
        class => ClassNameBin,
        selector => SelectorBin,
        kind => Kind,
        source => Source,
        intent => Intent,
        author => Author,
        author_kind => AuthorKind
    },
    add_flushability(
        maps:merge(Base, maps:get(before, MethodInfo, #{})), ClassNameBin, SelectorBin, Side
    ).

-doc """
What a method edit's entry has to say about the method before the edit, for an undo:
`prev_source`, or `prev_absent` when there was no such method. Empty when a file of the
project says it, or when it isn't known. To be asked before the edit is made.

An undo goes back to what the file has, not to the edit before. A class without a file
(typed at a prompt, or replaced by an evaluated text) has instead what its own text had,
so an edit takes this over from the unsaved one before it (BT-6989).
""".
-spec method_text_before(binary(), atom() | binary(), instance | class) -> before().
method_text_before(ClassNameBin, Selector, Side) ->
    case current_class_source(ClassNameBin) of
        undefined -> #{};
        Source -> method_text_before(ClassNameBin, Selector, Side, Source)
    end.

-doc "`method_text_before/3` for a caller that has the class's current source.".
-spec method_text_before(binary(), atom() | binary(), instance | class, binary()) -> before().
method_text_before(ClassNameBin, Selector, Side, ClassSource) ->
    SelectorBin = method_selector_binary(Selector),
    beamtalk_workspace_best_effort:run(
        fun() ->
            case has_project_file(ClassNameBin) of
                true -> #{};
                false -> unsaved_text_before(ClassNameBin, SelectorBin, Side, ClassSource)
            end
        end,
        #{},
        "Could not read the text of a method before its edit (the edit goes on)",
        #{class => ClassNameBin, selector => SelectorBin}
    ).

-doc """
Run `Load`, which loads the file at `Path` as it is on disk, and retire the unsaved edits
that this replaced, when a flush never writes that file (BT-7089): it is outside the
project. They say nothing about the class any more, and an undo must not go back to them.
The user is told which. They stay in the log.

An edit that a flush can still write to a file of the project stays pending. So does a
rename: it changed other classes too, which this load leaves as they are. An edit that has
nothing left to write is retired (`retire_settled_edits/1`).

The loaded classes also get the new names of renamed classes
(`beamtalk_repl_loader_renamed`, BT-7146). `Author` is who loads the file.

To be called inside the edit that loads the file, so that no edit made after the load is
retired.
""".
-spec loading_from_file(string(), beamtalk_refactor_support:author(), fun(() -> Result)) ->
    Result.
loading_from_file(Path, Author, Load) ->
    Result = Load(),
    File = beamtalk_native_text:from_native(Path),
    maybe
        ok ?= element(1, Result),
        Names = [
            Name
         || #{name := ClassName} <- element(2, Result),
            Name <- [unicode:characters_to_binary(ClassName)],
            %% The load of a protocol also answers its users, from other files.
            is_class_of_file(Name, Path)
        ],
        ok = beamtalk_repl_loader_renamed:after_load(Names, Author),
        ok = retire_settled_edits(Names),
        {not_flushable, _} ?= classify_source_file(File),
        ok = retire_replaced_edits(Names, Path)
    else
        _ -> ok
    end,
    Result.

-spec is_class_of_file(binary(), string()) -> boolean().
is_class_of_file(Name, Path) ->
    case class_source_file(Name) of
        nil ->
            false;
        File ->
            beamtalk_workspace_file:same_file(beamtalk_native_text:to_native(File), Path) =:= true
    end.

%% BT-7191: retire the edits of the classes `Names` that have nothing left to write: one that
%% was undone, and one that the file has already, because someone made it there too. Until the
%% load they are hidden as long as the file has the same text. Once the file changes again they
%% would show as an unsaved edit that nobody made, and a flush would refuse them, or write an
%% added method a second time. Nothing is lost, so nobody is told.
%%
%% Trials do not count: a flush never writes one, and an undo takes it back by itself. One
%% made before the settled edit goes with it, or it would show again.
-spec retire_settled_edits([binary()]) -> ok.
retire_settled_edits(Names) ->
    Edits = [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        is_edit_of_project_file(E),
        lists:any(fun(Name) -> beamtalk_workspace_changelog:is_of_class(E, Name) end, Names)
    ],
    Targets = maps:groups_from_list(
        fun({Key, _}) -> Key end,
        fun({_, E}) -> E end,
        beamtalk_workspace_changelog:with_shadow_keys(Edits)
    ),
    Seqs = lists:append([settled_seqs(Target) || Target <- maps:values(Targets)]),
    case Seqs =/= [] andalso beamtalk_workspace_changelog:retire_entries(Seqs) of
        {error, Reason} ->
            ?LOG_ERROR(
                "Edits that have nothing left to write could not be retired",
                #{seqs => Seqs, reason => Reason, domain => [beamtalk, runtime]}
            );
        _ ->
            ok
    end.

-spec is_edit_of_project_file(beamtalk_workspace_changelog:entry()) -> boolean().
is_edit_of_project_file(Entry) ->
    is_binary(beamtalk_workspace_changelog:entry_source_file(Entry)) andalso
        lists:member(
            beamtalk_workspace_changelog:entry_kind(Entry),
            [instance, class, 'remove-method', 'class-def']
        ).

%% The seqs that go when the last saved one of `Edits`, all of one target, has nothing left
%% to write.
-spec settled_seqs([beamtalk_workspace_changelog:entry(), ...]) -> [non_neg_integer()].
settled_seqs(Edits) ->
    Seq = fun beamtalk_workspace_changelog:entry_seq/1,
    Saved = [E || E <- Edits, beamtalk_workspace_changelog:entry_intent(E) =:= durable],
    case lists:sort(fun(A, B) -> Seq(A) >= Seq(B) end, Saved) of
        [Newest | _] ->
            case is_undone(Newest) orelse beamtalk_workspace_changelog:is_in_file(Newest) of
                true -> [Seq(E) || E <- Edits, Seq(E) =< Seq(Newest)];
                false -> []
            end;
        [] ->
            []
    end.

-spec retire_replaced_edits([binary()], string()) -> ok.
retire_replaced_edits(Names, Path) ->
    Replaced = [
        E
     || E <- beamtalk_workspace_changelog:active_entries(),
        lists:any(fun(Name) -> beamtalk_workspace_changelog:is_of_class(E, Name) end, Names),
        not beamtalk_workspace_changelog:entry_flushable(E),
        not lists:member(
            beamtalk_workspace_changelog:entry_kind(E), ['rename-class', 'rename-method']
        )
    ],
    Seqs = [beamtalk_workspace_changelog:entry_seq(E) || E <- Replaced],
    case beamtalk_workspace_changelog:retire_entries(Seqs) of
        ok when Replaced =:= [] ->
            ok;
        ok ->
            note_replaced(Replaced, Path, <<"They are no longer in `Workspace changes`">>);
        {error, Reason} ->
            ?LOG_ERROR(
                "The edits that a load replaced could not be retired",
                #{seqs => Seqs, reason => Reason, domain => [beamtalk, runtime]}
            ),
            note_replaced(
                Replaced,
                Path,
                <<
                    "The ChangeLog could not be written, so they still show in "
                    "`Workspace changes`: load the file again"
                >>
            )
    end.

-spec note_replaced([beamtalk_workspace_changelog:entry()], string(), binary()) -> ok.
note_replaced(Replaced, Path, Outcome) ->
    %% The newest edit of each method or class says what there was.
    Newest = maps:from_list(beamtalk_workspace_changelog:with_shadow_keys(Replaced)),
    Names = lists:usort([
        beamtalk_workspace_changelog:entry_name(E)
     || E <- maps:values(Newest), not is_undone(E)
    ]),
    beamtalk_refactor_support:note_warnings([
        iolist_to_binary([
            <<"Loading ">>,
            beamtalk_native_text:from_native(Path),
            <<" replaced these unsaved edits: ">>,
            lists:join(<<", ">>, Names),
            <<". ">>,
            Outcome
        ])
     || Names =/= []
    ]).

%% Whether an entry changed nothing: an undo is an edit too.
-spec is_undone(beamtalk_workspace_changelog:entry()) -> boolean().
is_undone(Entry) ->
    case beamtalk_workspace_changelog:edit_bodies(Entry) of
        {ok, Before, After} ->
            element(1, beamtalk_workspace_changelog_views:body_delta(Before, After));
        error ->
            false
    end.

-doc "Whether a project file, which a flush can write, holds the class now.".
-spec has_project_file(binary()) -> boolean().
has_project_file(ClassNameBin) ->
    case class_source_file(ClassNameBin) of
        nil -> false;
        File -> element(1, classify_source_file(File)) =:= flushable
    end.

-spec unsaved_text_before(binary(), binary(), instance | class, binary()) -> before().
unsaved_text_before(ClassNameBin, SelectorBin, Side, ClassSource) ->
    case beamtalk_workspace_changelog:recorded_text_before(ClassNameBin, SelectorBin, Side) of
        {ok, Body} ->
            #{prev_source => Body};
        absent ->
            #{prev_absent => true};
        unknown ->
            case
                beamtalk_compiler:resolve_method_span(ClassSource, ClassNameBin, SelectorBin, Side)
            of
                {ok, _Span, Body} -> #{prev_source => Body};
                {error, selector_not_found, _} -> #{prev_absent => true};
                {error, _, _} -> #{}
            end
    end.

-doc """
Append a `'class-def'` entry built by `class_def_entry/4`. Best effort: a ChangeLog
write must never fail or undo the in-memory install (the class is already live), as
in `emit_change_entry/1`.
""".
-spec emit_class_def_entry(map()) -> emit_result().
emit_class_def_entry(#{class := ClassNameBin} = Entry) ->
    emit_class_def(ClassNameBin, fun() -> Entry end).

-spec emit_class_def(binary(), fun(() -> map())) -> emit_result().
emit_class_def(ClassNameBin, Entry) ->
    append_entry(
        "Failed to emit ChangeLog entry for class redefinition (class still installed)",
        #{class_name => ClassNameBin},
        Entry
    ).

-doc """
Append, as `emit_class_def_entry/1` does, the `'class-def'` entry for a class that a
whole new text replaced (`beamtalk_repl_loader:load_class_module/3`). The class has no file any more, so
the entry is never flushable: the text would not say what to do with the methods
the file has.

`PrevSource`, `PrevFile` and `PrevModule` are what the class had before, which
`revert:` gives back.

The author is the caller's, resolved where the edit entered (ADR 0157): an install
job carries none of the caller's process state.
""".
-spec emit_replaced_class_entry(
    binary(), binary(), prev_class(), beamtalk_refactor_support:author()
) -> emit_result().
emit_replaced_class_entry(ClassNameBin, NewSource, Prev, Author) ->
    emit_class_def(ClassNameBin, fun() ->
        replaced_class_entry(ClassNameBin, NewSource, Prev, Author)
    end).

%% Stores the earlier source, so it needs the ChangeLog.
-spec replaced_class_entry(
    binary(), binary(), prev_class(), beamtalk_refactor_support:author()
) -> map().
replaced_class_entry(ClassNameBin, NewSource, {PrevSource, PrevFile, PrevModule}, Author) ->
    PrevSourceBin = unicode:characters_to_binary(PrevSource),
    Base = class_def_base(ClassNameBin, NewSource, PrevSourceBin, Author),
    Base#{
        flushable => false,
        not_flushable_reason => no_source_reason(ClassNameBin),
        undo_source_ref => store_body(PrevSourceBin),
        undo_source_file =>
            case PrevFile of
                nil -> undefined;
                _ -> PrevFile
            end,
        undo_module => PrevModule
    }.

-spec class_def_base(binary(), binary(), binary(), beamtalk_refactor_support:author()) -> map().
class_def_base(ClassNameBin, NewSource, PrevSource, {Author, AuthorKind}) ->
    #{
        class => ClassNameBin,
        kind => 'class-def',
        source => NewSource,
        prev_source => PrevSource,
        intent => durable,
        author => Author,
        author_kind => AuthorKind
    }.

-doc """
The `'class-def'` entry for a class whose header and fields are about to be
replaced and whose methods stay (`beamtalk_repl_loader_redefine`, BT-6973).
`Change` is what the replacement did to `LiveSource`, the stored text of the
class's file.

A flush writes the new definition over the old one in the file, and nothing else.
It must not drop a part of the file's definition that the new text never knew
about, so the entry is flushable only when the file still has a definition this
image has had: the one being replaced, or the one an earlier pending entry replaces
(`class_def_changed_on_disk`, followed by the parts the new text would drop). A
part left out of a text that replaces a known definition was left out on purpose.

A field declared below a method is outside the text a flush replaces and would be
declared twice (`class_def_state_after_method`).
""".
-spec class_def_entry(
    binary(),
    binary(),
    beamtalk_compiler_port:class_replacement(),
    beamtalk_refactor_support:author()
) -> map().
class_def_entry(ClassNameBin, LiveSource, #{previous := Previous, current := Current}, Author) ->
    %% `source_file` also without a flushable span: undo asks for it.
    Base = (class_def_base(ClassNameBin, Current, Previous, Author))#{
        source_file => class_source_file(ClassNameBin)
    },
    resolve_flushability(
        Base,
        ClassNameBin,
        "ChangeLog: could not read sourceFile for class-def entry; recording memory-only",
        fun(Placed, _SourceFile, Text) ->
            resolve_class_def_entry(Placed, ClassNameBin, LiveSource, Text)
        end
    ).

-spec resolve_class_def_entry(map(), binary(), binary(), binary()) -> map().
resolve_class_def_entry(#{source := Current} = Base, ClassNameBin, LiveSource, DiskSource) ->
    case beamtalk_compiler:replace_class_definition(DiskSource, ClassNameBin, Current) of
        {ok, #{state_below_a_method := true}} ->
            Base#{
                flushable => false,
                not_flushable_reason => <<"class_def_state_after_method">>
            };
        {ok, #{
            span := Span,
            prev_source := DiskDefinition,
            replacement := Replacement,
            missing := Missing
        }} ->
            case is_known_definition(DiskDefinition, ClassNameBin, LiveSource, Current) of
                true ->
                    Base#{
                        source => Replacement,
                        prev_source => DiskDefinition,
                        flushable => true,
                        span => Span
                    };
                false ->
                    Base#{
                        flushable => false,
                        not_flushable_reason => iolist_to_binary([
                            <<"class_def_changed_on_disk">>,
                            [[<<":">>, lists:join(<<", ">>, Missing)] || Missing =/= []]
                        ])
                    }
            end;
        {error, Reason, _Message} ->
            %% The file no longer has the class, or has it twice.
            span_error_entry(Base, <<>>, Reason)
    end.

%% Whether the image has had the definition that the file has now.
-spec is_known_definition(binary(), binary(), binary(), binary()) -> boolean().
is_known_definition(DiskDefinition, ClassNameBin, LiveSource, Current) ->
    Live =
        case beamtalk_compiler:replace_class_definition(LiveSource, ClassNameBin, Current) of
            {ok, #{prev_source := Definition}} -> [Definition];
            {error, _, _} -> []
        end,
    Pending = [
        Definition
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:is_of_class(E, ClassNameBin),
        beamtalk_workspace_changelog:entry_kind(E) =:= 'class-def',
        beamtalk_workspace_changelog:entry_flushable(E),
        {ok, Definition} <- [beamtalk_workspace_changelog:read_prev_source_body(E)]
    ],
    lists:any(
        fun(Known) -> string:trim(Known, trailing) =:= string:trim(DiskDefinition, trailing) end,
        Live ++ Pending
    ).

-doc """
What to tell the user about an entry of `class_def_entry/4` that a flush will not
write; nothing for one that it will.
""".
-spec class_def_warnings(map()) -> [binary()].
class_def_warnings(#{flushable := true}) ->
    [];
class_def_warnings(#{class := ClassNameBin, not_flushable_reason := Reason}) ->
    Why =
        case Reason of
            <<"class_def_state_after_method">> ->
                <<
                    "the file declares a field below a method. Move the declaration "
                    "above the methods in the file and load it again"
                >>;
            <<"class_def_changed_on_disk", Rest/binary>> ->
                [
                    <<"the file has another definition than the class had">>,
                    case Rest of
                        <<":", Missing/binary>> -> [<<" (the file also has: ">>, Missing, <<")">>];
                        <<>> -> []
                    end,
                    <<". Load the file again and repeat the change">>
                ];
            _ ->
                [<<"it is not flushable (">>, Reason, <<")">>]
        end,
    [
        iolist_to_binary([
            <<"The new definition of ">>,
            ClassNameBin,
            <<" is live, but a flush does not write it: ">>,
            Why
        ])
    ].

-doc """
Emit a `'rename-class'`/`'rename-method'` ChangeLog entry for a just-completed
`rewrite_sites/2` call (ADR 0114) — mirrors `emit_remove_change_entry/6`'s
placement (called by the caller AFTER the rewrite is already live; a
ChangeLog write failure never undoes an installed rewrite) and its best-
effort/self-swallowing failure handling.

`Spec` carries the identity fields the `sites`/`candidate_sites` schema
itself does not (ADR 0114 § ChangeLog schema) — `kind` (`'rename-class'` |
`'rename-method'`), the new `class` name, `intent`/`author`/`author_kind`,
and whichever of `selector`/`old_selector`/`side` (rename-method) or
`old_class`/`old_path`/`new_path` (rename-class) apply; `candidate_sites`
(rename-method's reported-never-rewritten senders) passes through verbatim —
this function neither computes nor validates it, since candidate-site
discovery is a future primitive's concern, not this mechanism's.

`flushable`/`not_flushable_reason` are derived generically from `RewriteResult`
via `classify_installed_site/1` + `beamtalk_workspace_changelog:sites_flushable/1`
— true iff every site (definition included) resolves to a flushable file,
matching both kinds' documented rule exactly. A `Definition` of `undefined`
(the dynamic-class case) always classifies the whole entry
`{not_flushable, <<"dynamic">>}`, matching both schemas' `not_flushable_reason:
"dynamic"` case. Each site's body is persisted to the ChangeLog's `sources/`
directory via `beamtalk_workspace_changelog:store_site_body/1` before the
entry itself is appended (a site's `source_ref`/`prev_source_ref` must
already be a written ref by the time `append/1` sees it — see that
function's doc).
""".
-spec emit_rewrite_change_entry(map(), beamtalk_repl_loader_rewrite:rewrite_result()) ->
    emit_result().
emit_rewrite_change_entry(Spec, RewriteResult) ->
    Result = append_entry(
        "Failed to emit ChangeLog entry for multi-site rewrite (rewrite still installed)",
        #{spec => Spec},
        fun() -> rewrite_change_entry(Spec, RewriteResult) end
    ),
    case Spec of
        %% The old name leads to this class now, but a file may mean one that had it before.
        #{kind := 'rename-class'} -> ok = beamtalk_repl_loader_renamed:restore_records();
        _ -> ok
    end,
    Result.

-spec rewrite_change_entry(map(), beamtalk_repl_loader_rewrite:rewrite_result()) -> map().
rewrite_change_entry(Spec, #{definition := Definition, sites := Sites}) ->
    #{
        kind := Kind,
        class := ClassNameBin,
        intent := Intent,
        author := Author,
        author_kind := AuthorKind
    } = Spec,
    AllInstalled = [Definition | Sites],
    {Flushable, NotFlushableReason} =
        beamtalk_workspace_changelog:sites_flushable(
            [classify_installed_site(S) || S <- AllInstalled]
        ),
    #{
        class => ClassNameBin,
        kind => Kind,
        selector => maps:get(selector, Spec, undefined),
        old_selector => maps:get(old_selector, Spec, undefined),
        side => maps:get(side, Spec, undefined),
        old_class => maps:get(old_class, Spec, undefined),
        old_path => maps:get(old_path, Spec, undefined),
        new_path => maps:get(new_path, Spec, undefined),
        sites => [site_append_input(S) || S <- AllInstalled],
        candidate_sites => maps:get(candidate_sites, Spec, undefined),
        intent => Intent,
        flushable => Flushable,
        not_flushable_reason => NotFlushableReason,
        author => Author,
        author_kind => AuthorKind
    }.

%% `undefined` (the dynamic-class definition-site case) always classifies as
%% not-flushable/"dynamic", matching both `'rename-class'`'s and
%% `'rename-method'`'s documented dynamic-class row (ADR 0114 § Refusal vs
%% flushability) — a class with no backing file can never be flushed
%% regardless of what its other sites look like. Reuses `classify_source_file/1`
%% (already exported for exactly this kind of reuse — see its own callers)
%% rather than re-deriving stdlib/dependency/project classification.
-spec classify_installed_site(beamtalk_repl_loader_rewrite:installed_rewrite_site() | undefined) ->
    flushable | {not_flushable, binary()}.
classify_installed_site(undefined) ->
    {not_flushable, <<"dynamic">>};
classify_installed_site(#{source_file := undefined}) ->
    {not_flushable, <<"dynamic">>};
classify_installed_site(#{source_file := SourceFile}) ->
    case classify_source_file(SourceFile) of
        {flushable, _AbsPath} -> flushable;
        {not_flushable, Reason} -> {not_flushable, Reason}
    end.

-spec site_append_input(beamtalk_repl_loader_rewrite:installed_rewrite_site() | undefined) ->
    beamtalk_workspace_changelog:site() | undefined.
site_append_input(undefined) ->
    undefined;
site_append_input(
    #{
        source_file := SourceFile, span := Span, prev_source := PrevSource, source := Source
    } = Site
) ->
    (maps:with([class, method], Site))#{
        source_file => SourceFile,
        span => Span,
        source_ref => store_body(Source),
        prev_source_ref => store_body(PrevSource)
    }.

%% Store a body an entry refers to besides its `source` and `prev_source`.
-spec store_body(binary()) -> binary() | undefined.
store_body(Body) ->
    case beamtalk_workspace_changelog:store_site_body(Body) of
        {ok, Ref} ->
            Ref;
        undefined ->
            undefined;
        {error, Reason} ->
            ?LOG_WARNING(
                "Failed to persist a body to ChangeLog sources/ (recorded without a body ref)",
                #{reason => Reason, domain => [beamtalk, runtime]}
            ),
            undefined
    end.

-spec patch_side(boolean()) -> instance | class.
patch_side(true) -> class;
patch_side(false) -> instance.

%% Best source for the patched method body, preferring the compiler-extracted
%% `method_source' (the `selector => body' fragment) and falling back to the raw
%% `expression' (the full `Class >> selector => body' line).
-spec method_source_binary(map()) -> binary().
method_source_binary(MethodInfo) ->
    case maps:get(method_source, MethodInfo, undefined) of
        Bin when is_binary(Bin) ->
            Bin;
        Str when is_list(Str) ->
            list_to_binary(Str);
        undefined ->
            case maps:get(expression, MethodInfo, <<>>) of
                B when is_binary(B) -> B;
                L when is_list(L) -> list_to_binary(L);
                _ -> <<>>
            end
    end.

%% Derive flushability and, when flushable, the on-disk span + prev_source.
%%
%% A class is flushable iff its `sourceFile' is non-nil AND lies inside the active
%% project tree. For flushable classes we resolve the method's byte span against
%% the *current on-disk* file (not the in-memory combined source) so a later
%% flush splices into exactly what is on disk. If the file cannot be read or the
%% span cannot be resolved, the patch downgrades to non-flushable.
-spec add_flushability(map(), binary(), binary(), instance | class) -> map().
add_flushability(Base, ClassNameBin, SelectorBin, Side) ->
    resolve_flushability(
        Base,
        ClassNameBin,
        "ChangeLog: could not read sourceFile for live patch; recording memory-only",
        fun(Placed, SourceFile, Text) ->
            resolve_span_entry(Placed, ClassNameBin, SelectorBin, Side, SourceFile, Text)
        end
    ).

%% Reason for a class with no backing `.bt' sourceFile (`class_source_file/1'
%% returned nil). Distinguishes a stdlib class — whose module is compiled to a
%% `.beam' on disk (`code:which/1' returns a path) — from a dynamically-created
%% / live-only class whose module exists only in memory (`code:which/1' returns
%% a non-path atom such as `non_existing', `cover_compiled', or `preloaded').
%% A protocol is never read from the path of the module it runs in, which all protocols
%% share: only one of the standard library is "stdlib" (BT-6993).
%% Matches the ChangeLog schema's documented "stdlib" / "dynamic" reasons so flush
%% summaries can tell the two apart.
-spec no_source_reason(binary()) -> binary().
no_source_reason(ClassNameBin) ->
    case class_module(ClassNameBin) of
        {ok, RunsIn} ->
            Name = binary_to_existing_atom(ClassNameBin, utf8),
            Module = beamtalk_protocol_registry:defining_module(Name, RunsIn),
            case beamtalk_class_registry:is_builtin_module(Module) of
                true -> <<"stdlib">>;
                false when Module =/= RunsIn -> <<"dynamic">>;
                false -> reason_of_path(code:which(Module))
            end;
        error ->
            <<"dynamic">>
    end.

%% A non-EMPTY path means a real `.beam' on disk → a precompiled class. `code:which/1'
%% returns `[]' (an empty list, so `is_list/1' is still true) for a module loaded from
%% binary with no file — that is a live-only / dynamic class, NOT stdlib.
-spec reason_of_path(file:filename() | atom()) -> binary().
reason_of_path([_ | _]) -> <<"stdlib">>;
reason_of_path(_) -> <<"dynamic">>.

%% Resolve a class name binary to its loaded BEAM module name, if the class is
%% registered. Returns `error' when the class is unknown / not loaded.
-spec class_module(binary()) -> {ok, atom()} | error.
class_module(ClassNameBin) ->
    case beamtalk_repl_errors:safe_to_existing_atom(ClassNameBin) of
        {ok, ClassName} ->
            case beamtalk_class_registry:class_exists(ClassName) of
                true ->
                    {ok, beamtalk_object_class:module_name_safe(ClassName)};
                false ->
                    protocol_module(ClassName)
            end;
        {error, _} ->
            error
    end.

-spec resolve_span_entry(map(), binary(), binary(), instance | class, binary(), binary()) -> map().
resolve_span_entry(Base, ClassNameBin, SelectorBin, Side, SourceFile, DiskSource) ->
    case beamtalk_compiler:resolve_method_span(DiskSource, ClassNameBin, SelectorBin, Side) of
        {ok, Span, PrevSource} ->
            store_disk_shaped_entry(Base, SourceFile, DiskSource, Span, PrevSource);
        {error, selector_not_found, _Message} ->
            %% Selector absent on disk (a brand-new method added live) is normal:
            %% record a flushable entry with no prev span — a later flush inserts
            %% the method. The compiler's canonical body is column-0, but the
            %% class body on disk is indented, so reshape the body to the class's
            %% sibling-method indentation at store time — mirroring
            %% `store_disk_shaped_entry`'s reshape — so flush's `insert_method`
            %% stays a verbatim insertion into an indented body.
            new_method_entry(Base, SourceFile, DiskSource);
        {error, Reason, _Message} ->
            %% Any other resolution failure downgrades to memory-only.
            span_error_entry(Base, SourceFile, Reason)
    end.

%% Reshape a brand-new method (no prior on-disk span) to the target class body's
%% indentation at store time, so flush's `insert_method' stays a verbatim insertion.
%% The compiler's canonical `unparse_method' body is column-0, but the
%% class body on disk is indented; an un-reshaped insertion would write the method
%% at column 0 into an indented class. The base indentation is derived from a
%% sibling method already on disk (falling back to the project's 2-space step),
%% mirroring `store_disk_shaped_entry''s store-time reshape. If the reshape FFI is
%% unavailable, downgrade to memory-only rather than store a column-0 body that
%% flush would insert un-indented.
-spec new_method_entry(map(), binary(), binary()) -> map().
new_method_entry(#{source := Canonical, class := Class} = Base, SourceFile, DiskSource) ->
    BaseIndent = sibling_method_indent(DiskSource, Class),
    %% Reshape via the compiler port: it re-lays-out the canonical body at the
    %% target indent (re-breaking width-sensitive lines, which a pure whitespace
    %% shift cannot), so the stored body is byte-identical to what
    %% `bt fmt' produces on disk. The port is already up here (the method was just
    %% compiled through it); a transient failure downgrades to memory-only rather
    %% than store a column-0 body flush would insert un-indented.
    case beamtalk_compiler:reindent_method_source(Canonical, BaseIndent, SourceFile) of
        {ok, Reindented} ->
            Base#{source => Reindented, flushable => true, source_file => SourceFile};
        {error, ReindentReason, _Msg} ->
            ?LOG_WARNING(
                "ChangeLog: could not reshape new-method body to class indentation; "
                "recording memory-only",
                #{
                    source_file => SourceFile,
                    reason => ReindentReason,
                    domain => [beamtalk, runtime]
                }
            ),
            %% This memory-only path is deliberate: the pure-Erlang shift was
            %% total but reshaped width-sensitive methods wrongly; port
            %% re-layout is correct, at the cost of a rare transient-failure
            %% downgrade.
            Base#{flushable => false, not_flushable_reason => <<"reindent_failed">>}
    end.

%% Derive the base indentation for a brand-new method from the class body on
%% disk: the leading whitespace of the first indented, non-blank, non-comment
%% line (a sibling method or field definition). Falls back to the project's
%% 2-space convention when the class body has no indented member yet (e.g. an
%% empty class). Comment lines (`//`, `///`) and the unindented class header are
%% skipped so the step reflects member indentation, not column 0.
-spec sibling_method_indent(binary()) -> binary().
sibling_method_indent(DiskSource) ->
    Lines = binary:split(DiskSource, <<"\n">>, [global]),
    sibling_method_indent_lines(Lines).

%% As `sibling_method_indent/1`, without looking at what follows the body of `Class`:
%% an extension or a type alias there has its own indentation (BT-6940).
-spec sibling_method_indent(binary(), binary()) -> binary().
sibling_method_indent(DiskSource, Class) ->
    case beamtalk_compiler:resolve_method_insertion(DiskSource, Class) of
        {ok, Offset} -> sibling_method_indent(binary:part(DiskSource, 0, Offset));
        {error, _, _} -> sibling_method_indent(DiskSource)
    end.

-spec sibling_method_indent_lines([binary()]) -> binary().
sibling_method_indent_lines([]) ->
    default_method_indent();
sibling_method_indent_lines([Line | Rest]) ->
    Indent = beamtalk_workspace_reshape:leading_ws(Line),
    Content = strip_leading_ws(Line),
    case Indent =/= <<>> andalso not is_comment_or_blank(Content) of
        true -> Indent;
        false -> sibling_method_indent_lines(Rest)
    end.

%% The project's default member indentation: two spaces (ADR 0082 / stdlib
%% convention). Used for a class with no indented member to copy.
-spec default_method_indent() -> binary().
default_method_indent() -> <<"  ">>.

%% True for a line whose content (leading whitespace already stripped) is empty
%% or a line comment — such lines do not establish member indentation.
-spec is_comment_or_blank(binary()) -> boolean().
is_comment_or_blank(<<>>) -> true;
is_comment_or_blank(<<"//", _/binary>>) -> true;
is_comment_or_blank(_) -> false.

%% Drop the leading run of spaces/tabs from a line.
-spec strip_leading_ws(binary()) -> binary().
strip_leading_ws(<<C, Rest/binary>>) when C =:= $\s; C =:= $\t ->
    strip_leading_ws(Rest);
strip_leading_ws(Bin) ->
    Bin.

%% Reshape the stored `source' (the compiler's canonical column-0
%% `unparse_method' body) to the on-disk byte-span shape so the ChangeEntry's
%% `source_ref' is a drop-in for `disk[span]' — `source_ref == disk[span]' by
%% construction. A later `Workspace flush' then splices it verbatim
%% with no reindent. The shape is that of the disk slice (`PrevSource') the patch
%% replaces: its indentation, and its `Thing >>' header if it has one (BT-6940). If the reshape FFI is unavailable,
%% downgrade to memory-only rather than store a column-0 body that flush would
%% splice into an indented region and corrupt the file.
-spec store_disk_shaped_entry(
    map(), binary(), binary(), #{start := non_neg_integer(), 'end' := non_neg_integer()}, binary()
) -> map().
store_disk_shaped_entry(
    #{source := Canonical} = Base, SourceFile, DiskSource, Span, PrevSource
) ->
    %% Reshape via the compiler port (re-layout in the shape of the replaced text),
    %% so `source_ref == disk[span]' even for width-sensitive methods a pure shift
    %% would reformat. The port is already up (the patch was just compiled through
    %% it); a transient failure downgrades to memory-only rather than store a
    %% column-0 body flush would splice into an indented region and corrupt it.
    case drop_in(Canonical, DiskSource, Span, PrevSource, SourceFile) of
        {ok, DiskShaped} ->
            Base#{
                source => DiskShaped,
                flushable => true,
                source_file => SourceFile,
                span => Span,
                prev_source => PrevSource
            };
        {error, ReindentReason, _Msg} ->
            ?LOG_WARNING(
                "ChangeLog: could not reshape patch body to disk indentation; "
                "recording memory-only",
                #{
                    source_file => SourceFile,
                    reason => ReindentReason,
                    domain => [beamtalk, runtime]
                }
            ),
            %% This memory-only path is deliberate (see new_method_entry/3):
            %% port re-layout is correct where the pure-Erlang shift reshaped
            %% width-sensitive methods wrongly.
            Base#{flushable => false, not_flushable_reason => <<"reindent_failed">>}
    end.

-doc """
The method in `MethodSource`, laid out to take the place of `Replaced`, the text of the
definition at `Span` of `Text`: with its indentation, its `Thing >>` header if it has one,
and its trailing newline, which only the last line of a file can lack (ADR 0082).

A definition that shares its line with others gets lines of its own (BT-7141). A comment in
the new text would otherwise take in what follows, or not belong to the method. What follows
it goes on in a line with the same indentation: with less, the parser would take the line
after that for a part of it.
""".
-spec drop_in(
    binary(),
    binary(),
    #{start := non_neg_integer(), 'end' := non_neg_integer()},
    binary(),
    binary() | undefined
) -> {ok, binary()} | {error, atom(), binary()}.
drop_in(MethodSource, Text, #{start := Start, 'end' := End}, Replaced, SourceFile) ->
    <<Before:Start/binary, _:(End - Start)/binary, After/binary>> = Text,
    LineBefore = lists:last(binary:split(Before, <<"\n">>, [global])),
    IsFirst = strip_leading_ws(LineBefore) =:= <<>>,
    Indent =
        case IsFirst of
            true -> <<LineBefore/binary, (beamtalk_workspace_reshape:leading_ws(Replaced))/binary>>;
            false -> shared_line_indent(Before, Replaced, After)
        end,
    Shape = <<Indent/binary, (strip_leading_ws(Replaced))/binary>>,
    IsShared = not IsFirst orelse not (ends_with_newline(Replaced) orelse at_line_end(After)),
    maybe
        {ok, Shaped} ?= beamtalk_compiler:reshape_method_source(MethodSource, Shape, SourceFile),
        %% An undone change leaves the line as it is.
        false ?= IsShared andalso is_same_method(Shaped, Shape, SourceFile) andalso {ok, Replaced},
        Own =
            case IsFirst of
                true ->
                    binary:part(
                        Shaped, byte_size(LineBefore), byte_size(Shaped) - byte_size(LineBefore)
                    );
                false ->
                    <<"\n", Shaped/binary>>
            end,
        {ok,
            case {ends_with_newline(Replaced), at_line_end(After)} of
                {true, _} ->
                    beamtalk_workspace_reshape:ensure_trailing_newline(Own);
                {false, true} ->
                    beamtalk_workspace_reshape:strip_trailing_newlines(Own);
                {false, false} ->
                    <<
                        (beamtalk_workspace_reshape:ensure_trailing_newline(Own))/binary,
                        Indent/binary
                    >>
            end}
    end.

%% Whether two texts of a method differ only in layout.
-spec is_same_method(binary(), binary(), binary() | undefined) -> boolean().
is_same_method(A, B, SourceFile) ->
    case
        {
            beamtalk_compiler:reshape_method_source(A, <<>>, SourceFile),
            beamtalk_compiler:reshape_method_source(B, <<>>, SourceFile)
        }
    of
        {{ok, BareA}, {ok, BareB}} -> string:trim(BareA) =:= string:trim(BareB);
        _ -> false
    end.

%% The indentation of a definition that gets a line of its own between `Before` and `After`:
%% that of the members of its class. The line that it stood on can be one of a long body,
%% which is indented deeper, and there the parser takes an `@expect` for a part of the body.
%% So it is the least indented line with a `=>` since the last line without indentation (a
%% header). When the members before it are all on the header's line, the lines below have it.
%% A definition written outside its class (`Thing >> size => ...`) has none.
-spec shared_line_indent(binary(), binary(), binary()) -> binary().
shared_line_indent(_Before, <<C, _/binary>>, _After) when C >= $A, C =< $Z ->
    <<>>;
shared_line_indent(Before, _Replaced, After) ->
    Lines = [
        Line
     || Line <- lists:reverse(binary:split(Before, <<"\n">>, [global])),
        not is_comment_or_blank(string:trim(Line))
    ],
    Indents = [
        beamtalk_workspace_reshape:leading_ws(Line)
     || Line <- lists:takewhile(
            fun(Line) -> beamtalk_workspace_reshape:leading_ws(Line) =/= <<>> end, Lines
        ),
        binary:match(Line, <<"=>">>) =/= nomatch
    ],
    case lists:sort(fun(A, B) -> byte_size(A) =< byte_size(B) end, Indents) of
        [Least | _] ->
            Least;
        [] ->
            [_RestOfLine | Below] = binary:split(After, <<"\n">>),
            sibling_method_indent(iolist_to_binary(Below))
    end.

-spec at_line_end(binary()) -> boolean().
at_line_end(<<>>) -> true;
at_line_end(<<"\n", _/binary>>) -> true;
at_line_end(<<"\r\n", _/binary>>) -> true;
at_line_end(_) -> false.

-spec ends_with_newline(binary()) -> boolean().
ends_with_newline(<<>>) -> false;
ends_with_newline(Bin) -> binary:last(Bin) =:= $\n.

%% A genuine span-resolution failure (`ambiguous', a port/transport error, ...)
%% downgrades the entry to memory-only with a reason. The brand-new-method case
%% (`selector_not_found') does NOT come here — it is reshaped and recorded
%% flushable by `new_method_entry/3'.
-spec span_error_entry(map(), binary(), atom()) -> map().
span_error_entry(Base, _SourceFile, Reason) ->
    Base#{
        flushable => false,
        not_flushable_reason =>
            iolist_to_binary([<<"span_unresolved:">>, atom_to_binary(Reason, utf8)])
    }.

%%% ----------------------------------------------------------------------------
%%% Method-removal ChangeLog entry (ADR 0112 Phase 3)
%%% ----------------------------------------------------------------------------

-doc """
What writes the ChangeLog entry of a method removal, once it is live. To be asked inside the
removal's edit, before the edit takes away the text that an undo needs. A caller that records
the removal itself passes `unlogged`.
""".
-spec removal_log(
    binary(), binary(), instance | class, beamtalk_refactor_support:author() | unlogged
) -> fun(() -> emit_result()).
removal_log(_ClassNameBin, _SelectorBin, _Side, unlogged) ->
    fun() -> ok end;
removal_log(ClassNameBin, SelectorBin, Side, {Author, AuthorKind}) ->
    Before = method_text_before(ClassNameBin, SelectorBin, Side),
    fun() ->
        Result = emit_remove_change_entry(
            ClassNameBin, SelectorBin, Side, Before, Author, AuthorKind
        ),
        ok = beamtalk_refactor_support:note_changelog_result(Result),
        Result
    end.

-doc """
Emit a `"remove-method"` ChangeLog entry for a just-completed method
removal.

Called by `beamtalk_behaviour_intrinsics:remove_selector/2` (backing
`Behaviour>>removeSelector:` / `removeSelector:ifAbsent:`) *after*
`remove_method/4` has already spliced the method out and hot-reloaded the
class — mirrors `emit_change_entry/1`'s placement for a patch (step 3, after
the memory install; ADR 0082's "install is authoritative, log is best-effort"
ordering, reused verbatim for removal per ADR 0112 § ChangeLog interaction)
and its best-effort/self-swallowing failure handling: a ChangeLog write
failure never undoes the removal, which is already live.

`sourceFile` / `flushable` / `not_flushable_reason` are derived by the exact
same classification `add_flushability/4` uses for a patch
(`class_source_file/1` / `classify_source_file/1` / `no_source_reason/1`,
reused directly rather than re-derived) — stdlib/dynamic/dependency classes
get `flushable: false` with the matching reason; an in-project class gets
`flushable: true`. `span` / `prev_source` are resolved against the CURRENT
on-disk file (not the in-memory source `remove_method/4` just spliced) —
matching how a patch's span is always resolved against disk rather than
memory — since that is the byte span a future flush-excise step will
need. A selector already absent from disk (the method being removed was
itself a live, never-flushed addition) has nothing to excise there either, so
the entry downgrades to `flushable: false, not_flushable_reason: "not_on_disk"`
rather than inventing a span, and `append_entry/3` then retires the pending
entries that added the method instead of logging the removal. `source_ref` is always absent — a removal has
no new body to store (ADR 0112 § ChangeLog interaction: `source_ref: null`);
the append input map below simply carries no `source` key, which
`beamtalk_workspace_changelog:do_append/2` treats as "no source_ref".
""".
-spec emit_remove_change_entry(
    binary(), atom() | binary(), instance | class, before(), binary(), human | agent
) ->
    emit_result().
emit_remove_change_entry(ClassNameBin, Selector, Side, Before, Author, AuthorKind) ->
    append_entry(
        "Failed to emit ChangeLog entry for method removal (removal still installed)",
        #{class => ClassNameBin, selector => Selector},
        fun() ->
            SelectorBin = method_selector_binary(Selector),
            Base = #{
                class => ClassNameBin,
                selector => SelectorBin,
                kind => 'remove-method',
                side => Side,
                intent => durable,
                author => Author,
                author_kind => AuthorKind
            },
            case Before of
                #{prev_absent := true} ->
                    %% Only an unsaved edit of a class without a file had added it.
                    Base#{
                        flushable => false,
                        not_flushable_reason => <<"not_on_disk">>,
                        prev_absent => true
                    };
                _ ->
                    add_removal_flushability(
                        maps:merge(Base, Before), ClassNameBin, SelectorBin, Side
                    )
            end
        end
    ).

%% Derive flushability + (when flushable) the on-disk span/prev_source for a
%% removal entry. Same classification as `add_flushability/4` (both go
%% through `resolve_flushability/4`) but never reshapes/stores a new
%% `source` — a removal has none to reshape.
-spec add_removal_flushability(map(), binary(), binary(), instance | class) -> map().
add_removal_flushability(Base, ClassNameBin, SelectorBin, Side) ->
    resolve_flushability(
        Base,
        ClassNameBin,
        "ChangeLog: could not read sourceFile for method removal; recording memory-only",
        fun(Placed, SourceFile, Text) ->
            resolve_removal_span_entry(
                Placed, ClassNameBin, SelectorBin, Side, SourceFile, Text
            )
        end
    ).

-spec resolve_removal_span_entry(
    map(), binary(), binary(), instance | class, binary(), binary()
) -> map().
resolve_removal_span_entry(Base, ClassNameBin, SelectorBin, Side, SourceFile, DiskSource) ->
    case beamtalk_compiler:resolve_method_span(DiskSource, ClassNameBin, SelectorBin, Side) of
        {ok, Span, PrevSource} ->
            Base#{
                flushable => true,
                source_file => SourceFile,
                span => Span,
                prev_source => PrevSource
            };
        {error, selector_not_found, _Message} ->
            %% Nothing on disk to excise (the method was a live, never-flushed
            %% addition) — nothing for a future flush-excise step to
            %% act on either.
            Base#{flushable => false, not_flushable_reason => <<"not_on_disk">>};
        {error, Reason, _Message} ->
            %% Any other resolution failure (ambiguous / port error / the file
            %% changed underneath us) downgrades to memory-only, exactly as a
            %% patch's span-resolution failure does.
            span_error_entry(Base, SourceFile, Reason)
    end.

-spec maybe_put_prev_source(map(), binary() | undefined) -> map().
maybe_put_prev_source(Base, undefined) -> Base;
maybe_put_prev_source(Base, PrevBody) when is_binary(PrevBody) -> Base#{prev_source => PrevBody}.

%%% ----------------------------------------------------------------------------
%%% Class-removal ChangeLog entry
%%% ----------------------------------------------------------------------------

-doc """
Snapshot a class's current full source and its on-disk flushability
classification, for a `"remove-class"` ChangeLog entry that will be appended
later — after `classRemoveFromSystemByName/1`'s teardown has already run.

Must be called BEFORE that teardown starts: `class_source_file/1` needs the
class's row to resolve its module (teardown drops it), and `beamtalk_workspace_meta:get_class_source/1` needs the
`class_sources` entry that `beamtalk_class_lifecycle:class_removed/2` purges
as part of the same teardown. Capturing here — mirrors the
"read+parse before mutate" ordering `compile:source:`'s patch hook already
uses — is what gives `revert:` (a later phase) something to restore
from.

Reuses `class_source_file/1` / `classify_source_file/1` / `no_source_reason/1`
— the exact same classification `add_flushability/4` uses for a patch — so a
dynamically-created (ClassBuilder) class gets `flushable => false,
not_flushable_reason => <<"dynamic">>` and an ordinary in-project class gets
`flushable => true, source_file => SourceFile`. `classRemoveFromSystemByName/1`
already refuses stdlib classes before this is ever called, so the `"stdlib"`
reason `no_source_reason/1` can also produce never actually reaches here.
Unlike the method-removal snapshot, there is no span to resolve (a class
removal excises the whole file entry, not a byte range within it) — the
ChangeLog entry this feeds always carries `span: null`.
""".
-spec capture_class_removal_snapshot(binary()) -> map().
capture_class_removal_snapshot(ClassNameBin) ->
    Protocol =
        case is_protocol(ClassNameBin) of
            true -> #{protocol => true};
            false -> #{}
        end,
    Base = maybe_put_prev_source(Protocol, current_class_source(ClassNameBin)),
    case class_source_file(ClassNameBin) of
        nil ->
            Base#{flushable => false, not_flushable_reason => no_source_reason(ClassNameBin)};
        SourceFile when is_binary(SourceFile) ->
            case classify_source_file(SourceFile) of
                {flushable, _AbsPath} ->
                    Base#{flushable => true, source_file => SourceFile};
                {not_flushable, Reason} ->
                    Base#{flushable => false, not_flushable_reason => Reason}
            end
    end.

%% One that is no longer registered, because its file is gone, still has its class object.
-spec is_protocol(binary()) -> boolean().
is_protocol(NameBin) ->
    beamtalk_repl_loader_protocol:is_protocol_name(NameBin) orelse
        class_module(NameBin) =:= {ok, beamtalk_protocol_object}.

%% The class's current tracked source text (whole-file, per `set_class_source/2`),
%% or `undefined` when nothing has been recorded for it (mirrors
%% `beamtalk_workspace_meta:get_class_source/1`'s own `undefined` degrade for
%% an untracked class). `get_class_source/1` always returns a plain list
%% (`string()`) or `undefined` per its own spec, never a binary.
-spec current_class_source(binary()) -> binary() | undefined.
current_class_source(ClassNameBin) ->
    case beamtalk_workspace_meta:get_class_source(ClassNameBin) of
        Source when is_list(Source) -> unicode:characters_to_binary(Source);
        undefined -> undefined
    end.

-doc """
Emit a `"remove-class"` ChangeLog entry for a just-completed
`removeFromSystem`.

Called by `beamtalk_behaviour_intrinsics:classRemoveFromSystemByName/1` at
its existing success point — immediately after `publish_class_removed/2` —
with `Snapshot` already captured by `capture_class_removal_snapshot/1` before
teardown began. Mirrors `emit_remove_change_entry/6`'s placement (ADR 0082's
"install is authoritative, log is best-effort" ordering) and its
best-effort/self-swallowing failure handling: a ChangeLog write failure never
undoes the removal, which is already irreversible in memory by this point.

`selector` and `side` are always absent (`null` in the persisted entry) — a
class removal has no method-level target (ADR 0082's established schema,
reused verbatim: `side: null` for every kind but `"remove-method"`).

Returns `{appended, Seq}` when a `"remove-class"` entry was recorded, `ok`
when the removal instead retired the class's pending entries, or a warning.
""".
-spec emit_remove_class_change_entry(binary(), map(), binary(), human | agent) ->
    emit_result() | {appended, non_neg_integer()}.
emit_remove_class_change_entry(NameBin, #{protocol := true} = Snapshot, _Author, _AuthorKind) ->
    protocol_removed(NameBin, Snapshot);
emit_remove_class_change_entry(ClassNameBin, Snapshot, Author, AuthorKind) ->
    %% BT-5190: one server call decides and acts (see
    %% `beamtalk_workspace_changelog:retire_new_class_or_append/2`), so a call
    %% that times out here still completes in order on the server.
    Meta = #{class => ClassNameBin},
    Label = "Failed to emit ChangeLog entry for class removal (removal still installed)",
    try
        Input = remove_class_input(ClassNameBin, Snapshot, Author, AuthorKind),
        case beamtalk_workspace_changelog:retire_new_class_or_append(ClassNameBin, Input) of
            {ok, {appended, Seq}} ->
                %% The seq lets `remove-class` read this entry's `flushable`
                %% flag without searching the log (BT-5819).
                ok = beamtalk_repl_loader_renamed:restore_records(),
                {appended, Seq};
            {ok, cancelled} ->
                %% No file ever had this class, so one that says its name means the class that
                %% was renamed away from it.
                beamtalk_repl_loader_renamed:restore_records();
            {error, AppendReason} ->
                ?LOG_ERROR(Label, Meta#{reason => AppendReason, domain => [beamtalk, runtime]}),
                {warning, append_failure_warning(AppendReason, Meta)}
        end
    catch
        exit:{timeout, _} = ErrReason:Stack ->
            ?LOG_WARNING(
                "Recording the removal of a class timed out",
                Meta#{reason => ErrReason, stack => Stack, domain => [beamtalk, runtime]}
            ),
            {warning, <<
                "The class was removed, but recording the removal in the ChangeLog timed "
                "out and is unconfirmed: the server still completes it, either retiring "
                "the class's pending entries or recording a `remove-class` entry. Check "
                "`Workspace changes` before a `Workspace flush`."
            >>};
        Class:Reason:Stack ->
            ?LOG_WARNING(Label, Meta#{
                error_class => Class,
                reason => Reason,
                stack => Stack,
                domain => [beamtalk, runtime]
            }),
            {warning, unrecorded_warning(Meta)}
    end.

%% A protocol is edited in its file for now (BT-7011): its removal is no unsaved change,
%% and neither are the edits of it that were not saved, so a flush leaves its file alone.
-spec protocol_removed(binary(), map()) -> emit_result().
protocol_removed(NameBin, Snapshot) ->
    Unsaved = [
        beamtalk_workspace_changelog:entry_seq(E)
     || E <- beamtalk_workspace_changelog:active_entries(),
        beamtalk_workspace_changelog:is_of_class(E, NameBin),
        beamtalk_workspace_kinds:rename(beamtalk_workspace_changelog:entry_kind(E)) =:= none
    ],
    case {Snapshot, beamtalk_workspace_changelog:retire_entries(Unsaved)} of
        {#{source_file := File}, Retired} ->
            Noted = beamtalk_workspace_best_effort:run(
                fun() -> beamtalk_workspace_meta:protocol_removed(NameBin, project_path(File)) end,
                failed,
                "Could not note that a protocol was removed (it is removed)",
                #{protocol => NameBin}
            ),
            {warning,
                iolist_to_binary([
                    NameBin,
                    <<" is removed from the running system only: ">>,
                    File,
                    case Noted of
                        ok -> <<" still declares it, and a sync loads it again.">>;
                        failed -> <<" still declares it; load that file to have it back.">>
                    end,
                    <<" To remove it for good, delete it from that file too.">>,
                    [<<" Its unsaved edits are dropped.">> || Unsaved =/= [], Retired =:= ok],
                    unretired(Retired)
                ])};
        {_NoFile, ok} ->
            ok;
        {_NoFile, Failed} ->
            {warning, iolist_to_binary([NameBin, <<" is removed.">>, unretired(Failed)])}
    end.

-spec unretired(ok | {error, term()}) -> binary().
unretired(ok) ->
    <<>>;
unretired({error, _}) ->
    <<
        " Its unsaved edits could not be dropped from the ChangeLog, so a flush may still "
        "write them: see `Workspace changes`."
    >>.

-spec project_path(binary()) -> file:filename().
project_path(File) ->
    beamtalk_repl_paths:project_file(beamtalk_native_text:to_native(File)).

-spec remove_class_input(binary(), map(), binary(), human | agent) -> map().
remove_class_input(ClassNameBin, Snapshot, Author, AuthorKind) ->
    Base = #{
        class => ClassNameBin,
        kind => 'remove-class',
        intent => durable,
        author => Author,
        author_kind => AuthorKind
    },
    maps:merge(
        Base,
        maps:with([flushable, not_flushable_reason, source_file, prev_source], Snapshot)
    ).

%% Resolve the class's source file via the BEAM module attribute (the same
%% source-of-truth `Behaviour>>sourceFile' reads). Returns nil for classes with
%% no backing file (stdlib / dynamic / not loaded).
-spec class_source_file(binary()) -> binary() | nil.
class_source_file(ClassNameBin) ->
    case beamtalk_repl_errors:safe_to_existing_atom(ClassNameBin) of
        {ok, ClassName} ->
            case beamtalk_class_registry:class_exists(ClassName) of
                true ->
                    ModuleName = beamtalk_object_class:module_name_safe(ClassName),
                    source_file_of(ClassNameBin, ModuleName);
                false ->
                    %% ADR 0127: a protocol's provision patch/removal is
                    %% recorded (and flushed) against the PROTOCOL's own file.
                    case protocol_module(ClassName) of
                        {ok, ProtocolModule} ->
                            source_file_of(ClassNameBin, ProtocolModule);
                        error ->
                            nil
                    end
            end;
        {error, _} ->
            nil
    end.

%% Classify a class's source file as flushable (in-project) or not.
%%
%% `flushable' requires the file to resolve to an absolute path inside the active
%% project source tree (per workspace metadata `project_path'). Files outside it
%% are a dependency, as are those in its `_build`; a workspace with no project path treats
%% all paths as
%% non-flushable (nothing to flush into). The path in the answer starts with the project
%% path, as the paths of compiled classes do, whichever name of the file was asked for.
-spec classify_source_file(binary()) ->
    {flushable, string()} | {not_flushable, binary()}.
classify_source_file(SourceFile) ->
    SourceStr = beamtalk_native_text:to_native(SourceFile),
    AbsPath = beamtalk_source_path:absname(SourceStr),
    case beamtalk_workspace_meta:get_metadata() of
        {ok, #{project_path := ProjectPath}} when is_binary(ProjectPath) ->
            ProjectRoot = beamtalk_source_path:absname(
                beamtalk_native_text:to_native(ProjectPath)
            ),
            case beamtalk_workspace_file:path_from(ProjectRoot, AbsPath) of
                {ok, ProjectFile} ->
                    case is_build_file(ProjectRoot, ProjectFile) of
                        true -> {not_flushable, dependency_reason(SourceFile)};
                        false -> {flushable, ProjectFile}
                    end;
                false ->
                    {not_flushable, dependency_reason(SourceFile)}
            end;
        _ ->
            %% No project context — cannot flush into a tree we do not know.
            {not_flushable, dependency_reason(SourceFile)}
    end.

%% Below `_build` lie the checkouts of git dependencies (`_build/deps`). They are not the
%% project's own files, and the next fetch replaces them (BT-6970).
-spec is_build_file(string(), string()) -> boolean().
is_build_file(ProjectRoot, ProjectFile) ->
    lists:prefix(filename:split(filename:join(ProjectRoot, "_build")), filename:split(ProjectFile)).

-spec dependency_reason(binary()) -> binary().
dependency_reason(SourceFile) ->
    iolist_to_binary([<<"dependency:">>, SourceFile]).

%% A protocol module from `beamtalk build` names no source file, but the workspace
%% recorded the file when it loaded the module. Without it, an edit would compile the
%% protocol as one that has no file, under another module name (BT-6888).
-spec source_file_of(binary(), module()) -> binary() | nil.
source_file_of(NameBin, Module) ->
    case beamtalk_reflection:source_file_from_module(Module) of
        nil ->
            case beamtalk_repl_loader_support:live_protocol_source(NameBin) of
                #{path := Path} -> beamtalk_native_text:from_native(Path);
                _ -> nil
            end;
        Path ->
            Path
    end.

%% The BEAM module that defines protocol `Name`, if it is registered.
-spec protocol_module(atom()) -> {ok, atom()} | error.
protocol_module(Name) ->
    case beamtalk_protocol_registry:protocol_info(Name) of
        #{module := Module} -> {ok, Module};
        _ -> error
    end.

-spec method_selector_binary(atom() | binary()) -> binary().
method_selector_binary(Sel) when is_binary(Sel) -> Sel;
method_selector_binary(Sel) when is_atom(Sel) -> atom_to_binary(Sel, utf8).
