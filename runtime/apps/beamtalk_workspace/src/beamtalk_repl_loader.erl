%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_loader).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Module loading and class activation for the Beamtalk REPL

Handles loading compiled Beamtalk modules into the BEAM runtime,
registering classes, triggering hot reload, and managing file paths.
Extracted from beamtalk_repl_eval.
""".

-export([
    handle_load/3,
    handle_load_source/3,
    load_class_module/3,
    load_protocol_module/4,
    define_protocol_inline/3,
    reload_method_definition/4
]).

%% Exported for testing (only in test builds)
-ifdef(TEST).
-export([
    load_compiled_module/6,
    extract_trailing_info/1,
    store_file_class_sources/3,
    store_class_sources/4,
    %% ADR 0082 extension: class-redefinition ChangeLog entry helpers.
    snapshot_class_def_prev_sources/1,
    emit_class_def_entries/4
]).
-endif.

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include("beamtalk_repl_loader.hrl").

%%% Public API

-doc """
Load a Beamtalk file and register its classes. `PrebuiltIndexes` is the class
indexes the compile reads (`beamtalk_repl_compiler:build_class_indexes/0`; a
batch load such as `:load dir` builds them once and passes them to every file).

The compile and the install are one edit of the single writer (ADR 0157 A2,
BT-6242), as a method save's are: what is compiled is what is installed,
against the image as it is, so the protocol sources the compile reads cannot
change before the install. A batch load is one such edit per file: the writer
is free between files, and an edit queued behind the load runs there.
""".
-spec handle_load(string(), beamtalk_repl_state:state(), map()) ->
    {ok, [map()], beamtalk_repl_state:state()} | {error, term(), beamtalk_repl_state:state()}.
handle_load(Path, State, Indexes) ->
    {LoadWait, Opts} = beamtalk_repl_loader_support:take_load_wait(Indexes),
    {UsersLater, LoadOpts} = beamtalk_repl_loader_support:take_users_later(Opts),
    case filelib:is_file(Path) of
        false ->
            {error, {file_not_found, Path}, State};
        true ->
            case read_source(Path) of
                {error, Reason} ->
                    {error, {read_error, Reason}, State};
                {ok, Source} ->
                    StdlibMode = beamtalk_repl_loader_support:is_stdlib_path(Path),
                    Author = beamtalk_refactor_support:current_author_context(),
                    Load = fun(PrebuiltIndexes) ->
                        Compiled = compile_file_named(Source, Path, StdlibMode, PrebuiltIndexes),
                        Install = fun() ->
                            ?ENTRIES:loading_from_file(Path, Author, fun() ->
                                install_compiled(Compiled, Source, Path, UsersLater, State)
                            end)
                        end,
                        beamtalk_repl_loader_support:with_load_wait(LoadWait, fun() ->
                            case UsersLater of
                                true ->
                                    Install();
                                false ->
                                    beamtalk_repl_loader_protocol:reload_users_of_gone(
                                        Path, Install
                                    )
                            end
                        end)
                    end,
                    beamtalk_repl_loader_support:run_edit_of(
                        unicode:characters_to_binary(Path),
                        fun() ->
                            case beamtalk_repl_loader_support:unless_edited(LoadOpts, Load) of
                                edited -> {error, edited_meanwhile, State};
                                Result -> Result
                            end
                        end,
                        fun(Refusal) -> {error, Refusal, State} end
                    )
            end
    end.

-spec read_source(string()) -> {ok, string()} | {error, term()}.
read_source(Path) ->
    case file:read_file(Path) of
        {ok, Binary} -> beamtalk_repl_loader_support:decode_source(Binary);
        {error, _} = Error -> Error
    end.

-doc """
Load Beamtalk source from an inline binary string (no file path). One edit of
the single writer, compile included, as `handle_load/3`.
""".
-spec handle_load_source(binary(), string(), beamtalk_repl_state:state()) ->
    {ok, [map()], beamtalk_repl_state:state()} | {error, term(), beamtalk_repl_state:state()}.
handle_load_source(SourceBin, Label, State) ->
    Source = beamtalk_repl_loader_support:source_text(SourceBin),
    beamtalk_repl_loader_support:run_edit_of(
        unicode:characters_to_binary(Label),
        fun() ->
            Indexes = beamtalk_repl_compiler:build_class_indexes(),
            PrebuiltIndexes = Indexes#{report_warnings => true},
            install_compiled(
                beamtalk_repl_compiler:compile_file(
                    Source, Label, false, undefined, PrebuiltIndexes
                ),
                Source,
                undefined,
                false,
                State
            )
        end,
        fun(Refusal) -> {error, Refusal, State} end
    ).

%% Install what a compile produced, inside the load's edit.
-spec install_compiled(
    {ok, binary(), [map()], atom()}
    | {ok, protocol_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {error, term()},
    string(),
    string() | undefined,
    boolean(),
    beamtalk_repl_state:state()
) ->
    {ok, [map()], beamtalk_repl_state:state()} | {error, term(), beamtalk_repl_state:state()}.
install_compiled({ok, protocol_definition, ProtocolInfo, _Warnings}, Source, Path, Later, State) ->
    %% Protocol definition: must match before the generic 4-tuple.
    case Later orelse not beamtalk_repl_loader_protocol:has_users(ProtocolInfo) of
        true -> install_protocol_source(ProtocolInfo, Source, Path, State);
        false -> reload_protocol(ProtocolInfo, Source, Path, State)
    end;
install_compiled({ok, Binary, ClassNames, ModuleName}, Source, undefined, _Later, State) ->
    Text = with_new_names(Source, ClassNames),
    load_compiled_module(Binary, ClassNames, ModuleName, Text, undefined, State);
install_compiled({ok, Binary, ClassNames, ModuleName}, Source, Path, _Later, State) ->
    load_compiled_module(Binary, ClassNames, ModuleName, Source, Path, State);
install_compiled({error, Reason}, _Source, _Path, _Later, State) ->
    {error, Reason, State}.

%% `beamtalk_repl_loader_renamed:with_new_names/2` for a text that is in no file.
-spec with_new_names(string(), [map()]) -> string().
with_new_names(Source, Classes) ->
    beamtalk_repl_loader_support:source_text(
        beamtalk_repl_loader_renamed:with_new_names(
            beamtalk_repl_loader_support:encode_source(Source),
            beamtalk_repl_loader_support:class_keys(Classes)
        )
    ).

-doc """
Load a compiled class module, activate it, and update REPL state.

Returns:
  {ok, ClassName, no_trailing, NewState}    - class loaded, no trailing expressions
  {ok, ClassName, {trailing, ModName, Bin}, NewState} - has trailing expressions to eval
  {error, Reason, NewState}
""".
-spec load_class_module(map(), string(), beamtalk_repl_state:state()) ->
    {ok, term(), no_trailing | {trailing, atom(), binary()}, beamtalk_repl_state:state()}
    | {error, term(), beamtalk_repl_state:state()}.
load_class_module(ClassInfo, Expression, State) ->
    Source = typed_source(Expression),
    %% BT-5724: snapshot, install and source write are one edit. BT-5953: it
    %% runs on the edit executor (ADR 0157 A2).
    %% The author is the caller's: resolved here, outside the job the edit runs in.
    Author = beamtalk_refactor_support:current_author_context(),
    beamtalk_repl_loader_support:run_edit(
        beamtalk_repl_loader_support:class_keys(maps:get(classes, ClassInfo)),
        fun() -> load_class_module_locked(ClassInfo, Source, State, Author) end,
        fun(Refusal) -> {error, Refusal, State} end
    ).

-spec load_class_module_locked(
    map(), string(), beamtalk_repl_state:state(), beamtalk_refactor_support:author()
) ->
    {ok, term(), no_trailing | {trailing, atom(), binary()}, beamtalk_repl_state:state()}
    | {error, term(), beamtalk_repl_state:state()}.
load_class_module_locked(ClassInfo, Typed, State, Author) ->
    #{binary := Binary, module_name := ClassModName, classes := Classes} = ClassInfo,
    Expression = with_new_names(Typed, Classes),
    %% ADR 0105 Phase 2: seed the shape-generation store from the
    %% about-to-be-replaced module's CURRENT __beamtalk_meta/0 before this
    %% class-body reload installs — see
    %% beamtalk_workspace_shape_store's moduledoc "Two-phase capture" for why
    %% this must run before code:load_binary, not after.
    beamtalk_repl_loader_recheck:prime_shape_capture(Classes),
    %% Snapshot each class's currently-tracked source BEFORE
    %% store_class_sources below overwrites it — see emit_class_def_entries/4's
    %% doc for why a redefinition of an already-loaded class needs the OLD
    %% source captured ahead of the install, not after.
    PrevSources = snapshot_class_def_prev_sources(Classes),
    %% ADR 0107 Phase A: load_class_binary/4
    %% bakes the "superclasses_losing_leaf_status/1 before code:load_binary/3"
    %% ordering requirement into one call — see its own doc and
    %% activate_module/4's doc for why.
    %% ADR 0157 A1b: the load, activation, source store and ChangeLog entry are
    %% one journaled install (BT-5015: a failed `register_class/0` fails it).
    {Sources, ClassName} = class_source_entries(Classes, ClassModName, Expression),
    Step = #{
        module => ClassModName,
        classes => Classes,
        binary => Binary,
        source_path => undefined,
        sources => Sources
    },
    case
        beamtalk_repl_loader_support:install_step(
            with_class_def_log(Step, Classes, Expression, PrevSources, Author), #{}
        )
    of
        {ok, _Warnings} ->
            case class_def_log_target(Classes, PrevSources) of
                none ->
                    %% No entry says that it was made for a question.
                    beamtalk_workspace_turns:define([
                        beamtalk_repl_loader_support:normalize_class_source_key(Name)
                     || #{name := Name} <- Classes
                    ]);
                _ ->
                    beamtalk_repl_loader_methods:maybe_autoflush(durable)
            end,
            TrailingInfo = extract_trailing_info(ClassInfo),
            {ok, ClassName, TrailingInfo, State};
        {error, Reason} ->
            {error, Reason, State}
    end.

-doc "Recompile and reload a class after a standalone method definition.".
-spec reload_method_definition(
    map(), [beamtalk_repl_protocol:warning()], string(), beamtalk_repl_state:state()
) ->
    {ok, term(), binary(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()}
    | {error, term(), binary(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()}.
reload_method_definition(MethodInfo, Warnings, Expression, State) ->
    #{class_name := ClassNameBin} = MethodInfo,
    case beamtalk_repl_loader_protocol:is_protocol_name(ClassNameBin) of
        true ->
            %% ADR 0127 §11: `P >> sel => ...` at the REPL edits the protocol's
            %% own source and re-expands every user (two-stage fan-out).
            beamtalk_repl_loader_protocol:patch_protocol_provision(
                ClassNameBin,
                maps:get(selector, MethodInfo),
                ?ENTRIES:method_source_binary(MethodInfo),
                MethodInfo#{intent => maps:get(intent, MethodInfo, durable)},
                Warnings ++ maps:get(header_warnings, MethodInfo, []),
                State
            );
        false ->
            %% The default author is the caller's, resolved here, outside the job
            %% the edit runs in (ADR 0157; BT-5805).
            Author = beamtalk_refactor_support:current_author_context(),
            %% BT-5415: one edit of this class at a time, from the stored
            %% source read to the load (see beamtalk_workspace_edit_executor).
            beamtalk_repl_loader_support:edit_module_classes(
                [ClassNameBin],
                fun() ->
                    reload_class_method_definition(
                        MethodInfo, Warnings, Expression, State, Author
                    )
                end,
                fun(Busy) -> {error, Busy, <<>>, Warnings, State} end
            )
    end.

-spec reload_class_method_definition(
    map(),
    [beamtalk_repl_protocol:warning()],
    string(),
    beamtalk_repl_state:state(),
    beamtalk_refactor_support:author()
) ->
    {ok, term(), binary(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()}
    | {error, term(), binary(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()}.
reload_class_method_definition(
    MethodInfo, Warnings, _Expression, State, {DefaultAuthor, DefaultKind}
) ->
    #{class_name := ClassNameBin} = MethodInfo,
    ExistingSource = beamtalk_workspace_class_source:find(ClassNameBin),
    case ExistingSource of
        undefined ->
            {error, beamtalk_repl_loader_methods:no_source_error(ClassNameBin), <<>>, Warnings,
                State};
        ClassSource ->
            %% BT-4721: a typed `Class >> sel => ...` is an explicit
            %% redefinition. It goes through the same structured install as an
            %% IDE/MCP save (`compile_method` replaces the existing selector and
            %% returns the merged class source), so the stored class source is the
            %% canonical merged text with no duplicate definition left in it.
            %%
            %% That path parses the method standalone, so it needs the BARE
            %% `selector => body` the compiler port recovered (`method_source`),
            %% never the typed `Class >> selector => body` line. Every caller in
            %% the REPL flow carries it; a MethodInfo without one is a bug in the
            %% caller, not user error, so say so instead of feeding the installer
            %% a `Class >>` line it cannot parse.
            case maps:get(method_source, MethodInfo, undefined) of
                undefined ->
                    {error,
                        {compile_error,
                            <<"internal error: method definition for ", ClassNameBin/binary,
                                " carries no method_source">>},
                        <<>>, Warnings, State};
                _ ->
                    %% BT-5805: with no author on the definition, the
                    %% evaluating process's own (a session started for a
                    %% signed-in user carries that user), else `repl`/human.
                    beamtalk_repl_loader_methods:install_method_with_source(
                        ClassNameBin,
                        maps:get(selector, MethodInfo),
                        %% With the comments above the header, which the
                        %% install judges against `ClassSource` (BT-7059).
                        maps:get(
                            commented_method_source,
                            MethodInfo,
                            ?ENTRIES:method_source_binary(MethodInfo)
                        ),
                        ClassSource,
                        maps:get(intent, MethodInfo, durable),
                        maps:get(author, MethodInfo, DefaultAuthor),
                        maps:get(author_kind, MethodInfo, DefaultKind),
                        Warnings,
                        State,
                        maps:get(is_class_method, MethodInfo, false)
                    )
            end
    end.

%%% Internal functions

%% Load a compiled module into BEAM, register its classes, and update REPL state.
%%
%% Deliberately does NOT emit a `'class-def'` ChangeLog entry, unlike
%% `load_class_module/3`. Every caller of this function (`handle_load/3`,
%% `handle_load_source/3`) compiles `Source` from `SourcePath` itself — a
%% `:load <file>` (or the initial project load) installs a class from the
%% SAME file `Workspace flush` would otherwise write it back to, so the live
%% image is, by construction, already in sync with disk: there is nothing
%% pending to log or flush. Logging here would produce a ChangeEntry whose
%% `source`/`prev_source` are byte-identical (a no-op diff) on every ordinary
%% project load — pure log noise, not a fix for anything.
-spec load_compiled_module(
    binary(),
    [map()],
    atom(),
    string(),
    string() | undefined,
    beamtalk_repl_state:state()
) ->
    {ok, [map()], beamtalk_repl_state:state()} | {error, term(), beamtalk_repl_state:state()}.
load_compiled_module(Binary, ClassNames, ModuleName, Source, SourcePath, State) ->
    %% BT-5724: a file load installs the module and writes the stored source
    %% as one edit of the single writer, so a concurrent method save either runs
    %% before it (and the file wins) or after it (and merges into the file's
    %% source); it never loads an older merged source over the file's.
    %% BT-5953: the edit runs on the edit executor (ADR 0157 A2).
    beamtalk_repl_loader_support:run_edit(
        beamtalk_repl_loader_support:class_keys(ClassNames),
        fun() ->
            beamtalk_repl_module_owner:loading_file(
                SourcePath, beamtalk_repl_loader_support:class_keys(ClassNames), fun() ->
                    load_compiled_module_locked(
                        Binary, ClassNames, ModuleName, Source, SourcePath, State
                    )
                end
            )
        end,
        fun(Refusal) -> {error, Refusal, State} end
    ).

-spec load_compiled_module_locked(
    binary(),
    [map()],
    atom(),
    string(),
    string() | undefined,
    beamtalk_repl_state:state()
) ->
    {ok, [map()], beamtalk_repl_state:state()} | {error, term(), beamtalk_repl_state:state()}.
load_compiled_module_locked(Binary, ClassNames, ModuleName, Source, SourcePath, State) ->
    %% ADR 0105 Phase 2: see load_class_module/3's identical comment.
    beamtalk_repl_loader_recheck:prime_shape_capture(ClassNames),
    %% ADR 0107 Phase A: see load_class_binary/4's doc. ADR 0157 A1b: the load,
    %% activation and source store are one journaled install.
    Step = #{
        module => ModuleName,
        classes => ClassNames,
        binary => Binary,
        source_path => SourcePath,
        sources => file_source_entries(ClassNames, Source)
    },
    case beamtalk_repl_loader_support:install_step(Step, #{}) of
        {ok, _Warnings} ->
            ok = beamtalk_repl_loader_support:track_declared_protocols(
                ModuleName, Source, SourcePath
            ),
            {ok, beamtalk_repl_compiler:without_start(ClassNames), State};
        {error, Reason} ->
            {error, Reason, State}
    end.

%% Record a protocol's source and load its module, under the protocol's edit
%% lock (BT-5724), so two loads of one protocol never interleave their source
%% writes and module loads.
-spec install_protocol_source(map(), string(), string() | undefined, beamtalk_repl_state:state()) ->
    {ok, [map()], beamtalk_repl_state:state()} | {error, term(), beamtalk_repl_state:state()}.
install_protocol_source(#{protocols := Protocols} = ProtocolInfo, Source, Path, State) ->
    %% BT-5954: the install is one edit of the single writer (ADR 0157 A2).
    beamtalk_repl_loader_support:run_edit(
        [beamtalk_workspace_edit_executor:key(P) || P <- Protocols],
        fun() ->
            %% The text is tracked as part of the install, once the module is live: a load that
            %% fails or is interrupted leaves the text of the protocol that is there (BT-7208).
            load_protocol_module(ProtocolInfo, Path, #{source => Source}, State)
        end,
        fun(Refusal) -> {error, Refusal, State} end
    ).

%% Load a protocol module into BEAM, register it, and update REPL state.
%% Used by handle_load/3 and handle_load_source, which have its source tracked
%% (`install_protocol_source/4`), and for a protocol typed without a file, which is not.
-spec load_protocol_module(
    map(), string() | undefined, #{source => string()}, beamtalk_repl_state:state()
) ->
    {ok, [map()], beamtalk_repl_state:state()} | {error, term(), beamtalk_repl_state:state()}.
load_protocol_module(ProtocolInfo, Path, Opts, State) ->
    case beamtalk_repl_loader_support:install_protocol(ProtocolInfo, Path, Opts) of
        {ok, ProtocolClassNames} -> {ok, ProtocolClassNames, State};
        {error, Reason} -> {error, Reason, State}
    end.

-doc """
Define a protocol typed at the REPL (no file). A protocol with loaded users
reloads as a file reload does: its users are recompiled against the new
provisions and installed with it, all or nothing
(`beamtalk_repl_loader_protocol:reload_protocol_fanout/3`, the same path the
stateless reload takes). One without users loads alone, as the first load of a
file does. `Expression` is the text the REPL evaluated; it is tracked as the
protocol's source when users are reloaded.
""".
-spec define_protocol_inline(map(), string(), beamtalk_repl_state:state()) ->
    {ok, [map()], beamtalk_repl_state:state()} | {error, term(), beamtalk_repl_state:state()}.
define_protocol_inline(ProtocolInfo, Expression, State) ->
    case beamtalk_repl_loader_protocol:has_users(ProtocolInfo) of
        false ->
            load_protocol_module(ProtocolInfo, undefined, #{}, State);
        true ->
            reload_protocol(ProtocolInfo, typed_source(Expression), undefined, State)
    end.

%% A protocol with loaded users: they are compiled again with it, all or nothing.
-spec reload_protocol(map(), string(), string() | undefined, beamtalk_repl_state:state()) ->
    {ok, [map()], beamtalk_repl_state:state()} | {error, term(), beamtalk_repl_state:state()}.
reload_protocol(ProtocolInfo, Source, Path, State) ->
    File =
        case Path of
            undefined -> "";
            _ -> Path
        end,
    case
        beamtalk_repl_loader_protocol:reload_protocol_fanout(
            {ok, protocol_definition, ProtocolInfo}, File, Source
        )
    of
        {ok, ClassNames} -> {ok, ClassNames, State};
        {error, Reason} -> {error, Reason, State}
    end.

%% The text of an expression typed in a session, which holds it as UTF-8 bytes.
-spec typed_source(string()) -> string().
typed_source(Expression) ->
    beamtalk_repl_loader_support:source_text(list_to_binary(Expression)).

%% The sources a file load stores for later method patching. The install journal
%% stores them (`beamtalk_workspace_install_journal:store_sources/1`); recovery
%% takes the same list.
-spec file_source_entries([map()], string()) -> [{binary(), string()}].
file_source_entries(ClassNames, Source) ->
    [
        {beamtalk_repl_loader_support:normalize_class_source_key(Name), Source}
     || #{name := Name} <- ClassNames
    ].

%% The sources an inline class definition stores for later method patching,
%% and the class name its reply carries. The install journal stores them
%% (`beamtalk_workspace_install_journal:store_sources/1`); recovery takes the
%% same list.
-spec class_source_entries([map()], atom(), string()) ->
    {[{binary(), string()}], term()}.
class_source_entries([], ClassModName, Expression) ->
    FallbackName = atom_to_binary(ClassModName, utf8),
    {[{FallbackName, Expression}], FallbackName};
class_source_entries([#{name := FirstName} | _] = Classes, _ClassModName, Expression) ->
    {
        [
            {beamtalk_repl_loader_support:normalize_class_source_key(Name), Expression}
         || #{name := Name} <- Classes
        ],
        beamtalk_repl_loader_support:normalize_class_source_key(FirstName)
    }.

-ifdef(TEST).
%% Test-only: the stores the install journal runs for a file load and an inline
%% class definition, without an install. Writes to workspace_meta; State is
%% returned unchanged.
-spec store_file_class_sources([map()], string(), beamtalk_repl_state:state()) ->
    beamtalk_repl_state:state().
store_file_class_sources(ClassNames, Source, State) ->
    ok = beamtalk_workspace_install_journal:store_sources(#{
        sources => file_source_entries(ClassNames, Source)
    }),
    State.

-spec store_class_sources([map()], atom(), string(), beamtalk_repl_state:state()) ->
    {term(), beamtalk_repl_state:state()}.
store_class_sources(Classes, ClassModName, Expression, State) ->
    {Sources, ClassName} = class_source_entries(Classes, ClassModName, Expression),
    ok = beamtalk_workspace_install_journal:store_sources(#{sources => Sources}),
    {ClassName, State}.
-endif.

%%% ----------------------------------------------------------------------------
%%% Class-redefinition ChangeLog entry (ADR 0082 extension)
%%% ----------------------------------------------------------------------------

%% By class, its source, file and module before an install.
-type prev_sources() :: #{
    binary() => {string() | undefined, binary() | nil, binary() | undefined}
}.

%% Snapshot each class's currently-tracked source (workspace_meta's
%% `class_sources`), its file and its module before an inline class-body install overwrites it via
%% `store_class_sources/4`. `undefined` for a class with no prior tracked
%% source — see `emit_class_def_entries/4`'s doc for why that case is
%% excluded from logging.
-spec snapshot_class_def_prev_sources([map()]) -> prev_sources().
snapshot_class_def_prev_sources(Classes) ->
    maps:from_list([
        {NameBin, {
            beamtalk_workspace_class_source:find(NameBin),
            ?ENTRIES:class_source_file(NameBin),
            case ?ENTRIES:class_module(NameBin) of
                {ok, Module} -> atom_to_binary(Module, utf8);
                error -> undefined
            end
        }}
     || #{name := Name} <- Classes,
        NameBin <- [beamtalk_repl_loader_support:normalize_class_source_key(Name)]
    ]).

-doc """
Log a `'class-def'` ChangeLog entry for each class in `Classes` that *replaced* an
already-loaded class (ADR 0082 extension).

Called from `load_class_module/3` after a successful inline install. A definition
without methods for a class that has a file does not come here: it keeps the methods
and the file (`beamtalk_repl_loader_redefine`).

Only classes with a PRIOR tracked source (`PrevSources`, snapshotted by
`snapshot_class_def_prev_sources/1` before this install overwrote it) are
logged here — a class with no prior source is a genuinely brand-new class
defined inline (`Foo subclass: Bar [...]` typed directly, never installed
before), which is out of scope here: this feature's acceptance criteria is
scoped to redefining an "*existing*" class, and `newClass:at:`'s own
`beamtalk_repl_loader_changelog_entries:emit_new_class_entry/3` already covers the brand-new-class case for the one
FFI chokepoint that creates a file for it. A REPL-typed brand-new inline class
recording no ChangeLog entry is the same pre-existing (unrelated) gap it
always was, not a regression introduced here.

Also skips logging entirely when `Classes` has more than one entry. The `:def`
tab always edits exactly one class; a multi-class inline eval (typed directly
at the REPL) would otherwise log one entry per class,
each carrying the *same* whole `Expression` text as its `source` — there is
no per-class slice of a raw multi-class eval to attribute correctly, and
logging the same shared text under N different classes would be misleading
audit history, not a fix. This is the same "out of scope" carve-out as the
brand-new-class case above.

Returns `true` iff at least one entry was appended, so the caller knows
whether an autoflush pass is worth triggering.
""".
-spec emit_class_def_entries(
    [map()], string(), prev_sources(), beamtalk_refactor_support:author()
) -> boolean().
emit_class_def_entries(Classes, Expression, PrevSources, Author) ->
    case class_def_log_target(Classes, PrevSources) of
        none ->
            false;
        {NameBin, Prev} ->
            beamtalk_refactor_support:note_changelog_result(
                ?ENTRIES:emit_replaced_class_entry(
                    NameBin, unicode:characters_to_binary(Expression), Prev, Author
                )
            ),
            true
    end.

%% The one class an inline install logs a `'class-def'` entry for and its prior
%% source, file and module, or `none` (see `emit_class_def_entries/4`'s doc for which installs
%% log nothing). Shared by the entry writer and the journal step.
-spec class_def_log_target([map()], prev_sources()) ->
    none | {binary(), beamtalk_repl_loader_changelog_entries:prev_class()}.
class_def_log_target([#{name := Name}], PrevSources) ->
    NameBin = beamtalk_repl_loader_support:normalize_class_source_key(Name),
    case PrevSources of
        #{NameBin := {PrevSource, _File, _Module} = Prev} when PrevSource =/= undefined ->
            {NameBin, Prev};
        #{} ->
            none
    end;
class_def_log_target(_MultipleOrNoClasses, _PrevSources) ->
    none.

%% The journal step's ChangeLog entry for an inline class install: the entry
%% `emit_class_def_entries/4` writes, found again by class and kind.
-spec with_class_def_log(
    map(),
    [map()],
    string(),
    prev_sources(),
    beamtalk_refactor_support:author()
) -> map().
with_class_def_log(Step, Classes, Expression, PrevSources, Author) ->
    case class_def_log_target(Classes, PrevSources) of
        none ->
            Step;
        {NameBin, _Prev} ->
            Step#{
                log => #{
                    emit => fun() ->
                        _ = emit_class_def_entries(Classes, Expression, PrevSources, Author),
                        ok
                    end,
                    class => NameBin
                }
            }
    end.

%% Extract trailing expression info from a class definition result.
-spec extract_trailing_info(map()) ->
    no_trailing | {trailing, atom(), binary()}.
extract_trailing_info(ClassInfo) ->
    case maps:find(trailing_binary, ClassInfo) of
        {ok, TrailingBinary} ->
            TrailingModName = maps:get(trailing_module_name, ClassInfo),
            {trailing, TrailingModName, TrailingBinary};
        error ->
            no_trailing
    end.

%% `beamtalk_repl_compiler:compile_file/5` under the file's module name
%% override; a path segment the naming rule rejects is a compile error before
%% anything is compiled.
-spec compile_file_named(string(), string(), boolean(), map()) ->
    {ok, binary(), [#{name := string(), superclass := string()}], atom()}
    | {ok, protocol_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {error, term()}.
compile_file_named(Source, Path, StdlibMode, PrebuiltIndexes) ->
    case beamtalk_repl_loader_reload:compute_package_module_name(Path) of
        {ok, ModuleNameOverride} ->
            beamtalk_repl_compiler:compile_file(
                Source, Path, StdlibMode, ModuleNameOverride, PrebuiltIndexes
            );
        {error, _} = Error ->
            Error
    end.
