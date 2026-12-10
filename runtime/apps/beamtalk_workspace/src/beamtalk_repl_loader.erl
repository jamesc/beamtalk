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
    handle_load/2,
    handle_load/3,
    handle_load_source/3,
    load_class_module/3,
    load_protocol_module/3,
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
    emit_class_def_entries/3
]).
-endif.

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include("beamtalk_repl_loader.hrl").

%%% Public API

-doc "Load a Beamtalk file and register its classes.".
-spec handle_load(string(), beamtalk_repl_state:state()) ->
    {ok, [map()], beamtalk_repl_state:state()} | {error, term(), beamtalk_repl_state:state()}.
handle_load(Path, State) ->
    case filelib:is_file(Path) of
        false ->
            {error, {file_not_found, Path}, State};
        true ->
            case file:read_file(Path) of
                {error, Reason} ->
                    {error, {read_error, Reason}, State};
                {ok, SourceBin} ->
                    Source = binary_to_list(SourceBin),
                    StdlibMode = beamtalk_repl_loader_support:is_stdlib_path(Path),
                    %% ADR 0127 §10a / BT-3593: ambient `protocol_sources`
                    %% context — see `with_ambient_protocol_sources/1`'s doc
                    %% for why a same-file-only `uses:` isn't enough here.
                    Snapshot = beamtalk_repl_loader_protocol:protocol_snapshot(),
                    PrebuiltIndexes = beamtalk_repl_loader_support:with_ambient_protocol_sources(
                        beamtalk_repl_compiler:build_class_indexes(), Snapshot
                    ),
                    case compile_file_named(Source, Path, StdlibMode, PrebuiltIndexes) of
                        %% Protocol definition from file compilation.
                        %% Must be matched before the generic 4-tuple to avoid
                        %% {ok, protocol_definition, Info, Warnings} binding to
                        %% {ok, Binary, ClassNames, ModuleName}.
                        {ok, protocol_definition, ProtocolInfo, _Warnings} ->
                            install_protocol_source(ProtocolInfo, Source, Path, State);
                        {ok, Binary, ClassNames, ModuleName} ->
                            %% BT-5743: a protocol reload may have run since
                            %% the compile read `Snapshot`.
                            beamtalk_repl_loader_protocol:recheck_users(
                                load_compiled_module(
                                    Binary, ClassNames, ModuleName, Source, Path, State
                                ),
                                ClassNames,
                                Snapshot
                            );
                        {error, Reason} ->
                            {error, Reason, State}
                    end
            end
    end.

-doc """
Load a Beamtalk file with pre-built class indexes.

Like `handle_load/2' but accepts pre-built class indexes to avoid
redundant class registry scans during batch loads (e.g. :load dir).
""".
-spec handle_load(string(), beamtalk_repl_state:state(), map()) ->
    {ok, [map()], beamtalk_repl_state:state()} | {error, term(), beamtalk_repl_state:state()}.
handle_load(Path, State, PrebuiltIndexes) ->
    case filelib:is_file(Path) of
        false ->
            {error, {file_not_found, Path}, State};
        true ->
            case file:read_file(Path) of
                {error, Reason} ->
                    {error, {read_error, Reason}, State};
                {ok, SourceBin} ->
                    Source = binary_to_list(SourceBin),
                    StdlibMode = beamtalk_repl_loader_support:is_stdlib_path(Path),
                    Snapshot = beamtalk_repl_loader_protocol:protocol_snapshot(),
                    FullIndexes = beamtalk_repl_loader_support:with_ambient_protocol_sources(
                        PrebuiltIndexes, Snapshot
                    ),
                    case compile_file_named(Source, Path, StdlibMode, FullIndexes) of
                        %% Protocol definition — must match before generic 4-tuple.
                        {ok, protocol_definition, ProtocolInfo, _Warnings} ->
                            install_protocol_source(ProtocolInfo, Source, Path, State);
                        {ok, Binary, ClassNames, ModuleName} ->
                            %% BT-5743: see handle_load/2.
                            beamtalk_repl_loader_protocol:recheck_users(
                                load_compiled_module(
                                    Binary, ClassNames, ModuleName, Source, Path, State
                                ),
                                ClassNames,
                                Snapshot
                            );
                        {error, Reason} ->
                            {error, Reason, State}
                    end
            end
    end.

-doc "Load Beamtalk source from an inline binary string (no file path).".
-spec handle_load_source(binary(), string(), beamtalk_repl_state:state()) ->
    {ok, [map()], beamtalk_repl_state:state()} | {error, term(), beamtalk_repl_state:state()}.
handle_load_source(SourceBin, Label, State) ->
    Source = binary_to_list(SourceBin),
    Snapshot = beamtalk_repl_loader_protocol:protocol_snapshot(),
    PrebuiltIndexes = beamtalk_repl_loader_support:with_ambient_protocol_sources(
        beamtalk_repl_compiler:build_class_indexes(), Snapshot
    ),
    case beamtalk_repl_compiler:compile_file(Source, Label, false, undefined, PrebuiltIndexes) of
        %% Protocol definition — must match before generic 4-tuple.
        {ok, protocol_definition, ProtocolInfo, _Warnings} ->
            install_protocol_source(ProtocolInfo, Source, undefined, State);
        {ok, Binary, ClassNames, ModuleName} ->
            %% BT-5743: see handle_load/2.
            beamtalk_repl_loader_protocol:recheck_users(
                load_compiled_module(Binary, ClassNames, ModuleName, Source, undefined, State),
                ClassNames,
                Snapshot
            );
        {error, Reason} ->
            {error, Reason, State}
    end.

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
    %% BT-5724: snapshot, install and source write are one edit. BT-5953: it
    %% runs on the edit executor (ADR 0157 A2); the body still takes the
    %% classes' locks, the exclusion against entry points not yet migrated.
    run_load_edit(
        beamtalk_repl_loader_support:class_lock_keys(maps:get(classes, ClassInfo)),
        fun() -> load_class_module_locked(ClassInfo, Expression, State) end,
        fun(Refusal) -> {error, Refusal, State} end
    ).

-spec load_class_module_locked(map(), string(), beamtalk_repl_state:state()) ->
    {ok, term(), no_trailing | {trailing, atom(), binary()}, beamtalk_repl_state:state()}
    | {error, term(), beamtalk_repl_state:state()}.
load_class_module_locked(ClassInfo, Expression, State) ->
    #{binary := Binary, module_name := ClassModName, classes := Classes} = ClassInfo,
    %% ADR 0105 Phase 2: seed the shape-generation store from the
    %% about-to-be-replaced module's CURRENT __beamtalk_meta/0 before this
    %% class-body reload installs — see
    %% beamtalk_workspace_shape_store's moduledoc "Two-phase capture" for why
    %% this must run before code:load_binary, not after.
    beamtalk_repl_loader_recheck:prime_shape_capture(Classes),
    %% Snapshot each class's currently-tracked source BEFORE
    %% store_class_sources below overwrites it — see emit_class_def_entries/3's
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
        beamtalk_workspace_install_journal:install(
            with_class_def_log(Step, Classes, Expression, PrevSources),
            fun(Journal) ->
                beamtalk_repl_loader_support:load_class_binary(
                    ClassModName, "", Binary, Classes, Journal
                )
            end
        )
    of
        {ok, _Warnings} ->
            NewState1 = beamtalk_repl_loader_support:maybe_add_loaded_module(ClassModName, State),
            %% Log a pending 'class-def' ChangeLog entry for each
            %% class in this eval that redefined an already-loaded class (the
            %% cockpit `:def` tab's "Compile" action against an *existing*
            %% class). Best-effort: a ChangeLog write must never fail or undo
            %% the in-memory install, which already succeeded above.
            case class_def_log_target(Classes, PrevSources) of
                none -> ok;
                _ -> beamtalk_repl_loader_methods:maybe_autoflush(durable)
            end,
            TrailingInfo = extract_trailing_info(ClassInfo),
            {ok, ClassName, TrailingInfo, NewState1};
        {activation_failed, {error, ActivateError}} ->
            {error, ActivateError, State};
        {load_error, Reason} ->
            ClassAtoms = beamtalk_repl_loader_support:class_name_atoms(Classes),
            case beamtalk_runtime_api:drain_pending_load_errors_by_names(ClassAtoms) of
                [{_ClassName, StructuredError} | _] ->
                    {error, StructuredError, State};
                [] ->
                    {error, {load_error, Reason}, State}
            end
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
                Warnings,
                State
            );
        false ->
            %% BT-5415: one edit of this class at a time, from the stored
            %% source read to the load (see beamtalk_workspace_class_lock).
            beamtalk_repl_loader_support:with_module_classes_locked(
                [ClassNameBin],
                fun() ->
                    reload_class_method_definition(MethodInfo, Warnings, Expression, State)
                end,
                fun(Busy) -> {error, Busy, <<>>, Warnings, State} end
            )
    end.

-spec reload_class_method_definition(
    map(), [beamtalk_repl_protocol:warning()], string(), beamtalk_repl_state:state()
) ->
    {ok, term(), binary(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()}
    | {error, term(), binary(), [beamtalk_repl_protocol:warning()], beamtalk_repl_state:state()}.
reload_class_method_definition(MethodInfo, Warnings, _Expression, State) ->
    #{class_name := ClassNameBin} = MethodInfo,
    ExistingSource = beamtalk_workspace_meta:get_class_source(ClassNameBin),
    case ExistingSource of
        undefined ->
            ErrorMsg =
                <<"Class source not available for ", ClassNameBin/binary,
                    " (source not recorded or workspace metadata unavailable)">>,
            {error, {compile_error, ErrorMsg}, <<>>, Warnings, State};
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
                    {DefaultAuthor, DefaultKind} =
                        beamtalk_refactor_support:current_author_context(),
                    beamtalk_repl_loader_methods:install_method_with_source(
                        ClassNameBin,
                        maps:get(selector, MethodInfo),
                        ?ENTRIES:method_source_binary(MethodInfo),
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
%% `load_class_module/3`. Every caller of this function (`handle_load/2,3`,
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
    %% under the classes' edit locks, so a concurrent method save either runs
    %% before it (and the file wins) or after it (and merges into the file's
    %% source); it never loads an older merged source over the file's.
    %% BT-5953: the edit runs on the edit executor (ADR 0157 A2).
    run_load_edit(
        beamtalk_repl_loader_support:class_lock_keys(ClassNames),
        fun() ->
            load_compiled_module_locked(Binary, ClassNames, ModuleName, Source, SourcePath, State)
        end,
        fun(Refusal) -> {error, Refusal, State} end
    ).

%% One load as one edit of the single writer (ADR 0157 A2, BT-5953): queued
%% behind earlier edits and run in an install job. `Fun` takes the classes'
%% locks (`beamtalk_workspace_install_job:with_classes/2`), the exclusion against
%% the entry points that have not moved to the executor yet. `OnRefused`
%% answers a refusal where nothing ran.
-spec run_load_edit([binary()], fun(() -> T), fun((#beamtalk_error{}) -> T)) -> T.
run_load_edit(Keys, Fun, OnRefused) ->
    Run = fun(_Ctx) -> beamtalk_workspace_install_job:with_classes(Keys, Fun) end,
    case beamtalk_workspace_edit_executor:run(#{keys => Keys}, Run) of
        {ok, Result} -> Result;
        {error, Refusal} -> OnRefused(Refusal)
    end.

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
    LoadPath =
        case SourcePath of
            undefined -> "";
            _ -> SourcePath
        end,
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
    case
        beamtalk_workspace_install_journal:install(Step, fun(Journal) ->
            beamtalk_repl_loader_support:load_class_binary(
                ModuleName, LoadPath, Binary, ClassNames, Journal
            )
        end)
    of
        {ok, _Warnings} ->
            NewState1 = beamtalk_repl_loader_support:maybe_add_loaded_module(ModuleName, State),
            NewState2 = beamtalk_repl_loader_support:track_module_source(
                ModuleName, SourcePath, NewState1
            ),
            {ok, ClassNames, NewState2};
        {activation_failed, {error, ActivateError}} ->
            {error, ActivateError, State};
        {load_error, Reason} ->
            ClassAtoms = beamtalk_repl_loader_support:class_name_atoms(ClassNames),
            case beamtalk_runtime_api:drain_pending_load_errors_by_names(ClassAtoms) of
                [{_ClassName, StructuredError} | _] ->
                    {error, StructuredError, State};
                [] ->
                    {error, {load_error, Reason}, State}
            end
    end.

%% Record a protocol's source and load its module, under the protocol's edit
%% lock (BT-5724), so two loads of one protocol never interleave their source
%% writes and module loads.
-spec install_protocol_source(map(), string(), string() | undefined, beamtalk_repl_state:state()) ->
    {ok, [map()], beamtalk_repl_state:state()} | {error, term(), beamtalk_repl_state:state()}.
install_protocol_source(#{protocols := Protocols} = ProtocolInfo, Source, Path, State) ->
    %% BT-5954: the install is one edit of the single writer (ADR 0157 A2).
    run_load_edit(
        [beamtalk_workspace_edit_executor:key(P) || P <- Protocols],
        fun() ->
            beamtalk_repl_loader_support:track_protocol_source(ProtocolInfo, Source, Path),
            load_protocol_module(ProtocolInfo, Path, State)
        end,
        fun(Refusal) -> {error, Refusal, State} end
    ).

%% Load a protocol module into BEAM, register it, and update REPL state.
%% Used by handle_load/2, handle_load/3, and handle_load_source.
-spec load_protocol_module(map(), string() | undefined, beamtalk_repl_state:state()) ->
    {ok, [map()], beamtalk_repl_state:state()} | {error, term(), beamtalk_repl_state:state()}.
load_protocol_module(ProtocolInfo, Path, State) ->
    #{binary := Binary, module_name := ModuleName, protocols := Protocols} = ProtocolInfo,
    ProtocolClassNames = [
        #{name => binary_to_list(P), superclass => "Object"}
     || P <- Protocols
    ],
    LoadPath =
        case Path of
            undefined -> "";
            _ -> Path
        end,
    %% ADR 0157 A1b: the load and activation are one journaled install (its
    %% protocol source is tracked before it, by `install_protocol_source/4`).
    %% activate_module calls register_class/0 which registers the protocol.
    Step = #{
        module => ModuleName,
        classes => ProtocolClassNames,
        binary => Binary,
        source_path => Path,
        sources => []
    },
    case
        beamtalk_workspace_install_journal:install(Step, fun(_Journal) ->
            case
                beamtalk_repl_loader_support:load_binary_scoped(
                    ModuleName, LoadPath, Binary, ProtocolClassNames
                )
            of
                {module, ModuleName} -> {ok, []};
                {error, _} = LoadError -> LoadError
            end
        end)
    of
        {ok, _Warnings} ->
            NewState1 = beamtalk_repl_loader_support:maybe_add_loaded_module(ModuleName, State),
            NewState2 = beamtalk_repl_loader_support:track_module_source(
                ModuleName, Path, NewState1
            ),
            {ok, ProtocolClassNames, NewState2};
        {activation_failed, {error, ActivateError}} ->
            {error, ActivateError, State};
        {load_error, Reason} ->
            ClassAtoms = beamtalk_repl_loader_support:class_name_atoms(ProtocolClassNames),
            case beamtalk_runtime_api:drain_pending_load_errors_by_names(ClassAtoms) of
                [{_ClassName, StructuredError} | _] ->
                    {error, StructuredError, State};
                [] ->
                    {error, {load_error, Reason}, State}
            end
    end.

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

%% Snapshot each class's currently-tracked source (workspace_meta's
%% `class_sources`) before an inline class-body install overwrites it via
%% `store_class_sources/4`. `undefined` for a class with no prior tracked
%% source — see `emit_class_def_entries/3`'s doc for why that case is
%% excluded from logging.
-spec snapshot_class_def_prev_sources([map()]) -> #{binary() => string() | undefined}.
snapshot_class_def_prev_sources(Classes) ->
    maps:from_list([
        {NameBin, beamtalk_workspace_meta:get_class_source(NameBin)}
     || #{name := Name} <- Classes,
        NameBin <- [beamtalk_repl_loader_support:normalize_class_source_key(Name)]
    ]).

-doc """
Log a pending `'class-def'` ChangeLog entry for each class in `Classes` that
*redefined* an already-loaded class (ADR 0082 extension).

Called from `load_class_module/3` after a successful inline class-body
install — the cockpit `:def` tab's "Compile" action against an *existing*
class routes through here
(`beamtalk_repl_eval:handle_class_definition/6` → `load_class_module/3`), and
previously installed the new class body with no ChangeLog entry at all: the
CHANGES dock stayed at "No pending changes" and `Workspace flush` silently
discarded the edit.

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
at the REPL, not through the tab) would otherwise log one entry per class,
each carrying the *same* whole `Expression` text as its `source` — there is
no per-class slice of a raw multi-class eval to attribute correctly, and
logging the same shared text under N different classes would be misleading
audit history, not a fix. This is the same "out of scope" carve-out as the
brand-new-class case above, not a data-loss concern (see
`add_class_def_flushability/2`'s doc — no `'class-def'` entry is ever
flushed to disk yet regardless).

Returns `true` iff at least one entry was appended, so the caller knows
whether an autoflush pass is worth triggering.
""".
-spec emit_class_def_entries([map()], string(), #{binary() => string() | undefined}) -> boolean().
emit_class_def_entries(Classes, Expression, PrevSources) ->
    case class_def_log_target(Classes, PrevSources) of
        none ->
            false;
        {NameBin, PrevSource} ->
            beamtalk_refactor_support:note_changelog_result(
                ?ENTRIES:emit_class_def_entry(NameBin, Expression, PrevSource)
            ),
            true
    end.

%% The one class an inline install logs a `'class-def'` entry for and its prior
%% source, or `none` (see `emit_class_def_entries/3`'s doc for which installs
%% log nothing). Shared by the entry writer and the journal step.
-spec class_def_log_target([map()], #{binary() => string() | undefined}) ->
    none | {binary(), string()}.
class_def_log_target([#{name := Name}], PrevSources) ->
    NameBin = beamtalk_repl_loader_support:normalize_class_source_key(Name),
    case maps:get(NameBin, PrevSources, undefined) of
        undefined -> none;
        PrevSource -> {NameBin, PrevSource}
    end;
class_def_log_target(_MultipleOrNoClasses, _PrevSources) ->
    none.

%% The journal step's ChangeLog entry for an inline class install: the entry
%% `emit_class_def_entries/3` writes, found again by class and kind.
-spec with_class_def_log(map(), [map()], string(), #{binary() => string() | undefined}) -> map().
with_class_def_log(Step, Classes, Expression, PrevSources) ->
    case class_def_log_target(Classes, PrevSources) of
        none ->
            Step;
        {NameBin, _PrevSource} ->
            Step#{
                log => #{
                    emit => fun() ->
                        _ = emit_class_def_entries(Classes, Expression, PrevSources),
                        ok
                    end,
                    class => NameBin,
                    kind => 'class-def'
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
