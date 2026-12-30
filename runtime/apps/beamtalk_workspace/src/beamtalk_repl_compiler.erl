%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_compiler).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Beamtalk compilation pipeline for the REPL

Handles Beamtalk source → Core Erlang → BEAM bytecode compilation,
including expression compilation, file compilation, and codegen display.
Uses the beamtalk_compiler OTP application (ADR 0022) exclusively.
""".

%% The session variable a statement assigns. Tagged, because any atom can be a
%% variable's name: `none := 3' must not read as "assigns nothing" (BT-6947).
-type assignment() :: {var, atom()} | none.
-type expression_info() :: #{
    assigned_var := assignment(),
    step_assignments := [assignment()],
    step_classes := [binary() | none]
}.
-export_type([assignment/0, expression_info/0]).

-export([
    compile_expression/3,
    compile_expression/4,
    compile_expression_no_registration/3,
    compile_expression_trace/3,
    compile_expression_trace/4,
    compile_file/4,
    compile_file/5,
    ask_for_file/5,
    compile_class_file/3,
    compile_for_codegen/3,
    compile_file_for_codegen/2,
    compile_method_reload/3,
    known_vars/1,
    known_vars/2,
    build_class_superclass_index/0,
    build_class_module_index/0,
    build_class_indexes/0,
    without_start/1,
    with_image_context/1
]).

%% Exported for testing (only in test builds)
-ifdef(TEST).
-export([
    compile_expression_via_port/3,
    compile_expression_via_port/4,
    compile_file_via_port/4,
    compile_file_via_port/5,
    assemble_class_result/5,
    compile_trailing_expressions/2,
    compile_standard_expression/3,
    compile_file_core/5,
    format_core_error/1,
    type_alias_definition_result/1
]).

%% Exported for tests only (BT-4903): no production caller.
-export([
    apply_module_name_override/2,
    apply_source_path/2,
    format_formatted_diagnostics/1,
    is_internal_key/1
]).
-endif.

%%% Public API

-doc "Compile a Beamtalk expression to bytecode.".
-spec compile_expression(string(), atom(), map()) ->
    {ok, binary(), expression_info(), [beamtalk_repl_protocol:warning()]}
    | {ok, class_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {ok, method_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {ok, protocol_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {ok, type_alias_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {error, term()}.
compile_expression(Expression, ModuleName, Bindings) ->
    compile_expression_via_port(Expression, ModuleName, Bindings).

-doc """
Compile a Beamtalk expression to bytecode, with earlier-turn type aliases.

`KnownTypeAliasSources' (ADR 0108 Phase 8) is the reparseable
`type Name = <expansion>' list from `beamtalk_repl_state:known_type_alias_sources/1'
— aliases declared in earlier turns of the same REPL session, forwarded so
`::' annotations in `Expression' resolve names this session already knows.
""".
-spec compile_expression(string(), atom(), map(), [binary()]) ->
    {ok, binary(), expression_info(), [beamtalk_repl_protocol:warning()]}
    | {ok, class_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {ok, method_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {ok, protocol_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {ok, type_alias_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {error, term()}.
compile_expression(Expression, ModuleName, Bindings, KnownTypeAliasSources) ->
    compile_expression_via_port(Expression, ModuleName, Bindings, KnownTypeAliasSources).

-doc """
Compile a Beamtalk expression the same way `compile_expression/3` does, but
without the `beamtalk_alias_xref` registration (or the bytecode compile that
triggers it) `compile_class_definition_result/2`/
`compile_protocol_definition_result/3` normally perform for a
`class_definition`/`protocol_definition` result.

CONTRACT WARNING: the `class_definition`/`method_definition`/
`protocol_definition`/`type_alias_definition` payload maps and warnings
lists returned here are always empty (`#{}`/`[]`), never the real compiled
payload. That is safe ONLY because the current, sole caller —
`beamtalk_repl_eval:eval_with_self/2` (`evaluate:`) — always rejects those
four result shapes outright and never inspects the payload; skipping
alias_xref registration and the bytecode compile that would normally
populate them is pure side-effect avoidance for a result about to be
discarded. Do NOT reuse this function for a new caller that reads the
payload of a definition-shaped result — call `compile_expression/3,4`
instead, or extend this function's registration behaviour first.

This function is NOT alias-unaware: `CompileOpts` below never sets
`known_type_aliases`, so `::` annotations in the expression still resolve
via `beamtalk_compiler_server`'s ambient-alias `maps:merge` backstop
— the same one `compile_expression/3,4` relies on when its own
caller omits `known_type_aliases`. Skipping registration only skips the
`beamtalk_alias_xref` write and bytecode compile for definition-shaped
results; it does not skip alias *resolution* for the expression itself.
""".
-spec compile_expression_no_registration(string(), atom(), map()) ->
    {ok, binary(), expression_info(), [beamtalk_repl_protocol:warning()]}
    | {ok, class_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {ok, method_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {ok, protocol_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {ok, type_alias_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {error, term()}.
compile_expression_no_registration(Expression, ModuleName, Bindings) ->
    SourceBin = list_to_binary(Expression),
    ModNameBin = atom_to_binary(ModuleName, utf8),
    KnownVars = known_vars(SourceBin, Bindings),
    CompileOpts = with_image_context(add_class_indexes(#{})),
    wrap_compiler_errors(
        fun() ->
            case
                beamtalk_compiler:compile_expression(SourceBin, ModNameBin, KnownVars, CompileOpts)
            of
                {ok, class_definition, _ClassInfo} ->
                    {ok, class_definition, #{}, []};
                {ok, method_definition, _MethodInfo} ->
                    {ok, method_definition, #{}, []};
                {ok, protocol_definition, _ProtocolInfo} ->
                    {ok, protocol_definition, #{}, []};
                {ok, type_alias_definition, _AliasInfo} ->
                    {ok, type_alias_definition, #{}, []};
                {ok, CoreErlang, Warnings, ExprInfo} ->
                    compile_standard_expression(CoreErlang, Warnings, ExprInfo);
                {error, Diagnostics} ->
                    {error, Diagnostics}
            end
        end,
        direct
    ).

-doc """
Compile a Beamtalk expression in trace mode.

Like `compile_expression/3' but the generated module's `eval/1' returns
`{[{<<"src0">>, Val0}, ...], FinalState}' — one step per top-level statement.
A definition is handled exactly as `compile_expression/3' handles it: a class or
protocol is compiled to bytecode and its alias xref edges are registered. The
info carries the same keys as a plain compile's (`expression_info()`).
""".
-spec compile_expression_trace(string(), atom(), map()) ->
    {ok, binary(), expression_info(), [beamtalk_repl_protocol:warning()]}
    | {ok, class_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {ok, method_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {ok, protocol_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {ok, type_alias_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {error, term()}.
compile_expression_trace(Expression, ModuleName, Bindings) ->
    compile_expression_trace(Expression, ModuleName, Bindings, []).

-doc """
Compile a Beamtalk expression in trace mode, with earlier-turn type aliases.

One path with `compile_expression/4' (BT-5790): the same request, and the same
handling of class, method, protocol and type alias definitions, which answer
exactly as for a plain compile. Only a plain expression's module differs: its
`eval/1' returns one step per top-level statement. Its info has the same keys
as a plain compile's: `step_assignments' and `step_classes' per statement, and
`assigned_var' always `none'.
""".
-spec compile_expression_trace(string(), atom(), map(), [binary()]) ->
    {ok, binary(), expression_info(), [beamtalk_repl_protocol:warning()]}
    | {ok, class_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {ok, method_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {ok, protocol_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {ok, type_alias_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {error, term()}.
compile_expression_trace(Expression, ModuleName, Bindings, KnownTypeAliasSources) ->
    compile_expression_via_port(trace, Expression, ModuleName, Bindings, KnownTypeAliasSources).

-doc "Compile a Beamtalk file to bytecode.".
-spec compile_file(string(), string(), boolean(), binary() | undefined) ->
    {ok, binary(), [#{name := string(), superclass := string()}], atom()}
    | {ok, protocol_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {error, term()}.
compile_file(Source, Path, StdlibMode, ModuleNameOverride) ->
    compile_file_via_port(Source, Path, StdlibMode, ModuleNameOverride).

-doc """
Compile a Beamtalk file to bytecode with pre-built class indexes.

Like `compile_file/4' but accepts pre-built class indexes to avoid
redundant class registry scans during batch loads.
""".
-spec compile_file(string(), string(), boolean(), binary() | undefined, map()) ->
    {ok, binary(), [#{name := string(), superclass := string()}], atom()}
    | {ok, protocol_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {error, term()}.
compile_file(Source, Path, StdlibMode, ModuleNameOverride, PrebuiltIndexes) ->
    compile_file_via_port(Source, Path, StdlibMode, ModuleNameOverride, PrebuiltIndexes).

-doc """
`compile_file/4` for a source that defines classes, with the compiler's warnings.
""".
-spec compile_class_file(string(), string(), binary() | undefined) ->
    {ok, binary(), [#{name := string(), superclass := string()}], atom(), [
        beamtalk_repl_protocol:warning()
    ]}
    | {ok, protocol_definition, map(), [beamtalk_repl_protocol:warning()]}
    | {error, term()}.
compile_class_file(Source, Path, ModuleNameOverride) ->
    compile_file_with_warnings(Source, Path, false, ModuleNameOverride, use_runtime_indexes).

-doc """
Compile a Beamtalk expression and return Core Erlang source (for show-codegen).
Does NOT compile to bytecode.
""".
-spec compile_for_codegen(binary(), binary(), [binary()]) ->
    {ok, binary(), [beamtalk_repl_protocol:warning()]} | {error, term()}.
compile_for_codegen(SourceBin, ModNameBin, KnownVars) ->
    wrap_compiler_errors(
        fun() ->
            Options = with_image_context(#{}),
            case beamtalk_compiler:compile_expression(SourceBin, ModNameBin, KnownVars, Options) of
                {ok, class_definition, ClassInfo} ->
                    #{core_erlang := CoreErlang, warnings := Warnings} = ClassInfo,
                    {ok, CoreErlang, Warnings};
                {ok, method_definition, _MethodInfo} ->
                    {error,
                        {compile_error,
                            <<"show-codegen does not support standalone method definitions">>}};
                %% Protocol definitions have no Core Erlang to show.
                {ok, protocol_definition, _ProtocolInfo} ->
                    {error,
                        {compile_error, <<"show-codegen does not support protocol definitions">>}};
                {ok, CoreErlang, Warnings, _ExprInfo} ->
                    {ok, CoreErlang, Warnings};
                {error, Diagnostics} ->
                    {error, {compile_error, format_formatted_diagnostics(Diagnostics)}}
            end
        end,
        wrapped
    ).

-doc """
Compile a Beamtalk source file and return Core Erlang source (for show-codegen).
Does NOT compile to bytecode. Used when inspecting codegen for a loaded class.
""".
-spec compile_file_for_codegen(binary(), string() | undefined) ->
    {ok, binary(), [beamtalk_repl_protocol:warning()]} | {error, term()}.
compile_file_for_codegen(SourceBin, Path) ->
    Options0 = #{},
    Options1 = apply_source_path(Options0, Path),
    Options = with_image_context(add_class_indexes(Options1)),
    wrap_compiler_errors(
        fun() ->
            case beamtalk_compiler:compile(SourceBin, Options) of
                {ok, #{core_erlang := CoreErlang} = CR} ->
                    Warnings = maps:get(warnings, CR, []),
                    {ok, CoreErlang, Warnings};
                {error, Diagnostics} ->
                    {error, {compile_error, format_formatted_diagnostics(Diagnostics)}}
            end
        end,
        wrapped
    ).

-doc """
Format a list of diagnostics as a human-readable binary string.
Handles both structured diagnostic maps and plain binaries (legacy).
""".
-spec format_formatted_diagnostics(list()) -> binary().
format_formatted_diagnostics([]) ->
    <<"Compilation failed">>;
format_formatted_diagnostics(FormattedList) ->
    Messages = [format_diagnostic_text(D) || D <- FormattedList],
    iolist_to_binary(lists:join(<<"\n">>, Messages)).

-doc "Format a single diagnostic for human-readable display.".
-spec format_diagnostic_text(term()) -> binary().
format_diagnostic_text(D) ->
    #{message := Msg} = Norm = beamtalk_repl_errors:normalize_diagnostic(D),
    LinePrefix =
        case maps:find(line, Norm) of
            {ok, Line} -> [<<"Line ">>, integer_to_binary(Line), <<": ">>];
            error -> []
        end,
    HintSuffix =
        case maps:find(hint, Norm) of
            {ok, Hint} -> [<<"\nHint: ">>, Hint];
            error -> []
        end,
    iolist_to_binary([LinePrefix, Msg, HintSuffix]).

-doc """
Build the `KnownVars' list passed to the compiler port for a REPL eval.

This is the set of names the structural validator must treat as already
defined so it does not flag them as unresolved classes / undefined variables.
It must mirror what the runtime name resolver
(`beamtalk_workspace_interface_primitives:resolve_name/2') can resolve as a
free identifier: user variable bindings — session locals plus `bind:as:'
globals, both already present as atom keys in `Bindings' (internal
`__'-prefixed keys excluded).

There are no workspace singleton binding names since ADR 0129: `Transcript',
`Workspace' and `Beamtalk' are class-side facade classes, which the compiler
already knows via the class hierarchy.

Class names (`Counter', `Integer', …) are not added here; the compiler already
knows them via the class hierarchy.
""".
-spec known_vars(map()) -> [binary()].
known_vars(Bindings) ->
    lists:usort([
        atom_to_binary(K, utf8)
     || K <- maps:keys(Bindings),
        is_atom(K),
        not is_internal_key(K)
    ]).

-doc """
`known_vars/1` for one source text: also the names in it that the IDE lends to its
agent (`beamtalk_workspace_lent_names`). They are in no list of names.
""".
-spec known_vars(binary(), map()) -> [binary()].
known_vars(SourceBin, Bindings) ->
    lists:usort(known_vars(Bindings) ++ beamtalk_workspace_lent_names:mentioned(SourceBin)).

-doc "Check if a binding key is internal (not a user variable).".
-spec is_internal_key(atom()) -> boolean().
is_internal_key(Key) when is_atom(Key) ->
    case atom_to_list(Key) of
        "__" ++ _ -> true;
        _ -> false
    end.

-doc """
Build a class→superclass index from the Beamtalk class hierarchy ETS table.

Used when compiling new source via the REPL to inform the compiler
which already-loaded classes are value objects vs actors.

The old name of a renamed class is in it as a subclass of the class. A file that was not
written since the rename still names it, and the registration gives such a subclass the renamed
class, so it must be compiled as the same kind of class.
""".
-spec build_class_superclass_index() -> #{binary() => binary()}.
build_class_superclass_index() ->
    FoldFun = fun
        ({_Class, none}, Acc) ->
            Acc;
        ({Class, Superclass}, Acc) when is_atom(Class), is_atom(Superclass) ->
            Acc#{atom_to_binary(Class, utf8) => atom_to_binary(Superclass, utf8)};
        (_, Acc) ->
            Acc
    end,
    Renamed = lists:foldl(FoldFun, #{}, beamtalk_runtime_api:renamed_class_names()),
    beamtalk_runtime_api:hierarchy_foldl(FoldFun, Renamed).

-doc """
Build a class→module index from all registered class gen-servers.

When a class lives in a subdirectory (e.g. src/singleton/app_logger.bt), the
Rust compiler's registry-miss fallback (ADR 0119's
`CoreErlangGenerator::own_package_id`, replacing the deleted
`user_package_prefix`) has no path info to recover the subdirectory segment
from. By passing a full class→module map, compiled_module_name/2 resolves
through the registry instead and uses the correct module name (e.g.
bt@gang_of_four@singleton@app_logger) instead of guessing bt@gang_of_four@app_logger.
""".
-spec build_class_module_index() -> #{binary() => binary()}.
build_class_module_index() ->
    ClassNames =
        try
            beamtalk_runtime_api:all_class_names()
        catch
            _:_ -> []
        end,
    lists:foldl(
        fun(ClassName, Acc) ->
            try
                ModuleName = beamtalk_runtime_api:module_name(ClassName),
                case {ClassName, ModuleName} of
                    {CN, MN} when is_atom(CN), is_atom(MN) ->
                        Acc#{atom_to_binary(CN, utf8) => atom_to_binary(MN, utf8)};
                    _ ->
                        Acc
                end
            catch
                _:_ -> Acc
            end
        end,
        #{},
        ClassNames
    ).

-doc """
Build both class indexes as a single options map.

Returns a map suitable for merging into compile options, containing
`class_superclass_index' and/or `class_module_index' keys when non-empty.
Intended to be built once before a batch of compilations. `compile_started' is the time they
are from (`beamtalk_class_heritage:stamp/0`); the compiled classes carry it to their install.
""".
-spec build_class_indexes() -> map().
build_class_indexes() ->
    add_class_indexes(#{}).

%% `Classes`, compiled with `Options`, with the time that these are from.
-spec with_start([map()], map()) -> [map()].
with_start(Classes, #{compile_started := Started}) ->
    [Class#{compile_started => Started} || Class <- Classes];
with_start(Classes, _Options) ->
    Classes.

-doc "`Classes` for the reply of a load, which does not say when they were compiled.".
-spec without_start([map()]) -> [map()].
without_start(Classes) ->
    [maps:remove(compile_started, Class) || Class <- Classes].

-doc """
Compile options with what the live image knows and the compiler does not: the text
and path of each protocol, for a class that `uses:` one of another file, and the
root of the workspace's project, whose Erlang modules are on the code path (BT-6925).

The one place this is put together (BT-6924). Each compile and check in this
module calls it at the time of the compile, as does whoever calls
`beamtalk_compiler` directly; so a batch load, which builds its class indexes
once, sees a protocol that an earlier file of the batch loaded. A key that
`Options` has already wins: a protocol reload passes the text it is about to
install.

The compiler server adds the classes, protocol signatures and session aliases
itself, and the compiler port the aliases, FFI specs and diagnostics settings of
the file's project (from `source_path`).
""".
-spec with_image_context(map()) -> map().
with_image_context(Options) ->
    WithProtocols = beamtalk_repl_loader_support:with_ambient_protocol_sources(Options),
    case beamtalk_repl_paths:project_root() of
        {ok, Root} -> maps:merge(#{project_root => Root}, WithProtocols);
        {error, _} -> WithProtocols
    end.

-doc """
Structured single-method compile + Core Erlang for the live-image write-surface.

The one install path for a live method (REPL `Class >> sel => ...`, `compile:source:`,
MCP `save_method`, IDE save): `MethodSource' is the BARE method body, parsed
standalone (comments and all) and merged into `ClassSource''s class by the
backend. Returns a map with the compiled `binary', `module_name' (atom),
`classes', the recovered `selector', `is_class_method', the canonical
`method_source' (byte-stable round-trip), and `warnings'.

Wrapped in `wrap_compiler_errors' so a
compiler crash becomes `{error, {compile_error, Msg}}'.
""".
-spec compile_method_reload(binary(), binary(), map()) -> {ok, map()} | {error, term()}.
compile_method_reload(ClassSource, MethodSource, Options) ->
    FullOptions = with_image_context(Options),
    wrap_compiler_errors(
        fun() ->
            case beamtalk_compiler:compile_method(ClassSource, MethodSource, FullOptions) of
                {ok, #{core_erlang := CoreErlang, module_name := ModNameBin} = CR} ->
                    % elp:fixme W0023 intentional atom creation
                    ModName = binary_to_atom(ModNameBin, utf8),
                    case beamtalk_compiler:compile_core_erlang(CoreErlang) of
                        {ok, _CompiledMod, Binary} ->
                            Classes = maps:get(classes, CR, []),
                            %% ADR 0108 hot-reload re-check trigger.
                            %% `additive`: `ClassSource`
                            %% here is the class's own reconstructed source —
                            %% `beamtalk_workspace_meta:get_class_source/1` is
                            %% keyed by class name and stores only that
                            %% class's subclass-definition text, not the
                            %% originating file's other top-level
                            %% declarations. A `type Name = ...` alias
                            %% declared as a *sibling* of this class in the
                            %% same source file (the exact `stdlib/src/ets.bt`
                            %% shape also seen in the other REPL-inline
                            %% paths) is therefore just as invisible to this
                            %% compile as it is to `compile_class_definition_result/2`
                            %% — `replace` here would silently clobber a real
                            %% edge a prior `:load` registered.
                            ReferencedAliases = maps:get(referenced_aliases, CR, []),
                            register_alias_xref_for_classes(Classes, ReferencedAliases, additive),
                            {ok, #{
                                binary => Binary,
                                module_name => ModName,
                                classes => with_start(Classes, Options),
                                selector => maps:get(selector, CR),
                                is_class_method => maps:get(is_class_method, CR, false),
                                method_source => maps:get(method_source, CR),
                                kept_as_typed => maps:get(kept_as_typed, CR, false),
                                merged_class_source => maps:get(merged_class_source, CR),
                                %% ADR 0105 Phase 1: declared signature,
                                %% forwarded so the signature-generation store can
                                %% capture it before the patch installs.
                                return_type => maps:get(return_type, CR, <<"Dynamic">>),
                                param_types => maps:get(param_types, CR, []),
                                warnings => maps:get(warnings, CR, [])
                            }};
                        {error, Reason} ->
                            {error, {compile_error, format_core_error(Reason)}}
                    end;
                {error, Diagnostics} ->
                    {error, {compile_error, format_formatted_diagnostics(Diagnostics)}}
            end
        end,
        wrapped
    ).

%%% Internal functions

-doc """
The REPL's result for a `type` declaration (ADR 0108 Phase 8): the port's
alias map with its `warnings` split out. Every other key the port sends is
kept, `params` (ADR 0164) among them: the session alias table replays each
declaration to later turns and to the compiler server's ambient cache with
its parameter list, and a whitelist here once dropped it, turning
`type Opt(T) = T | Nil` into `type Opt = T | Nil` for every later compile.
""".
-spec type_alias_definition_result(map()) ->
    {ok, type_alias_definition, map(), [beamtalk_repl_protocol:warning()]}.
type_alias_definition_result(AliasInfo) ->
    {ok, type_alias_definition, maps:remove(warnings, AliasInfo),
        maps:get(warnings, AliasInfo, [])}.

%% Compile expression via beamtalk_compiler OTP app (port backend).
compile_expression_via_port(Expression, ModuleName, Bindings) ->
    compile_expression_via_port(Expression, ModuleName, Bindings, []).

%% Compile expression via beamtalk_compiler OTP app (port backend), forwarding
%% earlier-turn type aliases (ADR 0108 Phase 8).
compile_expression_via_port(Expression, ModuleName, Bindings, KnownTypeAliasSources) ->
    compile_expression_via_port(plain, Expression, ModuleName, Bindings, KnownTypeAliasSources).

%% `Mode' picks the port command; everything else — options, and the handling
%% of every definition shape — is shared, so traced and plain compiles cannot
%% drift (BT-5790).
compile_expression_via_port(Mode, Expression, ModuleName, Bindings, KnownTypeAliasSources) ->
    SourceBin = list_to_binary(Expression),
    ModNameBin = atom_to_binary(ModuleName, utf8),
    KnownVars = known_vars(SourceBin, Bindings),
    CompileOpts0 = with_image_context(add_class_indexes(#{})),
    CompileOpts =
        case KnownTypeAliasSources of
            [] -> CompileOpts0;
            _ -> CompileOpts0#{known_type_aliases => KnownTypeAliasSources}
        end,
    wrap_compiler_errors(
        fun() ->
            Compile = fun(Opts) ->
                compile_expression_command(Mode, SourceBin, ModNameBin, KnownVars, Opts)
            end,
            case compile_in_own_module(Compile, CompileOpts, [], undefined) of
                {ok, class_definition, #{classes := Classes} = ClassInfo} ->
                    compile_class_definition_result(
                        ClassInfo#{classes := with_start(Classes, CompileOpts)}, ModuleName
                    );
                {ok, method_definition, MethodInfo} ->
                    Warnings = maps:get(warnings, MethodInfo, []),
                    %% ADR 0105 Phase 1: return_type/param_types ride
                    %% along so the signature-generation store can capture the
                    %% declared signature before the patch installs.
                    {ok, method_definition,
                        maps:with(
                            [
                                class_name,
                                selector,
                                is_class_method,
                                method_source,
                                commented_method_source,
                                header_warnings,
                                return_type,
                                param_types
                            ],
                            MethodInfo
                        ),
                        Warnings};
                %% Protocol definition — compile Core Erlang to BEAM.
                %% `additive`: this is the REPL-inline path, which
                %% may be missing file-local alias context.
                {ok, protocol_definition, ProtocolInfo} ->
                    compile_protocol_definition_result(ProtocolInfo, additive, none);
                %% ADR 0108 Phase 8: type alias definition — no
                %% Core Erlang/bytecode step (aliases erase entirely).
                {ok, type_alias_definition, AliasInfo} ->
                    type_alias_definition_result(AliasInfo);
                {ok, CoreErlang, Warnings, ExprInfo} ->
                    compile_standard_expression(CoreErlang, Warnings, ExprInfo);
                {error, Diagnostics} ->
                    %% Return structured diagnostics (maps with message/line/hint)
                    %% so callers can surface line numbers and hints to MCP clients.
                    {error, Diagnostics}
            end
        end,
        direct
    ).

compile_expression_command(plain, SourceBin, ModNameBin, KnownVars, CompileOpts) ->
    beamtalk_compiler:compile_expression(SourceBin, ModNameBin, KnownVars, CompileOpts);
compile_expression_command(trace, SourceBin, ModNameBin, KnownVars, CompileOpts) ->
    beamtalk_compiler:compile_expression_trace(SourceBin, ModNameBin, KnownVars, CompileOpts).

-doc """
Compile a protocol definition result to BEAM bytecode.

ADR 0108 hot-reload re-check trigger: also registers `ProtocolInfo`'s
`referenced_aliases` into `beamtalk_alias_xref`
for the compiled protocols — see `register_alias_xref_for_protocols/3`'s doc.

## History: why this used to be split into two functions

This function is shared by *two* callers: `compile_file_via_port/5` (a real
file compile) and `compile_expression_via_port/4` (a REPL-typed `Protocol
define: ...`). Before this, only the file-compile path's
`referenced_aliases` was the compiler-port's genuinely-computed set — the
REPL-inline path's was hardcoded `[]` (the Rust side didn't compute one for
that path yet), so registering unconditionally here would have let a
REPL-inline recompile of an already-`:load`ed protocol silently *clobber*
the real edge with `[]` (`beamtalk_alias_xref:register_class/2` is
whole-set replacement, not a delta — see its own doc). Registration used to
live only in a `compile_protocol_definition_result_for_file/1` wrapper the
file-compile path alone called.

A later change made the compiler port compute a genuine `referenced_aliases` set
for the REPL-inline path too (mirroring `compile_class_definition_result/2`,
classes' REPL-inline equivalent, which registers directly for the same
reason), so both callers now carry trustworthy data for *aliases declared in
the REPL session*.

## File-local aliases: the `Mode` parameter

"Trustworthy" above does not extend to an alias declared inside the SAME
file as the protocol/class (e.g. `stdlib/src/ets.bt`'s `type EtsTableType =
...` alongside `Ets`'s own method signatures) — a REPL-inline redefinition
of that protocol/class has no way to see a file-local alias it didn't also
declare in-session, so its `referenced_aliases` silently omits it, and an
unconditional whole-set-replace registration would clobber whatever a prior
`:load` of that file registered. `Mode` disambiguates this function's two
callers again (mirroring the earlier split, but for registration
semantics rather than whether to register at all): `compile_file_via_port/5`
passes `replace` (a file compile always has the complete picture for its own
file, so `beamtalk_alias_xref:register_class/2`'s whole-set-replace stays
correct and is still the only way to ever retire a stale edge);
`compile_expression_via_port/4` passes `additive`
(`beamtalk_alias_xref:register_class_additive/2` — see that function's doc
for why never removing an edge is the safe default for a REPL-inline compile
that might be missing file-local context).
""".
-spec compile_protocol_definition_result(
    map(), replace | additive, beamtalk_workspace_compile_first:compiled() | none
) ->
    {ok, protocol_definition, map(), [beamtalk_repl_protocol:warning()]} | {error, binary()}.
compile_protocol_definition_result(ProtocolInfo, Mode, First) ->
    #{
        core_erlang := CoreErlang,
        module_name := ModuleNameBin,
        protocols := Protocols,
        warnings := Warnings
    } = ProtocolInfo,
    % elp:fixme W0023 intentional atom creation
    ModuleName = binary_to_atom(ModuleNameBin, utf8),
    case compile_core_erlang(CoreErlang, First) of
        {ok, _CompiledMod, Binary} ->
            ReferencedAliases = maps:get(referenced_aliases, ProtocolInfo, []),
            register_alias_xref_for_protocols(Protocols, ReferencedAliases, Mode),
            {ok, protocol_definition,
                #{
                    binary => Binary,
                    module_name => ModuleName,
                    protocols => Protocols
                },
                Warnings};
        {error, Reason} ->
            ErrMsg = beamtalk_error:format_text("Failed to compile protocol module ~ts: ~tp", [
                ModuleNameBin, Reason
            ]),
            {error, ErrMsg}
    end.

-doc """
Compile a class definition result including optional trailing expressions.

ADR 0108 hot-reload re-check trigger: also
registers `ClassInfo`'s `referenced_aliases` into `beamtalk_alias_xref` for
every class this REPL-inline definition installs — see
`register_alias_xref_for_classes/3`'s doc for why the same flat set is
registered against every class in a multi-class source. Previously this
never registered anything (only the file-compile path's `compile_file_core/5`
did) because the compiler port hardcoded an empty `referenced_aliases` set
for REPL-inline class definitions; now that the port computes a genuine set
for aliases declared in the REPL session, registering here is as
safe as `compile_file_core/5` doing it for the file-compile path for aliases
declared *at the REPL* — but this function is exclusively the REPL-inline
call site (unlike `compile_protocol_definition_result/3`, `compile_file_core/5`
handles classes for the file-compile path directly), so it always registers
`additive`: a class whose alias reference was declared *inside the
same file* the class originally came from, not in the REPL session, is
invisible to this compile's `referenced_aliases`, and an unconditional
whole-set-replace registration would silently clobber a real edge a prior
`:load` registered. See `beamtalk_alias_xref:register_class_additive/2`'s doc.
""".
-spec compile_class_definition_result(map(), atom()) ->
    {ok, class_definition, map(), [beamtalk_repl_protocol:warning()]} | {error, binary()}.
compile_class_definition_result(ClassInfo, ModuleName) ->
    #{
        core_erlang := CoreErlang,
        module_name := ClassModNameBin,
        classes := Classes,
        warnings := Warnings
    } = ClassInfo,
    % elp:fixme W0023 intentional atom creation
    ClassModName = binary_to_atom(ClassModNameBin, utf8),
    case beamtalk_compiler:compile_core_erlang(CoreErlang) of
        {ok, _CompiledMod, Binary} ->
            ReferencedAliases = maps:get(referenced_aliases, ClassInfo, []),
            register_alias_xref_for_classes(Classes, ReferencedAliases, additive),
            TrailingResult = compile_trailing_expressions(ClassInfo, ModuleName),
            assemble_class_result(Binary, ClassModName, Classes, Warnings, TrailingResult);
        {error, Reason} ->
            {error, format_core_error(Reason)}
    end.

%% Compile trailing expressions attached to a class definition.
-spec compile_trailing_expressions(map(), atom()) ->
    {ok, binary(), atom(), expression_info()} | {error, binary()} | none.
compile_trailing_expressions(ClassInfo, ModuleName) ->
    % elp:fixme W0032 maps:find with complex branch logic
    case maps:find(trailing_core_erlang, ClassInfo) of
        {ok, TrailingCoreErlang} ->
            case beamtalk_compiler:compile_core_erlang(TrailingCoreErlang) of
                {ok, _TCompiledMod, TBinary} ->
                    TrailingInfo = maps:get(
                        trailing_expression_info,
                        ClassInfo,
                        #{assigned_var => none, step_assignments => [], step_classes => []}
                    ),
                    {ok, TBinary, ModuleName, decode_expression_info(TrailingInfo)};
                {error, Reason} ->
                    {error, format_core_error(Reason)}
            end;
        error ->
            none
    end.

%% Assemble the final class definition result map.
-spec assemble_class_result(binary(), atom(), list(), [beamtalk_repl_protocol:warning()], term()) ->
    {ok, class_definition, map(), [beamtalk_repl_protocol:warning()]} | {error, binary()}.
assemble_class_result(_Binary, _ClassModName, _Classes, _Warnings, {error, Msg}) ->
    {error, Msg};
assemble_class_result(Binary, ClassModName, Classes, Warnings, TrailingResult) ->
    BaseInfo = #{binary => Binary, module_name => ClassModName, classes => Classes},
    ClassInfo2 =
        case TrailingResult of
            {ok, TrailingBinary, TrailingModName, TrailingInfo} ->
                BaseInfo#{
                    trailing_binary => TrailingBinary,
                    trailing_module_name => TrailingModName,
                    trailing_expression_info => TrailingInfo
                };
            none ->
                BaseInfo
        end,
    {ok, class_definition, ClassInfo2, Warnings}.

%% Compile a standard (non-class, non-method) expression.
%%
%% The third element is what the compiler learned about the statements
%% (BT-4911): the session variable `compile_expression' assigns, or one entry
%% per `compile_expression_trace' step. The workspace never re-parses the source
%% to find it.
-spec compile_standard_expression(
    binary(),
    [beamtalk_repl_protocol:warning()],
    beamtalk_compiler_port:expression_info()
) ->
    {ok, binary(), expression_info(), [beamtalk_repl_protocol:warning()]} | {error, binary()}.
compile_standard_expression(CoreErlang, Warnings, ExprInfo) ->
    case beamtalk_compiler:compile_core_erlang(CoreErlang) of
        {ok, _CompiledMod, Binary} ->
            {ok, Binary, decode_expression_info(ExprInfo), Warnings};
        {error, Reason} ->
            {error, format_core_error(Reason)}
    end.

%% The compiler names variables as binaries; the workspace binds them by atom.
-spec decode_expression_info(beamtalk_compiler_port:expression_info()) -> expression_info().
decode_expression_info(#{
    assigned_var := Name, step_assignments := Names, step_classes := Classes
}) ->
    #{
        assigned_var => binding_name(Name),
        step_assignments => [binding_name(N) || N <- Names],
        step_classes => Classes
    }.

-spec binding_name(binary() | none) -> assignment().
binding_name(none) ->
    none;
binding_name(Name) when is_binary(Name) ->
    % elp:fixme W0023 intentional atom creation
    {var, binary_to_atom(Name, utf8)}.

%% Compile file via beamtalk_compiler OTP app (port backend).
compile_file_via_port(Source, Path, StdlibMode, ModuleNameOverride) ->
    compile_file_via_port(Source, Path, StdlibMode, ModuleNameOverride, use_runtime_indexes).

%% Compile file via beamtalk_compiler with pre-built class indexes.
%% Pass `use_runtime_indexes` to derive indexes from the runtime registry.
%% With `report_warnings => true` among them, the compiler's warnings go to whoever
%% collects this process's (`beamtalk_refactor_support:collect_changelog_warnings/1`):
%% the file is compiled because it was asked for, not as part of another change.
compile_file_via_port(Source, Path, StdlibMode, ModuleNameOverride, Indexes) ->
    {Report, PrebuiltIndexes} =
        case Indexes of
            #{report_warnings := R} -> {R, maps:remove(report_warnings, Indexes)};
            _ -> {false, Indexes}
        end,
    case
        compile_file_with_warnings(Source, Path, StdlibMode, ModuleNameOverride, PrebuiltIndexes)
    of
        {ok, Binary, ClassNames, ModuleName, Warnings} ->
            Report andalso report_file_warnings(Path, Warnings),
            {ok, Binary, ClassNames, ModuleName};
        {ok, protocol_definition, _Info, Warnings} = Protocol ->
            Report andalso report_file_warnings(Path, Warnings),
            Protocol;
        Error ->
            Error
    end.

-spec report_file_warnings(string(), [beamtalk_repl_protocol:warning()]) -> ok.
report_file_warnings(Path, Warnings) ->
    beamtalk_refactor_support:note_warnings([file_warning(Path, W) || W <- Warnings]).

-spec file_warning(string(), beamtalk_repl_protocol:warning()) -> binary().
file_warning(Path, #{message := Message, line := Line} = Warning) ->
    File = maps:get(file, Warning, beamtalk_native_text:from_native(Path)),
    %% The IDE's test panel makes a link of the place.
    In =
        case binary:last(Message) of
            End when End =:= $.; End =:= $? -> <<" In ">>;
            _ -> <<" in ">>
        end,
    Place = [In, File, <<" at line ">>, integer_to_binary(Line)],
    beamtalk_repl_protocol:warning_text(Warning#{message := iolist_to_binary([Message, Place])});
file_warning(Path, Warning) ->
    %% Not from a place in the source: the code generator's.
    iolist_to_binary([
        beamtalk_repl_protocol:warning_text(Warning),
        <<" in ">>,
        beamtalk_native_text:from_native(Path)
    ]).

compile_file_with_warnings(Source, Path, StdlibMode, ModuleNameOverride, Indexes) ->
    {First, PrebuiltIndexes} = take_compiled_first(Indexes),
    {SourceBin, Options, Replaces} =
        file_request(Source, Path, StdlibMode, ModuleNameOverride, PrebuiltIndexes),
    wrap_compiler_errors(
        fun() ->
            Compile = fun(Opts) -> compile_source(SourceBin, Opts, First) end,
            Ahead = with_module_ahead(First, Options, Replaces, Path),
            case compile_in_own_module(Compile, Ahead, Replaces, Path) of
                {ok,
                    #{
                        core_erlang := CoreErlang,
                        module_name := ModNameBin,
                        classes := Classes
                    } = CR} ->
                    % elp:fixme W0023 intentional atom creation
                    ModuleName = binary_to_atom(ModNameBin, utf8),
                    ReferencedAliases = maps:get(referenced_aliases, CR, []),
                    case
                        compile_file_core(CoreErlang, ModuleName, Classes, ReferencedAliases, First)
                    of
                        {ok, Binary, ClassNames, ModuleName} ->
                            {ok, Binary, with_start(ClassNames, Options), ModuleName,
                                maps:get(warnings, CR, [])};
                        {error, _} = Error ->
                            Error
                    end;
                %% Protocol definitions from the compile path — compile
                %% Core Erlang to BEAM and return a protocol_definition result.
                %% `compile_protocol_definition_result/3`
                %% itself registers `beamtalk_alias_xref` edges from
                %% `ProtocolInfo`'s `referenced_aliases` — see that
                %% function's doc. `replace`: this is the file-compile path,
                %% which always has the complete alias picture for its own
                %% file.
                {ok, protocol_definition, ProtocolInfo} ->
                    compile_protocol_definition_result(ProtocolInfo, replace, First);
                {error, Diagnostics} ->
                    {error, {compile_error, format_formatted_diagnostics(Diagnostics)}}
            end
        end,
        wrapped
    ).

%% What the compiler is asked for a file, and the classes that the compile replaces.
-spec file_request(
    string(), string(), boolean(), binary() | undefined, map() | use_runtime_indexes
) -> {binary(), map(), [binary()]}.
file_request(Source, Path, StdlibMode, ModuleNameOverride, PrebuiltIndexes) ->
    SourceBin = beamtalk_repl_loader_support:encode_source(Source),
    Options0 = #{stdlib_mode => StdlibMode},
    Options1 = apply_module_name_override(Options0, ModuleNameOverride),
    Options2 = apply_source_path(Options1, Path),
    {Replaces, Indexes} =
        case PrebuiltIndexes of
            #{replaces := Classes0} -> {Classes0, maps:remove(replaces, PrebuiltIndexes)};
            _ -> {[], PrebuiltIndexes}
        end,
    Options3 =
        case Indexes of
            use_runtime_indexes -> add_class_indexes(Options2);
            _ -> maps:merge(Options2, Indexes)
        end,
    {SourceBin, with_image_context(Options3), Replaces}.

-doc """
Ask the compiler for a file as `compile_file/5` does, for `beamtalk_workspace_compile_first`. Answers
the source and the options that it was asked with, and what it said.
""".
-spec ask_for_file(string(), string(), boolean(), binary() | undefined, map()) ->
    {binary(), map(), term()}.
ask_for_file(Source, Path, StdlibMode, ModuleNameOverride, PrebuiltIndexes) ->
    {SourceBin, Options, _Replaces} =
        file_request(Source, Path, StdlibMode, ModuleNameOverride, PrebuiltIndexes),
    {SourceBin, Options, beamtalk_compiler:compile(SourceBin, Options)}.

%% The result of the file from before the first load, and the options without it.
-spec take_compiled_first(map() | use_runtime_indexes) ->
    {beamtalk_workspace_compile_first:compiled() | none, map() | use_runtime_indexes}.
take_compiled_first(#{compiled_first := First} = Options) ->
    {First, maps:remove(compiled_first, Options)};
take_compiled_first(Options) ->
    {none, Options}.

-spec compile_source(binary(), map(), beamtalk_workspace_compile_first:compiled() | none) -> term().
compile_source(Source, Options, #{answer := Answer} = First) ->
    Edits = beamtalk_workspace_edit_executor:edits(),
    Aliases = beamtalk_compiler_server:get_aliases(),
    case beamtalk_workspace_compile_first:fits(First, Source, Options, Edits, Aliases) of
        true -> Answer;
        false -> beamtalk_compiler:compile(Source, Options)
    end;
compile_source(Source, Options, none) ->
    beamtalk_compiler:compile(Source, Options).

-spec compile_core_erlang(binary(), beamtalk_workspace_compile_first:compiled() | none) ->
    {ok, atom(), binary()} | {error, term()}.
compile_core_erlang(CoreErlang, First) ->
    case beamtalk_workspace_compile_first:beam(First, CoreErlang) of
        none -> beamtalk_compiler:compile_core_erlang(CoreErlang);
        Compiled -> beamtalk_compiler:use_compiled_ahead(Compiled)
    end.

%% `Compile`, and again under another module name when the first one belongs to a class that
%% the source does not define (`beamtalk_repl_module_owner:module_for/4`).
-spec compile_in_own_module(fun((map()) -> Result), map(), [binary()], string() | undefined) ->
    Result.
compile_in_own_module(Compile, Options, Replaces, Path) ->
    case Compile(Options) of
        {ok, #{module_name := Usual, classes := Classes}} = Compiled ->
            in_module(Compile, Options, Usual, Classes, Replaces, Path, Compiled);
        {ok, class_definition, #{module_name := Usual, classes := Classes}} = Compiled ->
            in_module(Compile, Options, Usual, Classes, Replaces, Path, Compiled);
        {ok, protocol_definition, #{module_name := Usual, protocols := Protocols}} = Compiled ->
            Names = [#{name => Protocol} || Protocol <- Protocols],
            in_module(Compile, Options, Usual, Names, Replaces, Path, Compiled);
        Other ->
            Other
    end.

%% A file that was compiled ahead for another module than the usual one is asked for with that one
%% at once, if it is still the right one.
-spec with_module_ahead(
    beamtalk_workspace_compile_first:compiled() | none, map(), [binary()], string() | undefined
) -> map().
with_module_ahead(none, Options, _Replaces, _Path) ->
    Options;
with_module_ahead(First, #{module_name := Usual} = Options, Replaces, Path) ->
    case beamtalk_workspace_compile_first:target(First) of
        {Module, [_ | _] = Defined} when Module =/= Usual ->
            case beamtalk_repl_module_owner:module_for(Usual, Defined, Replaces, Path) of
                Module -> Options#{module_name := Module};
                _ -> Options
            end;
        _ ->
            Options
    end;
with_module_ahead(_First, Options, _Replaces, _Path) ->
    Options.

in_module(Compile, Options, Usual, Classes, Replaces, Path, Compiled) ->
    Defined = beamtalk_repl_loader_support:class_keys(Classes),
    case beamtalk_repl_module_owner:module_for(Usual, Defined, Replaces, Path) of
        Usual -> Compiled;
        Module -> Compile(Options#{module_name => Module})
    end.

%% Compile the Core Erlang generated for a file and extract class metadata.
%%
%% ADR 0108 hot-reload re-check trigger: also registers
%% `ReferencedAliases` into `beamtalk_alias_xref` for every class this
%% compile installs — see `register_alias_xref_for_classes/3`'s doc for why
%% the same flat set is registered against every class in a multi-class
%% source, and why registering slightly before `code:load_binary/3` actually
%% installs the class is an accepted, harmless imprecision (this index is
%% advisory-only, matching every other ADR 0105/0108 store's risk
%% tolerance). `replace`: this is the file-compile path, which always has
%% the complete alias picture for its own file — it remains the
%% sole authority that can retire a stale edge.
-spec compile_file_core(
    binary(), atom(), list(), [binary()], beamtalk_workspace_compile_first:compiled() | none
) ->
    {ok, binary(), list(), atom()} | {error, term()}.
compile_file_core(CoreErlang, ModuleName, Classes, ReferencedAliases, First) ->
    case compile_core_erlang(CoreErlang, First) of
        {ok, _CompiledMod, Binary} ->
            ClassNames = [
                #{
                    name => binary_to_list(maps:get(name, C, <<"">>)),
                    superclass => binary_to_list(maps:get(superclass, C, <<"Object">>))
                }
             || C <- Classes
            ],
            register_alias_xref_for_classes(Classes, ReferencedAliases, replace),
            {ok, Binary, ClassNames, ModuleName};
        {error, Reason} ->
            {error, {core_compile_error, Reason}}
    end.

-doc """
Register `ReferencedAliases` into `beamtalk_alias_xref` for every class name
in `Classes` (the raw compiler-port `#{name := ..., superclass := ...}`
maps, ADR 0108 hot-reload re-check trigger).

`ReferencedAliases` is a **flat, whole-module** set
(`AnalysisResult::referenced_aliases`) — for a multi-class source (REPL
inline multi-class, a dependency file with several classes), a class that
itself referenced no alias still gets registered against every alias a
*sibling* class in the same source referenced. This is an accepted
over-approximation, not a bug: it means that sibling is occasionally an
unnecessary re-check candidate (comes back clean) on a later redefinition of
that alias, never a *missed* one — the same "advisory noise, not
correctness gap" tolerance every other ADR 0105/0108 mechanism accepts.
Per-class precision would need per-class alias-dependency tracking on the
Rust side, which the current design deliberately scopes to a flat per-compile set (see
`resolve_type_annotation_with_alias_deps`'s doc).

`Mode` selects which `beamtalk_alias_xref` registration primitive
to use: `replace` for a call site with the complete alias picture for its
source (`beamtalk_alias_xref:register_class/2`, whole-set-replace — can
retire a stale edge); `additive` for a call site that might be missing
file-local alias context, e.g. a REPL-inline redefinition
(`beamtalk_alias_xref:register_class_additive/2` — never removes an edge).
See those two functions' docs.
""".
-spec register_alias_xref_for_classes([map()], [binary()], replace | additive) -> ok.
register_alias_xref_for_classes(Classes, ReferencedAliases, Mode) ->
    RegisterFun = alias_xref_register_fun(Mode),
    lists:foreach(
        fun(C) ->
            case maps:get(name, C, <<>>) of
                <<>> -> ok;
                ClassNameBin -> RegisterFun(ClassNameBin, ReferencedAliases)
            end
        end,
        Classes
    ).

-doc """
Register `ReferencedAliases` into `beamtalk_alias_xref` for every protocol
name in `Protocols` (ADR 0108 hot-reload re-check trigger).

Protocol-shaped adapter over `beamtalk_alias_xref:register_class/2`/
`register_class_additive/2` (both themselves name-shape-agnostic — see their
docs — they just index `binary() -> [binary()]`): `Protocols` here is a
plain `[binary()]` of protocol names (`protocol_definition_ok_response`'s
`protocols` field, see `crates/beamtalk-compiler-port/src/main.rs`), unlike
`Classes`' `#{name := ..., superclass := ...}` maps, so this can't reuse
`register_alias_xref_for_classes/3` directly.

`Mode` — see `register_alias_xref_for_classes/3`'s doc.
""".
-spec register_alias_xref_for_protocols([binary()], [binary()], replace | additive) -> ok.
register_alias_xref_for_protocols(Protocols, ReferencedAliases, Mode) ->
    RegisterFun = alias_xref_register_fun(Mode),
    lists:foreach(
        fun
            %% Mirrors register_alias_xref_for_classes/3's empty-name guard —
            %% belt-and-braces against a malformed/empty protocol name
            %% binary reaching the xref index.
            (<<>>) ->
                ok;
            (ProtocolNameBin) ->
                RegisterFun(ProtocolNameBin, ReferencedAliases)
        end,
        Protocols
    ).

%% Resolve `Mode` to the `beamtalk_alias_xref` registration primitive it
%% names — see `register_alias_xref_for_classes/3`'s doc.
-spec alias_xref_register_fun(replace | additive) -> fun((binary(), [binary()]) -> ok).
alias_xref_register_fun(replace) -> fun beamtalk_alias_xref:register_class/2;
alias_xref_register_fun(additive) -> fun beamtalk_alias_xref:register_class_additive/2.

%% Build and merge class superclass and module indexes into a compile options map.
%%
%% Both indexes are conditionally included only when non-empty, keeping the
%% protocol backward-compatible with older port binaries.
-spec add_class_indexes(map()) -> map().
add_class_indexes(Opts0) ->
    %% Before the classes are read.
    Opts = Opts0#{compile_started => beamtalk_class_heritage:stamp()},
    SuperclassIndex = build_class_superclass_index(),
    Opts1 =
        case map_size(SuperclassIndex) of
            0 -> Opts;
            _ -> Opts#{class_superclass_index => SuperclassIndex}
        end,
    ModuleIndex = build_class_module_index(),
    case map_size(ModuleIndex) of
        0 -> Opts1;
        _ -> Opts1#{class_module_index => ModuleIndex}
    end.

%% Apply module name override to options.
-spec apply_module_name_override(map(), binary() | undefined) -> map().
apply_module_name_override(Options, undefined) ->
    Options;
apply_module_name_override(Options, ModuleNameOverride) ->
    Options#{module_name => ModuleNameOverride}.

%% Apply source path to options when available.
-spec apply_source_path(map(), string() | undefined) -> map().
apply_source_path(Options, undefined) ->
    Options;
apply_source_path(Options, Path) when is_list(Path) ->
    IsFilePath =
        lists:member($/, Path) orelse
            lists:member($\\, Path) orelse
            filename:extension(Path) =:= ".bt",
    case IsFilePath of
        true -> Options#{source_path => beamtalk_native_text:from_native(Path)};
        false -> Options
    end;
apply_source_path(Options, NotAPath) ->
    %% The compiler refuses what is not text (BT-6971).
    Options#{source_path => NotAPath}.

-doc """
Wrap compiler calls with shared error handling for exit/error/throw.
ErrorStyle controls error wrapping:
  direct  - returns {error, Message} directly (for expression compilation)
  wrapped - wraps as {error, {compile_error, Message}} (for file compilation)
""".
-spec wrap_compiler_errors(fun(() -> term()), direct | wrapped) -> term().
wrap_compiler_errors(Fun, ErrorStyle) ->
    wrap_compiler_errors(Fun, ErrorStyle, fun beamtalk_workspace_compiler:restart/0).

%% Without a compiler, `Restart' is asked for one and `Fun' runs once more.
wrap_compiler_errors(Fun, ErrorStyle, Restart) ->
    try
        Fun()
    catch
        exit:{noproc, _} ->
            case Restart() of
                ok ->
                    wrap_compiler_errors(Fun, ErrorStyle, fun() -> none end);
                {error, Error} ->
                    wrap_error(beamtalk_error:format_safe(Error), ErrorStyle);
                none ->
                    wrap_error(
                        <<"Compiler not available. Ensure beamtalk_compiler application is started.">>,
                        ErrorStyle
                    )
            end;
        exit:{timeout, _} ->
            wrap_error(<<"Compilation timed out.">>, ErrorStyle);
        exit:{Reason, _} ->
            wrap_error(
                beamtalk_error:format_text("Compiler error: ~tp", [Reason]),
                ErrorStyle
            );
        error:Reason ->
            wrap_error(
                beamtalk_error:format_text("Compiler error: ~tp", [Reason]),
                ErrorStyle
            );
        throw:Reason ->
            wrap_error(
                beamtalk_error:format_text("Compiler error: ~tp", [Reason]),
                ErrorStyle
            )
    end.

-spec wrap_error(binary(), direct | wrapped) -> {error, term()}.
wrap_error(Msg, direct) -> {error, Msg};
wrap_error(Msg, wrapped) -> {error, {compile_error, Msg}}.

-spec format_core_error(term()) -> binary().
format_core_error(Reason) ->
    beamtalk_error:format_text("Core Erlang compile error: ~tp", [Reason]).
