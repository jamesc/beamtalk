%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_loader_redefine).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Changing the definition of a class that has a source file (ADR 0082, BT-6973).

A class definition says what the class is: its superclass, modifiers, header
clauses and fields. Its methods are not part of it. So a definition typed for a
class that was loaded from a file changes that much and keeps the methods and the
file, as a method save does for one method: the new text replaces the old one in
the class's stored source (the whole text of its file), the result is compiled and
installed as a reload of the file would be, and the ChangeLog entry replaces the
same text in the file when it is flushed.

A text that also defines methods, and a class without a file, are not for this
module: the text replaces the whole class (`beamtalk_repl_loader:load_class_module/3`).
""".

-export([target/1, redefine/2, revert/3]).

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include("beamtalk_repl_loader.hrl").

-type redefined() :: #{
    %% How many methods the class kept, both sides.
    methods := non_neg_integer(),
    %% The parts of the old definition the new one leaves out, for a reader.
    missing := [binary()],
    warnings := [beamtalk_repl_protocol:warning()]
}.
-export_type([redefined/0]).

-doc """
The loaded class whose definition `Expression` (as typed, UTF-8 bytes) replaces, or
`none` when it is anything other than the header and fields of one class that has
a source file.
""".
-spec target(string()) -> {ok, binary()} | none.
target(Expression) ->
    Source = list_to_binary(Expression),
    %% Spares every other expression a round trip to the compiler.
    case binary:match(Source, <<"subclass:">>) of
        nomatch ->
            none;
        _ ->
            case beamtalk_compiler:class_of_definition_only(Source) of
                {ok, ClassName} when is_binary(ClassName) -> target_class(ClassName);
                _ -> none
            end
    end.

-spec target_class(binary()) -> {ok, binary()} | none.
target_class(ClassName) ->
    case ?ENTRIES:class_module(ClassName) of
        {ok, Module} ->
            HasFile = ?ENTRIES:class_source_file(ClassName) =/= nil,
            case HasFile andalso not beamtalk_class_registry:is_stdlib_module(Module) of
                true -> {ok, ClassName};
                false -> none
            end;
        error ->
            none
    end.

-doc """
Give `ClassName` the header and fields of `Definition` (a text `target/1`
accepts) and keep its methods. Nothing changes when the class does not compile
with them.
""".
-spec redefine(binary(), binary()) -> {ok, redefined()} | {error, term()}.
redefine(ClassName, Definition) ->
    %% The author is the caller's: resolved outside the job the edit runs in.
    Author = beamtalk_refactor_support:current_author_context(),
    edit_source(ClassName, fun(Source) ->
        maybe
            {ok, #{merged := Merged, methods := Methods, missing := Missing} = Change} ?=
                replace_definition(Source, ClassName, Definition),
            Entry = ?ENTRIES:class_def_entry(ClassName, Source, Change, Author),
            Log = #{
                emit => fun() -> ?ENTRIES:emit_class_def_entry(Entry) end,
                class => ClassName,
                kind => 'class-def'
            },
            {ok, Warnings} ?= install(ClassName, Merged, #{log => Log}),
            ok = beamtalk_repl_loader_methods:maybe_autoflush(durable),
            {ok, #{
                methods => Methods,
                missing => Missing,
                warnings => Warnings ++ ?ENTRIES:class_def_warnings(Entry)
            }}
        end
    end).

-doc """
Undo a redefinition: put `Previous` in the place of `Definition`, the texts of its
ChangeLog entry. Writes no entry of its own.
""".
-spec revert(binary(), binary(), binary()) -> {ok, redefined()} | {error, term()}.
revert(ClassName, Definition, Previous) ->
    edit_source(ClassName, fun(Source) ->
        maybe
            {ok, #{span := #{start := Start, 'end' := End}, methods := Methods}} ?=
                replace_definition(Source, ClassName, Definition),
            %% `Previous` has the `///` comment of the class only if it had one.
            Merged = beamtalk_workspace_span:splice(
                Source, {Start, End}, beamtalk_workspace_reshape:ensure_trailing_newline(Previous)
            ),
            {ok, Warnings} ?= install(ClassName, Merged, #{}),
            {ok, #{methods => Methods, missing => [], warnings => Warnings}}
        end
    end).

%% Run `Fun` with the class's stored source as one edit of the single writer.
-spec edit_source(binary(), fun((binary()) -> {ok, redefined()} | {error, term()})) ->
    {ok, redefined()} | {error, term()}.
edit_source(ClassName, Fun) ->
    beamtalk_repl_loader_support:edit_module_classes(
        [ClassName],
        fun() ->
            case beamtalk_workspace_meta:get_class_source(ClassName) of
                undefined ->
                    {error,
                        {compile_error,
                            <<"Class source not available for ", ClassName/binary,
                                " (source not recorded or workspace metadata unavailable)">>}};
                Source ->
                    Fun(beamtalk_repl_loader_support:encode_source(Source))
            end
        end,
        fun(Busy) -> {error, Busy} end
    ).

-spec replace_definition(binary(), binary(), binary()) ->
    {ok, beamtalk_compiler_port:class_replacement()} | {error, {compile_error, binary()}}.
replace_definition(Source, ClassName, Definition) ->
    case beamtalk_compiler:replace_class_definition(Source, ClassName, Definition) of
        {ok, _} = Ok -> Ok;
        {error, _Reason, Message} -> {error, {compile_error, Message}}
    end.

%% Compile `Merged`, the whole text of the class's file, and install it with the
%% file it came from. `LogStep` is the journal step's ChangeLog part, if any.
-spec install(binary(), binary(), map()) ->
    {ok, [beamtalk_repl_protocol:warning()]} | {error, term()}.
install(ClassName, Merged, LogStep) ->
    Source = beamtalk_repl_loader_support:source_text(Merged),
    {ModuleName, SourcePath} = beamtalk_repl_loader_support:patch_module_target(ClassName),
    Path = beamtalk_repl_loader_support:source_path_or_empty(SourcePath),
    case beamtalk_repl_compiler:compile_class_file(Source, Path, ModuleName) of
        {ok, Binary, Classes, Module, Warnings} ->
            %% Before the load: the shape the new one is compared with.
            beamtalk_repl_loader_recheck:prime_shape_capture(Classes),
            Step = LogStep#{
                module => Module,
                classes => Classes,
                binary => Binary,
                source_path => SourcePath,
                sources => [
                    {beamtalk_repl_loader_support:normalize_class_source_key(Name), Source}
                 || #{name := Name} <- Classes
                ]
            },
            case beamtalk_repl_loader_support:install_step(Step, #{}) of
                {ok, InstallWarnings} -> {ok, Warnings ++ InstallWarnings};
                {error, _} = Error -> Error
            end;
        {ok, protocol_definition, _, _} ->
            {error, {compile_error, <<ClassName/binary, " is not defined by its source">>}};
        {error, {compile_error, Message}} when is_binary(Message) ->
            %% The lines are those of the whole class, not of the text that was typed.
            {error,
                {compile_error,
                    <<ClassName/binary,
                        " does not compile with this definition, so nothing changed. "
                        "Lines are counted in the text of its file.\n", Message/binary>>}};
        {error, _} = Error ->
            Error
    end.
