%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_class_source).

%%% **DDD Context:** Workspace Context

-moduledoc """
The source that a change of a class starts from (BT-5166).

A method is changed by compiling its whole class again. `beamtalk_workspace_meta` holds
the text of the project's own classes and of every class changed since. It does not hold
the classes of the dependencies, nor those of a release: there can be many, and few are
ever changed. Their text is in the `.beam` that the build wrote (`beamtalk_source_chunk`),
and is read from there when one of them is changed.

Never from the `.bt` file: that can be newer than the running code by then, and a change
of one method would bring in the others. A `.beam` can be newer too, so it counts only if
it is the code that runs.
""".

-export([find/1]).

-doc """
The text to change class `ClassNameBin` in, as `beamtalk_workspace_meta:get_class_source/1`
answers it. `undefined` for a class of the standard library, and for one whose text is
nowhere.
""".
-spec find(binary()) -> string() | undefined.
find(ClassNameBin) ->
    case beamtalk_workspace_meta:get_class_source(ClassNameBin) of
        undefined -> built_from(ClassNameBin);
        Source -> Source
    end.

-spec built_from(binary()) -> string() | undefined.
built_from(ClassNameBin) ->
    maybe
        {ok, Module} ?= beamtalk_repl_loader_changelog_entries:class_module(ClassNameBin),
        true ?= is_atom(Module) andalso Module =/= undefined,
        false ?= beamtalk_class_registry:is_builtin_module(Module),
        {ok, Beam} ?= beam(Module),
        {ok, {Module, Md5}} ?= beam_lib:md5(Beam),
        true ?= erlang:get_module_info(Module, md5) =:= Md5,
        {ok, Source} ?= beamtalk_source_chunk:read(Beam),
        beamtalk_repl_loader_support:source_text(Source)
    else
        _ -> undefined
    end.

%% A build replaces the files of the dependencies while their code runs.
-spec beam(module()) -> {ok, binary()} | {error, term()}.
beam(Module) ->
    case beamtalk_workspace_dependency_sync:loaded_binary(Module) of
        {ok, _} = Kept ->
            Kept;
        error ->
            case code:which(Module) of
                [_ | _] = File -> file:read_file(File);
                _ -> {error, no_file}
            end
    end.
