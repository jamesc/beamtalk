%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_lookup).

%%% **DDD Context:** Object System Context

-include("beamtalk.hrl").

-moduledoc """
The one reader of a text that names a class (BT-7398): what a person or a tool writes for
`Beamtalk classNamed:`, `Beamtalk help:`, `beamtalk run`, or the `class` of a REPL op, which
the REPL, the MCP server, the language server and the IDE all send.

A text is the name of a class (`Parser`) or a package and a name (`json@Parser`). It is matched
exactly: `json@Parser` names a class only when the loaded `Parser` is package `json`'s. There is
no "the only class with that name", so a wrong package is told and never ignored.
""".

-export([
    find/1,
    is_class_of_package/2,
    is_qualified/1,
    not_found_error/1,
    not_from_package_hint/2
]).

-export_type([found/0]).

-type found() ::
    {ok, atom()}
    | not_found
    %% A class of that name is loaded, but it is another package's.
    | {other_package, Name :: atom(), Package :: binary()}.

-doc "The loaded class that `Text` names. Never creates an atom.".
-spec find(binary() | atom()) -> found().
find(Text) when is_atom(Text) ->
    find(atom_to_binary(Text));
find(Text) when is_binary(Text) ->
    case binary:split(Text, <<"@">>) of
        [Name] ->
            find_name(Name);
        [Package, Name] ->
            case find_name(Name) of
                {ok, Class} ->
                    case is_class_of_package(Class, Package) of
                        true -> {ok, Class};
                        false -> {other_package, Class, Package}
                    end;
                not_found ->
                    not_found
            end
    end.

-spec find_name(binary()) -> {ok, atom()} | not_found.
find_name(Text) ->
    case beamtalk_text:to_existing_atom(Text) of
        {ok, Name} ->
            case beamtalk_class_registry:class_exists(Name) of
                true -> {ok, Name};
                false -> not_found
            end;
        error ->
            not_found
    end.

-doc "Whether `Text` is written with a package (`json@Parser`).".
-spec is_qualified(binary()) -> boolean().
is_qualified(Text) ->
    binary:match(Text, <<"@">>) =/= nomatch.

-doc """
The error for a `Text` that names no class, where there is no workspace to point at: the entry of
`beamtalk run` or of an escript. For another package's class the hint says so.
""".
-spec not_found_error(binary()) -> #beamtalk_error{}.
not_found_error(Text) ->
    Error = beamtalk_error:with_message(
        beamtalk_error:new(class_not_found, 'Program'), beamtalk_error:no_class_message(Text)
    ),
    case find(Text) of
        {other_package, Class, Package} ->
            beamtalk_error:with_hint(Error, not_from_package_hint(Class, Package));
        _ ->
            Error
    end.

-doc "The hint of an error about `Package@Name` when the loaded class `Name` is another package's.".
-spec not_from_package_hint(atom(), binary()) -> binary().
not_from_package_hint(Name, Package) ->
    beamtalk_error:format_text("The loaded class ~ts is not from package '~ts'", [Name, Package]).

-doc """
Whether the class `Name` is `Package`'s.

A class whose module names no package was typed at the prompt or redefined with `ClassBuilder`: it
is the root package's, or that of the package whose class it replaced. A dependency's protocol
that is redefined at the prompt counts as the root package's. A name no class has is left to the
send or reference that follows, which reports it.
""".
-spec is_class_of_package(atom(), binary()) -> boolean().
is_class_of_package(Name, Package) ->
    case beamtalk_class_metadata:lookup_module(Name) of
        {ok, Module} ->
            %% All protocols share one module, which names no package.
            Defining = beamtalk_protocol_registry:defining_module(Name, Module),
            case beamtalk_module_name:package_of(Defining) of
                undefined ->
                    beamtalk_package:root_package_name() =:= Package orelse
                        lists:member(Name, beamtalk_package:classes_if_loaded(Package));
                Owner ->
                    Owner =:= Package
            end;
        not_found ->
            true
    end.
