%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_module_owner).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Which module a class loaded into the workspace is compiled into.

A class normally gets the module that its name or its file's path gives (the usual module).
Two classes can want the same one: `RnD renameTo: #RnB` leaves `RnB` in `bt@rn_d`, where its
running actors are, and a new `RnD` would be compiled into `bt@rn_d` again. So would the class
of a file in a package whose class header was changed. The rule is:

**A load never replaces the module of a live class that the loaded source does not define.**

- `module_for/4` answers the module for a source that was just compiled. When the usual module
  belongs to another class it is `<usual>__2`, or the first number that is free.
- A class that is live in such a module stays there: its actors run that module.
- So does a class that is loaded again from the file its module came from. A renamed class
  whose rename was written to disk has a file that gives another module than the one its
  actors run.
- So does a class whose module a running actor runs (BT-7130). A process can't change to another module,
  so the actor would keep the old code. This is a class that was typed at the prompt and is
  loaded from a file now, or whose file is in another directory. A class typed at the prompt
  does not get the module of a dependency's class.
- `check/3` is the same rule at the install, for a source compiled before the edit began.

The names exist in a running workspace only. `beamtalk build` compiles each file into its usual
module, and so does a restarted workspace.
""".

-export([module_for/4, check/3, loading_file/3, is_in/2]).

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-doc """
The module to compile a source into: `Usual`, or another one when `Usual` belongs to a live
class that is neither in `Defined` (the classes of the source) nor in `Replaced` (the classes
whose recompile this is: a rename compiles the class under its new name into its own module).
`Path` is the file of the source, `undefined` or `""` when it has none. The names of a source
without a class are its protocols.
""".
-spec module_for(binary(), [binary()], [binary()], string() | undefined) -> binary().
module_for(Usual, Defined, Replaced, Path) ->
    Entries = entries(),
    case [Module || Name <- Defined, Module <- home(Name, Entries), stays(Module, Usual, Path)] of
        [Module | _] ->
            case owners(Module, Defined ++ Replaced, Entries) of
                [] -> Module;
                _ -> free(Usual, Entries)
            end;
        [] ->
            case owners(Usual, Defined ++ Replaced, Entries) of
                [] -> Usual;
                _ -> free(Usual, Entries)
            end
    end.

-doc """
`ok`, or the error of an install that would replace the module of a live class outside
`Classes`. The compile chose the module, so this happens only when another load took it
between a compile and its install.
""".
-spec check(atom(), [binary()], [binary()]) -> ok | {error, #beamtalk_error{}}.
check(Module, Defined, Replaced) ->
    case owners(atom_to_binary(Module, utf8), Defined ++ Replaced, entries()) of
        [] ->
            ok;
        [Owner | _] ->
            Error = beamtalk_error:new(runtime_error, 'Workspace', 'load:'),
            {error,
                beamtalk_error:with_hint(
                    beamtalk_error:with_message(
                        Error,
                        <<"Nothing was loaded: while the source was compiled, the class ",
                            Owner/binary, " was loaded into the module it needs">>
                    ),
                    <<"Load it again">>
                )}
    end.

-doc "Whether the live class `Class` is in `Module`.".
-spec is_in(binary(), binary()) -> boolean().
is_in(Class, Module) ->
    lists:member({Class, Module}, entries()).

%% The live classes whose module came from the file `Path` and which its source, defining
%% `Defined`, no longer has. A class with a rename that is not written to disk yet is not among
%% them: its file still has the old name.
-spec left_behind(string() | undefined, [binary()]) -> [binary()].
left_behind(Path, _Defined) when Path =:= undefined; Path =:= "" ->
    [];
left_behind(Path, Defined) ->
    File = absolute(Path),
    Base = filename:basename(File),
    case
        [
            Class
         || {Class, Module} <- entries(),
            not lists:member(Class, Defined),
            %% The name first: this runs over every class at every load.
            source_basename(Module) =:= Base,
            source_file(Module) =:= File
        ]
    of
        [] -> [];
        Left -> Left -- renamed_in_memory()
    end.

-doc """
Run the load of the file `Path`, whose source defines `Defined`, and tell the user which
classes the file no longer defines. They stay: a load replaces classes and never removes one.
Said once, when the file's new classes arrive, and not at each later load.
""".
-spec loading_file(string() | undefined, [binary()], fun(() -> Result)) -> Result.
loading_file(Path, Defined, Load) ->
    Left =
        case lists:all(fun(Name) -> home(Name, entries()) =/= [] end, Defined) of
            true -> [];
            false -> left_behind(Path, Defined)
        end,
    Result = Load(),
    case Left =/= [] andalso element(1, Result) of
        ok -> beamtalk_refactor_support:note_warnings([left_warning(Class, Path) || Class <- Left]);
        _ -> ok
    end,
    Result.

left_warning(Class, Path) ->
    iolist_to_binary([
        Class,
        <<" is no longer defined in ">>,
        beamtalk_native_text:from_native(Path),
        <<"; it stays in this workspace until you remove it (">>,
        Class,
        <<" removeFromSystem)">>
    ]).

%% Every live class with its module, or with the one it had before `ClassBuilder` redefined it.
-spec entries() -> [{binary(), binary()}].
entries() ->
    [
        {atom_to_binary(Class, utf8), atom_to_binary(Module, utf8)}
     || {Class, Module} <- beamtalk_class_registry:live_code_entries(), is_atom(Module)
    ].

%% The module that `Name`, a class or a protocol, was compiled into.
home(Name, Entries) ->
    case beamtalk_repl_errors:safe_to_existing_atom(Name) of
        {ok, Atom} ->
            case beamtalk_protocol_registry:defining_module(Atom, undefined) of
                undefined -> [Module || {Class, Module} <- Entries, Class =:= Name];
                Module -> [atom_to_binary(Module, utf8)]
            end;
        {error, badarg} ->
            []
    end.

owners(Module, Ours, Entries) ->
    [Class || {Class, M} <- Entries, M =:= Module, not lists:member(Class, Ours)].

%% Whether a class that is live in `Module` stays there, when `Usual` is its usual module.
stays(Usual, Usual, _Path) ->
    false;
stays(Module, Usual, Path) ->
    is_numbered(Module, Usual) orelse
        (Path =/= undefined andalso Path =/= "" andalso
            same_package(Module, Usual) andalso source_file(Module) =:= absolute(Path)) orelse
        (project_package(Module) =:= project_package(Usual) andalso
            % elp:fixme W0023 intentional atom creation
            beamtalk_actor_scan:is_running(binary_to_atom(Module, utf8))).

%% The module of a class typed at the prompt names no package. The class is one of the project's.
project_package(Module) ->
    case package(Module) of
        undefined -> beamtalk_workspace_meta:get_package_name();
        Package -> Package
    end.

is_numbered(Module, Usual) ->
    Size = byte_size(Usual),
    case Module of
        <<Usual:Size/binary, "__", Number/binary>> when Number =/= <<>> ->
            lists:all(fun(C) -> C >= $0 andalso C =< $9 end, binary_to_list(Number));
        _ ->
            false
    end.

same_package(A, B) ->
    package(A) =:= package(B).

package(Module) ->
    % elp:fixme W0023 intentional atom creation
    beamtalk_module_name:package_of(binary_to_atom(Module, utf8)).

-spec source_basename(binary()) -> string() | undefined.
source_basename(Module) ->
    case beamtalk_reflection:embedded_source_from_module(binary_to_existing_atom(Module, utf8)) of
        nil -> undefined;
        Path -> filename:basename(beamtalk_native_text:to_native(Path))
    end.

%% No live class, no loaded module and no file on the code path has the name. The loads of a
%% workspace run one at a time, so two of them cannot find the same one.
free(Usual, Entries) ->
    free(Usual, Entries, 2).

free(Usual, Entries, N) ->
    Name = <<Usual/binary, "__", (integer_to_binary(N))/binary>>,
    % elp:fixme W0023 intentional atom creation
    Module = binary_to_atom(Name, utf8),
    Taken =
        lists:keymember(Name, 2, Entries) orelse erlang:module_loaded(Module) orelse
            code:which(Module) =/= non_existing,
    case Taken of
        true -> free(Usual, Entries, N + 1);
        false -> Name
    end.

-spec source_file(binary()) -> string() | undefined.
source_file(Module) ->
    case beamtalk_reflection:source_file_from_module(binary_to_existing_atom(Module, utf8)) of
        nil -> undefined;
        File -> absolute(beamtalk_native_text:to_native(File))
    end.

absolute(Path) ->
    beamtalk_repl_paths:project_file(Path).

renamed_in_memory() ->
    [
        beamtalk_workspace_changelog:entry_class(Entry)
     || Entry <- beamtalk_workspace_changelog:durable_pending(),
        beamtalk_workspace_changelog:entry_kind(Entry) =:= 'rename-class'
    ].
