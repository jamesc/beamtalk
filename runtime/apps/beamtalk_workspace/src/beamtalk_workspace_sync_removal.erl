%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_sync_removal).

%%% **DDD Context:** Workspace Context

-moduledoc """
What a project sync takes out of the workspace: the classes, protocols and `native/` modules of
files that the project has no more, and those that a dependency has no more (BT-7464).

It comes last. Actors go on while a sync compiles and loads, and until the new code of a class is
loaded its old code runs, which names what is gone. So `beamtalk_workspace_project_sync` asks for
`new/1` before it compiles, and calls `remove/2` once all is loaded. In between:

- The compiler does not see what goes (`compile_options/1`), as `beamtalk build` doesn't. So a file
  that still names a class gets its warning or its error.
- If a file can't be loaded, or the sync is stopped, nothing is removed (`keep/2`).

What something still uses stays, with a warning that says who does: an actor of the class, a value
that an actor has, a method that began before the sync. Its old code can need all else that is gone,
so that stays too. No process is ended. The files stay in the workspace's record of what is loaded,
so the next sync finds them deleted again and tries again.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([new/1, compile_options/1, class_names/1, modules/1, protocols/2, remove/2, keep/2]).

-export_type([gone/0]).

-type gone() :: #{
    %% The deleted `.bt` files.
    files := [string()],
    %% The deleted `.erl` files.
    natives := [string()],
    %% The modules of those that are there.
    native_modules := [module()],
    dependencies := beamtalk_workspace_dependency_sync:gone(),
    %% The names of the classes that the compiler is not to see.
    hidden := [binary()],
    %% The modules that the files and the dependencies had.
    modules := [module()]
}.

%% What is over once a sync has removed what it could: the files that need no more care, and the
%% dependencies that lost something. `kept` is true when something or a failed load held everything
%% back, so that nothing that is gone was removed. It is false when nothing was gone.
-type removed() :: #{
    files := [string()], dependencies := [binary()], warnings := [binary()], kept := boolean()
}.

-doc """
What is gone: the project's deleted `files` and `natives`, and what `load_changed/3` found gone in
the dependencies. `native_files` are the `.erl` files that are there. `defined` are the classes of the
files that are loaded now, and `needs` what those have as superclass. A class that is among `defined`
isn't gone, its file moved. One that a file still needs as superclass can't be removed, so the
compiler goes on seeing it.
""".
-spec new(#{
    files := [string()],
    natives := [string()],
    native_files := [string()],
    dependencies := beamtalk_workspace_dependency_sync:gone(),
    defined := [binary()],
    needs := [binary()]
}) -> gone().
new(#{files := [], natives := [], dependencies := #{rows := []} = Dependencies}) ->
    #{
        files => [],
        natives => [],
        native_modules => [],
        dependencies => Dependencies,
        hidden => [],
        modules => []
    };
new(#{
    files := Files,
    natives := Natives,
    native_files := NativeFiles,
    dependencies := #{classes := OfDependencies, modules := DependencyModules} = Dependencies,
    defined := Defined,
    needs := Needs
}) ->
    Modules = [M || {_, M} <- modules_of(Files)],
    %% More than one file can need the same class.
    StillNeeded = lists:usort(Needs) -- Defined,
    ModToClass = beamtalk_workspace_module_removal:module_to_class_name_map(),
    Classes = [Class || M <- Modules, #{M := Class} <- [ModToClass]] ++ OfDependencies,
    #{
        files => Files,
        natives => Natives,
        native_modules => [native_module(File) || File <- NativeFiles],
        dependencies => Dependencies,
        hidden => [
            Class
         || Class <- lists:usort(Classes) -- Defined,
            not lists:any(fun(N) -> lists:member(N, with_subclasses(Class)) end, StillNeeded)
        ],
        modules => Modules ++ DependencyModules
    }.

-doc "The names of the classes that go.".
-spec class_names(gone()) -> [binary()].
class_names(#{hidden := Hidden}) -> Hidden.

-doc "The modules that go, or that another module takes the class of.".
-spec modules(gone()) -> [module()].
modules(#{modules := Modules}) -> Modules.

-doc """
The names of the protocols that go. `Tracked` are those of the project's files. One can also be in
another file or package.
""".
-spec protocols(gone(), #{string() => [binary()]}) -> [binary()].
protocols(#{files := Files, dependencies := #{protocols := OfDependencies}}, Tracked) ->
    OfDependencies ++ [P || File <- Files, P <- maps:get(File, Tracked, [])].

-doc "The options of the compiles of the sync (`beamtalk_compiler_server:compile/2`).".
-spec compile_options(gone()) ->
    #{
        batch_gone_classes := [binary()], batch_gone_files := [binary()]
    }.
compile_options(#{files := Files, dependencies := #{sources := Sources}, hidden := Hidden}) ->
    #{
        batch_gone_classes => Hidden,
        batch_gone_files => [beamtalk_native_text:from_native(F) || F <- Files ++ Sources]
    }.

-doc """
Remove what is gone and nothing uses. Every file of the sync is loaded.
""".
-spec remove(gone(), beamtalk_repl_loader_support:load_wait()) -> removed().
remove(#{files := [], natives := [], dependencies := #{rows := []}}, _LoadWait) ->
    #{files => [], dependencies => [], warnings => [], kept => false};
remove(#{native_modules := Natives} = Gone, LoadWait) ->
    remove_unless(Gone, fun() ->
        case old_code_users(Natives, LoadWait) of
            [] -> left_behind_users();
            Users -> Users
        end
    end).

-doc """
Take care of what is gone when a sync has not loaded every file, for `Reason`: nothing is removed.
Only the module that a class was in goes, when another module has the class now.
""".
-spec keep(gone(), binary()) -> removed().
keep(#{files := [], natives := [], dependencies := #{rows := []}}, _Reason) ->
    #{files => [], dependencies => [], warnings => [], kept => false};
keep(Gone, Reason) ->
    remove_unless(Gone, fun() -> [Reason] end).

%% One module of a gone file, with its class if that is there and in no other module.
-type row() :: {string(), module(), binary() | undefined}.

%% `Why` answers a reason to remove nothing, if there is one besides the users of what is gone.
-spec remove_unless(gone(), fun(() -> [binary()])) -> removed().
remove_unless(
    #{
        files := Files,
        natives := Natives,
        native_modules := NativesHere,
        dependencies := Dependencies
    },
    Why
) ->
    ModToClass = beamtalk_workspace_module_removal:module_to_class_name_map(),
    %% Those of now: a class whose file moved can have stayed in its module, which has the new file.
    Rows = [{File, M, maps:get(M, ModToClass, undefined)} || {File, M} <- modules_of(Files)],
    {Going, Moved} = lists:partition(fun has_names/1, Rows),
    %% One whose file moved is loaded from there.
    NativeRows = [
        {File, M}
     || File <- Natives, M <- [native_module(File)], not lists:member(M, NativesHere)
    ],
    %% First, as it waits: a method that ends meanwhile can have made an actor of a class that goes.
    Reasons =
        case {Going, NativeRows, Dependencies} of
            {[], [], #{rows := []}} -> [];
            _ -> Why()
        end,
    Users = beamtalk_workspace_module_removal:users(
        [M || {_, M, _} <- Rows] ++ [M || {_, M} <- NativeRows]
    ),
    InUse =
        [
            {File, gone_text(Row), ["it is still used by ", User]}
         || {File, M, _} = Row <- Going, #{M := User} <- [Users]
        ] ++
            [
                {File, module_text(M), ["it is still used by ", User]}
             || {File, M} <- NativeRows, #{M := User} <- [Users]
            ],
    Blocked =
        case InUse of
            [_ | _] -> [old_code_text(User) || User <- maps:values(Users)];
            [] -> Reasons
        end,
    {Refused, Stay} =
        case Blocked of
            [] ->
                {remove_classes(Going, ModToClass) ++ remove_natives(NativeRows), []};
            [Reason | _] ->
                {InUse, [
                    {File, Text, Reason}
                 || {File, Text} <-
                        [{File, gone_text(Row)} || {File, _, _} = Row <- Going] ++
                            [{File, module_text(M)} || {File, M} <- NativeRows],
                    not lists:keymember(Text, 2, InUse)
                ]}
        end,
    MovedWarnings = lists:append([unload_moved(Row, Users) || Row <- Moved]),
    #{removed := Owners, warnings := DependencyWarnings} =
        beamtalk_workspace_dependency_sync:remove_gone(Dependencies, Blocked),
    #{
        files => (Files ++ Natives) -- [File || {File, _, _} <- Refused ++ Stay],
        dependencies => Owners,
        kept => Blocked =/= [],
        warnings => MovedWarnings ++
            [stays_text([Text], Reason) || {_, Text, Reason} <- Refused] ++
            [
                stays_text([Text || {_, Text, _} <- Stay], Reason)
             || [{_, _, Reason} | _] <- [Stay]
            ] ++ DependencyWarnings
    }.

%% The modules that the workspace loaded from these files.
-spec modules_of([string()]) -> [{string(), module()}].
modules_of([]) ->
    [];
modules_of(Files) ->
    Wanted = maps:from_keys(Files, true),
    case beamtalk_workspace_meta:loaded_modules() of
        {ok, Loaded} -> [{File, M} || {M, File} <- Loaded, is_map_key(File, Wanted)];
        {error, not_started} -> []
    end.

-spec native_module(string()) -> module().
native_module(File) ->
    % elp:fixme W0023 intentional atom creation
    list_to_atom(filename:basename(File, ".erl")).

%% Whether a class or a protocol is still in the module.
-spec has_names(row()) -> boolean().
has_names({_File, _Module, Class}) when is_binary(Class) ->
    true;
has_names({_File, Module, undefined}) ->
    beamtalk_repl_loader_support:module_protocols(Module) =/= [].

%% One that runs a class's or a native module's code from before a load of this sync, or has a block
%% of it: that can name what is gone. A method gets a moment to end.
-spec old_code_users([module()], beamtalk_repl_loader_support:load_wait()) -> [binary()].
old_code_users(Natives, LoadWait) ->
    Old = [
        M
     || {M, _} <- code:all_loaded(),
        erlang:check_old_code(M),
        beamtalk_module_name:is_class_module(M) orelse lists:member(M, Natives)
    ],
    %% A method of the old code can have asked for the sync.
    Own = [old_code_text("the method that asked for the sync") || M <- Old, is_run_here(M)],
    case
        Own =:= [] andalso
            beamtalk_repl_loader_support:with_load_wait(LoadWait, fun() ->
                beamtalk_repl_loader_support:await_old_code_unused(Old)
            end)
    of
        false -> lists:sublist(Own, 1);
        ok -> [];
        {in_use, Holders} -> [old_code_text(Text) || {_, Text} <- lists:sublist(Holders, 1)]
    end.

%% A module whose class is in another one now, and that an actor from before runs or a block needs.
%% That is no old code for the VM.
-spec left_behind_users() -> [binary()].
left_behind_users() ->
    LeftBehind = [
        M
     || {M, _} <- code:all_loaded(),
        beamtalk_module_name:is_user_class_module(M),
        {Class, _} <- proplists:get_value(
            beamtalk_class, erlang:get_module_info(M, attributes), []
        ),
        {ok, Current} <- [beamtalk_class_metadata:lookup_module(Class)],
        Current =/= M
    ],
    Users = maps:to_list(beamtalk_workspace_module_removal:users(LeftBehind)),
    [
        iolist_to_binary([
            old_code_text(User),
            case is_run_by_actor(Module) of
                true -> ". Start it again to let a sync remove what is gone";
                false -> ". A sync removes what is gone once that needs it no more"
            end
        ])
     || {Module, User} <- lists:sublist(Users, 1)
    ].

%% Only an actor can be started again: a block in a table, say, has to go.
-spec is_run_by_actor(module()) -> boolean().
is_run_by_actor(Module) ->
    is_map_key(Module, beamtalk_workspace_module_removal:actors([Module])).

-spec is_run_here(module()) -> boolean().
is_run_here(Module) ->
    erlang:check_process_code(self(), Module).

-spec old_code_text(iodata()) -> binary().
old_code_text(User) ->
    iolist_to_binary(["old code that can need it is still used by ", User]).

%% Subclasses first. Answers those that stay.
-spec remove_classes([row()], #{module() => binary()}) -> [{string(), iodata(), iodata()}].
remove_classes(Rows, ModToClass) ->
    Ordered = lists:keysort(1, [
        {length(with_subclasses(Class)), Row}
     || {_, _, Class} = Row <- Rows
    ]),
    [
        {File, gone_text(Row), message_text(Error)}
     || {_, {File, Module, _} = Row} <- Ordered,
        {refused, _, Error} <- [remove_class(File, Module, ModToClass)]
    ].

-spec remove_class(string(), module(), #{module() => binary()}) ->
    ok | {refused, binary(), #beamtalk_error{}}.
remove_class(File, Module, ModToClass) ->
    ?LOG_INFO("sync-project: file deleted, unloading: ~ts", [File], #{
        domain => [beamtalk, runtime]
    }),
    beamtalk_workspace_module_removal:remove_class(Module, ModToClass).

-spec remove_natives([{string(), module()}]) -> [].
remove_natives(Rows) ->
    lists:foreach(
        fun({File, Module}) ->
            ?LOG_INFO("sync-project: native .erl file deleted: ~ts", [File], #{
                domain => [beamtalk, runtime]
            }),
            ok = beamtalk_workspace_module_removal:remove_unused_native(Module)
        end,
        Rows
    ),
    [].

%% Another module has the class now. Compiled code that names the class looks it up then, so only
%% what runs in the module itself needs it. Said once, as the class is up to date.
-spec unload_moved(row(), #{module() => binary()}) -> [binary()].
unload_moved({_File, Module, undefined}, Users) ->
    ok = beamtalk_repl_loader_support:forget_module_protocols(Module),
    case Users of
        #{Module := User} ->
            [
                iolist_to_binary([
                    "The old module ",
                    atom_to_binary(Module),
                    " of a class that is in another one now stays loaded: it is still used by ",
                    User,
                    case is_run_by_actor(Module) of
                        true ->
                            ". An actor can't change to the new module: start it again to have it"
                            " run the new code";
                        false ->
                            ". A sync unloads it once that needs it no more"
                    end
                ])
            ];
        #{} ->
            ok = beamtalk_workspace_module_removal:unload(Module),
            []
    end.

-spec with_subclasses(binary() | undefined) -> [binary()].
with_subclasses(undefined) ->
    [];
with_subclasses(Name) ->
    case beamtalk_text:to_existing_atom(Name) of
        {ok, Class} ->
            [Name | [atom_to_binary(C) || C <- beamtalk_class_registry:all_subclasses(Class)]];
        _ ->
            [Name]
    end.

-spec gone_text(row()) -> iodata().
gone_text({_File, _Module, Class}) when is_binary(Class) ->
    ["Class ", Class];
gone_text({_File, Module, undefined}) ->
    ["Protocol ", lists:join(", ", beamtalk_repl_loader_support:module_protocols(Module))].

-spec module_text(module()) -> iodata().
module_text(Module) ->
    ["Module ", atom_to_binary(Module)].

-spec message_text(#beamtalk_error{}) -> binary().
message_text(#beamtalk_error{message = Message}) ->
    #{message := Text} = beamtalk_repl_errors:normalize_diagnostic(#{message => Message}),
    Text.

-spec stays_text([iodata(), ...], iodata()) -> binary().
stays_text(Names, Reason) ->
    beamtalk_workspace_module_removal:stays_text(Names, "of the project", Reason).
