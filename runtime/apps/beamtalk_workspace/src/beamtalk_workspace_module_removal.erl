%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_module_removal).

%%% **DDD Context:** Workspace Context

-moduledoc """
Take a module out of the running workspace because its source is gone: a deleted
file of the project (`beamtalk_workspace_project_sync`) or a module a dependency no
longer has (`beamtalk_workspace_dependency_sync`).
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([
    module_to_class_name_map/0,
    remove_class/2, remove_class/3,
    remove_native/1, remove_native/2,
    users/1
]).

%% Whether `users/1` is to be asked, or its caller has and nobody uses the module: it is slow, and
%% takes as long for a hundred modules as for one.
-type check() :: check | unused.

-doc """
Build a map from BEAM module atom to Beamtalk class name binary.
Reads every loaded class once.
""".
-spec module_to_class_name_map() -> #{atom() => binary()}.
module_to_class_name_map() ->
    ClassNames =
        try
            beamtalk_runtime_api:all_class_names()
        catch
            _:_ -> []
        end,
    lists:foldl(
        fun(ClassName, Acc) ->
            try
                ModAtom = beamtalk_runtime_api:module_name(ClassName),
                Acc#{ModAtom => atom_to_binary(ClassName, utf8)}
            catch
                _:_ -> Acc
            end
        end,
        #{},
        ClassNames
    ).

-doc """
Remove the class `Module` defines from the system, and forget the module.
`ModToClass` is `module_to_class_name_map/0`, made once per batch.

This is no edit of the user, so the ChangeLog gets no entry (BT-6970). Edits of the class
that are not written yet stay pending.

A refusal (BT-4936, e.g. the class is supervised) leaves the class loaded and the
module registered.

When no class is in `Module` any more, because another module defines it now, the module is
unloaded if nothing uses it (BT-7365), and `in_use` is the answer otherwise.
""".
-spec remove_class(module(), #{atom() => binary()}) ->
    ok | in_use | {refused, binary(), #beamtalk_error{}}.
remove_class(Module, ModToClass) ->
    remove_class(Module, ModToClass, check).

-spec remove_class(module(), #{atom() => binary()}, check()) ->
    ok | in_use | {refused, binary(), #beamtalk_error{}}.
remove_class(Module, ModToClass, Check) when not is_map_key(Module, ModToClass) ->
    beamtalk_repl_loader_support:forget_module_protocols(Module),
    unload_unused(Module, Check);
remove_class(Module, ModToClass, _Check) ->
    Removed =
        maybe
            {ok, ClassNameBin} ?= maps:find(Module, ModToClass),
            {ok, ClassName} ?= beamtalk_repl_errors:safe_to_existing_atom(ClassNameBin),
            {error, #beamtalk_error{} = Reason} ?=
                beamtalk_runtime_api:remove_class_unrecorded(ClassName),
            %% Gone, before or now (an error can also say that only its code could not be
            %% unloaded): nothing left to keep registered.
            true ?= beamtalk_class_registry:class_exists(ClassName),
            ?LOG_WARNING(
                "Class removal refused during sync; the class stays loaded until removed by hand",
                #{class => ClassName, reason => Reason, domain => [beamtalk, runtime]}
            ),
            {refused, ClassNameBin, Reason}
        else
            _ -> ok
        end,
    case Removed of
        ok -> beamtalk_repl_loader_support:forget_module_protocols(Module);
        {refused, _, _} -> ok
    end,
    Removed.

-doc """
Unload a native Erlang module and forget when it was compiled. A module that something uses
stays (`users/1`), and `in_use` is the answer.
""".
-spec remove_native(module()) -> ok | in_use.
remove_native(Module) ->
    remove_native(Module, check).

-spec remove_native(module(), check()) -> ok | in_use.
remove_native(Module, Check) ->
    maybe
        ok ?= unload_unused(Module, Check),
        %% Erase the compile-time mtime persistent_term entry along with the module —
        %% otherwise it outlives the module forever (one entry per ever-deleted native
        %% module, each `put` also scanning every scheduler for global GC).
        beamtalk_workspace_native_build:erase_native_compile_mtime(Module),
        ok
    end.

%% No process is ended for this. A process that `users/1` can't see, such as one with a block of
%% the module in its mailbox, keeps the code until it is done with it: the module is no longer the
%% current code then, but not freed, and the next try frees it.
-spec unload_unused(module(), check()) -> ok | in_use.
unload_unused(Module, Check) ->
    case code:soft_purge(Module) andalso (Check =:= unused orelse users([Module]) =:= #{}) of
        true ->
            _ = beamtalk_class_derived_cache:delete_module_code(Module),
            case code:soft_purge(Module) of
                true -> ok;
                false -> in_use
            end;
        false ->
            in_use
    end.

-doc """
Those of the loaded `Modules` that something uses, each with who does, for the user to read
(BT-7365):

- a process whose behaviour callbacks it has, such as an actor, also an idle one;
- a supervisor with a child of it, which can start it again;
- a process that runs one of its functions now, or has a block of it on its stack, which is
  where a waiting actor has its state;
- an ETS table with a block of it.

Compiled code that names a class is no user: once the class is in another module, it looks the
class up (`beamtalk_class_assumptions`).
""".
-spec users([module()]) -> #{module() => binary()}.
users(Modules) ->
    Loaded = [M || M <- Modules, erlang:module_loaded(M)],
    Callbacks =
        #{
            M => process_text(Pid)
         || Loaded =/= [],
            Pid <- processes(),
            {{dictionary, '$initial_call'}, {M, _, _}} <- [
                erlang:process_info(Pid, {dictionary, '$initial_call'})
            ],
            lists:member(M, Loaded)
        },
    Children =
        #{
            M => iolist_to_binary(["a child of the supervisor ", atom_to_binary(Supervisor)])
         || M <- Loaded -- maps:keys(Callbacks),
            #{supervisor := Supervisor} <- beamtalk_supervisor:supervised_children_of(M)
        },
    Known = maps:merge(Callbacks, Children),
    %% The slow ones only for what nobody uses so far.
    Running = running(Loaded -- maps:keys(Known)),
    maps:merge_with(
        fun(_, Text, _) -> Text end,
        maps:merge(Known, Running),
        in_tables(Loaded -- maps:keys(maps:merge(Known, Running)))
    ).

%% The stack as text is the one way to see all of its frames and the terms in them, and it copies
%% nothing of the process. In a process of its own, so that the caller is looked at too: a method
%% of the old code can have asked for the sync.
-spec running([module()]) -> #{module() => binary()}.
running([]) ->
    #{};
running(Modules) ->
    Caller = self(),
    Tag = make_ref(),
    {Scanner, Ref} = spawn_monitor(fun() -> Caller ! {Tag, scan_stacks(Modules)} end),
    receive
        {Tag, Found} ->
            true = demonitor(Ref, [flush]),
            Found;
        %% When in doubt, a module stays.
        {'DOWN', Ref, process, Scanner, _} ->
            maps:from_keys(Modules, <<"a process">>)
    end.

-spec scan_stacks([module()]) -> #{module() => binary()}.
scan_stacks(Modules) ->
    %% The VM writes `('bt@a@b':method/1 + 8)` for a frame and `#Fun<bt@a@b.0.1>` for a block, and
    %% quotes only some names.
    Patterns = [
        {M,
            binary:compile_pattern([
                <<"('", Name/binary, "':">>,
                <<"(", Name/binary, ":">>,
                <<"#Fun<'", Name/binary, "'.">>,
                <<"#Fun<", Name/binary, ".">>
            ])}
     || M <- Modules, Name <- [atom_to_binary(M)]
    ],
    #{
        M => process_text(Pid)
     || Pid <- processes(),
        Pid =/= self(),
        {backtrace, Stack} <- [erlang:process_info(Pid, backtrace)],
        {M, Pattern} <- Patterns,
        binary:match(Stack, Pattern) =/= nomatch
    }.

%% Tables that only their owner can read are left out.
-spec in_tables([module()]) -> #{module() => binary()}.
in_tables([]) ->
    #{};
in_tables(Modules) ->
    Wanted = maps:from_keys(Modules, true),
    #{
        M => beamtalk_error:format_text("a block in the table ~tp", [Name])
     || Table <- ets:all(),
        Name <- [ets:info(Table, name)],
        M <- modules_in_table(Table, Wanted)
    }.

-spec modules_in_table(ets:table(), #{module() => true}) -> [module()].
modules_in_table(Table, Wanted) ->
    try
        ets:foldl(fun(Row, Found) -> modules_in(Row, Wanted, Found) end, [], Table)
    catch
        %% Private, or gone.
        error:badarg -> []
    end.

-spec modules_in(term(), #{module() => true}, [module()]) -> [module()].
modules_in([Head | Tail], Wanted, Found) ->
    modules_in(Tail, Wanted, modules_in(Head, Wanted, Found));
modules_in(Term, Wanted, Found) when is_tuple(Term) ->
    modules_in(tuple_to_list(Term), Wanted, Found);
modules_in(Term, Wanted, Found) when is_map(Term) ->
    maps:fold(fun(K, V, Acc) -> modules_in([K | V], Wanted, Acc) end, Found, Term);
modules_in(Term, Wanted, Found) when is_function(Term) ->
    {module, Module} = erlang:fun_info(Term, module),
    {env, Env} = erlang:fun_info(Term, env),
    Inner = modules_in(Env, Wanted, Found),
    case is_map_key(Module, Wanted) of
        true -> [Module | Inner];
        false -> Inner
    end;
modules_in(_, _Wanted, Found) ->
    Found.

-spec process_text(pid()) -> binary().
process_text(Pid) ->
    Names = [
        atom_to_binary(Name)
     || Name <- [
            beamtalk_actor_registry:pid_class_name(Pid),
            beamtalk_actor_registry:registered_name_for_pid(Pid)
        ],
        Name =/= nil
    ],
    iolist_to_binary(lists:join(" ", ["process" || Names =:= []] ++ Names ++ [pid_to_list(Pid)])).
