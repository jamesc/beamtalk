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

%% How many processes ask others at once. Each may hold the stack of one as text.
-define(ASKING_AT_ONCE, 200).

-export([
    module_to_class_name_map/0,
    remove_class/2,
    remove_native/1,
    remove_unused_native/1,
    unload/1,
    unload_classless/2,
    users/1,
    actors/1,
    old_module_advice/1,
    stays_text/3
]).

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
""".
-spec remove_class(module(), #{atom() => binary()}) -> ok | {refused, binary(), #beamtalk_error{}}.
remove_class(Module, ModToClass) ->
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
Unload a native Erlang module and forget when it was compiled. One that something uses
(`users/1`) stays, and the answer says who does.
""".
-spec remove_native(module()) -> ok | {in_use, binary()}.
remove_native(Module) ->
    case users([Module]) of
        #{Module := User} -> {in_use, User};
        #{} -> remove_unused_native(Module)
    end.

-doc "`remove_native/1` of a module that `users/1` has no user of.".
-spec remove_unused_native(module()) -> ok.
remove_unused_native(Module) ->
    _ = code:soft_purge(Module),
    ok = unload(Module),
    %% Erase the compile-time mtime persistent_term entry along with the module —
    %% otherwise it outlives the module forever (one entry per ever-deleted native
    %% module, each `put` also scanning every scheduler for global GC).
    beamtalk_workspace_native_build:erase_native_compile_mtime(Module),
    ok.

-doc """
Unload a module that has no class any more (BT-7365), say because another module has it now. It
comes after `users/1` found no user. `Binary` is the module's file. The answer is `kept` when the
module has to stay all the same.

`users/1` can't see every block: one in the state of a hibernated process, in a mailbox or in a
private ETS table, say. The VM doesn't count them either (`check_process_code/2`). A block goes on
working when its module is deleted and not purged, as after a reload of the module, but not when it
calls a function by the module's name. So a module stays when one of its blocks can get to such a
call, and also when that can't be told: it has code from before a reload, or runs other code than
`Binary`.
""".
-spec unload_classless(module(), binary() | undefined) -> ok | kept.
unload_classless(Module, Binary) ->
    case
        erlang:module_loaded(Module) andalso
            (erlang:check_old_code(Module) orelse
                beam_lib:md5(Binary) =/= {ok, {Module, erlang:get_module_info(Module, md5)}} orelse
                blocks_name_module(Module, Binary))
    of
        true -> kept;
        false -> unload(Module)
    end.

-doc """
Unload a module without a class. The code of one with blocks is never freed here, as that would
break them. No process is ended.
""".
-spec unload(module()) -> ok.
unload(Module) ->
    HasBlocks =
        erlang:module_loaded(Module) andalso
            lists:any(fun is_lifted/1, erlang:get_module_info(Module, functions)),
    _ = beamtalk_class_derived_cache:delete_module_code(Module),
    _ = HasBlocks orelse code:soft_purge(Module),
    ok.

%% Whether it is a function that the compiler made, as it does for each block.
-spec is_lifted({atom(), arity()}) -> boolean().
is_lifted({Name, _Arity}) ->
    lists:prefix("-", atom_to_list(Name)).

%% Whether a block of the module, or a function that it calls, has the module's name: for a call, or
%% to give it to other code.
-spec blocks_name_module(module(), binary()) -> boolean().
blocks_name_module(Module, Binary) ->
    case beam_disasm:file(Binary) of
        {beam_file, Module, _, _, _, Functions} ->
            Code =
                #{
                    {Name, Arity} => [I || I <- Is, element_1(I) =/= func_info]
                 || {function, Name, Arity, _, Is} <- Functions
                },
            names_module([F || F <- maps:keys(Code), is_lifted(F)], Module, Code, #{});
        _ ->
            true
    end.

-spec element_1(term()) -> term().
element_1(Instruction) when is_tuple(Instruction) -> element(1, Instruction);
element_1(Instruction) -> Instruction.

-spec names_module([{atom(), arity()}], module(), #{{atom(), arity()} => [term()]}, #{
    {atom(), arity()} => true
}) -> boolean().
names_module([], _Module, _Code, _Seen) ->
    false;
names_module([Function | Rest], Module, Code, Seen) when is_map_key(Function, Seen) ->
    names_module(Rest, Module, Code, Seen);
names_module([Function | Rest], Module, Code, Seen) ->
    case local_calls(maps:get(Function, Code, []), Module, Rest) of
        named -> true;
        Next -> names_module(Next, Module, Code, Seen#{Function => true})
    end.

%% The functions of the module that `Term`, of its instructions, calls without its name, before
%% `Found`. `named` if it has the name anywhere else.
-spec local_calls(term(), module(), named | [{atom(), arity()}]) -> named | [{atom(), arity()}].
local_calls(_Term, _Module, named) ->
    named;
local_calls({Module, Name, Arity}, Module, Found) when is_atom(Name), is_integer(Arity) ->
    [{Name, Arity} | Found];
local_calls(Module, Module, _Found) ->
    named;
local_calls([Head | Tail], Module, Found) ->
    local_calls(Tail, Module, local_calls(Head, Module, Found));
local_calls(Term, Module, Found) when is_tuple(Term) ->
    local_calls(tuple_to_list(Term), Module, Found);
local_calls(Term, Module, Found) when is_map(Term) ->
    local_calls(maps:to_list(Term), Module, Found);
local_calls(Term, Module, Found) when is_function(Term) ->
    case erlang:fun_info(Term, module) of
        {module, Module} -> named;
        _ -> Found
    end;
local_calls(_Term, _Module, Found) ->
    Found.

-doc """
Those of the loaded `Modules` that something uses, each with who does, for the user to read
(BT-7365):

- a process whose behaviour callbacks it has, such as an actor, also an idle one;
- a supervisor with a child of it, which can start it again;
- a process that runs one of its functions now, or has a block of it on its stack, which is
  where a waiting actor has its state;
- an ETS table with a block of it;
- a process or an ETS table that has a value of its class: a send to that finds the class by its
  name, so it would fail without the class (BT-7464).

This finds each actor, but not each block or value (`unload_classless/2`).

Compiled code that names a class is no user: once the class is in another module, it looks the
class up (`beamtalk_class_assumptions`).
""".
-spec users([module()]) -> #{module() => binary()}.
users(Modules) ->
    Loaded = [M || M <- Modules, erlang:module_loaded(M)],
    Callbacks = actors(Loaded),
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

-doc """
Those of `users/1` that a process has as its behaviour callbacks, such as an actor. That one goes on
with the module until it is started again.
""".
-spec actors([module()]) -> #{module() => binary()}.
actors([]) ->
    #{};
actors(Modules) ->
    in_processes(Modules, fun() ->
        fun(Pid) ->
            case erlang:process_info(Pid, {dictionary, '$initial_call'}) of
                {{dictionary, '$initial_call'}, {M, _, _}} -> [M || lists:member(M, Modules)];
                _ -> []
            end
        end
    end).

-doc """
The end of a warning about the old `Modules` of classes that are in other ones now, and that
something uses. Only an actor can be started again: a block in a table, say, has to go.
""".
-spec old_module_advice([module()]) -> iodata().
old_module_advice(Modules) ->
    Actors = actors(Modules),
    [
        [
            ". An actor can't change to the module its class is in now: start it again to have it"
            " run the new code"
         || map_size(Actors) > 0
        ],
        [
            ". A sync unloads what no actor runs once nothing needs it"
         || Modules -- maps:keys(Actors) =/= []
        ]
    ].

%% The stack as text is the one way to see all of its frames and the terms in them, and it copies
%% nothing of the process.
-spec running([module()]) -> #{module() => binary()}.
running([]) ->
    #{};
running(Modules) ->
    in_processes(Modules, fun() ->
        Patterns = stack_patterns(Modules),
        fun(Pid) ->
            case erlang:process_info(Pid, backtrace) of
                {backtrace, Stack} ->
                    [M || {M, Pattern} <- Patterns, binary:match(Stack, Pattern) =/= nomatch];
                undefined ->
                    []
            end
        end
    end).

%% What a stack has of each module that it needs.
-spec stack_patterns([module()]) -> [{module(), binary:cp()}].
stack_patterns(Modules) ->
    %% The VM writes `('bt@a@b':method/1 + 8)` for a frame and `#Fun<bt@a@b.0.1>` for a block, and
    %% quotes only some names. The class of a value is among what its map has.
    [
        {M,
            binary:compile_pattern([
                <<"('", Name/binary, "':">>,
                <<"(", Name/binary, ":">>,
                <<"#Fun<'", Name/binary, "'.">>,
                <<"#Fun<", Name/binary, ".">>
                | [
                    beamtalk_error:format_text("~tw=>~tw", [?BT_CLASS_TAG_KEY, Class])
                 || Class <- classes_in(M)
                ]
            ])}
     || M <- Modules, Name <- [atom_to_binary(M)]
    ].

%% Those of `Modules` that something finds in a process, each with that one. `Prepare` makes what
%% looks at a process, and is not run by the caller: a module can be gone meanwhile. The caller is
%% looked at too: a method of the old code can have asked for the sync.
%%
%% A process answers `process_info/2` once it is scheduled, and who asked waits for that. So many
%% ask at once: with one after the other, a busy machine takes a turn of its scheduler for each
%% process (BT-7472).
-spec in_processes([module()], fun(() -> fun((pid()) -> [module()]))) ->
    #{module() => binary()}.
in_processes(Modules, Prepare) ->
    %% None of those that ask is among them.
    Shares = shares(processes()),
    Collector = ask(fun() ->
        Uses = Prepare(),
        Answers = [answer_of(A) || A <- [ask(fun() -> found_in(S, Uses) end) || S <- Shares]],
        case lists:member(unknown, Answers) of
            true -> unknown;
            false -> lists:append(Answers)
        end
    end),
    case answer_of(Collector) of
        %% When in doubt, a module stays.
        unknown -> maps:from_keys(Modules, <<"a process">>);
        Found -> #{M => process_text(Pid) || {M, Pid} <- lists:sort(Found)}
    end.

%% `Pids`, dealt out to those that ask at once.
-spec shares([pid()]) -> [[pid()]].
shares(Pids) ->
    Dealt = lists:zip(Pids, [N rem ?ASKING_AT_ONCE || N <- lists:seq(1, length(Pids))]),
    maps:values(maps:groups_from_list(fun({_, N}) -> N end, fun({Pid, _}) -> Pid end, Dealt)).

-spec found_in([pid()], fun((pid()) -> [module()])) -> [{module(), pid()}].
found_in(Pids, Uses) ->
    [{M, Pid} || Pid <- Pids, M <- Uses(Pid)].

%% Has a process of its own find out what `Fun` returns, for `answer_of/1`.
-spec ask(fun(() -> [{module(), pid()}] | unknown)) -> {reference(), reference()}.
ask(Fun) ->
    Asker = self(),
    Tag = make_ref(),
    {_, Ref} = spawn_monitor(fun() -> Asker ! {Tag, Fun()} end),
    {Tag, Ref}.

%% `unknown` if the process was ended before it had the answer.
-spec answer_of({reference(), reference()}) -> [{module(), pid()}] | unknown.
answer_of({Tag, Ref}) ->
    receive
        {Tag, Answer} ->
            true = demonitor(Ref, [flush]),
            Answer;
        {'DOWN', Ref, process, _, _} ->
            unknown
    end.

%% The classes that are in the module now. One that another module took over is not its any more.
-spec classes_in(module()) -> [atom()].
classes_in(Module) ->
    [
        Class
     || {Class, _} <- proplists:get_value(
            beamtalk_class, erlang:get_module_info(Module, attributes), []
        ),
        beamtalk_class_metadata:lookup_module(Class) =:= {ok, Module}
    ].

%% Tables that only their owner can read are left out.
-spec in_tables([module()]) -> #{module() => binary()}.
in_tables([]) ->
    #{};
in_tables(Modules) ->
    Wanted = maps:from_list(
        [{M, M} || M <- Modules] ++ [{{class, C}, M} || M <- Modules, C <- classes_in(M)]
    ),
    #{
        M => beamtalk_error:format_text("a block or a value in the table ~tp", [Name])
     || Table <- ets:all(),
        Name <- [ets:info(Table, name)],
        M <- modules_in_table(Table, Wanted)
    }.

%% What tells that a term needs a module: a block of it, or a value of its class.
-type wanted() :: #{module() | {class, atom()} => module()}.

-spec modules_in_table(ets:table(), wanted()) -> [module()].
modules_in_table(Table, Wanted) ->
    try
        ets:foldl(fun(Row, Found) -> modules_in(Row, Wanted, Found) end, [], Table)
    catch
        %% Private, or gone.
        error:badarg -> []
    end.

-spec modules_in(term(), wanted(), [module()]) -> [module()].
modules_in([Head | Tail], Wanted, Found) ->
    modules_in(Tail, Wanted, modules_in(Head, Wanted, Found));
modules_in(Term, Wanted, Found) when is_tuple(Term) ->
    modules_in(tuple_to_list(Term), Wanted, Found);
modules_in(Term, Wanted, Found) when is_map(Term) ->
    OfClass =
        case Term of
            #{?BT_CLASS_TAG_KEY := Class} when is_map_key({class, Class}, Wanted) ->
                [maps:get({class, Class}, Wanted)];
            #{} ->
                []
        end,
    maps:fold(fun(K, V, Acc) -> modules_in([K | V], Wanted, Acc) end, OfClass ++ Found, Term);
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

-doc """
The warning about `Names`, such as `Class Foo`, that `Of` (`of the project`, say) has no more and
that stay loaded for `Reason`.
""".
-spec stays_text([iodata(), ...], iodata(), iodata()) -> binary().
stays_text(Names, Of, Reason) ->
    {Are, Stay} =
        case Names of
            [_] -> {" is", " stays"};
            _ -> {" are", " stay"}
        end,
    iolist_to_binary([
        lists:join(", ", Names), Are, " no longer part ", Of, " but", Stay, " loaded: ", Reason
    ]).
