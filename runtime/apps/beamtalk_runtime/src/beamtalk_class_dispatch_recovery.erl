%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_dispatch_recovery).

%%% **DDD Context:** Runtime Context

-moduledoc """
Crash recovery and self-instantiation for class sends, split out of `beamtalk_class_dispatch` (BT-5047).

What runs when a class send finds its class process dead (`noproc`) and
restarts it to retry (`handle_class_crash_recovery/3`) and the metaclass self-instantiation paths
(`handle_self_instantiation/3`, `handle_metaclass_self_call/2`). These are
cold paths; `class_send_with_recovery/3` stays in `beamtalk_class_dispatch`.
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").
-export([
    handle_class_crash_recovery/3,
    send_by_name/3,
    raise_not_recovered/3,
    handle_metaclass_self_call/2,
    handle_self_instantiation/3
]).

-doc "Attempt to recover from a crashed class process and retry the operation.".
-spec handle_class_crash_recovery(pid(), beamtalk_class_dispatch:selector(), fun((pid()) -> term())) ->
    term().
handle_class_crash_recovery(ClassPid, Selector, Action) ->
    case beamtalk_class_registry:class_name_for_pid(ClassPid) of
        {ok, ClassName} ->
            case beamtalk_class_registry:restart_class(ClassName) of
                {ok, NewPid} ->
                    %% Retry with the restarted class process. Wrap in try/catch
                    %% so that if the restarted process crashes again immediately,
                    %% the caller gets a clean error instead of a raw noproc exit.
                    try
                        Action(NewPid)
                    catch
                        exit:{noproc, _} ->
                            Error2 = beamtalk_error:new(
                                class_not_found,
                                ClassName,
                                Selector,
                                <<"Class process crashed again immediately after restart">>
                            ),
                            beamtalk_error:raise(Error2)
                    end;
                {error, Reason} ->
                    raise_not_recovered(ClassName, Selector, Reason)
            end;
        not_found ->
            case beamtalk_class_registry:removed_class_name(ClassPid) of
                {ok, Removed} ->
                    send_to_name_holder(Removed, Selector, Action);
                not_found ->
                    %% Cannot identify the class — raise a clear error.
                    Error = beamtalk_error:new(
                        class_not_found,
                        unknown,
                        Selector,
                        <<"Class process is not running (pid not found in registry)">>
                    ),
                    beamtalk_error:raise(Error)
            end
    end.

%% How many names one send through a class object is resolved to, at most: renames that keep
%% moving the class could keep it looking.
-define(SEND_BY_NAME_ATTEMPTS, 8).

-doc """
Resolve the class object that holds `HeldName`, which no process has, and answer
`Send(ClassPid, ClassName)` for the class it stands for (ADR 0167 §2, the cold half of
`beamtalk_class_dispatch:class_object_send/4`).

1. A class that is down is restarted, and one that is being renamed or restarted is waited
   for (`beamtalk_class_registry:recover_class/1`). At the restart limit the send raises
   the limit's error, and a class that exists but cannot be reached now raises
   `class_unavailable`.
2. When no class holds the name, the rename record is read (`current_name/1`), as a read
   through the object does, and the class it leads to is resolved the same way. The record is
   read again once that class is found: when it leads elsewhere by then, the class moved on
   and its name may be another class's, so the send resolves again.
3. With no such record the send raises `class_not_found` for the held name.
""".
-spec send_by_name(
    atom(), beamtalk_class_dispatch:selector(), fun((pid(), atom()) -> term())
) -> term().
send_by_name(HeldName, Selector, Send) ->
    send_by_name(HeldName, HeldName, Selector, Send, ?SEND_BY_NAME_ATTEMPTS).

-spec send_by_name(
    atom(),
    atom(),
    beamtalk_class_dispatch:selector(),
    fun((pid(), atom()) -> term()),
    non_neg_integer()
) -> term().
send_by_name(HeldName, ClassName, Selector, Send, Left) ->
    case beamtalk_class_registry:recover_class(ClassName) of
        {ok, ClassPid} when ClassName =:= HeldName ->
            Send(ClassPid, ClassName);
        {ok, ClassPid} ->
            %% Found through the record, in two steps. In between, the class can have moved on
            %% and another one can have taken `ClassName`, which this object never stood for.
            case beamtalk_class_registry:current_name(HeldName) of
                {ok, ClassName} -> Send(ClassPid, ClassName);
                _Moved -> follow_record(HeldName, Selector, Send, Left)
            end;
        {error, Reason} when
            Reason =:= not_registered; element(1, Reason) =:= no_module_for_class
        ->
            follow_record(HeldName, Selector, Send, Left);
        {error, Reason} ->
            raise_not_recovered(ClassName, Selector, Reason)
    end.

-spec follow_record(
    atom(), beamtalk_class_dispatch:selector(), fun((pid(), atom()) -> term()), non_neg_integer()
) -> term().
follow_record(HeldName, Selector, Send, Left) ->
    case Left > 0 andalso beamtalk_class_registry:current_name(HeldName) of
        {ok, Current} -> send_by_name(HeldName, Current, Selector, Send, Left - 1);
        _NoneOrTooMany -> raise_no_class(HeldName, Selector)
    end.

-spec raise_no_class(atom(), beamtalk_class_dispatch:selector()) -> no_return().
raise_no_class(HeldName, Selector) ->
    beamtalk_error:raise(
        beamtalk_error:new(
            class_not_found,
            HeldName,
            Selector,
            <<"No class has this name: it was removed, or it is not loaded on this node">>
        )
    ).

%% The error of a send to a class that has a row and no process, by
%% `beamtalk_class_registry:recover_class/1`'s reason.
-spec raise_not_recovered(atom(), beamtalk_class_dispatch:selector(), term()) -> no_return().
raise_not_recovered(_ClassName, Selector, {restart_limit, _, _, _} = Limit) ->
    beamtalk_error:raise(beamtalk_class_restart_limit:limit_error(Limit, Selector));
raise_not_recovered(ClassName, Selector, in_class_process) ->
    %% A class process starts nothing, so the limit was not asked: ask it, so a class that is
    %% down answers as it does to any other caller.
    ok = beamtalk_class_registry:raise_if_down(ClassName, Selector),
    beamtalk_class_dispatch:raise_class_unavailable(ClassName, Selector, in_class_process);
raise_not_recovered(ClassName, Selector, Reason) when
    Reason =:= unregistered_alive; Reason =:= killed
->
    beamtalk_class_dispatch:raise_class_unavailable(ClassName, Selector, Reason);
raise_not_recovered(ClassName, Selector, _Reason) ->
    beamtalk_error:raise(
        beamtalk_error:new(
            class_not_found,
            ClassName,
            Selector,
            <<"Class process crashed and could not be restarted">>
        )
    ).

%% A send to a class process whose class was removed (BT-6776). The send goes to the class
%% that the removed class's name stands for now; with none, `class_not_found` names the class.
-spec send_to_name_holder(
    atom(), beamtalk_class_dispatch:selector(), fun((pid()) -> term())
) -> term().
send_to_name_holder(HeldName, Selector, Action) ->
    ClassName =
        case beamtalk_class_registry:current_name(HeldName) of
            {ok, Current} -> Current;
            not_found -> HeldName
        end,
    case beamtalk_class_registry:ensure_class(ClassName) of
        NewPid when is_pid(NewPid), NewPid =/= self() ->
            try
                Action(NewPid)
            catch
                %% The holder stopped before or during the call: removed or
                %% renamed. A `killed` class keeps its row and is restarted, so
                %% it is not reported as removed.
                exit:{Reason, {gen_server, call, [NewPid | _]}} = Exit:Stack ->
                    case
                        Reason =:= noproc orelse
                            beamtalk_class_registry:is_deliberate_stop(Reason)
                    of
                        true -> raise_removed(ClassName, Selector);
                        false -> erlang:raise(exit, Exit, Stack)
                    end
            end;
        NewPid when is_pid(NewPid) ->
            %% A call to our own process would exit `calling_self`.
            beamtalk_error:raise(
                beamtalk_error:new(
                    dispatch_error,
                    ClassName,
                    Selector,
                    <<
                        "A class method sent through a class object held from before its "
                        "class was redefined; use `self` instead"
                    >>
                )
            );
        undefined ->
            raise_removed(ClassName, Selector)
    end.

-spec raise_removed(atom(), beamtalk_class_dispatch:selector()) -> no_return().
raise_removed(ClassName, Selector) ->
    beamtalk_error:raise(
        beamtalk_error:new(class_not_found, ClassName, Selector, <<"The class was removed">>)
    ).

%%% ============================================================================
%%% Internal Functions — Self-Instantiation
%%% ============================================================================
-doc """
Perform instantiation directly when a class method self-sends new/spawn.

Instead of raising an error when a class method sends new/spawn to itself,
bypasses gen_server and calls beamtalk_class_instantiation directly. Class
name, module and abstractness are read from the class's row.

`actor.bt` declares real `class sealed spawn`/`spawnWith:`
bodies (`beamtalk_actor_ffi:doSpawn/1`, `doSpawnWith/2`), matching the treatment
given to `new`/`new:`. This function — and the explicit `spawn`/`spawnWith:`
clauses of `beamtalk_class_dispatch:class_send_plain/5`, and `handle_metaclass_self_call/2` below
— deliberately keep routing through `class_self_spawn`/`class_self_new`
directly rather than falling through to generic inherited class-method
dispatch: doing so would mean a self-send here reaches the lifted body via
`gen_server:call(self(), ...)`, which deadlocks — the exact regression this
routing exists to avoid. Same "keep the shim, the lifted body is
the dynamic-dispatch definition, not the one every path actually calls"
choice made for `new`/`new:` — see `beamtalk_actor_ffi:doSpawn/1`'s doc.
""".
-spec handle_self_instantiation(new | spawn, atom(), list()) -> term().
handle_self_instantiation(Type, Selector, Args) ->
    {ClassName, Module, IsAbstract0} = beamtalk_object_class_read:own_class_facts(),
    case {ClassName, Module, IsAbstract0} of
        {undefined, _, _} ->
            %% Fallback: no class row for this process — called from a non-class process.
            handle_self_instantiation_error(Selector);
        {_, undefined, _} ->
            handle_self_instantiation_error(Selector);
        {_, _, undefined} ->
            handle_self_instantiation_error(Selector);
        {CN, Mod, IsAbstract} when is_boolean(IsAbstract) ->
            case Type of
                new ->
                    beamtalk_class_instantiation:class_self_new(CN, Mod, Args);
                spawn ->
                    beamtalk_class_instantiation:class_self_spawn(CN, Mod, IsAbstract, Args)
            end
    end.

-doc """
Handle `self class <selector>` self-calls from within a class method.

The class gen_server cannot `gen_server:call(self(), ...)` — the metaclass
dispatch path would deadlock. Short-circuit the spawn/new family to the same
helpers used by `self new` and `self spawnAs:`, and raise a
clear, structured error for any other selector so callers see a useful
diagnostic rather than an opaque `calling_self` timeout.
""".
-spec handle_metaclass_self_call(beamtalk_class_dispatch:selector(), list()) -> term().
handle_metaclass_self_call('new', []) ->
    handle_self_instantiation(new, 'new', []);
handle_metaclass_self_call('new:', [Map]) ->
    handle_self_instantiation(new, 'new:', [Map]);
handle_metaclass_self_call(spawn, []) ->
    handle_self_instantiation(spawn, spawn, []);
handle_metaclass_self_call('spawnWith:', [Map]) ->
    handle_self_instantiation(spawn, 'spawnWith:', [Map]);
handle_metaclass_self_call('spawnAs:', [Name]) ->
    handle_metaclass_self_named_spawn('spawnAs:', #{}, Name);
handle_metaclass_self_call('spawnWith:as:', [InitArgs, Name]) ->
    handle_metaclass_self_named_spawn('spawnWith:as:', InitArgs, Name);
handle_metaclass_self_call(Selector, _Args) ->
    ClassName = self_class_name(),
    Error0 = beamtalk_error:new(dispatch_error, ClassName, Selector),
    Error1 = beamtalk_error:with_hint(
        Error0,
        beamtalk_error:chars_to_binary(
            io_lib:format(
                "'self class ~ts' inside a class method of '~ts' would deadlock "
                "(gen_server:call to self). Only spawn/new selectors can be "
                "short-circuited from the class process. Send this message "
                "from outside the class, or use `self ~ts` directly if the "
                "method is defined on the instance side.",
                [Selector, ClassName, Selector]
            )
        )
    ),
    beamtalk_error:raise(Error1).

-doc """
Perform a named spawn directly from within a class method.

Mirrors `handle_self_instantiation/3` but routes to `class_self_spawn_as` /
`class_self_spawn_with`, which return a Beamtalk `Result` rather than raising.
""".
-spec handle_metaclass_self_named_spawn('spawnAs:' | 'spawnWith:as:', term(), term()) -> term().
handle_metaclass_self_named_spawn(Selector, InitArgs, Name) ->
    {ClassName, Module, IsAbstract0} = beamtalk_object_class_read:own_class_facts(),
    case {ClassName, Module, IsAbstract0} of
        {CN, Mod, IsAbstract} when
            is_atom(CN),
            is_atom(Mod),
            is_boolean(IsAbstract),
            CN =/= undefined,
            Mod =/= undefined
        ->
            case Selector of
                'spawnAs:' ->
                    beamtalk_class_instantiation:class_self_spawn_as(CN, Mod, IsAbstract, Name);
                'spawnWith:as:' ->
                    beamtalk_class_instantiation:class_self_spawn_with(
                        CN, Mod, IsAbstract, InitArgs, Name
                    )
            end;
        _ ->
            handle_self_instantiation_error(Selector)
    end.

-doc """
Fallback error when the class's row metadata is missing.

Preserves the original selector and names the class from the pid
reverse index (`self_class_name/0`) for diagnostic purposes.
""".
-spec handle_self_instantiation_error(atom()) -> no_return().
handle_self_instantiation_error(Selector) ->
    ClassName = self_class_name(),
    Error0 = beamtalk_error:new(instantiation_error, ClassName, Selector),
    Error1 = beamtalk_error:with_hint(
        Error0,
        <<
            "Self-instantiation requires class metadata in the class row "
            "(published during class process init). This error indicates the call "
            "originated from a non-class process or the class was not initialized correctly."
        >>
    ),
    beamtalk_error:raise(Error1).

-doc """
The class name for diagnostics raised from a class process: the one the pid
reverse index holds for it, or `unknown` for a process that
never initialised as a class.
""".
-spec self_class_name() -> atom().
self_class_name() ->
    case beamtalk_object_class_read:own_class_name() of
        undefined -> unknown;
        ClassName -> ClassName
    end.
