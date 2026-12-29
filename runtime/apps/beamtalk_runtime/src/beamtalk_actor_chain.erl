%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_actor_chain).

%%% **DDD Context:** Actor System Context

-moduledoc """
What the classes of an actor's superclass chain decide about how it starts and stops:

- which `initialize` methods run (ADR 0078: every class that defines one, from the
  top down, each once);
- which fields must have a value afterwards: typed, without a default, not `late`
  and not admitting `nil`;
- whether the process traps exits, so that `terminate:` runs at a shutdown
  (BT-3596), and whether a `Server` gets linked exits in `onLinkedExit:reason:`
  (BT-4052).

All of it is read from the class table when an actor starts, never written into the
compiled class (BT-7119): a class anywhere in the chain can gain, lose or change such
a method or field, or get another superclass, while the classes below it stay as they
are. The answer is memoised in `beamtalk_class_derived_cache`, which every class write
invalidates, so a start costs a few cached reads.

An actor whose class, or a class above it, has no row does not start: nothing says
which `initialize` it skips. The runtime registers what is loaded when it starts
(`beamtalk_module_activation:activate_loaded/1`), so this is an actor started without a
running runtime, or one whose class is being removed or cannot be loaded. An actor that
already runs is not stopped for it.

Called by generated code: `enter/1` begins the outermost `init/1` and `init_result/3`
ends it, `run_initialize/2` is the `initialize` step of `handle_continue/2`, and a
`Server`'s `handle_info/2` asks `linked_exit/3`.
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([facts/1, enter/1, init_result/3, run_initialize/2, linked_exit/3]).

-export_type([facts/0]).

%% A class that defines `initialize`, with its module (`undefined` for a class made at
%% run time, which has none).
-type initializer() :: {beamtalk_object_class:class_name(), module() | undefined}.
-type required_field() ::
    {beamtalk_object_class:class_name(), Field :: atom(), Type :: binary()}.
-type facts() :: #{
    %% The class of the chain that has no row, or `none`: the other facts then miss
    %% what it and the classes above it decide.
    unregistered := none | beamtalk_object_class:class_name(),
    initializers := [initializer()],
    required := [required_field()],
    traps_exit := boolean(),
    exit_hook := boolean()
}.

-doc """
The facts of `Class`'s chain. Lists are ordered from the topmost class down. `Actor`'s
own `initialize` and `terminate:` and `Server`'s own `onLinkedExit:reason:` do nothing
and do not count.
""".
-spec facts(beamtalk_object_class:class_name()) -> facts().
facts(Class) ->
    beamtalk_class_derived_cache:fetch_registered(
        {actor_chain, Class}, Class, fun() -> compute(Class) end
    ).

-spec compute(beamtalk_object_class:class_name()) -> facts().
compute(Class) ->
    {Chain, Unregistered} = below_actor(Class),
    ExitHook =
        lists:member('Server', Chain) andalso
            overrides(Class, 'onLinkedExit:reason:', 'Server'),
    #{
        unregistered => Unregistered,
        initializers => [
            {Name, Module}
         || Name <- Chain,
            {ok, Owner, Module} <- [beamtalk_dispatch:method_owner(Name, initialize)],
            Owner =:= Name
        ],
        required => lists:flatmap(fun own_required_fields/1, Chain),
        traps_exit => ExitHook orelse overrides(Class, 'terminate:', 'Actor'),
        exit_hook => ExitHook
    }.

%% `Class` and the classes above it, up to but without `Actor`, topmost first, and the
%% class without a row that the walk ended at, or `none`.
-spec below_actor(beamtalk_object_class:class_name()) ->
    {[beamtalk_object_class:class_name()], none | beamtalk_object_class:class_name()}.
below_actor(Class) ->
    Step = fun
        ({'Actor', Below}, _Depth) ->
            {found, {Below, none}};
        ({Name, Below}, _Depth) ->
            case beamtalk_class_metadata:lookup_superclass(Name) of
                {ok, none} -> {found, {[Name | Below], none}};
                {ok, Super} -> {next, {Super, [Name | Below]}};
                not_found -> {found, {[Name | Below], Name}}
            end
    end,
    case beamtalk_hierarchy:walk_or_warn({Class, []}, Step, "beamtalk_actor_chain", #{}) of
        {found, Answer} -> Answer;
        {cycle, {_Name, Names}} -> {Names, none}
    end.

%% The facts of a chain that is wholly registered, or a `class_not_found` that names the
%% class that is not.
-spec start_facts(beamtalk_object_class:class_name()) -> {ok, facts()} | {error, #beamtalk_error{}}.
start_facts(Class) ->
    start_facts(Class, false).

-spec start_facts(beamtalk_object_class:class_name(), LoadedAbove :: boolean()) ->
    {ok, facts()} | {error, #beamtalk_error{}}.
start_facts(Class, LoadedAbove) ->
    case facts(Class) of
        #{unregistered := none} = Facts ->
            {ok, Facts};
        #{unregistered := Missing} when LoadedAbove ->
            Hint =
                <<"An actor needs its class: is the beamtalk_runtime application started, and the class's module on the code path?">>,
            {error, beamtalk_error:with_hint(beamtalk_error:new(class_not_found, Missing), Hint)};
        #{} ->
            ok = load_above(Class),
            start_facts(Class, true)
    end.

%% Load the modules of the classes above `Class`: loading a class does not load its
%% superclass, and the start of an actor may be the first use of it. Each compiled actor
%% names its superclass's module, and `'__beamtalk_secrets'/0` calls that up the chain.
-spec load_above(beamtalk_object_class:class_name()) -> ok.
load_above(Class) ->
    case beamtalk_class_metadata:lookup_module(Class) of
        {ok, Module} ->
            try Module:'__beamtalk_secrets'() of
                _ -> ok
            catch
                %% The module is not there, or the superclass was removed: the class
                %% stays unregistered.
                error:undef -> ok;
                error:{secret_metadata_unavailable, _, _} -> ok
            end;
        not_found ->
            ok
    end.

%% Whether `Class` finds `Selector` below `Default`, the class with the method that does
%% nothing.
-spec overrides(beamtalk_object_class:class_name(), atom(), beamtalk_object_class:class_name()) ->
    boolean().
overrides(Class, Selector, Default) ->
    case beamtalk_dispatch:method_owner(Class, Selector) of
        {ok, Owner, _Module} -> Owner =/= Default;
        none -> false
    end.

-spec own_required_fields(beamtalk_object_class:class_name()) -> [required_field()].
own_required_fields(Class) ->
    maybe
        {ok, Module} ?= beamtalk_class_metadata:lookup_module(Class),
        {ok, Meta} ?= beamtalk_class_metadata:read_meta(Module),
        [{Class, Field, Type} || {Field, Type} <- maps:get(init_required_fields, Meta, [])]
    else
        _ -> []
    end.

-doc """
The start of an actor's own `init/1` (never of one called as the helper of a
subclass): mark the process as an actor of `Class`, and let it trap exits if its chain
has something to run at an exit. The answer is for `init_result/3`. Raises
`class_not_found` when a class of the chain is not registered.

The default values of the fields run next. Whoever starts the actor waits for them, so
a send back to it is a `deadlock_detected` (BT-7442).
""".
-spec enter(beamtalk_object_class:class_name()) -> facts().
enter(Class) ->
    #{traps_exit := TrapsExit} =
        Facts =
        case start_facts(Class) of
            {ok, Found} -> Found;
            {error, Error} -> beamtalk_error:raise(Error)
        end,
    _ = TrapsExit andalso process_flag(trap_exit, true),
    _ = put('$beamtalk_actor', Class),
    ok = beamtalk_start_waiters:take_from_starter(),
    %% Its presence is what `beamtalk_actor_registry:resolve_global_conflict/3` checks;
    %% actor listings show it.
    _ = put('$beamtalk_actor_started_at', erlang:system_time(microsecond)),
    Facts.

-doc """
The answer of an actor's own `init/1`: announce the start, and defer to
`handle_continue/2` when there is an `initialize` to run or a field to check.
Deferred, so that the actor's loop runs when `initialize` does and a send to `self`
cannot deadlock; OTP handles no message before that step.
""".
-spec init_result(beamtalk_object_class:class_name(), map(), facts()) ->
    {ok, map()} | {ok, map(), {continue, initialize}}.
init_result(Class, State, #{initializers := Initializers, required := Required}) ->
    ok = beamtalk_actor:lifecycle_started(Class),
    %% From here on only a starter that waits for `initialize` waits (`take_init_ack/2`).
    ok = beamtalk_start_waiters:clear(),
    case {Initializers, Required} of
        {[], []} ->
            {ok, beamtalk_actor:take_init_ack(State, initialized)};
        _ ->
            {ok, beamtalk_actor:take_init_ack(State, initializing), {continue, initialize}}
    end.

-doc """
Run the `initialize` methods of `Class`'s chain on `State`, each on the state the one
before it left, then check that every required field has a value. The first that fails
is logged and stops the actor.
""".
-spec run_initialize(beamtalk_object_class:class_name(), map()) ->
    {ok, map()} | {stop, term(), map()}.
run_initialize(Class, State) ->
    case start_facts(Class) of
        {ok, #{initializers := Initializers, required := Required}} ->
            case run_each(Initializers, beamtalk_actor:make_self(State), State) of
                {ok, NewState} -> check_required(Required, Class, NewState);
                Stop -> Stop
            end;
        {error, Error} ->
            stop_failed(Error, Class, State)
    end.

%% Stop an actor for `Error`. The exception object is the reason: Beamtalk code reads it in
%% `onExit:` and `#DOWN`.
-spec stop_failed(#beamtalk_error{}, beamtalk_object_class:class_name(), map()) ->
    {stop, term(), map()}.
stop_failed(Error, Class, State) ->
    Reason = beamtalk_exception_handler:wrap(Error),
    ok = beamtalk_actor:ack_init_failed(Reason),
    ?LOG_ERROR(beamtalk_error:format_safe(Error), #{
        class => Class, reason => Error, domain => [beamtalk, runtime]
    }),
    {stop, Reason, State}.

-spec check_required([required_field()], beamtalk_object_class:class_name(), map()) ->
    {ok, map()} | {stop, term(), map()}.
check_required([], _Class, State) ->
    {ok, State};
check_required([{Owner, Field, Type} | Rest], Class, State) ->
    case maps:get(Field, State, nil) of
        nil ->
            Hint = beamtalk_error:format_text(
                "~ts field '~ts' (:: ~ts) was not initialized~ts",
                [Owner, Field, Type, internal_field_note(Owner, Field)]
            ),
            Error = beamtalk_error:with_hint(
                beamtalk_error:new(uninitialized_state_error, Owner), Hint
            ),
            stop_failed(Error, Class, State);
        _ ->
            check_required(Rest, Class, State)
    end.

%% Only the package of an `internal` field can set it (ADR 0071), so a caller must not try to
%% pass it.
-spec internal_field_note(beamtalk_object_class:class_name(), atom()) -> unicode:chardata().
internal_field_note(Owner, Field) ->
    maybe
        {ok, Module} ?= beamtalk_class_metadata:lookup_module(Owner),
        {ok, #{internal_fields := Fields} = Meta} ?= beamtalk_class_metadata:read_meta(Module),
        true ?= lists:member(Field, Fields),
        [
            ". The field is internal",
            case Meta of
                #{package := Package} when Package =/= none ->
                    io_lib:format(" to package '~ts'", [Package]);
                _ ->
                    ""
            end,
            ": its class has to give it a default or assign it in 'initialize'"
        ]
    else
        _ -> ""
    end.

-doc """
What the `handle_info/2` of a `Server` of `Class` does first: `{hook, Pid, Reason}` when
`Msg` is the exit of a linked process and the chain has an `onLinkedExit:reason:` to
send it to, normal exits included; else as `beamtalk_actor:handle_linked_exit/2`.
""".
-spec linked_exit(term(), map(), beamtalk_object_class:class_name()) ->
    {stop, term(), map()} | {noreply, map()} | {hook, term(), term()} | pass.
linked_exit({'EXIT', From, Reason} = Msg, State, Class) ->
    case facts(Class) of
        #{exit_hook := true} -> {hook, From, Reason};
        _ -> beamtalk_actor:handle_linked_exit(Msg, State)
    end;
linked_exit(_Msg, _State, _Class) ->
    pass.

-spec run_each([initializer()], #beamtalk_object{}, map()) -> {ok, map()} | {stop, term(), map()}.
run_each([], _Self, State) ->
    {ok, State};
run_each([{Owner, Module} | Rest], Self, State) ->
    case run_one(Owner, Module, Self, State) of
        {reply, _, NewState} ->
            run_each(Rest, Self, NewState);
        {error, {Type, Reason, Stack} = Raised, ErrState} when is_list(Stack) ->
            ok = beamtalk_actor:ack_init_failed(Raised),
            ?LOG_ERROR(beamtalk_error:format_safe({Type, Reason}, Stack), #{
                class => Owner,
                reason => {Type, Reason},
                stacktrace => Stack,
                domain => [beamtalk, runtime]
            }),
            {stop, Raised, ErrState};
        {error, Error, ErrState} ->
            ok = beamtalk_actor:ack_init_failed(Error),
            ?LOG_ERROR(beamtalk_error:format_safe(Error), #{
                class => Owner, reason => Error, domain => [beamtalk, runtime]
            }),
            {stop, Error, ErrState}
    end.

%% One `initialize`, with the actor's state installed for sends to `self`.
-spec run_one(
    beamtalk_object_class:class_name(), module() | undefined, #beamtalk_object{}, map()
) -> {reply, term(), map()} | {error, term(), map()}.
run_one(Owner, Module, Self, State) ->
    Old = beamtalk_actor_state:install(State),
    Result =
        try
            send_initialize(Owner, Module, Self, State)
        catch
            %% A `^` out of a block whose method is gone: a bare error, as in the
            %% generated `safe_dispatch/4`.
            throw:Nlr when ?IS_NLR(Nlr) ->
                {error, Nlr, State};
            Type:Reason:Stack ->
                {error, {Type, Reason, beamtalk_exception_handler:capture_stacktrace(Stack)}, State}
        end,
    ok = beamtalk_actor_state:uninstall(Old),
    Result.

%% The send starts at the class that defines the method, so an override below it is
%% not found.
-spec send_initialize(
    beamtalk_object_class:class_name(), module() | undefined, #beamtalk_object{}, map()
) -> {reply, term(), map()} | {error, term(), map()}.
send_initialize(Owner, undefined, Self, State) ->
    case beamtalk_dispatch:lookup(initialize, [], Self, State, Owner) of
        {reply, Result, _} ->
            %% A runtime fun gets no state: what it changed through sends to `self` is
            %% in the installed state.
            {reply, Result, beamtalk_actor_state:take()};
        {error, Error} ->
            {error, Error, State}
    end;
send_initialize(_Owner, Module, Self, State) ->
    Module:dispatch(initialize, [], Self, State).
