%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_actor_initialize).

%%% **DDD Context:** Actor System Context

-moduledoc """
The `initialize` chain of an actor start (ADR 0078): every class above the actor's
class that defines `initialize`, and the class itself, from the top down, each once.

The chain is read from the class table when the actor starts, not fixed when the
actor's class is compiled (BT-7119): a class anywhere in the chain can gain, lose or
change its `initialize`, or get another superclass, while the classes below it stay
as they are. The chain is memoised in `beamtalk_class_derived_cache`, which every
class write invalidates, so a start costs one cached read in `init/1` and one more
when there is an `initialize` to run.

Called by generated code: `init_result/3` ends the outermost `init/1`, `run/2` is the
`initialize` step of `handle_continue/2`.
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([chain/1, init_result/3, run/2]).

-type entry() :: {beamtalk_object_class:class_name(), module() | undefined}.

-doc """
The classes whose own `initialize` runs when a `Class` starts, topmost first, each
with its module (`undefined` for a class made at run time, which has none). `Actor`'s
own `initialize` does nothing and is left out.
""".
-spec chain(beamtalk_object_class:class_name()) -> [entry()].
chain(Class) ->
    beamtalk_class_derived_cache:fetch_registered(
        {initialize_chain, Class}, Class, fun() -> chain_from(Class, []) end
    ).

%% `method_owner/2` answers the nearest class that defines it; what is above that
%% class is asked for the next one.
-spec chain_from(beamtalk_object_class:class_name() | none, [entry()]) -> [entry()].
chain_from(none, Acc) ->
    Acc;
chain_from(Class, Acc) ->
    case beamtalk_dispatch:method_owner(Class, initialize) of
        none ->
            Acc;
        {ok, 'Actor', _} ->
            Acc;
        {ok, Owner, Module} ->
            chain_from(beamtalk_object_class_read:superclass_safe(Owner), [{Owner, Module} | Acc])
    end.

-doc """
The answer of an actor's own `init/1` (never of one called as the helper of a
subclass): announce the start, and defer to `handle_continue/2` when there is an
`initialize` to run or, with `HasFieldCheck`, fields to check afterwards. Deferred, so
that the actor's loop runs when `initialize` does and a send to `self` cannot
deadlock; OTP handles no message before that step.
""".
-spec init_result(beamtalk_object_class:class_name(), map(), boolean()) ->
    {ok, map()} | {ok, map(), {continue, initialize}}.
init_result(Class, State, HasFieldCheck) ->
    ok = beamtalk_actor:lifecycle_started(Class),
    case HasFieldCheck orelse chain(Class) =/= [] of
        true ->
            {ok, beamtalk_actor:take_init_ack(State, initializing), {continue, initialize}};
        false ->
            {ok, beamtalk_actor:take_init_ack(State, initialized)}
    end.

-doc """
Run the chain of `Class` on `State`: each `initialize` gets the state the one before
it left. The first that fails is logged with the class that defines it and stops the
actor.
""".
-spec run(beamtalk_object_class:class_name(), map()) -> {ok, map()} | {stop, term(), map()}.
run(Class, State) ->
    case chain(Class) of
        [] -> {ok, State};
        Chain -> run_each(Chain, beamtalk_actor:make_self(State), State)
    end.

-spec run_each([entry()], #beamtalk_object{}, map()) -> {ok, map()} | {stop, term(), map()}.
run_each([], _Self, State) ->
    {ok, State};
run_each([{Owner, Module} | Rest], Self, State) ->
    case run_one(Owner, Module, Self, State) of
        {reply, _, NewState} ->
            run_each(Rest, Self, NewState);
        {error, {Type, Reason, Stack} = Raised, ErrState} when is_list(Stack) ->
            ?LOG_ERROR(beamtalk_error:format_safe({Type, Reason}, Stack), #{
                class => Owner,
                reason => {Type, Reason},
                stacktrace => Stack,
                domain => [beamtalk, runtime]
            }),
            {stop, Raised, ErrState};
        {error, Error, ErrState} ->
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
                {error, {Type, Reason, beamtalk_exception_handler:capture_stacktrace(Stack)},
                    State}
        end,
    ok = beamtalk_actor_state:uninstall(Old),
    _ = erase(?BT_CALL_STACK_KEY),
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
        {error, _, _} = Error ->
            Error;
        {error, Error} ->
            {error, Error, State}
    end;
send_initialize(_Owner, Module, Self, State) ->
    Module:dispatch(initialize, [], Self, State).
