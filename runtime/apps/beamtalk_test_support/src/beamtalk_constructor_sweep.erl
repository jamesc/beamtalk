%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_constructor_sweep).

%%% **DDD Context:** Object System Context (test support)

-moduledoc """
The sweep over the class-side constructors (ADR 0167 §4).

A constructor runs in the caller, so what it ties to its process ends with the caller. `sweep/1`
runs every constructor of the given classes, each in a fresh process, and answers those that
left that process with a link (a port is one), a monitor or an ETS table. The process owns
nothing before, so there are no false positives. The process that a `startLink` answers may be
linked.

The constructors are read from what the classes published, so a new one is
swept without a change here. It must be given arguments in `arguments/2`, though, when it takes
one: a constructor without them is a failure, not a skip.

Used by `beamtalk_constructor_sweep_tests` for the stdlib and by `just test-examples`, through
`main/1`, for the example packages.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([sweep/1, constructors/1, main/1]).

-export_type([failure/0]).

-type constructor() :: {Class :: atom(), Selector :: atom()}.
-type problem() ::
    %% What the constructor left with the process.
    {left, [{link | monitor | table, term()}]}
    %% It takes an argument that `arguments/2` does not know.
    | no_arguments
    | {raised, term()}.
-type failure() :: {constructor(), problem()}.

-doc """
Run every constructor of `Classes`. Answers how many ran and those that failed.
""".
-spec sweep([atom()]) -> {non_neg_integer(), [failure()]}.
sweep(Classes) ->
    Constructors = [{Class, Selector} || Class <- Classes, Selector <- constructors(Class)],
    Failures = [
        {Constructor, Problem}
     || Constructor <- Constructors, Problem <- [run(Constructor)], Problem =/= ok
    ],
    {length(Constructors), Failures}.

-doc """
The constructor selectors of `Class`: those whose generated function a send calls itself (its
own `new`, and the `new` and `new:` that the compiler generates for a `Value`), and the class
methods `new`, `new:`, `startLink` and `startLink:`, its own or inherited.
""".
-spec constructors(atom()) -> [atom()].
constructors(Class) ->
    Direct = [
        Selector
     || {Selector, Args} <- [{new, []}, {'new:', [#{}]}],
        beamtalk_class_dispatch:lookup_direct_constructor(Class, Selector, Args) =/= error
    ],
    Methods = [
        Selector
     || Selector <- [new, 'new:', startLink, 'startLink:'],
        beamtalk_class_dispatch:in_caller_owner(Class, Selector) =/= decline
    ],
    lists:usort(Direct ++ Methods).

%% Representative arguments of the constructors that take one. The generated `new:` of a
%% `Value` takes a dictionary of fields.
-spec arguments(atom(), atom()) -> {ok, list()} | unknown.
arguments(_Class, new) ->
    {ok, []};
arguments(_Class, startLink) ->
    {ok, []};
arguments('AtomicCounter', 'new:') ->
    {ok, [beamtalk_constructor_sweep_counter]};
arguments(Class, 'new:') when
    Class =:= 'Array'; Class =:= 'List'; Class =:= 'Set'; Class =:= 'Tuple'
->
    {ok, [[1, 2]]};
%% These refuse, whatever the argument.
arguments(Class, 'new:') when
    Class =:= 'DateTime';
    Class =:= 'Duration';
    Class =:= 'Random';
    Class =:= 'Regex';
    Class =:= 'Stream';
    Class =:= 'Uuid'
->
    {ok, [1]};
arguments(Class, 'new:') ->
    case beamtalk_class_dispatch:lookup_direct_constructor(Class, 'new:', [#{}]) of
        {ok, _Module} ->
            {ok, [#{}]};
        error ->
            %% `Actor` refuses it for all its subclasses.
            case beamtalk_class_derived_cache:inherits_from(Class, 'Actor') of
                true -> {ok, [#{}]};
                false -> unknown
            end
    end;
arguments(_Class, _Selector) ->
    unknown.

-spec run(constructor()) -> ok | problem().
run({Class, Selector}) ->
    case arguments(Class, Selector) of
        unknown -> no_arguments;
        {ok, Args} -> run_in_fresh_process(Class, Selector, Args)
    end.

-spec run_in_fresh_process(atom(), atom(), list()) -> ok | problem().
run_in_fresh_process(Class, Selector, Args) ->
    Sweep = self(),
    {Pid, Ref} = spawn_monitor(fun() ->
        Sweep ! {self(), construct(Class, Selector, Args)}
    end),
    receive
        {Pid, Outcome} ->
            true = erlang:demonitor(Ref, [flush]),
            Outcome;
        {'DOWN', Ref, process, Pid, Reason} ->
            {raised, Reason}
    end.

-spec construct(atom(), atom(), list()) -> ok | problem().
construct(Class, Selector, Args) ->
    Before = processes(),
    try beamtalk_class_dispatch:class_send(Class, Selector, Args) of
        Instance ->
            Linked = beamtalk_constructor_check:linked_answer(Selector, Instance),
            Problem = left_here(Linked),
            ok = stop(Linked, Before),
            ok = clean_up(Class, Instance),
            Problem
    catch
        %% A class that cannot be instantiated (`Integer new`, `Regex new: 1`) says so. Its
        %% constructor ran.
        error:#{error := #beamtalk_error{kind = Kind}} when
            Kind =:= instantiation_error; Kind =:= user_error
        ->
            left_here([]);
        _:Reason ->
            {raised, Reason}
    end.

%% A named counter belongs to the runtime and would outlive the sweep.
-spec clean_up(atom(), term()) -> ok.
clean_up('AtomicCounter', Counter) ->
    _ = beamtalk_message_dispatch:send(Counter, delete, []),
    ok;
clean_up(_Class, _Instance) ->
    ok.

%% The process that a `startLink` answered would outlive the sweep, and a registered one would be in
%% the way of the next constructor. It may have no link to this process (`self supervise`). One that
%% was there `Before`, this process included, is not the constructor's.
-spec stop([{link, pid()}], [pid()]) -> ok.
stop(Linked, Before) ->
    lists:foreach(
        fun beamtalk_test_proc:kill_and_wait/1,
        [Pid || {link, Pid} <- Linked, not lists:member(Pid, Before)]
    ).

%% A fresh process owns nothing, so all it has now is the constructor's.
-spec left_here([{link, pid()}]) -> ok | problem().
left_here(Meant) ->
    [{links, Links}, {monitors, Monitors}] = process_info(self(), [links, monitors]),
    Left =
        [{link, Link} || Link <- Links] ++
            [{monitor, Monitored} || {_Type, Monitored} <- Monitors] ++
            [{table, ets:info(T, name)} || T <- beamtalk_constructor_check:owned_tables()],
    case Left -- Meant of
        [] -> ok;
        Unmeant -> {left, Unmeant}
    end.

-doc """
Sweep the classes of the built package whose ebin directory is given and stop the node:
status 0 when every constructor left nothing, else 1, with each failure on standard error.
""".
-spec main([file:filename()]) -> no_return().
main([EbinDir]) ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_stdlib),
    ok = beamtalk_test_boot:boot_real_stdlib('Object'),
    {ok, []} = beamtalk_module_activation:activate_ebin(EbinDir),
    Modules = beamtalk_module_activation:find_bt_modules_in_dir(EbinDir),
    Classes = [
        Class
     || {Module, Class} <- maps:to_list(beamtalk_class_registry:module_to_class_map()),
        lists:member(Module, Modules)
    ],
    {Swept, Failures} = sweep(Classes),
    io:format("constructor sweep: ~p classes, ~p constructors~n", [
        length(Classes), Swept
    ]),
    lists:foreach(
        fun({{Class, Selector}, Problem}) ->
            io:format(standard_error, "~ts class >> ~ts: ~tp~n", [Class, Selector, Problem])
        end,
        Failures
    ),
    halt(
        case Classes =/= [] andalso Failures =:= [] of
            true -> 0;
            false -> 1
        end
    ).
