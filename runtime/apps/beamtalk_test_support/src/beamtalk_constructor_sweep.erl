%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_constructor_sweep).

%%% **DDD Context:** Object System Context (test support)

-moduledoc """
The sweep over the class-side constructors that run in the caller (ADR 0167 §4).

The compiler lets a constructor run in the caller when its allow-list proves that it creates
nothing tied to the process that runs it. `sweep/1` tests that proof: it runs every such
constructor of the given classes, each in a fresh process, and answers those that left that
process with a link (a port is one), a monitor or an ETS table. The process owns nothing
before, so there are no false positives.

Which constructors run in the caller is read from what the classes published, so a new one is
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
    | {raised, term()}
    %% It ran in the constructor owner although it is published as running in the caller.
    | not_in_caller.
-type failure() :: {constructor(), problem()}.

-doc """
Run every constructor of `Classes` that runs in the caller. Answers how many ran and those that
failed.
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
The constructor selectors of `Class` that run in the caller: those that the class publishes as
direct (its own proven `new`, and the `new` and `new:` that the compiler generates for a
`Value`), and the class methods `new:`, `startLink` and `startLink:` that it leaves out of its
process-bound selectors.
""".
-spec constructors(atom()) -> [atom()].
constructors(Class) ->
    Pid = class_pid(Class),
    Direct = [
        Selector
     || {Selector, Args} <- [{new, []}, {'new:', [#{}]}],
        beamtalk_class_dispatch:lookup_direct_constructor(Pid, Selector, Args) =/= error
    ],
    Methods = [
        Selector
     || Selector <- ['new:', startLink, 'startLink:'],
        beamtalk_class_dispatch:in_caller_owner(Pid, Selector) =/= decline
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
arguments(Class, 'new:') ->
    case beamtalk_class_dispatch:lookup_direct_constructor(class_pid(Class), 'new:', [#{}]) of
        {ok, _Module} -> {ok, [#{}]};
        error -> unknown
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
    CallsBefore = owner_calls(Class),
    Sweep = self(),
    {Pid, Ref} = spawn_monitor(fun() ->
        Sweep ! {self(), construct(Class, Selector, Args)}
    end),
    receive
        {Pid, Outcome} ->
            true = erlang:demonitor(Ref, [flush]),
            case {Outcome, owner_calls(Class)} of
                {ok, CallsBefore} -> ok;
                {ok, _} -> not_in_caller;
                {Problem, _} -> Problem
            end;
        {'DOWN', Ref, process, Pid, Reason} ->
            {raised, Reason}
    end.

-spec construct(atom(), atom(), list()) -> ok | problem().
construct(Class, Selector, Args) ->
    try beamtalk_class_dispatch:class_send(class_pid(Class), Selector, Args) of
        Instance ->
            Problem = left_here(),
            ok = clean_up(Class, Instance),
            Problem
    catch
        %% A class that cannot be instantiated (`Integer new`) says so. Its constructor ran.
        error:#{error := #beamtalk_error{kind = instantiation_error}} -> left_here();
        _:Reason -> {raised, Reason}
    end.

%% A named counter belongs to the runtime and would outlive the sweep.
-spec clean_up(atom(), term()) -> ok.
clean_up('AtomicCounter', Counter) ->
    _ = beamtalk_message_dispatch:send(Counter, delete, []),
    ok;
clean_up(_Class, _Instance) ->
    ok.

%% A fresh process owns nothing, so all it has now is the constructor's.
-spec left_here() -> ok | problem().
left_here() ->
    [{links, Links}, {monitors, Monitors}] = process_info(self(), [links, monitors]),
    Left =
        [{link, Link} || Link <- Links] ++
            [{monitor, Monitored} || {_Type, Monitored} <- Monitors] ++
            [{table, ets:info(T, name)} || T <- beamtalk_constructor_owner:owned_tables()],
    case Left of
        [] -> ok;
        _ -> {left, Left}
    end.

-spec owner_calls(atom()) -> non_neg_integer().
owner_calls(Class) ->
    #{classes := Calls} = beamtalk_constructor_owner:stats(),
    maps:get(Class, Calls, 0).

-spec class_pid(atom()) -> pid().
class_pid(Class) ->
    Pid = beamtalk_class_registry:whereis_class(Class),
    true = is_pid(Pid),
    Pid.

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
    io:format("constructor sweep: ~p classes, ~p constructors run in the caller~n", [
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
