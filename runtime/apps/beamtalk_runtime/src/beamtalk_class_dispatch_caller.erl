%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_dispatch_caller).

%%% **DDD Context:** Object System Context

-moduledoc """
Class sends with a dedicated route that starts in the caller (ADR 0167 §3): `spawn`,
`spawnWith:`, `spawnAs:` and `spawnWith:as:` on an actor class (`spawn_actor/4`), the run
selectors a class inherits from `TestCase` (`run_tests/5`), and the constructors that no
direct call answers (`construct/5`, ADR 0167 §4), which the class's constructor owner runs
when they need a process that outlives the caller. A class method whose class is not there or
not loaded yet runs here too (`run_method/4`). Split out of `beamtalk_class_dispatch`,
which decides that a send takes one of these routes.

None asks the class process anything: the class's module and abstract flag come from
its metadata row, so all work while that process is busy or suspended. What the process
used to guarantee is kept here:

- **A class that is starting or loading (BT-6781, BT-6804).** The send waits for the first
  start to return and for the module's code to be current, so it never runs a module whose
  `-on_load` has not returned. Only the caller waits: the class process stays free for the
  `-on_load`, which calls it. The wait is bounded by the send's timeout and running out of
  it raises that the class is loading.
- **A class that is reloaded.** The row is read again after a wait, and a start that found
  its module gone is made again on the module an update gave the class.
- **A class that is removed.** A removal stops the instances it finds and then the class.
  An actor that a send started meanwhile, after the removal looked, is stopped here, and
  the send raises `class_not_found` (`beamtalk_class_removal:removed_since/2`).
- **A class process that is down** is restarted first, or the send raises the restart
  limit's error, as every class send does (`class_send_with_recovery/3`). A send through an
  object of a removed class goes to the class that holds the name now (BT-6776).
""".

-include("beamtalk.hrl").

-export([spawn_actor/4, run_tests/5, construct/5, run_method/4, started_live_class/3]).

%% The reply tag `[alias | Alias]` is OTP's own improper list.
-dialyzer({no_improper_lists, run_loaded_tests/3}).

%% The class send being answered, and when its wait for a loading class ends.
-record(send, {
    class_pid :: pid(),
    selector :: beamtalk_class_dispatch:selector(),
    args :: list(),
    %% The timeout the caller gave, or `default`.
    timeout :: beamtalk_class_dispatch:call_timeout(),
    %% The same with the default filled in, for the wait and its error.
    wait :: timeout(),
    deadline :: integer() | infinity
}).

%%====================================================================
%% spawn, spawnWith:, spawnAs:, spawnWith:as:
%%====================================================================

-doc """
Start an actor of the class at `ClassPid` in the calling process and answer it
(`Selector` is `spawn` or `spawnWith:`), or raise what the start raised. The named spawns,
`spawnAs:` and `spawnWith:as:`, answer a `Result` of the same.

The actor's `initialize` has its own bound, so a `default` timeout adds none. An explicit
one bounds the whole start: the start then runs in a helper process, and running out of
time raises `timeout`. As with any start that times out, an actor whose `initialize` is
still running then is not stopped. A named or a `native:` one is: it is still linked to the
helper, which is killed. That frees the name.
""".
-spec spawn_actor(
    pid(), beamtalk_class_dispatch:selector(), list(), beamtalk_class_dispatch:call_timeout()
) -> term().
spawn_actor(ClassPid, Selector, Args, Timeout) ->
    Wait = beamtalk_class_dispatch:instantiation_call_timeout(Timeout),
    Send = new_send(live_class(ClassPid, Selector), Selector, Args, Timeout, Wait),
    {ClassName, Result} = start_actor(Send),
    case is_named(Selector) of
        true -> beamtalk_class_instantiation:named_spawn_result(ClassName, Selector, Result);
        false -> beamtalk_class_dispatch:unwrap_class_call(Result)
    end.

-spec is_named(beamtalk_class_dispatch:selector()) -> boolean().
is_named(Selector) ->
    Selector =:= 'spawnAs:' orelse Selector =:= 'spawnWith:as:'.

-spec start_actor(#send{}) -> {atom(), {ok, #beamtalk_object{}} | {error, term()}}.
start_actor(#send{selector = Selector} = Send) ->
    ClassName = started_class(Send),
    {ClassName, start_actor(ClassName, settled_generation(ClassName, Selector), Send)}.

%% The name of the class, once it is published.
-spec started_class(#send{}) -> atom().
started_class(#send{class_pid = ClassPid, selector = Selector, wait = Wait}) ->
    started_class(ClassPid, Selector, Wait).

-spec started_class(pid(), beamtalk_class_dispatch:selector(), timeout()) -> atom().
started_class(ClassPid, Selector, Wait) ->
    case beamtalk_class_dispatch:started_class_name(ClassPid, Selector, Wait) of
        {ok, ClassName} ->
            ClassName;
        not_found ->
            %% Removed, or stopped, since it was found alive.
            Name =
                case beamtalk_class_dispatch:name_before_call(ClassPid) of
                    undefined -> beamtalk_class_registry:registered_class_name(ClassPid);
                    Known -> Known
                end,
            raise_gone(Name, Selector)
    end.

%% The class's removal generation, read while no removal of it runs. One that is running is
%% waited for: the class is gone when it returns, unless it failed.
-spec settled_generation(atom(), beamtalk_class_dispatch:selector()) -> non_neg_integer().
settled_generation(ClassName, Selector) ->
    Generation = beamtalk_class_removal:generation(ClassName),
    case beamtalk_class_removal:in_progress(ClassName) of
        false ->
            Generation;
        true ->
            %% Read again: this one counts the running removal.
            Running = beamtalk_class_removal:generation(ClassName),
            ok = beamtalk_class_dispatch:require_not_removed(ClassName, Running - 1, Selector),
            Running
    end.

%% `Generation` was read before the class's facts, so a removal that began since is seen.
-spec start_actor(atom(), non_neg_integer(), #send{}) ->
    {ok, #beamtalk_object{}} | {error, term()}.
start_actor(ClassName, Generation, #send{selector = Selector} = Send) ->
    case loaded_class(ClassName, Send) of
        {renamed, NewName} ->
            start_actor(NewName, settled_generation(NewName, Selector), Send);
        Facts ->
            start_loaded_actor(ClassName, Facts, Generation, Send)
    end.

-spec start_loaded_actor(atom(), {module(), boolean()}, non_neg_integer(), #send{}) ->
    {ok, #beamtalk_object{}} | {error, term()}.
start_loaded_actor(ClassName, {Module, IsAbstract}, Generation, Send) ->
    #send{selector = Selector, args = Args} = Send,
    Result = bounded(ClassName, Send, fun() ->
        case is_named(Selector) of
            true ->
                beamtalk_class_instantiation:handle_named_spawn(
                    Args, ClassName, Module, IsAbstract
                );
            false ->
                beamtalk_class_instantiation:handle_spawn(Args, ClassName, Module, IsAbstract)
        end
    end),
    case beamtalk_class_removal:changed_since(ClassName, Generation) of
        true ->
            try
                ok = beamtalk_class_dispatch:require_not_removed(ClassName, Generation, Selector),
                Result
            catch
                Class:Reason:Stack ->
                    ok = stop_started(Result),
                    erlang:raise(Class, Reason, Stack)
            end;
        false ->
            case module_gone(Result, Module) andalso class_facts(ClassName) of
                {Other, _} when Other =/= Module ->
                    %% The module was unloaded before its `spawn` was entered, and an
                    %% update has given the class another: nothing was started.
                    start_actor(ClassName, Generation, Send);
                _ ->
                    Result
            end
    end.

%% Whether a start found no code: `Module:spawn` is what `spawn` calls, `Module:init` what a
%% named start does.
-spec module_gone({ok, #beamtalk_object{}} | {error, term()}, module()) -> boolean().
module_gone({error, undef}, _Module) -> true;
module_gone({error, {undef, [{Module, init, _, _} | _]}}, Module) -> true;
module_gone(_Result, _Module) -> false.

-spec stop_started({ok, #beamtalk_object{}} | {error, term()}) -> ok.
stop_started({ok, #beamtalk_object{pid = Pid}}) ->
    %% Linked only when a supervisor's factory made the send.
    true = unlink(Pid),
    beamtalk_behaviour_intrinsics:kill_and_wait(Pid);
stop_started({error, _}) ->
    ok.

%% Run `Start` here, or in a helper process bounded by an explicit timeout.
-spec bounded(atom(), #send{}, fun(() -> T)) -> T.
bounded(_ClassName, #send{timeout = Timeout}, Start) when
    Timeout =:= default; Timeout =:= infinity
->
    Start();
bounded(ClassName, #send{deadline = Deadline} = Send, Start) ->
    %% The new actor runs `initialize` for the session author it is started for.
    Helper = beamtalk_refactor_support:with_session_author(Start),
    case beamtalk_bounded:run(Helper, remaining(Deadline)) of
        {ok, Result} -> supervised(Result);
        {raised, Class, Reason, Stack} -> erlang:raise(Class, Reason, Stack);
        {down, Reason} -> exit(Reason);
        timeout -> raise_timeout(ClassName, Send)
    end.

%% In a supervised child's factory the supervisor makes the send, and the actor is linked to
%% it. One started in a helper process gets its link here.
%% One that crashed before that is reported to the supervisor as `noproc`.
-spec supervised(T) -> T.
supervised({ok, #beamtalk_object{pid = Pid}} = Result) ->
    case get(?BT_SUPERVISOR_SPAWN_CONTEXT_KEY) of
        true -> true = link(Pid);
        _ -> ok
    end,
    Result;
supervised(Result) ->
    Result.

%%====================================================================
%% new, new:, startLink, startLink:
%%====================================================================

%% How often a constructor that never started is sent again: its owner was stopped, or its
%% class was renamed, between the lookup and the call.
-define(CONSTRUCT_ATTEMPTS, 5).

-doc """
Run the constructor `Selector` of the class at `ClassPid` and answer its reply, `{ok, Result}`
or `{error, _}` (`beamtalk_class_constructor:run/5`). A constructor that needs a process that
outlives the caller runs in the class's constructor owner, which is started when the class
has none (`beamtalk_constructor_owner`); any other, and one that a constructor of the same
class makes, runs here.

The wait is bounded by `Timeout`; `default` is `construct_timeout/3`. Running out of it raises
`timeout`, and the constructor goes on in the owner. A constructor whose owner was stopped
before it ran is sent again, or raises `class_not_found` when the class is gone. One whose
owner was killed may have run, so it is not sent again: it raises `class_unavailable`.
""".
-spec construct(
    pid(),
    beamtalk_class_constructor:kind(),
    beamtalk_class_dispatch:selector(),
    list(),
    beamtalk_class_dispatch:call_timeout()
) -> {ok, term()} | {error, term()}.
construct(ClassPid, Kind, Selector, Args, Timeout) ->
    Wait = construct_timeout(Kind, Selector, Timeout),
    Send = new_send(ClassPid, Selector, Args, Timeout, Wait),
    %% A class with an owner in use has started, and is not being removed (its owner is
    %% stopped then), so once its code is loaded nothing else is asked first.
    case
        beamtalk_class_dispatch:local_class_alive(ClassPid) andalso
            beamtalk_class_registry:class_name_for_pid(ClassPid)
    of
        {ok, ClassName} ->
            case owner_in_use(ClassName) of
                {ok, Owner} -> construct_in(Owner, ClassName, Kind, Send, ?CONSTRUCT_ATTEMPTS);
                not_found -> construct_resolved(Kind, Send, ?CONSTRUCT_ATTEMPTS)
            end;
        _DownOrRemoved ->
            construct_resolved(Kind, Send, ?CONSTRUCT_ATTEMPTS)
    end.

-doc """
Run the class method `Selector`, which is no constructor, of the class at `ClassPid` in this
process and answer its reply, `{ok, Result}` or `{error, _}` (`{error, not_found}` when the
class has no such method).

For a send that the owner memo does not settle (`beamtalk_class_dispatch:class_send/4`): the
class may still be loading, be in a removal or be renamed meanwhile, which is waited for or
followed as for a constructor. `Timeout` bounds the wait for the load; running out of it
raises that the class is loading. The method itself has no bound, like any that runs in the
caller.
""".
-spec run_method(
    pid(), beamtalk_class_dispatch:selector(), list(), beamtalk_class_dispatch:call_timeout()
) -> {ok, term()} | {error, term()}.
run_method(ClassPid, Selector, Args, Timeout) ->
    Wait = construct_timeout(class_method, Selector, Timeout),
    Send = new_send(ClassPid, Selector, Args, Timeout, Wait),
    construct_resolved(class_method, Send, ?CONSTRUCT_ATTEMPTS).

%% `new` and `new:` have the bound of an instantiation. A constructor sent as a class method
%% (`startLink`, `startLink:`) has that of a class method, which is longer: a supervisor or a
%% connection may start slowly.
-spec construct_timeout(
    beamtalk_class_constructor:kind(),
    beamtalk_class_dispatch:selector(),
    beamtalk_class_dispatch:call_timeout()
) -> timeout().
construct_timeout(class_method, Selector, default) ->
    beamtalk_class_dispatch:class_method_call_timeout(Selector);
construct_timeout(_Kind, _Selector, Timeout) ->
    beamtalk_class_dispatch:instantiation_call_timeout(Timeout).

%% The class's owner, unless the class is moving to a module whose load has not ended: a
%% send waits for that here, not in the owner.
-spec owner_in_use(atom()) -> {ok, pid()} | not_found.
owner_in_use(ClassName) ->
    maybe
        {ok, _} = Found ?= beamtalk_constructor_owner:registered(ClassName),
        {ok, Module} ?= beamtalk_class_metadata:lookup_module(ClassName),
        true ?= beamtalk_class_metadata:is_code_loaded(ClassName, Module),
        Found
    else
        _ -> not_found
    end.

-spec construct_resolved(beamtalk_class_constructor:kind(), #send{}, non_neg_integer()) ->
    {ok, term()} | {error, term()}.
construct_resolved(Kind, #send{class_pid = ClassPid0, selector = Selector} = Send0, Attempts) ->
    ClassPid = live_class(ClassPid0, Selector),
    Send = Send0#send{class_pid = ClassPid},
    ClassName = started_class(Send),
    _ = settled_generation(ClassName, Selector),
    case loaded_class(ClassName, Send) of
        {renamed, _NewName} ->
            construct_again(ClassName, Kind, Send, Attempts);
        {_Module, IsAbstract} ->
            construct_loaded(ClassName, IsAbstract, Kind, Send, Attempts)
    end.

-spec construct_loaded(
    atom(), boolean(), beamtalk_class_constructor:kind(), #send{}, non_neg_integer()
) -> {ok, term()} | {error, term()}.
construct_loaded(ClassName, IsAbstract, Kind, Send, Attempts) ->
    #send{class_pid = ClassPid, selector = Selector, args = Args} = Send,
    %% `run/5` refuses to instantiate an abstract class, but runs its class methods.
    case
        (Kind =:= class_method orelse not IsAbstract) andalso
            beamtalk_class_constructor:needs_owner(Kind, ClassName, Selector)
    of
        false ->
            unless_moved(
                beamtalk_class_constructor:run(Kind, Selector, Args, ClassName, ClassPid),
                ClassName,
                Kind,
                Send,
                Attempts
            );
        true ->
            case beamtalk_constructor_owner:ensure(ClassName) of
                {ok, Owner} -> construct_in(Owner, ClassName, Kind, Send, Attempts);
                class_gone -> construct_again(ClassName, Kind, Send, Attempts);
                {error, Reason} -> raise_owner_not_started(ClassName, Selector, Reason)
            end
    end.

-spec construct_in(
    pid(), atom(), beamtalk_class_constructor:kind(), #send{}, non_neg_integer()
) -> {ok, term()} | {error, term()}.
construct_in(Owner, ClassName, Kind, Send, Attempts) ->
    #send{class_pid = ClassPid, selector = Selector, args = Args, deadline = Deadline} = Send,
    case beamtalk_constructor_owner:is_owner_of(ClassName) of
        true ->
            unless_moved(
                beamtalk_class_constructor:run(Kind, Selector, Args, ClassName, ClassPid),
                ClassName,
                Kind,
                Send,
                Attempts
            );
        false ->
            try
                beamtalk_constructor_owner:construct(
                    Owner, Kind, ClassPid, {Selector, Args}, remaining(Deadline)
                )
            of
                Reply -> unless_moved(Reply, ClassName, Kind, Send, Attempts)
            catch
                exit:{timeout, {gen_server, call, [Owner | _]}} ->
                    raise_timeout(ClassName, Send);
                exit:{Reason, {gen_server, call, [Owner | _]}} ->
                    %% An owner answers what the constructor raises, so a deliberate stop
                    %% means that it was stopped before it took this call.
                    case
                        Reason =:= noproc orelse
                            beamtalk_class_registry:is_deliberate_stop(Reason)
                    of
                        true -> construct_again(ClassName, Kind, Send, Attempts);
                        false -> raise_owner_gone(ClassName, Selector, Reason)
                    end
            end
    end.

%% The reply, unless nothing ran because the class had moved off `ClassName`.
-spec unless_moved(
    {ok, term()} | {error, term()} | moved,
    atom(),
    beamtalk_class_constructor:kind(),
    #send{},
    non_neg_integer()
) -> {ok, term()} | {error, term()}.
unless_moved(moved, ClassName, Kind, Send, Attempts) ->
    construct_again(ClassName, Kind, Send, Attempts);
unless_moved(Reply, _ClassName, _Kind, _Send, _Attempts) ->
    Reply.

-spec construct_again(atom(), beamtalk_class_constructor:kind(), #send{}, non_neg_integer()) ->
    {ok, term()} | {error, term()}.
construct_again(ClassName, _Kind, #send{selector = Selector}, 0) ->
    raise_gone(ClassName, Selector);
construct_again(_ClassName, Kind, Send, Attempts) ->
    construct_resolved(Kind, Send, Attempts - 1).

-spec raise_owner_gone(atom(), beamtalk_class_dispatch:selector(), term()) -> no_return().
raise_owner_gone(ClassName, Selector, Reason) ->
    beamtalk_class_dispatch:raise_class_unavailable(
        ClassName, Selector, {constructor_owner, Reason}
    ).

-spec raise_owner_not_started(atom(), beamtalk_class_dispatch:selector(), term()) ->
    no_return().
raise_owner_not_started(ClassName, Selector, Reason) ->
    beamtalk_class_dispatch:raise_class_unavailable(
        ClassName,
        Selector,
        {constructor_owner_not_started, beamtalk_supervisor_errors:start_reason(Reason)}
    ).

%%====================================================================
%% TestCase run selectors
%%====================================================================

-doc """
Run the tests of `ClassName` that `Selector` (a run selector `TestCase` defines) names and
answer the class method reply.

The tests run in a process of their own, so
nothing they leave in a mailbox or process dictionary reaches the caller. The wait is bounded: 5
minutes by default (`beamtalk_class_dispatch:class_method_call_timeout/1`), or `Timeout`.
Running out of it raises `timeout`; the tests go on, and their late answer is dropped.
""".
-spec run_tests(
    pid(),
    atom(),
    beamtalk_class_dispatch:selector(),
    list(),
    beamtalk_class_dispatch:call_timeout()
) -> {ok, term()} | {error, term()}.
run_tests(ClassPid, ClassName, Selector, Args, Timeout) ->
    Wait =
        case Timeout of
            default -> beamtalk_class_dispatch:class_method_call_timeout(Selector);
            _ -> Timeout
        end,
    run_tests(ClassName, new_send(ClassPid, Selector, Args, Timeout, Wait)).

%% One wait for the whole run, however often the class is renamed meanwhile.
-spec run_tests(atom(), #send{}) -> {ok, term()} | {error, term()}.
run_tests(ClassName, Send) ->
    case loaded_class(ClassName, Send) of
        {renamed, NewName} -> run_tests(NewName, Send);
        {Module, _IsAbstract} -> run_loaded_tests(ClassName, Module, Send)
    end.

-spec run_loaded_tests(atom(), module(), #send{}) -> {ok, term()} | {error, term()}.
run_loaded_tests(ClassName, Module, Send) ->
    #send{selector = Selector, args = Args, deadline = Deadline} = Send,
    %% An alias, so a reply that comes after the wait has ended never reaches the mailbox.
    %% The tag is the one `gen_server:reply/2` sends through an alias.
    Alias = erlang:alias(),
    Tag = [alias | Alias],
    %% The runner adds the class's own and inherited selectors from the row.
    Runner = beamtalk_test_case:spawn_test_execution(
        Selector, Args, ClassName, Module, #{}, {self(), Tag}
    ),
    Ref = erlang:monitor(process, Runner),
    Outcome =
        receive
            {Tag, Reply} -> Reply;
            {'DOWN', Ref, process, Runner, Reason} -> {error, crashed(ClassName, Selector, Reason)}
        after remaining(Deadline) -> timeout
        end,
    true = erlang:demonitor(Ref, [flush]),
    _ = erlang:unalias(Alias),
    receive
        {Tag, _Late} -> ok
    after 0 -> ok
    end,
    case Outcome of
        timeout -> raise_timeout(ClassName, Send);
        _ -> Outcome
    end.

-spec crashed(atom(), beamtalk_class_dispatch:selector(), term()) -> #beamtalk_error{}.
crashed(ClassName, Selector, Reason) ->
    beamtalk_error:with_details(
        beamtalk_error:new(test_execution_failed, ClassName, Selector), #{reason => Reason}
    ).

%%====================================================================
%% The class: alive, loaded, or gone
%%====================================================================

-spec new_send(
    pid(),
    beamtalk_class_dispatch:selector(),
    list(),
    beamtalk_class_dispatch:call_timeout(),
    timeout()
) -> #send{}.
new_send(ClassPid, Selector, Args, Timeout, Wait) ->
    Deadline =
        case Wait of
            infinity -> infinity;
            _ -> erlang:monotonic_time(millisecond) + Wait
        end,
    #send{
        class_pid = ClassPid,
        selector = Selector,
        args = Args,
        timeout = Timeout,
        wait = Wait,
        deadline = Deadline
    }.

-spec remaining(integer() | infinity) -> timeout().
remaining(infinity) -> infinity;
remaining(Deadline) -> max(0, Deadline - erlang:monotonic_time(millisecond)).

-doc """
The class at `ClassPid` with its name, for a send that asks the class's row before it runs
anything (`beamtalk_class_dispatch:metaclass_object_send/3`). A class that is down is
restarted, and one that is starting is waited for, up to `Wait`. Raises as a class send does
when there is no such class.
""".
-spec started_live_class(pid(), beamtalk_class_dispatch:selector(), timeout()) ->
    {pid(), atom()}.
started_live_class(ClassPid0, Selector, Wait) ->
    ClassPid = live_class(ClassPid0, Selector),
    {ClassPid, started_class(ClassPid, Selector, Wait)}.

%% The class's process, restarted when it is down. Only this check runs under the crash
%% recovery, which makes its action twice: a start must be made once.
-spec live_class(pid(), beamtalk_class_dispatch:selector()) -> pid().
live_class(ClassPid, Selector) ->
    beamtalk_class_dispatch:class_send_with_recovery(ClassPid, Selector, fun(Pid) ->
        case beamtalk_class_dispatch:local_class_alive(Pid) of
            true -> Pid;
            %% The shape of the exit the recovery reads the dead process from.
            false -> exit({noproc, {gen_server, call, [Pid, Selector]}})
        end
    end).

%% The class's module and abstract flag, once the module's code is loaded; `{renamed, NewName}`
%% when the class has lost the row under `ClassName` to a rename.
-spec loaded_class(atom(), #send{}) -> {module(), boolean()} | {renamed, atom()}.
loaded_class(ClassName, #send{selector = Selector, deadline = Deadline} = Send) ->
    case class_facts(ClassName) of
        {Module, _} = Facts ->
            case beamtalk_class_metadata:is_code_loaded(ClassName, Module) of
                true ->
                    Facts;
                false ->
                    %% `code:ensure_loaded/1` has no timeout, and waits for an `-on_load`.
                    Load = fun() -> code:ensure_loaded(Module) end,
                    case beamtalk_bounded:run(Load, remaining(Deadline)) of
                        timeout ->
                            #send{class_pid = ClassPid, wait = Wait} = Send,
                            beamtalk_class_dispatch:raise_class_loading(ClassPid, Selector, Wait);
                        _LoadedOrFailed ->
                            %% A load that failed is answered by the send itself. The
                            %% load, or an update during it, may have changed the row.
                            case class_facts(ClassName) of
                                {Module, _} = Current -> Current;
                                _ -> loaded_class(ClassName, Send)
                            end
                    end
            end;
        not_found ->
            case beamtalk_class_registry:renamed_from(ClassName, Send#send.class_pid) of
                {ok, NewName} -> {renamed, NewName};
                no -> raise_gone(ClassName, Selector)
            end
    end.

-spec class_facts(atom()) -> {module(), boolean()} | not_found.
class_facts(ClassName) ->
    case
        {
            beamtalk_class_metadata:lookup_module(ClassName),
            beamtalk_class_metadata:lookup_is_abstract(ClassName)
        }
    of
        {{ok, Module}, {ok, IsAbstract}} -> {Module, IsAbstract};
        %% A class with no module has no code to run: the start answers `undef`.
        {not_found, {ok, IsAbstract}} -> {undefined, IsAbstract};
        {_, not_found} -> not_found
    end.

-spec raise_gone(atom(), beamtalk_class_dispatch:selector()) -> no_return().
raise_gone(ClassName, Selector) ->
    _ = beamtalk_class_registry:await_removal(ClassName),
    beamtalk_class_dispatch:raise_class_gone(ClassName, Selector).

-spec raise_timeout(atom(), #send{}) -> no_return().
raise_timeout(ClassName, #send{selector = Selector, wait = Wait}) ->
    Error = beamtalk_error:new(
        timeout,
        ClassName,
        Selector,
        <<"It may legitimately take longer: send it with a longer timeout">>
    ),
    beamtalk_error:raise(
        beamtalk_error:with_message_fmt(
            Error, "~ts ~ts did not finish within ~tp ms", [ClassName, Selector, Wait]
        )
    ).
