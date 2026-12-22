%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_dispatch_caller).

%%% **DDD Context:** Object System Context

-moduledoc """
Class sends with a dedicated route that run in the caller (ADR 0167 §3): `spawn`,
`spawnWith:`, `spawnAs:` and `spawnWith:as:` on an actor class (`spawn_actor/4`), and the run selectors a class inherits
from `TestCase` (`run_tests/5`). Split out of `beamtalk_class_dispatch`, which decides
that a send takes one of these routes.

Neither asks the class process anything: the class's module and abstract flag come from
its metadata row, so both work while that process is busy or suspended. What the process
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

-export([spawn_actor/4, run_tests/5]).

%% The reply tag `[alias | Alias]` is OTP's own improper list.
-dialyzer({no_improper_lists, run_tests/5}).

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
still running then is not stopped. A `native:` one is: it is still linked to the helper,
which is killed.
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
start_actor(#send{class_pid = ClassPid, selector = Selector, wait = Wait} = Send) ->
    case beamtalk_class_dispatch:started_class_name(ClassPid, Selector, Wait) of
        {ok, ClassName} ->
            {ClassName, start_actor(ClassName, settled_generation(ClassName, Selector), Send)};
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
            ok = beamtalk_class_dispatch:await_removal(ClassName),
            ok = require_class(ClassName, Running - 1, Selector),
            Running
    end.

%% `Generation` was read before the class's facts, so a removal that began since is seen.
-spec start_actor(atom(), non_neg_integer(), #send{}) ->
    {ok, #beamtalk_object{}} | {error, term()}.
start_actor(ClassName, Generation, #send{selector = Selector, args = Args} = Send) ->
    {Module, IsAbstract} = loaded_class(ClassName, Send),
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
            ok = beamtalk_class_dispatch:await_removal(ClassName),
            try
                ok = require_class(ClassName, Generation, Selector),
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

%% Raise `class_not_found` when a removal has taken `ClassName` since `Generation`, or is
%% still taking it (this process cannot wait for it, or stopped waiting).
-spec require_class(atom(), integer(), beamtalk_class_dispatch:selector()) -> ok.
require_class(ClassName, Generation, Selector) ->
    case
        beamtalk_class_removal:removed_since(ClassName, Generation) orelse
            beamtalk_class_removal:in_progress(ClassName)
    of
        true -> beamtalk_class_dispatch:raise_class_gone(ClassName, Selector);
        false -> ok
    end.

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
%% TestCase run selectors
%%====================================================================

-doc """
Run the tests of `ClassName` that `Selector` (a run selector `TestCase` defines) names and
answer the class method reply.

The tests run in a process of their own, as they did when the class process started it, so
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
    #send{deadline = Deadline} = Send = new_send(ClassPid, Selector, Args, Timeout, Wait),
    {Module, _IsAbstract} = loaded_class(ClassName, Send),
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

%% The class's module and abstract flag, once the module's code is loaded.
-spec loaded_class(atom(), #send{}) -> {module(), boolean()}.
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
            raise_gone(ClassName, Selector)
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
    ok = beamtalk_class_dispatch:await_removal(ClassName),
    beamtalk_class_dispatch:raise_class_gone(ClassName, Selector).

-spec raise_timeout(atom(), #send{}) -> no_return().
raise_timeout(ClassName, #send{selector = Selector, wait = Wait}) ->
    Error = beamtalk_error:new(
        timeout,
        ClassName,
        Selector,
        <<"It may legitimately take longer: send it with a longer timeout">>
    ),
    Message = beamtalk_error:chars_to_binary(
        io_lib:format("~ts ~ts did not finish within ~tp ms", [ClassName, Selector, Wait])
    ),
    beamtalk_error:raise(beamtalk_error:with_message(Error, Message)).
