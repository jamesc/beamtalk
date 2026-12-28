%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Object System Context

-module(beamtalk_value_print).
-moduledoc """
The one rule for rendering a value object *nested* in another value's text
(BT-6787): a field of a `Value`, an element of a collection, a tuple or a plain
map. The counterpart of `beamtalk_actor_print`, which does the same for actors.

## Rule (ADR 0094 §3, §4)

A nested value prints through its own `printString`. A class may override it to
hide a field, so no failure may fall back to showing the fields:

| `printString` of the nested value's class | Result |
|---|---|
| inherited from `Value` or `Object` | not this module's case: the caller renders it (`override/1` answers `none`) |
| overridden, answers text | that text |
| overridden, raises, answers a non-String, never returns or allocates without bound | `ClassName(...)` |
| overridden, and prints the value itself again (its holder, say), or nests more than `?MAX_ACTIVE` overrides | `ClassName(...)` at the repeated value |

Who overrides `printString` is asked at every print
(`beamtalk_dispatch:method_owner/2`, whose memo every class write invalidates),
so a hot reload that adds or removes an override shows in the next print.

## Bound

An override that can run user code runs in a killable worker (`run_bounded/2`),
so it sees the worker's `self()` and process dictionary. A stdlib override
(`DateTime`, `Duration`, ...) that reaches no user code runs in the caller.

- In the caller, the overrides of one outermost print (`with_scope/1`) share
  `?SCOPE_BUDGET_MS`, and only *failed* renders spend it: the text is program
  data, so it must not be cut because a large collection takes long to print.
- In a worker, the bound is what the worker has left.

Either way one override gets at most half of what is left, so the text around
an override that never returns still has time to finish, and many of them cost
one budget in total. `beamtalk_actor_print:with_value_guard/2` replaces the
budget for callers whose output must not depend on load. The guard is
then the bound of each override, not halved or shared.
""".

-include("beamtalk.hrl").

-export([
    override/1,
    render/2,
    send_print_string/1,
    render_display/1,
    elided/1,
    with_scope/1,
    run_bounded/2
]).

%% Time that failed overrides of one outermost print may cost its caller.
-define(SCOPE_BUDGET_MS, 1000).
%% Overrides that may be running inside each other. Matches the structural
%% renderer's depth cap.
-define(MAX_ACTIVE, 5).
%% BT-5906: heap cap (words) for a printString worker (~64 MB).
-define(WORKER_MAX_HEAP_WORDS, 8_000_000).
%% Backstop before the watchdog kills a worker whose caller never answered.
-define(WATCHDOG_GRACE_MS, 1000).

%% Milliseconds failed renders have cost the current `with_scope/1`.
-define(SPENT_KEY, '$beamtalk_value_print_spent').
%% In a worker: when its caller stops waiting (monotonic ms).
-define(DEADLINE_KEY, '$beamtalk_value_print_deadline').
%% In a worker: the values whose overrides are running, innermost first.
-define(ACTIVE_KEY, '$beamtalk_value_print_active').

-doc """
Whose `printString` an instance of `ClassName` answers with: a `user` class's
override, a `stdlib` class's, or `none` when it is the default of `Value` or
`Object` (or the class is not registered).
""".
-spec override(atom()) -> user | stdlib | none.
override(ClassName) ->
    override(ClassName, 'printString').

-spec override(atom(), 'printString' | 'displayString') -> user | stdlib | none.
override(ClassName, Selector) ->
    case beamtalk_dispatch:method_owner(ClassName, Selector) of
        {ok, Owner, _Module} when Owner =:= 'Value'; Owner =:= 'Object'; Owner =:= 'ProtoObject' ->
            none;
        {ok, _Owner, undefined} ->
            user;
        {ok, _Owner, Module} ->
            case beamtalk_module_name:is_stdlib_module(Module) of
                true -> stdlib;
                false -> user
            end;
        none ->
            none
    end.

-doc """
The text of `Value`, an instance of `ClassName` whose class overrides
`printString`, per the module rule. Never raises and never hangs.
""".
-spec render(map(), atom()) -> binary().
render(Value, ClassName) ->
    render(Value, ClassName, 'printString').

-doc """
The `displayString` text of `Value`, a tagged map inside a collection that is
being displayed, under the same rule: what fails is elided, not raised.
""".
-spec render_display(map()) -> binary().
render_display(Value) ->
    render(Value, beamtalk_tagged_map:class_of(Value, 'Object'), 'displayString').

-spec render(map(), atom(), 'printString' | 'displayString') -> binary().
render(Value, ClassName, Selector) ->
    Print = fun() ->
        beamtalk_actor_print:reply_text(beamtalk_primitive:send(Value, Selector, []))
    end,
    Result =
        case runs_user_code(Value) of
            true ->
                render_in_worker(Value, Print);
            false ->
                try
                    {ok, Print()}
                catch
                    _:_ -> error
                end
        end,
    case Result of
        {ok, {ok, Text}} -> Text;
        _ -> elided(ClassName)
    end.

-doc """
What `printString` answers for `Value`, sent in a worker if it can run user
code. For a printer that walks a container itself (`beamtalk_container_print`)
instead of having `render/2` send the container the message: raises where that
would have elided the whole.
""".
-spec send_print_string(term()) -> binary().
send_print_string(Value) ->
    Print = fun() ->
        beamtalk_actor_print:reply_text(beamtalk_primitive:send(Value, 'printString', []))
    end,
    Result =
        case runs_user_code(Value) of
            true -> render_in_worker(Value, Print);
            false -> {ok, Print()}
        end,
    case Result of
        {ok, {ok, Text}} -> Text;
        _ -> error(print_failed)
    end.

-doc "The text of a value that is not expanded: `ClassName(...)`.".
-spec elided(atom()) -> binary().
elided(ClassName) ->
    <<(atom_to_binary(ClassName, utf8))/binary, "(...)">>.

-doc """
Run `Fun` as (part of) one print: the overrides it renders share one budget. A
nested call reuses the enclosing scope.
""".
-spec with_scope(fun(() -> T)) -> T when T :: term().
with_scope(Fun) ->
    case erlang:get(?SPENT_KEY) of
        undefined ->
            _ = erlang:put(?SPENT_KEY, 0),
            try
                Fun()
            after
                erlang:erase(?SPENT_KEY)
            end;
        _ ->
            Fun()
    end.

%%% Internal

-spec render_in_worker(map(), fun(() -> term())) -> {ok, term()} | error.
render_in_worker(Value, Print) ->
    Active =
        case erlang:get(?ACTIVE_KEY) of
            undefined -> [];
            Values -> Values
        end,
    Timeout = timeout_ms(),
    case
        Timeout =:= 0 orelse length(Active) >= ?MAX_ACTIVE orelse
            lists:any(fun(V) -> V =:= Value end, Active)
    of
        true ->
            error;
        false ->
            Start = erlang:monotonic_time(millisecond),
            Result = run_bounded(
                fun() ->
                    _ = erlang:put(?ACTIVE_KEY, [Value | Active]),
                    Print()
                end,
                Timeout
            ),
            _ = Result =:= error andalso spend(erlang:monotonic_time(millisecond) - Start),
            Result
    end.

%% What the next override may take; 0 when the budget is spent.
-spec timeout_ms() -> non_neg_integer().
timeout_ms() ->
    case {erlang:get(?DEADLINE_KEY), beamtalk_actor_print:value_guard_ms()} of
        {undefined, undefined} ->
            Spent =
                case erlang:get(?SPENT_KEY) of
                    undefined -> 0;
                    Ms -> Ms
                end,
            max(0, ?SCOPE_BUDGET_MS - Spent) div 2;
        {undefined, GuardMs} ->
            GuardMs;
        {Deadline, _} ->
            max(0, Deadline - erlang:monotonic_time(millisecond)) div 2
    end.

-spec spend(non_neg_integer()) -> ok.
spend(Ms) ->
    case erlang:get(?SPENT_KEY) of
        undefined -> ok;
        Spent -> _ = erlang:put(?SPENT_KEY, Spent + Ms)
    end,
    ok.

%% Whether printing `Term` can run user code: a user class's `printString`, or a
%% message to an actor (a compiled container such as `Result` sends its element
%% `printString`). A plain walk that itself runs none.
-spec runs_user_code(term()) -> boolean().
runs_user_code(#beamtalk_object{}) ->
    true;
runs_user_code(Map) when is_map(Map) ->
    case beamtalk_tagged_map:class_of(Map) of
        undefined ->
            false;
        ClassName ->
            override(ClassName) =:= user orelse override(ClassName, 'displayString') =:= user
    end orelse
        maps:fold(
            fun(K, V, Acc) -> Acc orelse runs_user_code(K) orelse runs_user_code(V) end,
            false,
            Map
        );
runs_user_code([Head | Tail]) ->
    runs_user_code(Head) orelse runs_user_code(Tail);
runs_user_code(#beamtalk_error{}) ->
    %% `beamtalk_error:format/1` prints the message, not the details.
    false;
runs_user_code(Tuple) when is_tuple(Tuple) ->
    runs_user_code(tuple_to_list(Tuple));
runs_user_code(_) ->
    false.

-doc """
Run `Fun` in a heap-capped worker and wait at most `Timeout` ms for its
answer: `{ok, Result}`, or `error` if it raised, was heap-killed, timed out or could not
be started (the node is at its process limit, BT-6884).

The worker never outlives the call or the caller: the caller kills it on
timeout, and a watchdog process (which spawns the worker, and monitors the
caller and the worker, with a backstop timer) kills it if the caller dies at any
point, e.g. on a client disconnect. A plain link would not do: a heap-kill would propagate to the
caller.

The worker knows when its caller stops waiting, so a value nested in what `Fun`
prints gets a part of that time (see the module doc). Shared with the REPL's
result encoder (`beamtalk_repl_json`).
""".
-spec run_bounded(fun(() -> term()), pos_integer()) -> {ok, term()} | error.
run_bounded(Fun, Timeout) ->
    Caller = self(),
    %% The worker's messages come through an alias, so one that is late (the
    %% scheduler stalled) is dropped, not left in the caller's mailbox, where an
    %% actor's `handleInfo:` would get it (BT-6809).
    Alias = erlang:alias(),
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    Work = beamtalk_refactor_support:keep_save_mark(Fun),
    %% The watchdog is spawned first and itself spawns the worker, so there is
    %% no instant at which a live worker has no watchdog: if the caller dies at
    %% any point, the watchdog (monitoring it from its first action; a monitor
    %% on an already dead process fires at once) kills the worker.
    Result =
        try spawn(fun() -> watchdog(Caller, Alias, Work, Deadline, Timeout) end) of
            Watchdog ->
                receive
                    {Alias, worker, Worker} ->
                        await_bounded(Worker, Alias, Deadline);
                    {Alias, no_worker} ->
                        error
                after Timeout ->
                    Watchdog ! {Alias, stop},
                    error
                end
        catch
            error:system_limit -> error
        end,
    _ = erlang:unalias(Alias),
    ok = flush(Alias),
    Result.

-spec watchdog(pid(), reference(), fun(() -> term()), integer(), pos_integer()) -> ok.
watchdog(Caller, Alias, Fun, Deadline, Timeout) ->
    CallerRef = erlang:monitor(process, Caller),
    try spawn_worker(Alias, Fun, Deadline) of
        {Worker, WorkerRef} ->
            Alias ! {Alias, worker, Worker},
            receive
                {'DOWN', CallerRef, process, _, _} -> ok;
                {'DOWN', WorkerRef, process, _, _} -> ok;
                %% The caller gave up before it knew the worker.
                {Alias, stop} -> ok
            after Timeout + ?WATCHDOG_GRACE_MS -> ok
            end,
            true = exit(Worker, kill),
            ok
    catch
        error:system_limit ->
            Alias ! {Alias, no_worker},
            ok
    end.

-spec spawn_worker(reference(), fun(() -> term()), integer()) -> {pid(), reference()}.
spawn_worker(Alias, Fun, Deadline) ->
    spawn_opt(
        fun() ->
            _ = erlang:put(?DEADLINE_KEY, Deadline),
            Result =
                try
                    {ok, Fun()}
                catch
                    _:_ -> error
                end,
            Alias ! {Alias, Result}
        end,
        [
            monitor,
            {max_heap_size, #{
                size => ?WORKER_MAX_HEAP_WORDS, kill => true, error_logger => false
            }}
        ]
    ).

-spec await_bounded(pid(), reference(), integer()) -> {ok, term()} | error.
await_bounded(Worker, Alias, Deadline) ->
    Ref = erlang:monitor(process, Worker),
    receive
        {Alias, Result} ->
            erlang:demonitor(Ref, [flush]),
            Result;
        {'DOWN', Ref, process, Worker, _Reason} ->
            %% Heap-killed or crashed before replying.
            error
    after max(0, Deadline - erlang:monotonic_time(millisecond)) ->
        exit(Worker, kill),
        receive
            {'DOWN', Ref, process, Worker, _} -> error
        end
    end.

%% Drop what arrived before the alias was turned off.
-spec flush(reference()) -> ok.
flush(Alias) ->
    receive
        {Alias, _} -> flush(Alias);
        {Alias, worker, _} -> flush(Alias)
    after 0 -> ok
    end.
