%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_monitor).
-behaviour(gen_server).

%%% **DDD Context:** Object System Context

-moduledoc """
Eager crash recovery for class gen_server processes.

`beamtalk_class_sup` starts class processes as `temporary` children, so OTP
never auto-restarts them (see that module's doc for why). This monitor owns
the restart policy instead: `beamtalk_object_class:start/2` registers every
started class here via `watch/2`, and on an abnormal `'DOWN'` the monitor
eagerly rebuilds the class through
`beamtalk_class_registry:restart_class/1` — fresh from ETS metadata and the
module's `__beamtalk_meta/0` — without waiting for the next message send
(the lazy path, kept as a fallback in
`beamtalk_class_dispatch:class_send_with_recovery/3`).

The restart limit (`beamtalk_class_restart_limit`, BT-6250) stops a crash-looping
class from restarting forever. The monitor keeps no budget of its own (BT-6481):
`restart_class/1` checks the one limit every restart path shares and answers
`{error, {restart_limit, ...}}` once it is spent, and the monitor then gives up on
the class with a `?LOG_ERROR`. Two budgets could disagree (each counted attempts
the other did not), and when the monitor's ran out first the class was neither
restarted nor down. A later send or lookup that recovers the class
(`beamtalk_class_registry:recover_class/1`) is held to the same limit: while it
is spent the class stays down and the caller gets a restart-limit error, not
"no such class"; once the window passes, the next send or lookup restarts it.
The limit is per class, so one bad class never affects the others — the
failure-isolation property a shared supervisor restart-intensity counter cannot
provide.

A crash is restarted until a restart succeeds or the limit is spent (BT-6481). A
restart whose new process dies before `start/2` returns (its `init/1` crashed or
was killed) was never watched, so no `'DOWN'` would ever bring the monitor back
to it: the monitor tries again at once. A restart that another caller won (a lazy
recovery) answers that caller's process, which may still be starting and may
yet fail, and that caller does not retry: the monitor watches whatever process
the restart answers, so its death is restarted like any crash. Only a start that
ran and failed is tried again. Each such attempt spends a slot of the limit, so a
class whose `init/1` always crashes ends down after `max` attempts, as an OTP
supervisor gives up at its restart intensity. So once a watched class
dies abnormally it ends up either live again or down, never dead with restarts
left.

Normal exits (`normal`, `shutdown`, `{shutdown, _}`) are deliberate stops —
`removeFromSystem` uses `gen_server:stop/1` — and are never restarted.

Every `'DOWN'` of a watched class, deliberate or not, first calls
`beamtalk_class_shadow_flags:invalidate/1` (BT-4316): the class's static call
keys serve a class reference holding the dead pid, and must go before a
restart registers a new one. A class that died while no monitor was running
sends no `'DOWN'`, so `init/1` erases every class's static call keys
(`beamtalk_class_shadow_flags:erase_all_static_call_keys/0`).
""".

-include_lib("kernel/include/logger.hrl").

%% API
-export([start_link/0, watch/2, unwatch/1]).
%% gen_server callbacks
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

-record(state, {
    %% pid → monitor ref, to ignore duplicate watch casts for a live pid
    watched = #{} :: #{pid() => reference()},
    %% monitor ref → class name, for 'DOWN' resolution
    refs = #{} :: #{reference() => atom()}
}).

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc """
Start the monitor (called by beamtalk_runtime_sup). Its restart limit is
`beamtalk_class_restart_limit:limit/0`; tests change it through the
`class_restart_limit` application environment variable.
""".
-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc """
Register a class process for crash monitoring.

Called by `beamtalk_object_class:start/2` after every successful start
(including restarts). Synchronous on purpose: `start/2` must not return
until the monitor has *requested* its monitor, otherwise a kill delivered
before the watch is processed surfaces as a `noproc` 'DOWN' — indistinguishable
from the deliberate-stop race `is_deliberate_stop/2` exists for. A no-op when the monitor is not
running (EUnit suites without the runtime supervision tree).

The call narrows that window; it does not close it. The monitor request
reaches `Pid` as a signal, and the BEAM orders signals only between one sender
and one receiver, so a kill sent by a third process right after `watch/2`
returns can overtake it (BT-5102: about 2 in 100000 watch-then-kill rounds
on OTP 28). `Pid` is then already gone when the request arrives, the 'DOWN'
reason is `noproc`. While the class's metadata is still present the monitor
treats that as a crash and restarts eagerly (BT-5110); a removed class has no
metadata and is left alone. A test
that kills a watched process and expects a restart must first wait until the
process lists this monitor in `process_info(Pid, monitored_by)`.
""".
-spec watch(atom(), pid()) -> ok.
watch(ClassName, Pid) ->
    case whereis(?MODULE) of
        undefined ->
            ok;
        Monitor when Monitor =:= self() ->
            %% The monitor's own eager restart re-enters start/2 → watch/2
            %% from inside handle_info; a call-to-self would deadlock. The
            %% self-queued cast is processed before any later message, so the
            %% monitor is requested before the monitor handles anything else,
            %% as on the call path (with the same signal-ordering caveat as
            %% the docstring).
            gen_server:cast(?MODULE, {watch, ClassName, Pid});
        _ ->
            gen_server:call(?MODULE, {watch, ClassName, Pid})
    end.

-doc """
Stop monitoring `ClassName` ahead of deliberate removal.

`classRemoveFromSystemByName/1` kills the class's live actors before
stopping the class gen_server itself (`gen_server:stop/1`, reason
`normal`/`shutdown`). An actor is never linked to the class process it was
spawned through: dynamic-dispatch `{spawn, _}` and `self spawn`/`self
spawnWith:` spawn unlinked (`beamtalk_actor:safe_spawn/2` uses
`gen_server:start/3`, not `start_link/3`), and `self spawnAs:`/`self
spawnWith:as:` unlink
immediately after a successful spawn (`beamtalk_class_instantiation:do_class_self_named_spawn/6`)
— so an actor kill can no longer take the class process down with it. This
unwatch stays as defense in depth against the class's own deliberate stop
racing eager recovery (a kill/crash landing on the class process itself,
from any other source, in the removal window). Synchronous (a cast could
lose the race
against the 'DOWN' delivery), except when the monitor itself calls it from an
eager restart cancelled by a removal (BT-6427): a call to itself would exit
`calling_self`, so it casts, and the self-queued cast runs before any later
message. A no-op when the monitor is not running.
""".
-spec unwatch(atom()) -> ok.
unwatch(ClassName) ->
    case whereis(?MODULE) of
        undefined ->
            ok;
        Monitor when Monitor =:= self() ->
            %% BT-6427: the monitor's own eager restart can reach an unwatch
            %% (a restart cancelled by a removal, `beamtalk_class_registry`);
            %% a call-to-self would exit `calling_self`. The self-queued cast
            %% runs before any later message, as for `watch/2`.
            gen_server:cast(?MODULE, {unwatch, ClassName});
        _ ->
            gen_server:call(?MODULE, {unwatch, ClassName})
    end.

%%% ============================================================================
%%% gen_server callbacks
%%% ============================================================================

init([]) ->
    beamtalk_logging_config:set_domain(runtime),
    State0 = #state{},
    %% If this monitor crashed and was restarted by beamtalk_runtime_sup, the
    %% surviving class processes are no longer watched — re-adopt them from
    %% the row owners so eager recovery is not silently lost for
    %% the rest of the node's life.
    Survivors = beamtalk_class_registry:loaded_class_entries(),
    State1 = lists:foldl(
        fun({Name, Pid}, Acc) -> do_watch(Name, Pid, Acc) end,
        State0,
        Survivors
    ),
    %% BT-4316: a class killed while no monitor was running sent no 'DOWN',
    %% so its static call keys (which hold the dead pid) were never erased.
    %% A fresh monitor cannot tell which classes died, so it erases them all;
    %% each call site re-installs from the live class on its next send. This
    %% runs after adoption: a survivor that dies from here on sends a 'DOWN'
    %% (`noproc` if it is already dead), and one that died before adoption is
    %% caught by this sweep. A restart (eager or lazy) re-registers through
    %% `beamtalk_class_metadata:publish/3`, which invalidates, so a
    %% missed 'DOWN' cannot outlive a restart either.
    ok = beamtalk_class_shadow_flags:erase_all_static_call_keys(),
    {ok, State1}.

handle_call({watch, ClassName, Pid}, _From, State) ->
    {reply, ok, do_watch(ClassName, Pid, State)};
handle_call({unwatch, ClassName}, _From, State) ->
    {reply, ok, do_unwatch(ClassName, State)};
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_call}, State}.

handle_cast({watch, ClassName, Pid}, State) ->
    {noreply, do_watch(ClassName, Pid, State)};
handle_cast({unwatch, ClassName}, State) ->
    {noreply, do_unwatch(ClassName, State)};
handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info({'DOWN', Ref, process, Pid, Reason}, #state{watched = Watched, refs = Refs} = State) ->
    State1 = State#state{
        watched = maps:remove(Pid, Watched),
        refs = maps:remove(Ref, Refs)
    },
    case maps:find(Ref, Refs) of
        error ->
            {noreply, State1};
        {ok, ClassName} ->
            %% BT-4316: the class's static call keys hold this pid in the
            %% class reference they serve; erase them (and the derived flag)
            %% before any restart, so a dead pid is never served once the
            %% death is seen, whatever the reason. This waits on the tag
            %% locks; their holders only do ETS and `persistent_term` reads
            %% and writes, never a gen_server call, so they cannot block on
            %% this monitor.
            ok = beamtalk_class_shadow_flags:invalidate(ClassName),
            case is_deliberate_stop(ClassName, Reason) of
                true ->
                    {noreply, State1};
                false ->
                    {noreply, watch_restarted(ClassName, restart(ClassName, Reason), State1)}
            end
    end;
handle_info(_Info, State) ->
    {noreply, State}.

%%% ============================================================================
%%% Internal
%%% ============================================================================

do_watch(ClassName, Pid, #state{watched = Watched, refs = Refs} = State) ->
    case maps:is_key(Pid, Watched) of
        true ->
            State;
        false ->
            Ref = erlang:monitor(process, Pid),
            State#state{
                watched = Watched#{Pid => Ref},
                refs = Refs#{Ref => ClassName}
            }
    end.

%% `normal`/`shutdown`/`{shutdown, _}` are defined once in
%% `beamtalk_class_registry:is_deliberate_stop/1`, which also gates
%% `beamtalk_object_class:terminate/2`'s removal teardown (BT-4622).
%% `noproc` is this module's own case: the pid was already dead when the monitor
%% request reached it. That is a deliberate stop only when the class's metadata is
%% gone (a removal erases it before the process dies, so a defined-then-removed
%% class is not resurrected). Metadata still present means the process died early
%% (BT-5110): treat it as a crash and restart eagerly rather than wait for the
%% next send's lazy recovery. A stale pid whose class a lazy recovery already
%% restarted is left alone, so it does not spend the restart budget.
is_deliberate_stop(ClassName, noproc) ->
    beamtalk_class_metadata:lookup_module(ClassName) =:= not_found orelse
        is_pid(beamtalk_class_registry:whereis_class(ClassName));
is_deliberate_stop(_ClassName, Reason) ->
    beamtalk_class_registry:is_deliberate_stop(Reason).

%% BT-6481: watch the process `restart_class/1` answers, whoever started it. A
%% restart that lost the race to another caller (a lazy recovery) answers that
%% caller's process, which can still be in `init/1`: its start may yet fail, and
%% that caller does not retry. Watched, its death sends a 'DOWN' and is restarted
%% like any crash. A process this monitor started is watched once (`do_watch/3`
%% keeps one ref per pid), and the `watch/2` its start queued is then a no-op.
-spec watch_restarted(atom(), {ok, pid()} | done, #state{}) -> #state{}.
watch_restarted(ClassName, {ok, Pid}, State) -> do_watch(ClassName, Pid, State);
watch_restarted(_ClassName, done, State) -> State.

%% Restart a class that died abnormally, until a restart succeeds or the restart limit
%% is spent (BT-6481). `restart_class/1` checks the limit and the start it makes records
%% the attempt (`beamtalk_object_class:within_restart_limit/3`), so this keeps no count
%% of its own. A failed attempt spent a slot (`record/1` runs after every start that
%% ran), so the retries end at the limit; `Attempts` is the same limit
%% again, a guard against an answer that spent nothing.
-spec restart(atom(), term()) -> {ok, pid()} | done.
restart(ClassName, Reason) ->
    {Max, _Window} = beamtalk_class_restart_limit:limit(),
    restart(ClassName, Reason, Max).

-spec restart(atom(), term(), non_neg_integer()) -> {ok, pid()} | done.
restart(ClassName, Reason, Attempts) ->
    %% restart_class/1 rebuilds from ETS + __beamtalk_meta/0 and logs its own warning
    %% about dropped hot patches; the caller watches the process it answers
    %% (`watch_restarted/3`). The catch matters:
    %% supervisor:start_child exits (rather than returning an error) while
    %% beamtalk_class_sup is itself dead or restarting, and a monitor crash here would
    %% silently lose every remaining watch.
    try beamtalk_class_registry:restart_class(ClassName) of
        {ok, NewPid} ->
            {ok, NewPid};
        {error, {no_module_for_class, _}} ->
            %% Already removed by a lazy-recovery caller that won the removal race.
            done;
        {error, {class_being_removed, _}} ->
            %% BT-6427: a removal won the race with this restart, which stopped what
            %% it started. A deliberate stop, not a failed restart: no error log.
            done;
        {error, {module_less_class_removed, _}} ->
            %% BT-4646: a module-less (ClassBuilder) class cannot be restarted;
            %% restart_class/1 removed it and logged the warning.
            done;
        {error, {restart_limit, _, _, _} = Limit} ->
            %% No restart: the registry dropped the pid without a metadata write,
            %% invalidating pid-dependent cached facts (notably the defining-method
            %% owner, whose compute reads `whereis_class`).
            beamtalk_class_metadata:flush_derived(),
            ?LOG_ERROR(
                "~ts; giving up on eager restart (a send or lookup restarts it once "
                "the window passes)",
                [beamtalk_class_restart_limit:describe(Limit)],
                #{class => ClassName, reason => Reason}
            ),
            done;
        {error, {remove_lock_unavailable, _, _} = Unavailable} ->
            %% A module-less class's removal lock was not granted in time (5 s). No
            %% start ran and no slot was spent, so trying again would only stall
            %% the monitor (every `watch/2` waits on it); a later send or lookup
            %% recovers the class.
            beamtalk_class_metadata:flush_derived(),
            ?LOG_ERROR(
                "Eager restart of crashed class '~p' failed: ~p",
                [ClassName, Unavailable],
                #{class => ClassName, reason => Unavailable}
            ),
            done;
        {error, _RestartReason} when Attempts > 1 ->
            %% The new process died before it was watched (restart_class/1 logged
            %% it): no 'DOWN' will come for it, so try again now.
            restart(ClassName, Reason, Attempts - 1);
        {error, RestartReason} ->
            %% A failed restart leaves the class dead like the limit branch above:
            %% flush for the same reason.
            beamtalk_class_metadata:flush_derived(),
            ?LOG_ERROR(
                "Eager restart of crashed class '~p' failed: ~p",
                [ClassName, RestartReason],
                #{class => ClassName, reason => RestartReason}
            ),
            done
    catch
        ErrClass:CatchReason ->
            beamtalk_class_metadata:flush_derived(),
            ?LOG_ERROR(
                "Eager restart of crashed class '~p' raised ~p:~p",
                [ClassName, ErrClass, CatchReason],
                #{class => ClassName, reason => CatchReason}
            ),
            done
    end.

-spec do_unwatch(atom(), #state{}) -> #state{}.
do_unwatch(ClassName, #state{watched = Watched, refs = Refs} = State) ->
    ClassRefs = [R || R := N <- Refs, N =:= ClassName],
    lists:foreach(fun(R) -> erlang:demonitor(R, [flush]) end, ClassRefs),
    RefSet = sets:from_list(ClassRefs, [{version, 2}]),
    State#state{
        watched = maps:filter(fun(_P, R) -> not sets:is_element(R, RefSet) end, Watched),
        refs = maps:without(ClassRefs, Refs)
    }.
