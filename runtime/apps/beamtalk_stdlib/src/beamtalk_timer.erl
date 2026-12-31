%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_timer).

%%% **DDD Context:** Object System Context

-moduledoc """
Timer class implementation — delayed and repeating work via Erlang timers.

Provides one-shot delays (`after:do:`), repeating intervals (`every:do:`),
message timers (`send:to:after:`, `send:to:every:`) and process sleep
(`sleep:`). Timer instances are cancellable value objects.

Timer objects are represented as tagged maps of one of three shapes:
```
#{'$beamtalk_class' => 'Timer', pid  => pid()}         %% block timers, repeating message timers
#{'$beamtalk_class' => 'Timer', tref => reference()}   %% one-shot message timers
#{'$beamtalk_class' => 'Timer', later => reference(),  %% `(self after: ms) look` in an actor
  tref => reference(), actor => pid()}
```

`later` is the key in the actor's table of messages to come
(`beamtalk_actor_waits`), which holds the selector and the arguments, so the
Timer does not.

## Message Timers (BT-4048)

`send:to:after:` delivers a message to a process exactly as `erlang:send/2`
would, so a Server receives it in `handleInfo:`.

- **One-shot** (`send:to:after:`) to a local target is backed by
  `erlang:send_after/3` — no extra process. `cancel` is
  `erlang:cancel_timer/1` (true when it had not fired yet) and `isActive` is
  `erlang:read_timer/1 =/= false`. `send_after/3` only accepts a local pid or
  a local registered name, so a remote target (a pid on another node, a
  `{registered, Name, Node}` actor, a global name held on another node) uses
  a small one-shot process instead, with the pid-based cancel protocol.
- **Repeating** (`send:to:every:`) uses the same spawned-process machinery
  as `every:do:` (not `timer:send_interval/3`), so `cancel`/`isActive` share
  the pid-based ack protocol of block timers. The process is not linked to
  the creator; it monitors the target (a pid, a registered name or
  `{Name, Node}`) and stops when the target dies, so a restarted named
  Server never inherits its predecessor's ticks. Each tick is scheduled
  against an absolute monotonic deadline, so intervals do not drift; ticks
  missed while the process was descheduled are skipped, not replayed.
  Because the process is not linked to its creator, a caller that targets
  another process owns the handle and must `cancel` it.

A target that has died makes the timer a silent no-op, as in OTP. A global
name is resolved once, when the timer is created. A one-shot timer reference
is node-local: `cancel`/`isActive` answer false on another node.

## Block Timers and `cancel`

The process a Timer names never runs user code. A block timer runs its block in
a linked process of its own, started at the first firing, so the timer process
can always answer while a block runs.

`cancel/1` asks the timer process and waits for its answer, with no timeout: a
timeout could only guess. `true` means this call stopped a firing that had not
started (all further ticks of a repeating timer). `false` means there was
nothing left to stop: a one-shot had already fired, or the timer had ended or
was already cancelled.

## Who a block timer ends with (BT-7402)

A block timer that an actor made ends with that actor, however the actor ends. The
link does that for an abnormal end only, so the timer process also monitors the actor.
A block that runs at a normal end (`stop`) is finished and does not run again, as after
`cancel`. A timer that a block of such a timer makes belongs to the same actor.

A process that is no actor (a script, an evaluation in the REPL, a test) leaves its
timers running when it ends normally: an evaluation ends as soon as it has answered
the Timer.

## A block that fails (BT-7290)

An error in a block is logged as a warning, and an `every:do:` timer goes on. A
block that fails at every tick is logged the 1st, 2nd, 4th, 8th time and so on
(`beamtalk_callback_log:tally/4`), so it cannot flood the log.

A reload of the block's class has two effects, and neither stops the load:

- **The timer waits.** Its processes hold the block but do not run it, so a purge
  of the old code does not end them. The call of the block then fails, inside the
  `try` in `run_block/3`, which logs it.
- **The block runs.** A purge kills the block's process, which no `try` sees. The
  timer process monitors it and logs its end (`block_ended/3`). It then exits with the
  same reason, so the caller gets the exit signal as before. To live long enough for
  that, the timer process traps exits, and passes on any other exit signal
  as an untrapped one would (`{'EXIT', _, _}` in `wait_or_cancel/3` and `await_block/5`).

## FFI Shims

`beamtalk_erlang_proxy:native_call` names the Erlang function with
`selector_to_function/1`: the first keyword of the Beamtalk selector, trailing
colon stripped. The colon-free functions (`'after'/2`, `every/2`, `sleep/1`,
`sendAfter/3`, `sendEvery/3`) are the implementations, so
`(Erlang beamtalk_timer) after: ms do: block` calls `'after'/2` directly.
""".

%% Class methods
-export(['after'/2, every/2, sleep/1]).
-export(['sendAfter'/3, 'sendEvery'/3]).

%% `(self after: ms) look` in an actor (ADR 0172)
-export([later/4, 'afterOnlyForSelf'/1]).

%% Instance methods
-export([cancel/1, 'isActive'/1, 'printString'/1]).

-ifdef(TEST).
-export([next_deadline/3]).
-endif.

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_runtime/include/beamtalk_max_timeout.hrl").
-include_lib("kernel/include/logger.hrl").

-type t() :: #{?BT_CLASS_TAG_KEY := 'Timer', atom() => term()}.
-export_type([t/0]).

%%% ============================================================================
%%% Class Methods
%%% ============================================================================

-doc """
Evaluate `Block` once after the given delay. Returns a Timer.

The delay is Integer milliseconds or a Duration, at most 4294967295 ms
(about 49.7 days); a longer delay raises a type error.
""".
-spec 'after'(integer() | beamtalk_duration:t(), Do :: function()) -> t().
'after'(#{?BT_CLASS_TAG_KEY := 'Duration'} = D, Block) ->
    'after'(beamtalk_duration:'asMilliseconds'(D), Block);
'after'(Ms, _Block) when is_integer(Ms), Ms > ?MAX_TIMEOUT_MS ->
    beamtalk_error:raise_type_error(
        'Timer',
        'after:do:',
        <<"Delay must be an Integer or a Duration from 0 to 4294967295 ms">>,
        #{got => Ms}
    );
'after'(Ms, Block) when is_integer(Ms), Ms >= 0, is_function(Block, 0) ->
    make_timer(start_block_timer(Ms, once, Block));
'after'(Ms, _Block) when is_integer(Ms) ->
    beamtalk_error:raise_type_error(
        'Timer',
        'after:do:',
        <<"Delay must be a non-negative Integer or a non-negative Duration">>,
        #{got => Ms}
    );
'after'(Ms, Block) when is_function(Block, 0) ->
    beamtalk_error:raise_type_error(
        'Timer',
        'after:do:',
        <<"Delay must be a non-negative Integer or a non-negative Duration">>,
        #{got => Ms}
    );
'after'(_, _) ->
    beamtalk_error:raise_type_error(
        'Timer', 'after:do:', <<"Expected an Integer or Duration delay and a Block">>
    ).

-doc """
Evaluate `Block` at the given repeat interval. Returns a Timer.

The interval is Integer milliseconds or a Duration, at most 4294967295 ms
(about 49.7 days); a longer interval raises a type error.
""".
-spec every(integer() | beamtalk_duration:t(), Do :: function()) -> t().
every(#{?BT_CLASS_TAG_KEY := 'Duration'} = D, Block) ->
    every(beamtalk_duration:'asMilliseconds'(D), Block);
every(Ms, _Block) when is_integer(Ms), Ms > ?MAX_TIMEOUT_MS ->
    beamtalk_error:raise_type_error(
        'Timer',
        'every:do:',
        <<"Interval must be an Integer or a Duration from 1 to 4294967295 ms">>,
        #{got => Ms}
    );
every(Ms, Block) when is_integer(Ms), Ms > 0, is_function(Block, 0) ->
    make_timer(start_block_timer(Ms, repeat, Block));
every(Ms, _Block) when is_integer(Ms) ->
    beamtalk_error:raise_type_error(
        'Timer', 'every:do:', <<"Interval must be a positive Integer or a positive Duration">>, #{
            got => Ms
        }
    );
every(Ms, Block) when is_function(Block, 0) ->
    beamtalk_error:raise_type_error(
        'Timer', 'every:do:', <<"Interval must be a positive Integer or a positive Duration">>, #{
            got => Ms
        }
    );
every(_, _) ->
    beamtalk_error:raise_type_error(
        'Timer',
        'every:do:',
        <<"Expected a positive Integer or a positive Duration interval and a Block">>
    ).

-doc """
Send `Msg` to `Target` once after the given delay. Returns a Timer.

`Target` is an Actor (including a Server) or a raw pid; the delay is Integer
milliseconds or a Duration. Backed by `erlang:send_after/3`.
""".
-spec 'sendAfter'(term(), term(), integer() | beamtalk_duration:t()) -> t().
'sendAfter'(Msg, Target, #{?BT_CLASS_TAG_KEY := 'Duration'} = D) ->
    'sendAfter'(Msg, Target, beamtalk_duration:'asMilliseconds'(D));
'sendAfter'(Msg, Target, Ms) when is_integer(Ms), Ms >= 0, Ms =< ?MAX_TIMEOUT_MS ->
    case resolve_dest('send:to:after:', Target) of
        unreachable ->
            %% An unregistered global name: an inert timer — cancel answers
            %% false, isActive false.
            make_tref_timer(make_ref());
        {ok, Dest} when is_atom(Dest) ->
            make_tref_timer(erlang:send_after(Ms, Dest, Msg));
        {ok, Dest} when is_pid(Dest), node(Dest) =:= node() ->
            make_tref_timer(erlang:send_after(Ms, Dest, Msg));
        {ok, Dest} ->
            %% Remote target: send_after/3 rejects it, so a one-shot process.
            make_timer(spawn(fun() -> send_once(Ms, Dest, Msg) end))
    end;
'sendAfter'(_Msg, _Target, Ms) ->
    beamtalk_error:raise_type_error(
        'Timer',
        'send:to:after:',
        <<"Delay must be an Integer or a Duration from 0 to 4294967295 ms">>,
        #{got => Ms}
    ).

-doc """
Send `Msg` to `Target` at the given repeat interval. Returns a Timer.

`Target` is an Actor (including a Server) or a raw pid; the interval is
Integer milliseconds or a Duration. Runs in a small unlinked process (the
`every:do:` machinery) that stops on `cancel` or when a pid target dies.
""".
-spec 'sendEvery'(term(), term(), integer() | beamtalk_duration:t()) -> t().
'sendEvery'(Msg, Target, #{?BT_CLASS_TAG_KEY := 'Duration'} = D) ->
    'sendEvery'(Msg, Target, beamtalk_duration:'asMilliseconds'(D));
'sendEvery'(Msg, Target, Ms) when is_integer(Ms), Ms > 0, Ms =< ?MAX_TIMEOUT_MS ->
    case resolve_dest('send:to:every:', Target) of
        unreachable ->
            make_tref_timer(make_ref());
        {ok, Dest} ->
            Pid = spawn(fun() ->
                %% monitor/2 takes a pid, a local name or {Name, Node}; an
                %% unregistered name answers DOWN at once and the loop stops.
                Mon = erlang:monitor(process, Dest),
                send_loop(Ms, Dest, Msg, Mon, erlang:monotonic_time(millisecond) + Ms)
            end),
            make_timer(Pid)
    end;
'sendEvery'(_Msg, _Target, Ms) ->
    beamtalk_error:raise_type_error(
        'Timer',
        'send:to:every:',
        <<"Interval must be an Integer or a Duration from 1 to 4294967295 ms">>,
        #{got => Ms}
    ).

-doc """
`(self after: ms) selector` in an actor (ADR 0172): send `Selector` with `Args`
to this actor itself after the delay. Returns a Timer. The compiler turns the
two sends into this call (`core_erlang/later_sends.rs`).

A `perform:` is unwrapped here, so its name is checked now and the message is a
send of that name. A message that never uses the mailbox (`pid`, `isAlive`,
`respondsTo:`, ...) can't be sent later, nor can `continueWith:` and
`deferReply`, which belong to the message being handled.
""".
-spec later(#beamtalk_object{}, integer() | beamtalk_duration:t(), atom(), list()) -> t().
later(Self, #{?BT_CLASS_TAG_KEY := 'Duration'} = D, Selector, Args) ->
    later(Self, beamtalk_duration:'asMilliseconds'(D), Selector, Args);
later(#beamtalk_object{pid = Pid} = Self, Ms, Selector0, Args0) when
    is_integer(Ms), Ms >= 0, Ms =< ?MAX_TIMEOUT_MS
->
    ok = beamtalk_actor_waits:check_self(Self, 'after:'),
    {Selector, Args} = beamtalk_actor:performed_send(Selector0, Args0),
    ok = check_later(Self, Selector, Args),
    {Ref, TRef} = beamtalk_actor_waits:later(Ms, Selector, Args),
    #{?BT_CLASS_TAG_KEY => 'Timer', later => Ref, tref => TRef, actor => Pid};
later(_Self, Ms, _Selector, _Args) ->
    raise_after_delay(Ms).

-doc """
The body of `Actor >> after:`. Only a send that is not the form gets here: to
another actor, through `perform:`, or from a script.
""".
-spec 'afterOnlyForSelf'(term()) -> no_return().
'afterOnlyForSelf'(_Ms) ->
    beamtalk_error:raise(beamtalk_actor_waits:only_for_self_error('after:')).

-doc """
Block the current process for the given delay.

The delay is Integer milliseconds or a Duration.
""".
-spec sleep(integer() | beamtalk_duration:t()) -> 'nil'.
sleep(#{?BT_CLASS_TAG_KEY := 'Duration'} = D) ->
    sleep(beamtalk_duration:'asMilliseconds'(D));
sleep(Ms) when is_integer(Ms), Ms >= 0 ->
    timer:sleep(Ms),
    nil;
sleep(Other) ->
    beamtalk_error:raise_type_error(
        'Timer', 'sleep:', <<"Delay must be a non-negative Integer or a non-negative Duration">>, #{
            got => Other
        }
    ).

%%% ============================================================================
%%% Instance Methods
%%% ============================================================================

-doc """
Cancel this timer. Returns true if this stopped a firing that had not started,
false if there was nothing left to stop.

The answer comes from the timer process (see the module doc); if that process
has already ended, its monitor's DOWN message answers false.
""".
-spec cancel(t()) -> boolean().
cancel(#{?BT_CLASS_TAG_KEY := 'Timer', later := Ref, tref := TRef} = Self) ->
    ok = check_actor(Self, cancel),
    case beamtalk_actor_waits:cancel(Ref) of
        true ->
            %% The entry is gone, so it does not matter who wins this race.
            _ = erlang:cancel_timer(TRef, [{async, true}, {info, false}]),
            true;
        false ->
            false
    end;
cancel(#{?BT_CLASS_TAG_KEY := 'Timer', tref := TRef}) ->
    erlang:cancel_timer(TRef) =/= false;
cancel(#{?BT_CLASS_TAG_KEY := 'Timer', pid := Pid}) ->
    ask(Pid, cancel).

-doc "True if this timer is still scheduled to fire, or is running its block.".
-spec 'isActive'(t()) -> boolean().
'isActive'(#{?BT_CLASS_TAG_KEY := 'Timer', later := Ref} = Self) ->
    ok = check_actor(Self, 'isActive'),
    beamtalk_actor_waits:is_waiting(Ref);
'isActive'(#{?BT_CLASS_TAG_KEY := 'Timer', tref := TRef}) ->
    erlang:read_timer(TRef) =/= false;
'isActive'(#{?BT_CLASS_TAG_KEY := 'Timer', pid := Pid}) ->
    ask(Pid, is_active).

-doc "Human-readable representation.".
-spec 'printString'(t()) -> beamtalk_string:t().
'printString'(#{?BT_CLASS_TAG_KEY := 'Timer'} = Self) ->
    %% BT-4173: printString answers a String.
    beamtalk_primitive:string_from_binary(
        case shown_active(Self) of
            true -> <<"Timer(active)">>;
            false -> <<"Timer(inactive)">>
        end
    ).

%%% ============================================================================
%%% FFI entry points (explicit renames: `sendAfter/3`, `sendEvery/3`)
%%%
%%% The (Erlang beamtalk_timer) FFI and `self delegate` resolve through
%%% beamtalk_erlang_proxy:native_call, which names the function with
%%% selector_to_function/1 (first keyword, trailing colon stripped). These
%%% colon-free functions are the implementations, not forwarders:
%%%
%%%   (Erlang beamtalk_timer) after: ms do: block  → 'after'/2
%%%   (Erlang beamtalk_timer) every: ms do: block  → every/2
%%%   (Erlang beamtalk_timer) sleep: ms            → sleep/1
%%%   (Erlang beamtalk_timer) sendAfter: m to: t delay: ms    → sendAfter/3
%%%   (Erlang beamtalk_timer) sendEvery: m to: t interval: ms → sendEvery/3
%%%   (Erlang beamtalk_timer) cancel: self         → cancel/1  (direct)
%%%   (Erlang beamtalk_timer) isActive: self       → isActive/1 (direct)
%%%   (Erlang beamtalk_timer) printString: self    → printString/1 (direct)
%%% ============================================================================

%%% ============================================================================
%%% Internal Functions
%%% ============================================================================

%% `isActive` for a printed text, which never raises. Another process can't see
%% an actor's table, so there it says whether the timer still runs.
-spec shown_active(t()) -> boolean().
shown_active(#{later := _Ref, tref := TRef, actor := Pid}) when Pid =/= self() ->
    erlang:read_timer(TRef) =/= false;
shown_active(Self) ->
    'isActive'(Self).

%% Whether `Selector` can be sent to the actor itself later. For a `perform:`,
%% `Selector` and `Args` are what it performs.
-spec check_later(#beamtalk_object{}, term(), term()) -> ok.
check_later(Self, Selector, Args) ->
    case later_problem(Self, Selector, Args) of
        none -> ok;
        #beamtalk_error{} = Error -> beamtalk_error:raise(Error)
    end.

-spec later_problem(#beamtalk_object{}, term(), term()) ->
    none | #beamtalk_error{}.
later_problem(_Self, _Selector, Args) when not is_list(Args) ->
    after_error(type_error, <<"The arguments of the message to send later must be a List">>);
%% A `perform:` that is left after unwrapping has a name that is no Symbol.
later_problem(_Self, Selector, _Args) when
    Selector =:= 'perform:';
    Selector =:= 'perform:withArguments:';
    Selector =:= 'perform:withArguments:timeout:'
->
    after_error(type_error, <<"The message to send later must be named by a Symbol">>);
later_problem(Self, Selector, Args) ->
    Expected = beamtalk_class_builder:selector_arity(Selector),
    case length(Args) of
        Expected ->
            case is_answered_without_mailbox(Self, Selector, Args) of
                false ->
                    none;
                true ->
                    beamtalk_error:with_hint(
                        after_error(
                            unsupported_operation,
                            iolist_to_binary([
                                "'",
                                atom_to_binary(Selector),
                                "' is not sent as a message to the actor, so it can't be sent later"
                            ])
                        ),
                        <<"Send a message whose method does it">>
                    )
            end;
        Actual ->
            after_error(
                arity_mismatch,
                beamtalk_error:format_text(
                    "#~ts takes ~B argument(s), got ~B", [
                        atom_to_binary(Selector), Expected, Actual
                    ]
                )
            )
    end.

%% `stop` and its like are requests to the actor, which it carries out as for
%% `self stop`.
-spec is_answered_without_mailbox(#beamtalk_object{}, atom(), list()) -> boolean().
is_answered_without_mailbox(_Self, Selector, _Args) when
    Selector =:= stop; Selector =:= 'stopWith:'; Selector =:= 'stopWith:timeout:'
->
    false;
is_answered_without_mailbox(Self, Selector, Args) ->
    beamtalk_actor_waits:never_reaches_an_actor(Selector) orelse
        beamtalk_actor_send:needs_resolved_pid(Selector) orelse
        beamtalk_message_dispatch:from_reference(Self, Selector, Args) =/= ask_actor.

-spec after_error(atom(), binary()) -> #beamtalk_error{}.
after_error(Kind, Message) ->
    beamtalk_error:with_message(beamtalk_error:new(Kind, 'Actor', 'after:'), Message).

-spec raise_after_delay(term()) -> no_return().
raise_after_delay(Ms) ->
    beamtalk_error:raise_type_error(
        'Actor',
        'after:',
        <<"Delay must be an Integer or a Duration from 0 to 4294967295 ms">>,
        #{got => Ms}
    ).

%% Only the actor can reach its own table.
-spec check_actor(t(), atom()) -> ok.
check_actor(#{actor := Pid}, _Method) when Pid =:= self() ->
    ok;
check_actor(_Self, Method) ->
    beamtalk_error:raise(
        beamtalk_error:with_hint(
            beamtalk_error:with_message(
                beamtalk_error:new(unsupported_operation, 'Timer', Method),
                <<"The Timer of `(self after: ms) ...` can only be used by the actor that made it">>
            ),
            <<"Send that actor a message whose method does it">>
        )
    ).

-spec make_timer(pid()) -> t().
make_timer(Pid) ->
    #{?BT_CLASS_TAG_KEY => 'Timer', pid => Pid}.

-spec make_tref_timer(reference()) -> t().
make_tref_timer(TRef) ->
    #{?BT_CLASS_TAG_KEY => 'Timer', tref => TRef}.

%% Resolve a `to:` target to `{ok, Dest}`, where `Dest` is what
%% `erlang:send/2` accepts: a pid, a locally registered name (re-resolved on
%% every delivery, like OTP) or `{Name, Node}`. Answers `unreachable` for a
%% global name that is not currently registered; raises for a non-target.
-spec resolve_dest(atom(), term()) -> {ok, pid() | atom() | {atom(), node()}} | unreachable.
resolve_dest(_Selector, Pid) when is_pid(Pid) ->
    {ok, Pid};
resolve_dest(_Selector, #beamtalk_object{pid = Pid}) when is_pid(Pid) ->
    {ok, Pid};
resolve_dest(_Selector, #beamtalk_object{pid = {registered, Name}}) ->
    {ok, Name};
resolve_dest(_Selector, #beamtalk_object{pid = {registered, Name, Node}}) when Node =:= node() ->
    {ok, Name};
resolve_dest(_Selector, #beamtalk_object{pid = {registered, Name, Node}}) ->
    {ok, {Name, Node}};
resolve_dest(_Selector, #beamtalk_object{pid = {global, Name}}) ->
    case global:whereis_name(Name) of
        undefined -> unreachable;
        Pid -> {ok, Pid}
    end;
resolve_dest(Selector, Other) ->
    beamtalk_error:raise_type_error('Timer', Selector, <<"Target must be an Actor or a Pid">>, #{
        got => Other
    }).

%% One-shot message timer for a remote target (send_after/3 is local-only).
-spec send_once(non_neg_integer(), pid() | {atom(), node()}, term()) -> ok.
send_once(Ms, Dest, Msg) ->
    wait_or_cancel(Ms, no_target(), fun() ->
        Dest ! Msg,
        ok
    end).

%% Repeating message-timer loop. Stops on cancel or when the monitored
%% target dies. `Next` is the absolute monotonic deadline of the next tick,
%% so a slow send never shifts later ticks; missed deadlines are skipped.
-spec send_loop(
    pos_integer(), pid() | atom() | {atom(), node()}, term(), reference(), integer()
) -> ok.
send_loop(Ms, Dest, Msg, Mon, Next) ->
    Wait = max(0, Next - erlang:monotonic_time(millisecond)),
    wait_or_cancel(Wait, {none, #{Mon => fun(_Reason) -> ok end}}, fun() ->
        %% badarg only if a registered name vanished just before this send
        (try
            Dest ! Msg
        catch
            error:badarg -> ok
        end),
        send_loop(Ms, Dest, Msg, Mon, next_deadline(Next, erlang:monotonic_time(millisecond), Ms))
    end).

%% The deadline after the tick due at `Next`, given the time `Now` that tick
%% was sent: the first phase point (`Next + k * Ms`, k >= 1) after `Now`.
%% Ticks missed while the process was descheduled are skipped instead of
%% replayed as a burst, and the phase stays fixed (no drift).
-spec next_deadline(integer(), integer(), pos_integer()) -> integer().
next_deadline(Next, Now, Ms) ->
    Skipped = max(0, (Now - Next) div Ms),
    Next + (Skipped + 1) * Ms.

%% Ask a timer process; one that has ended has nothing to cancel and is not active.
-spec ask(pid(), cancel | is_active) -> boolean().
ask(Pid, Question) ->
    Mon = erlang:monitor(process, Pid),
    Pid ! {Question, self(), Mon},
    receive
        {Mon, Answer} ->
            erlang:demonitor(Mon, [flush]),
            Answer;
        {'DOWN', Mon, process, Pid, _Reason} ->
            false
    end.

%% What a timer process watches while it waits: the process of its block, and for each
%% monitor what to do when that process ends.
-type watched() :: {pid() | none, #{reference() | none => fun((Reason :: term()) -> ok)}}.

-spec no_target() -> watched().
no_target() ->
    {none, #{}}.

%% The wait every timer process shares: answer `ask/2`, stop on a cancel or on the
%% `'DOWN'` of what it watches; otherwise run `OnTimeout` after `Ms`. The `'EXIT'`
%% clauses are for a block timer, which traps exits.
-spec wait_or_cancel(non_neg_integer(), watched(), fun(() -> ok)) -> ok.
wait_or_cancel(Ms, {Watched, OnDown} = Target, OnTimeout) ->
    Started = erlang:monotonic_time(millisecond),
    Again = fun() ->
        Waited = erlang:monotonic_time(millisecond) - Started,
        wait_or_cancel(max(0, Ms - Waited), Target, OnTimeout)
    end,
    receive
        {cancel, From, Ref} ->
            From ! {Ref, true},
            ok;
        {is_active, From, Ref} ->
            From ! {Ref, true},
            Again();
        {'DOWN', Mon, process, _, Reason} when is_map_key(Mon, OnDown) ->
            (maps:get(Mon, OnDown))(Reason);
        {'EXIT', From, Reason} ->
            ok = pass_on_exit(From, Reason, Watched),
            Again()
    after Ms ->
        OnTimeout()
    end.

%% What an exit signal does to a process that does not trap exits. That of the
%% block's own process is left to its `'DOWN'`, which comes too.
-spec pass_on_exit(pid(), term(), pid() | none) -> ok.
pass_on_exit(Watched, _Reason, Watched) -> ok;
pass_on_exit(_From, normal, _Watched) -> ok;
pass_on_exit(_From, Reason, _Watched) -> exit(Reason).

%% A block timer's block, and what a log line calls it. The name is read when the
%% timer is set: once the block's code is purged, the VM no longer knows it. It is `[]`
%% if that has happened already, to a block that an actor kept for example.
-record(block, {
    timer :: once | repeat,
    function :: function(),
    mfa :: {module(), atom() | [], arity()},
    %% The actor that the timer ends with, if an actor made it.
    owner :: pid() | undefined
}).

%% In the process of a block: the timer's `owner`, for the timers that the block makes.
-define(OWNER_KEY, '$bt_timer_owner').

%% Start the process of an `after:do:` (`once`) or `every:do:` (`repeat`) timer,
%% linked to the caller. BT-5842: `Block` runs for the session author that set
%% the timer, so that is captured here, in the caller.
-spec start_block_timer(non_neg_integer(), once | repeat, function()) -> pid().
start_block_timer(Ms, Mode, Function) ->
    [{module, Module}, {name, Name}, {arity, Arity}] =
        [erlang:fun_info(Function, Item) || Item <- [module, name, arity]],
    Block = #block{
        timer = Mode, function = Function, mfa = {Module, Name, Arity}, owner = maker_actor()
    },
    RunnerFun = beamtalk_refactor_support:with_session_author(fun() -> block_runner(Block) end),
    spawn_link(fun() ->
        _ = process_flag(trap_exit, true),
        block_timer(Ms, Block, RunnerFun, monitor_owner(Block), undefined)
    end).

%% The actor that a timer made in this process ends with, if any.
-spec maker_actor() -> pid() | undefined.
maker_actor() ->
    case get('$beamtalk_actor') of
        undefined -> get(?OWNER_KEY);
        _Class -> self()
    end.

%% An owner that has ended already gives its `'DOWN'` at once.
-spec monitor_owner(#block{}) -> reference() | none.
monitor_owner(#block{owner = undefined}) -> none;
monitor_owner(#block{owner = Owner}) -> erlang:monitor(process, Owner).

-spec block_timer(
    non_neg_integer(),
    #block{},
    fun(() -> ok),
    reference() | none,
    {pid(), reference()} | undefined
) -> ok.
block_timer(Ms, Block, RunnerFun, OwnerMon, Runner0) ->
    %% `none` is the key of no monitor.
    OwnerDown = #{OwnerMon => fun(_Reason) -> ok end},
    Watched =
        case Runner0 of
            undefined ->
                {none, OwnerDown};
            {Pid0, Mon0} ->
                {Pid0, OwnerDown#{Mon0 => fun(Reason) -> block_ended(Block, Pid0, Reason) end}}
        end,
    wait_or_cancel(Ms, Watched, fun() ->
        {Pid, Mon} = Runner = ensure_runner(Runner0, RunnerFun),
        Pid ! {run_block, self()},
        case await_block(Pid, Mon, OwnerMon, Block, false) of
            next -> block_timer(Ms, Block, RunnerFun, OwnerMon, Runner);
            stop -> ok
        end
    end).

-spec ensure_runner({pid(), reference()} | undefined, fun(() -> ok)) -> {pid(), reference()}.
ensure_runner(undefined, RunnerFun) -> spawn_opt(RunnerFun, [link, monitor]);
ensure_runner(Runner, _RunnerFun) -> Runner.

%% Answer `ask/2` while the block runs. A one-shot has fired, so it cannot be
%% cancelled any more; cancelling a repeating timer stops its further ticks, and so does
%% the end of the actor that it ends with. `stop` when there is no further tick to wait for.
-spec await_block(pid(), reference(), reference() | none, #block{}, boolean()) -> next | stop.
await_block(Pid, Mon, OwnerMon, #block{timer = Mode} = Block, Cancelled) ->
    receive
        {block_done, Pid} when Mode =:= repeat, not Cancelled ->
            next;
        {block_done, Pid} ->
            stop;
        {cancel, From, Ref} ->
            Stopped = Mode =:= repeat andalso not Cancelled,
            From ! {Ref, Stopped},
            await_block(Pid, Mon, OwnerMon, Block, Cancelled orelse Stopped);
        {is_active, From, Ref} ->
            From ! {Ref, not Cancelled},
            await_block(Pid, Mon, OwnerMon, Block, Cancelled);
        {'DOWN', OwnerMon, process, _, _Reason} ->
            await_block(Pid, Mon, none, Block, true);
        {'DOWN', Mon, process, Pid, Reason} ->
            ok = block_ended(Block, Pid, Reason),
            stop;
        {'EXIT', From, Reason} ->
            ok = pass_on_exit(From, Reason, Pid),
            await_block(Pid, Mon, OwnerMon, Block, Cancelled)
    end.

%% The process of the block ended under it: killed because a load replaced the code it
%% ran, or by an exit signal, of a process that the block linked to for example. An
%% abnormal reason takes the timer process down too, and through its link the caller.
-spec block_ended(#block{}, pid(), term()) -> ok.
block_ended(#block{function = Function} = Block, Pid, Reason) ->
    ?LOG_WARNING(
        "The process of ~ts was ended: ~ts",
        [
            describe(Block),
            case Reason =:= killed andalso beamtalk_callback_log:is_replaced(Function) of
                false when Reason =:= killed ->
                    %% Nothing tells who killed it, so this names the likely cause.
                    [
                        <<
                            "killed. A reload does that to a block that runs a method of a class "
                            "that was loaded again, since only the last two versions of a class "
                            "are kept. The timer has ended. "
                        >>,
                        advice(once)
                    ];
                true ->
                    [
                        <<
                            "it still ran the block when its class was loaded again. Only the "
                            "last two versions of a class are kept, and a process that runs an "
                            "older one is killed. "
                        >>,
                        advice(once)
                    ];
                false ->
                    [beamtalk_error:term_text(Reason), <<". The timer has ended.">>]
            end
        ],
        #{domain => [beamtalk, stdlib], exit_reason => Reason, block_pid => Pid}
    ),
    case Reason of
        normal -> ok;
        _ -> exit(Reason)
    end.

%% The process a timer's block runs in: the same one for every tick. It ends
%% with its timer process, however that ends. The link does not do that for a
%% normal exit, so it monitors the timer while it waits for the next tick, and
%% only then: a block can empty its own mailbox.
-spec block_runner(#block{}) -> ok.
block_runner(#block{owner = Owner} = Block) ->
    _ = Owner =/= undefined andalso put(?OWNER_KEY, Owner),
    receive
        {run_block, Timer} -> run_ticks(Block, Timer, #{})
    end.

-spec run_ticks(#block{}, pid(), beamtalk_callback_log:tally() | #{}) -> ok.
run_ticks(Block, Timer, Failures0) ->
    Failures = run_block(Block, Timer, Failures0),
    Timer ! {block_done, self()},
    Mon = erlang:monitor(process, Timer),
    receive
        {run_block, Timer} ->
            erlang:demonitor(Mon, [flush]),
            run_ticks(Block, Timer, Failures);
        {'DOWN', Mon, process, Timer, _Reason} ->
            ok
    end.

%% A timer block's own failure never kills the timer. It is logged: nobody else
%% hears of it.
-spec run_block(#block{}, pid(), beamtalk_callback_log:tally() | #{}) ->
    beamtalk_callback_log:tally() | #{}.
run_block(#block{function = Function} = Block, Timer, Failures0) ->
    try
        Function(),
        Failures0
    catch
        Class:Reason:Stack ->
            {Verdict, Count, Failures} =
                beamtalk_callback_log:tally(Class, Reason, Stack, Failures0),
            case Verdict of
                quiet ->
                    ok;
                log ->
                    beamtalk_callback_log:warn(describe(Block), Class, Reason, Stack, #{
                        domain => [beamtalk, stdlib],
                        callback => Function,
                        advice => advice(Block#block.timer),
                        failures => Count,
                        meta => #{timer_pid => Timer}
                    })
            end,
            Failures
    end.

-spec describe(#block{}) -> iodata().
describe(#block{timer = Mode, mfa = {Module, Name, _Arity} = Mfa}) ->
    Selector =
        case Mode of
            once -> <<"after:do:">>;
            repeat -> <<"every:do:">>
        end,
    [
        <<"The block of a Timer ">>,
        Selector,
        <<" (">>,
        case Name of
            [] -> [<<"a block of ">>, owner(Module)];
            _ -> beamtalk_stack_frame:render_mfa(Mfa)
        end,
        <<")">>
    ].

%% The class of a module, or the module if it has none (any more).
-spec owner(module()) -> binary().
owner(Module) ->
    case beamtalk_class_registry:class_name_for_module(Module) of
        {ok, Class} -> atom_to_binary(Class, utf8);
        not_found -> atom_to_binary(Module, utf8)
    end.

%% What to do about a block that a reload made useless: `repeat` for a timer that
%% goes on, `once` for one that has ended.
-spec advice(once | repeat) -> binary().
advice(repeat) ->
    <<"Cancel this timer and set it again: ", (why_again())/binary>>;
advice(once) ->
    <<"Set the timer again: ", (why_again())/binary>>.

-spec why_again() -> binary().
why_again() ->
    <<
        "a new block uses the current code. A timer that sends a message "
        "(`Timer send:to:after:` or `send:to:every:`) holds no block, so a reload does not "
        "affect it."
    >>.
