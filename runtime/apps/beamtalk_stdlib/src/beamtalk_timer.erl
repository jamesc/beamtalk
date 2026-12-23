%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_timer).

%%% **DDD Context:** Object System Context

-moduledoc """
Timer class implementation — delayed and repeating work via Erlang timers.

Provides one-shot delays (`after:do:`), repeating intervals (`every:do:`),
message timers (`send:to:after:`, `send:to:every:`) and process sleep
(`sleep:`). Timer instances are cancellable value objects.

Timer objects are represented as tagged maps of one of two shapes:
```
#{'$beamtalk_class' => 'Timer', pid  => pid()}         %% block timers, repeating message timers
#{'$beamtalk_class' => 'Timer', tref => reference()}   %% one-shot message timers
```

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

%% Instance methods
-export([cancel/1, 'isActive'/1, 'printString'/1]).

-ifdef(TEST).
-export([next_deadline/3]).
-endif.

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% Largest delay `erlang:send_after/3` and `receive ... after` accept.
-define(MAX_TIMEOUT_MS, 4294967295).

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
        'Timer', 'after:do:', <<"Delay must be an Integer or a Duration from 0 to 4294967295 ms">>
    );
'after'(Ms, Block) when is_integer(Ms), Ms >= 0, is_function(Block, 0) ->
    make_timer(start_block_timer(Ms, once, Block));
'after'(Ms, _Block) when is_integer(Ms) ->
    beamtalk_error:raise_type_error(
        'Timer', 'after:do:', <<"Delay must be a non-negative Integer or a non-negative Duration">>
    );
'after'(_Ms, Block) when is_function(Block, 0) ->
    beamtalk_error:raise_type_error(
        'Timer', 'after:do:', <<"Delay must be a non-negative Integer or a non-negative Duration">>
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
        <<"Interval must be an Integer or a Duration from 1 to 4294967295 ms">>
    );
every(Ms, Block) when is_integer(Ms), Ms > 0, is_function(Block, 0) ->
    make_timer(start_block_timer(Ms, repeat, Block));
every(Ms, _Block) when is_integer(Ms) ->
    beamtalk_error:raise_type_error(
        'Timer', 'every:do:', <<"Interval must be a positive Integer or a positive Duration">>
    );
every(_Ms, Block) when is_function(Block, 0) ->
    beamtalk_error:raise_type_error(
        'Timer', 'every:do:', <<"Interval must be a positive Integer or a positive Duration">>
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
'sendAfter'(_Msg, _Target, _Ms) ->
    beamtalk_error:raise_type_error(
        'Timer',
        'send:to:after:',
        <<"Delay must be an Integer or a Duration from 0 to 4294967295 ms">>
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
'sendEvery'(_Msg, _Target, _Ms) ->
    beamtalk_error:raise_type_error(
        'Timer',
        'send:to:every:',
        <<"Interval must be an Integer or a Duration from 1 to 4294967295 ms">>
    ).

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
sleep(_) ->
    beamtalk_error:raise_type_error(
        'Timer', 'sleep:', <<"Delay must be a non-negative Integer or a non-negative Duration">>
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
cancel(#{?BT_CLASS_TAG_KEY := 'Timer', tref := TRef}) ->
    erlang:cancel_timer(TRef) =/= false;
cancel(#{?BT_CLASS_TAG_KEY := 'Timer', pid := Pid}) ->
    ask(Pid, cancel).

-doc "True if this timer is still scheduled to fire, or is running its block.".
-spec 'isActive'(t()) -> boolean().
'isActive'(#{?BT_CLASS_TAG_KEY := 'Timer', tref := TRef}) ->
    erlang:read_timer(TRef) =/= false;
'isActive'(#{?BT_CLASS_TAG_KEY := 'Timer', pid := Pid}) ->
    ask(Pid, is_active).

-doc "Human-readable representation.".
-spec 'printString'(t()) -> beamtalk_string:t().
'printString'(#{?BT_CLASS_TAG_KEY := 'Timer'} = Self) ->
    %% BT-4173: printString answers a String.
    beamtalk_primitive:string_from_binary(
        case 'isActive'(Self) of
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
resolve_dest(Selector, _Other) ->
    beamtalk_error:raise_type_error('Timer', Selector, <<"Target must be an Actor or a Pid">>).

%% One-shot message timer for a remote target (send_after/3 is local-only).
-spec send_once(non_neg_integer(), pid() | {atom(), node()}, term()) -> ok.
send_once(Ms, Dest, Msg) ->
    wait_or_cancel(Ms, undefined, fun() ->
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
    wait_or_cancel(Wait, Mon, fun() ->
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

%% The wait every timer process shares: answer `ask/2`, stop on a cancel or,
%% when `Mon` is a monitor reference, on its target's `'DOWN'`; otherwise run
%% `OnTimeout` after `Ms`.
-spec wait_or_cancel(non_neg_integer(), reference() | undefined, fun(() -> ok)) -> ok.
wait_or_cancel(Ms, Mon, OnTimeout) ->
    Started = erlang:monotonic_time(millisecond),
    receive
        {cancel, From, Ref} ->
            From ! {Ref, true},
            ok;
        {is_active, From, Ref} ->
            From ! {Ref, true},
            Waited = erlang:monotonic_time(millisecond) - Started,
            wait_or_cancel(max(0, Ms - Waited), Mon, OnTimeout);
        {'DOWN', Mon, process, _, _} ->
            ok
    after Ms ->
        OnTimeout()
    end.

%% Start the process of an `after:do:` (`once`) or `every:do:` (`repeat`) timer,
%% linked to the caller. BT-5842: `Block` runs for the session author that set
%% the timer, so that is captured here, in the caller.
-spec start_block_timer(non_neg_integer(), once | repeat, function()) -> pid().
start_block_timer(Ms, Mode, Block) ->
    RunnerFun = beamtalk_refactor_support:with_session_author(fun() -> block_runner(Block) end),
    spawn_link(fun() -> block_timer(Ms, Mode, RunnerFun, undefined) end).

-spec block_timer(
    non_neg_integer(), once | repeat, fun(() -> ok), {pid(), reference()} | undefined
) -> ok.
block_timer(Ms, Mode, RunnerFun, Runner0) ->
    wait_or_cancel(Ms, undefined, fun() ->
        {Pid, Mon} = Runner = ensure_runner(Runner0, RunnerFun),
        Pid ! {run_block, self()},
        case await_block(Pid, Mon, Mode, false) of
            next -> block_timer(Ms, Mode, RunnerFun, Runner);
            stop -> ok
        end
    end).

-spec ensure_runner({pid(), reference()} | undefined, fun(() -> ok)) -> {pid(), reference()}.
ensure_runner(undefined, RunnerFun) -> spawn_opt(RunnerFun, [link, monitor]);
ensure_runner(Runner, _RunnerFun) -> Runner.

%% Answer `ask/2` while the block runs. A one-shot has fired, so it cannot be
%% cancelled any more; cancelling a repeating timer stops its further ticks.
%% `stop` when there is no further tick to wait for.
-spec await_block(pid(), reference(), once | repeat, boolean()) -> next | stop.
await_block(Pid, Mon, Mode, Cancelled) ->
    receive
        {block_done, Pid} when Mode =:= repeat, not Cancelled ->
            next;
        {block_done, Pid} ->
            stop;
        {cancel, From, Ref} ->
            Stopped = Mode =:= repeat andalso not Cancelled,
            From ! {Ref, Stopped},
            await_block(Pid, Mon, Mode, Cancelled orelse Stopped);
        {is_active, From, Ref} ->
            From ! {Ref, not Cancelled},
            await_block(Pid, Mon, Mode, Cancelled);
        {'DOWN', Mon, process, Pid, _Reason} ->
            %% The block ended its own process. An abnormal reason also takes
            %% this one down through the link.
            stop
    end.

%% The process a timer's block runs in: the same one for every tick. It ends
%% with its timer process, however that ends. The link does not do that for a
%% normal exit, so it monitors the timer while it waits for the next tick, and
%% only then: a block can empty its own mailbox.
-spec block_runner(function()) -> ok.
block_runner(Block) ->
    receive
        {run_block, Timer} -> run_ticks(Block, Timer)
    end.

-spec run_ticks(function(), pid()) -> ok.
run_ticks(Block, Timer) ->
    run_block(Block),
    Timer ! {block_done, self()},
    Mon = erlang:monitor(process, Timer),
    receive
        {run_block, Timer} ->
            erlang:demonitor(Mon, [flush]),
            run_ticks(Block, Timer);
        {'DOWN', Mon, process, Timer, _Reason} ->
            ok
    end.

%% A timer block's own failure never kills the timer.
-spec run_block(function()) -> ok.
run_block(Block) ->
    try
        Block(),
        ok
    catch
        _:_ -> ok
    end.
