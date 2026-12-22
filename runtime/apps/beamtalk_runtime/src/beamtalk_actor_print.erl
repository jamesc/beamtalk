%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Object System Context

-module(beamtalk_actor_print).
-moduledoc """
The one rule for rendering a live actor as text where the caller has no send
of its own: the REPL result encoder (BT-5763) and `Transcript show:` / the
console (`beamtalk_primitive:display_string/1`, BT-5894).

## Rule (ADR 0094)

An actor renders through its `printString`, so an override is honoured. Every
failure degrades to the tuple-derived `Actor(Class, pid)` label
(`beamtalk_primitive:process_label/1`, read from the tuple, no message):

| Situation | Result |
|-----------|--------|
| actor with no override | the label (its default `printString` is the label) |
| override answers text | that text |
| override raises, answers a non-String, or times out | the label |
| process dead or not local | the label, no message sent |
| render budget spent | the label, no message sent |
| the caller *is* the actor (`Transcript show: self` in a method) | the runtime's self-send path runs the override in-process on the in-hand state (no `gen_server:call`, so no deadlock) |

## Budget (BT-5763)

All actors rendered in one top-level call share a single
`?RENDER_BUDGET_MS` budget (stamped by `with_budget/1`, cleared afterwards);
each message is capped at `?ACTOR_PRINT_TIMEOUT_MS` or what remains of it. A
list of 40 wedged actors therefore costs about one budget, not forty.

The in-process (self) case is not bounded by the budget: it is the caller's own
code running in the caller's own process, like any method it calls.
""".

-include("beamtalk.hrl").

-export([
    render/1,
    with_budget/1,
    with_value_guard/2,
    reply_text/1,
    timeout_ms/0,
    value_timeout_ms/0,
    value_guard_ms/0,
    credit/1,
    bound_ms/1
]).

-define(ACTOR_PRINT_TIMEOUT_MS, 250).
-define(RENDER_BUDGET_MS, 250).
-define(DEADLINE_KEY, '$beamtalk_actor_print_deadline').
-define(CREDIT_KEY, '$beamtalk_actor_print_credit').
-define(FLOOR_KEY, '$beamtalk_actor_print_floor_used').
-define(VALUE_GUARD_KEY, '$beamtalk_actor_print_value_guard').
%% BT-5906: credit() limits (see its doc).
-define(CREDIT_MAX_CALL_MS, 25).
-define(CREDIT_MAX_TOTAL_MS, 5000).

-doc """
Render a live actor per the module rule. Never raises.

Anything that is not a local live actor reference answers its tuple label.
""".
-spec render(#beamtalk_object{}) -> binary().
render(#beamtalk_object{pid = Pid} = Obj) when is_pid(Pid) ->
    case is_local_process_alive(Pid) of
        false -> beamtalk_primitive:process_label(Obj);
        true -> bounded_send(Obj)
    end;
render(Obj) ->
    beamtalk_primitive:process_label(Obj).

-doc """
Run `Fun` under one shared render budget. A nested call reuses the enclosing
budget; the outermost call stamps it and clears it again, even on a raise.
""".
-spec with_budget(fun(() -> T)) -> T when T :: term().
with_budget(Fun) ->
    case erlang:get(?DEADLINE_KEY) of
        undefined ->
            erlang:put(?DEADLINE_KEY, erlang:monotonic_time(millisecond) + ?RENDER_BUDGET_MS),
            try
                Fun()
            after
                erlang:erase(?DEADLINE_KEY),
                erlang:erase(?CREDIT_KEY),
                erlang:erase(?FLOOR_KEY)
            end;
        _ ->
            Fun()
    end.

-doc """
The display text of a `printString` reply.

Since BT-4170 `printString` answers a tagged String (`{beamtalk_string, Bin}`);
a bare binary (a Binary, or a legacy primitive's reply) is also accepted. Both
go through `ensure_utf8/1`, so non-UTF-8 bytes render as Binary print-string
text and never reach a JSON encoder raw. Any other reply is `error`.
""".
-spec reply_text(term()) -> {ok, binary()} | error.
reply_text({beamtalk_string, Bin}) when is_binary(Bin) ->
    {ok, beamtalk_primitive:ensure_utf8(Bin)};
reply_text(Bin) when is_binary(Bin) ->
    {ok, beamtalk_primitive:ensure_utf8(Bin)};
reply_text(_) ->
    error.

%%% Internal

-doc """
Give `Ms` milliseconds back to the render budget of the enclosing
`with_budget/1` scope (no-op outside one). BT-5906: a value object whose
`printString` answers quickly is not a wedge, so the time it took must not eat
the budget that bounds the ones that never answer; otherwise a large result of
fast value objects would run out of budget part-way and show structural labels.

Bounded so it cannot lift the per-result bound: only an answer that took at
most `?CREDIT_MAX_CALL_MS` is credited (a slow-but-finishing `printString`
spends the budget like any other), and the credit in one scope is capped at
`?CREDIT_MAX_TOTAL_MS`, a hard ceiling on how far the deadline can move.
""".
-spec credit(non_neg_integer()) -> ok.
credit(Ms) when Ms > 0, Ms =< ?CREDIT_MAX_CALL_MS ->
    case erlang:get(?DEADLINE_KEY) of
        undefined ->
            ok;
        Deadline ->
            Used = erlang:get(?CREDIT_KEY),
            Total =
                case Used of
                    undefined -> 0;
                    _ -> Used
                end,
            Grant = min(Ms, ?CREDIT_MAX_TOTAL_MS - Total),
            case Grant > 0 of
                true ->
                    _ = erlang:put(?DEADLINE_KEY, Deadline + Grant),
                    _ = erlang:put(?CREDIT_KEY, Total + Grant),
                    ok;
                false ->
                    ok
            end
    end;
credit(_) ->
    ok.

-doc """
Run `Fun` with the value-object bound (BT-5906) widened to `GuardMs`: a hang
guard, not a budget. For callers that must not change output with load, e.g.
the stdlib test-oracle formatter, where a slow but terminating `printString`
must still format in full. Actor rendering is unaffected. A nested call keeps
the enclosing guard.
""".
-spec with_value_guard(pos_integer(), fun(() -> T)) -> T when T :: term().
with_value_guard(GuardMs, Fun) ->
    case erlang:get(?VALUE_GUARD_KEY) of
        undefined ->
            erlang:put(?VALUE_GUARD_KEY, GuardMs),
            try
                Fun()
            after
                erlang:erase(?VALUE_GUARD_KEY)
            end;
        _ ->
            Fun()
    end.

-doc """
Milliseconds a value object's `printString` dispatch may take (BT-5906): what is
left of the result budget, or the `with_value_guard/2` hang guard if one is set.
`0` means the budget is spent.
""".
-spec value_timeout_ms() -> non_neg_integer().
value_timeout_ms() ->
    case value_guard_ms() of
        undefined -> timeout_ms();
        GuardMs -> GuardMs
    end.

-doc "The hang guard set by `with_value_guard/2`, or `undefined` outside one.".
-spec value_guard_ms() -> pos_integer() | undefined.
value_guard_ms() ->
    erlang:get(?VALUE_GUARD_KEY).

-doc """
Milliseconds a bounded render (BT-5906) may take: what is left of the budget,
or, once the budget is spent, `FloorMs` for the first render in the scope only,
then `0` (answer the label without running anything), so a result of N looping
values cannot cost N floors.
""".
-spec bound_ms(pos_integer()) -> non_neg_integer().
bound_ms(FloorMs) ->
    case erlang:get(?VALUE_GUARD_KEY) of
        undefined -> budget_bound_ms(FloorMs);
        GuardMs -> GuardMs
    end.

-spec budget_bound_ms(pos_integer()) -> non_neg_integer().
budget_bound_ms(FloorMs) ->
    case timeout_ms() of
        0 ->
            case erlang:get(?FLOOR_KEY) of
                undefined ->
                    _ = erlang:put(?FLOOR_KEY, true),
                    FloorMs;
                _ ->
                    0
            end;
        Ms ->
            Ms
    end.

-doc """
Milliseconds left of the render budget, capped per actor (BT-5906: also the
bound for a value object's `printString` worker). `0` means the budget is spent.
""".
-spec timeout_ms() -> non_neg_integer().
timeout_ms() ->
    case erlang:get(?DEADLINE_KEY) of
        undefined ->
            ?ACTOR_PRINT_TIMEOUT_MS;
        Deadline ->
            max(0, min(?ACTOR_PRINT_TIMEOUT_MS, Deadline - erlang:monotonic_time(millisecond)))
    end.

-spec bounded_send(#beamtalk_object{}) -> binary().
bounded_send(#beamtalk_object{pid = Pid} = Obj) ->
    %% The caller is the actor: the runtime's self-send path runs `printString`
    %% in-process on the running callback's state (no `gen_server:call`, so no
    %% deadlock) and is not bounded by the budget, so a spent budget does not
    %% apply. From no running callback it fails fast and degrades to the label.
    case timeout_ms() of
        0 when Pid =/= self() ->
            beamtalk_primitive:process_label(Obj);
        Timeout0 ->
            Timeout = max(Timeout0, 1),
            try beamtalk_message_dispatch:send(Obj, 'printString', [], Timeout) of
                Reply -> text_or_label(Reply, Obj)
            catch
                _:_ -> beamtalk_primitive:process_label(Obj)
            end
    end.

-spec text_or_label(term(), #beamtalk_object{}) -> binary().
text_or_label(Reply, Obj) ->
    case reply_text(Reply) of
        {ok, Text} -> Text;
        error -> beamtalk_primitive:process_label(Obj)
    end.

%% is_process_alive/1 raises badarg for remote pids, so probe defensively.
-spec is_local_process_alive(pid()) -> boolean().
is_local_process_alive(Pid) ->
    try
        is_process_alive(Pid)
    catch
        _:_ -> false
    end.
