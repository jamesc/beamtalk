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
| the caller *is* the actor (`Transcript show: self` in a method) | the override runs in-process on the in-hand state; no send, so no deadlock |

## Budget (BT-5763)

All actors rendered in one top-level call share a single
`?RENDER_BUDGET_MS` budget (stamped by `with_budget/1`, cleared afterwards);
each message is capped at `?ACTOR_PRINT_TIMEOUT_MS` or what remains of it. A
list of 40 wedged actors therefore costs about one budget, not forty.

The in-process (self) case is not bounded by the budget: it is the caller's own
code running in the caller's own process, like any method it calls.
""".

-include("beamtalk.hrl").

-export([render/1, with_budget/1, reply_text/1]).

-define(ACTOR_PRINT_TIMEOUT_MS, 250).
-define(RENDER_BUDGET_MS, 250).
-define(DEADLINE_KEY, '$beamtalk_actor_print_deadline').

-doc """
Render a live actor per the module rule. Never raises.

Anything that is not a local live actor reference answers its tuple label.
""".
-spec render(#beamtalk_object{}) -> binary().
render(#beamtalk_object{pid = Pid} = Obj) when is_pid(Pid) ->
    case Pid =:= self() of
        true ->
            in_process(Obj);
        false ->
            case is_local_process_alive(Pid) of
                false -> beamtalk_primitive:process_label(Obj);
                true -> bounded_send(Obj)
            end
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
                erlang:erase(?DEADLINE_KEY)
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

%% Milliseconds left of the render budget, capped per actor.
-spec timeout_ms() -> non_neg_integer().
timeout_ms() ->
    case erlang:get(?DEADLINE_KEY) of
        undefined ->
            ?ACTOR_PRINT_TIMEOUT_MS;
        Deadline ->
            max(0, min(?ACTOR_PRINT_TIMEOUT_MS, Deadline - erlang:monotonic_time(millisecond)))
    end.

-spec bounded_send(#beamtalk_object{}) -> binary().
bounded_send(Obj) ->
    case timeout_ms() of
        0 ->
            beamtalk_primitive:process_label(Obj);
        Timeout ->
            try beamtalk_message_dispatch:send(Obj, 'printString', [], Timeout) of
                Reply -> text_or_label(Reply, Obj)
            catch
                _:_ -> beamtalk_primitive:process_label(Obj)
            end
    end.

%% The caller is the actor: a self `gen_server:call` would deadlock, so run
%% `printString` in this process against the state the running callback holds.
-spec in_process(#beamtalk_object{}) -> binary().
in_process(#beamtalk_object{class = Class, pid = Pid} = Obj) ->
    case beamtalk_actor_state:cell_owner() of
        Pid ->
            try
                State = beamtalk_actor_state:view(Obj, none),
                beamtalk_dispatch:lookup('printString', [], Obj, State, Class)
            of
                {reply, Reply, _} -> text_or_label(Reply, Obj);
                _ -> beamtalk_primitive:process_label(Obj)
            catch
                _:_ -> beamtalk_primitive:process_label(Obj)
            end;
        _ ->
            %% Not inside one of this actor's callbacks (a bare process that
            %% happens to be the pid, e.g. a stopped callback): no state to run on.
            beamtalk_primitive:process_label(Obj)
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
