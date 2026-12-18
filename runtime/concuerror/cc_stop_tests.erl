%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
-module(cc_stop_tests).
-export([stops_in_time/0, ignores_until_deadline/0, dies_on_its_own/0]).

%% BT-6415: `beamtalk_stop:stop/3`, the bounded-wait stop. Three processes at most: the
%% owner (this process, which calls stop/3), the target, and a helper. The target is a
%% plain process that speaks the `sys:terminate` protocol the way a gen_server's `sys`
%% loop does: it replies `ok` and only then exits with the reason.
%%
%% The contract (moduledoc of `beamtalk_stop`), checked on every schedule:
%%  - the result is one of the documented ones (`ok`, or `exit` with `noproc`, `timeout`
%%    or the target's own reason), never `error:timeout_value`;
%%  - once the target is gone, the owner's mailbox holds nothing left over (no stray
%%    reply, no stray `'DOWN'` for the stop's monitor);
%%  - the stop's monitor is removed (a stray `'DOWN'` is how a leaked one shows up).

%% The target takes the stop before a generous deadline (`infinity`): the result is
%% `ok` and nothing is left behind.
stops_in_time() ->
    Target = spawn(fun() -> target(none) end),
    ok = beamtalk_stop:stop(Target, normal, infinity),
    await_gone(Target),
    ok.

%% The target holds off the stop until the helper releases it, which can be before or
%% after the 0 ms deadline passes: the result is `ok` or `exit(timeout)`.
ignores_until_deadline() ->
    Target = spawn(fun() -> target(release) end),
    spawn(fun() -> Target ! release end),
    Result = run_stop(Target, normal, 0),
    true = (Result =:= ok) orelse (Result =:= {exit, timeout}),
    await_gone(Target),
    ok.

%% The target dies by itself (`boom`) while the stop is in flight: whichever of the
%% target's reply, its death and the stop's monitor comes first, the result is a
%% documented one.
dies_on_its_own() ->
    Target = spawn(fun() -> target(none) end),
    spawn(fun() -> Target ! die end),
    Result = run_stop(Target, shutdown, infinity),
    case Result of
        ok -> ok;
        {exit, noproc} -> ok;
        {exit, {boom, {sys, terminate, _}}} -> ok;
        {exit, boom} -> ok
    end,
    %% Concuerror models `demonitor(Ref, [flush])` of a monitor on an already-dead pid as
    %% not catching its `noproc` 'DOWN' while that is still in flight (a toy test of just
    %% that call fails the same way, and the real VM never delivers it). So on the
    %% `noproc` path only, one `noproc` 'DOWN' is let through.
    await_gone(Target, Result =:= {exit, noproc}),
    ok.

run_stop(Target, Reason, Timeout) ->
    try beamtalk_stop:stop(Target, Reason, Timeout) of
        ok -> ok
    catch
        exit:E -> {exit, E}
    end.

%% Wait until the target is gone, then check nothing else reached the owner.
await_gone(Target) -> await_gone(Target, false).

await_gone(Target, AllowNoproc) ->
    Ref = erlang:monitor(process, Target),
    receive
        {'DOWN', Ref, process, Target, _} -> ok
    end,
    %% A reply that arrives after a timed-out call is dropped by the real `sys` call (it
    %% replies to an alias); `cc_sys` has no alias, so that one message is let through.
    Late = get(cc_reply_tag),
    receive
        {Late, ok} -> await_clean(Target, AllowNoproc);
        {'DOWN', _, process, Target, noproc} when AllowNoproc -> await_clean(Target, false);
        Stray -> exit({stray_message, Stray})
    after 0 -> ok
    end.

await_clean(Target, AllowNoproc) ->
    receive
        {'DOWN', _, process, Target, noproc} when AllowNoproc -> await_clean(Target, false);
        Stray -> exit({stray_message, Stray})
    after 0 -> ok
    end.

%% `Hold` is `release` for a target that ignores the stop until it is released.
target(Hold) ->
    receive
        release when Hold =:= release -> target(none);
        die -> exit(boom);
        {system, From, {terminate, Reason}} when Hold =:= none ->
            gen:reply(From, ok),
            exit(Reason)
    end.
