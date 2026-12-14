%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_restart_limit).

%%% **DDD Context:** Runtime Context

-moduledoc """
The one restart limit for a crashed class process (BT-6250).

`beamtalk_class_registry:restart_class/1` is the single restart path: the
eager `beamtalk_class_monitor`, the lazy send recovery
(`beamtalk_class_dispatch_recovery`), `Beamtalk classNamed:` and the recovering
resolver (`beamtalk_class_registry:ensure_class/1`) all go through it. It asks
this module before every real restart attempt, so a class whose `init/1` always
crashes costs `max` attempts per `window_ms` and then answers
`{error, {restart_limit, Name, Max, WindowMs}}` instead of retrying on every
send.

An attempt is recorded when it is made, whether or not it then succeeds. The
history is per class in a shared ETS table (the callers are arbitrary
processes). The caller takes the per-class restart lock
(`beamtalk_class_registry:restart_class/1`) around the call, so two callers
cannot both spend the last slot.

The limit defaults to 3 restarts in 30 s, the monitor's own budget. The
`beamtalk_runtime` application env `class_restart_limit` (`#{max => N,
window_ms => Ms}`) overrides it; tests shrink the window with it.
""".

-export([admit/1, refund/1, limit/0, describe/1]).

-define(TABLE, beamtalk_class_restart_history).
-define(DEFAULT_MAX, 3).
-define(DEFAULT_WINDOW_MS, 30000).

-doc """
Record a restart attempt for `ClassName` and say whether it may go ahead.

Returns `ok` and records the attempt, or `{error, {restart_limit, ClassName,
Max, WindowMs}}` (nothing recorded) when `Max` attempts already fall inside the
window.
""".
-spec admit(atom()) -> ok | {error, {restart_limit, atom(), pos_integer(), pos_integer()}}.
admit(ClassName) ->
    ensure_table(),
    {Max, Window} = limit(),
    Now = erlang:monotonic_time(millisecond),
    Recent = [T || T <- history(ClassName), Now - T < Window],
    case length(Recent) >= Max of
        true ->
            true = ets:insert(?TABLE, {ClassName, Recent}),
            {error, {restart_limit, ClassName, Max, Window}};
        false ->
            true = ets:insert(?TABLE, {ClassName, [Now | Recent]}),
            ok
    end.

-doc """
Give back the slot of the newest attempt: it found the class already restarted
by a concurrent caller, so it restarted nothing.
""".
-spec refund(atom()) -> ok.
refund(ClassName) ->
    try
        case history(ClassName) of
            [_Newest | Rest] -> true = ets:insert(?TABLE, {ClassName, Rest});
            [] -> true
        end,
        ok
    catch
        error:badarg -> ok
    end.

-doc "The configured `{Max, WindowMs}`.".
-spec limit() -> {pos_integer(), pos_integer()}.
limit() ->
    Cfg =
        case application:get_env(beamtalk_runtime, class_restart_limit) of
            {ok, M} when is_map(M) -> M;
            _ -> #{}
        end,
    {maps:get(max, Cfg, ?DEFAULT_MAX), maps:get(window_ms, Cfg, ?DEFAULT_WINDOW_MS)}.

-doc "A user-facing sentence for a `{restart_limit, ...}` error.".
-spec describe({restart_limit, atom(), pos_integer(), pos_integer()}) -> binary().
describe({restart_limit, ClassName, Max, WindowMs}) ->
    iolist_to_binary(
        io_lib:format(
            "Class ~ts crashed and was restarted ~b times within ~b ms; "
            "not restarting it again until the window passes (restart limit)",
            [ClassName, Max, WindowMs]
        )
    ).

-spec history(atom()) -> [integer()].
history(ClassName) ->
    case ets:lookup(?TABLE, ClassName) of
        [{_, Ts}] -> Ts;
        [] -> []
    end.

-spec ensure_table() -> ok.
ensure_table() ->
    case ets:whereis(?TABLE) of
        undefined ->
            beamtalk_ets_heir:ensure_shared_table(?TABLE, [set, public, named_table]);
        _ ->
            ok
    end.
