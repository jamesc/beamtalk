%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_restart_limit).

-include("beamtalk.hrl").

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

An attempt is recorded after its start ran, whether or not it succeeded; a
caller that lost the race to a concurrent restart records nothing. The history
is per class in a shared ETS table (the callers are arbitrary processes).
`restart_class/1` asks `check/1` before it takes the start on, and
`beamtalk_object_class` asks again and records around the start, inside
`beamtalk_class_sup`, which starts one class at a time (BT-6628). So, while that
supervisor runs, concurrent callers cannot exceed the limit, and a class that is
down is not brought back by a caller that asked before its last slot was spent.
Without it (standalone EUnit, or while it restarts) nothing serialises the
starts, and the limit can be exceeded by callers that pass the check together.

The monitor keeps no budget of its own (BT-6481): this table is the one count, so
the monitor gives up exactly when `check/1` stops answering `ok`, and a class it
gives up on is down. The limit defaults to 3 restarts in 30 s. The
`beamtalk_runtime` application env `class_restart_limit` (`#{max => N,
window_ms => Ms}`) overrides it; tests shrink the window with it.
""".

-export([
    ensure_table/0,
    check/1,
    record/1,
    forget/1,
    limit/0,
    describe/1,
    limit_error/1,
    limit_error/2,
    is_limit_error/1,
    catch_down/1,
    tag/1
]).

-define(TABLE, beamtalk_class_restart_history).
-define(DEFAULT_MAX, 3).
-define(DEFAULT_WINDOW_MS, 30000).

-doc """
Say whether `ClassName` may be restarted now: `ok`, or `{error, {restart_limit,
ClassName, Max, WindowMs}}` when `Max` restart attempts already fall inside the
window. Records nothing; the caller records the attempt with `record/1` once
its start has actually run.
""".
-spec check(atom()) -> ok | {error, {restart_limit, atom(), pos_integer(), pos_integer()}}.
check(ClassName) ->
    {Max, Window} = limit(),
    case with_table(fun() -> recent(ClassName, Window) end) >= Max of
        true -> {error, {restart_limit, ClassName, Max, Window}};
        false -> ok
    end.

-doc """
Record one restart attempt that started (or tried to start) a class process,
whether or not it then succeeded. A caller that found the class already
restarted by a concurrent caller started nothing and records nothing, so one
crash spends one slot however many callers race to recover it.

One row per attempt (a `duplicate_bag`), so concurrent recorders never replace
each other's write.
""".
-spec record(atom()) -> ok.
record(ClassName) ->
    true = with_table(fun() ->
        ets:insert(?TABLE, {ClassName, erlang:monotonic_time(millisecond)})
    end),
    ok.

-doc "Drop `ClassName`'s history: the class was removed, so its crashes no longer count.".
-spec forget(atom()) -> ok.
forget(ClassName) ->
    %% No table: nothing to forget, so no recreate (unlike `check/1` and `record/1`).
    try
        true = ets:delete(?TABLE, ClassName),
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

-doc """
The `class_not_found` error every caller raises or returns for a `{restart_limit, ...}`
reason, with `describe/1` as its message. The one place that fixes the kind and message.
""".
-spec limit_error({restart_limit, atom(), pos_integer(), pos_integer()}) -> #beamtalk_error{}.
limit_error(Limit) ->
    limit_error(Limit, undefined).

-doc "`limit_error/1` for a send of `Selector` (`undefined`: no send).".
-spec limit_error({restart_limit, atom(), pos_integer(), pos_integer()}, atom() | undefined) ->
    #beamtalk_error{}.
limit_error({restart_limit, ClassName, _, _} = Limit, Selector) ->
    tag(
        beamtalk_error:with_message(
            beamtalk_error:new(class_not_found, ClassName, Selector), describe(Limit)
        )
    ).

%% The detail that tells this error from a class that is not there (BT-6490): both are
%% `class_not_found`, so a caller that must tell them apart reads it with `is_limit_error/1`.
-spec tag(#beamtalk_error{}) -> #beamtalk_error{}.
tag(#beamtalk_error{details = Details} = Error) ->
    %% Merge, so the details the error already carries are kept (BT-6495).
    beamtalk_error:with_details(Error, maps:merge(Details, #{restart_limit => true})).

-doc """
Run `Fun`; `{down, Error}` when it raises the restart-limit error of a class that is down
(BT-6490), else `{ok, Value}`. Any other raise passes through with its stacktrace. The one
classifier for a caller that must answer for a down class itself (a reply in a class process,
a candidate that cannot match).
""".
-spec catch_down(fun(() -> Value)) -> {ok, Value} | {down, #beamtalk_error{}}.
catch_down(Fun) ->
    try
        {ok, Fun()}
    catch
        error:Raised:Stack ->
            case beamtalk_error:extract_beamtalk_error(Raised, 3) of
                #beamtalk_error{} = E ->
                    case is_limit_error(E) of
                        true -> {down, E};
                        false -> erlang:raise(error, Raised, Stack)
                    end;
                _ ->
                    erlang:raise(error, Raised, Stack)
            end
    end.

-doc "Whether `Error` is a `limit_error/1,2`: the class exists but its restart limit is spent.".
-spec is_limit_error(term()) -> boolean().
is_limit_error(#beamtalk_error{kind = class_not_found, details = #{restart_limit := true}}) ->
    true;
is_limit_error(_) ->
    false.

%% The attempts of `ClassName` inside the window. Older rows are dropped here, so
%% a crash-looping class's rows stay bounded by the limit and the window.
-spec recent(atom(), pos_integer()) -> non_neg_integer().
recent(ClassName, Window) ->
    Cutoff = erlang:monotonic_time(millisecond) - Window,
    _ = ets:select_delete(?TABLE, [{{ClassName, '$1'}, [{'=<', '$1', Cutoff}], [true]}]),
    length(ets:lookup(?TABLE, ClassName)).

-doc """
Create the history table. `beamtalk_runtime_app` calls it at start so the app master owns it
and `beamtalk_ets_heir` adopts it (BT-6516); `check/1` and `record/1` still call it as a
fallback for a runtime started without the app (tests).
""".
-spec ensure_table() -> ok.
ensure_table() ->
    case ets:whereis(?TABLE) of
        undefined ->
            beamtalk_ets_heir:ensure_shared_table(?TABLE, [duplicate_bag, public, named_table]);
        _ ->
            ok
    end.

%% Run `Fun` against the table, creating it first. The table can still be taken away between
%% the create and the use (its owner died with no heir: a runtime started without the app), so
%% a `badarg` recreates it and tries once more, rather than reaching the caller raw (BT-6516).
-spec with_table(fun(() -> Result)) -> Result.
with_table(Fun) ->
    ok = ensure_table(),
    try
        Fun()
    catch
        error:badarg ->
            ok = ensure_table(),
            Fun()
    end.
