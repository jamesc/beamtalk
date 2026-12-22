%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_tracing).

%%% **DDD Context:** Runtime Context

-moduledoc """
Erlang shim for the Tracing stdlib class (ADR 0069 Phase 3).

Delegates all operations to beamtalk_trace_store. This shim exists
so that the Beamtalk Tracing class can use the `(Erlang module) selector`
FFI pattern. It also handles unwrapping #beamtalk_object{} records to
extract pids for actor-specific queries.

FFI name mapping: the Beamtalk `(Erlang mod) selector: arg` syntax
calls the Erlang function named after the first keyword WITHOUT the
trailing colon. Multi-keyword selectors use the first keyword as the
function name, arity = number of arguments.

  (Erlang beamtalk_tracing) enable          → enable/0
  (Erlang beamtalk_tracing) tracesFor: a    → tracesFor/1
  (Erlang beamtalk_tracing) tracesFor: a selector: s → tracesFor/2
  (Erlang beamtalk_tracing) maxEvents: sz   → maxEvents/1
  (Erlang beamtalk_tracing) maxEvents       → maxEvents/0

See also: beamtalk_trace_store
See also: docs/ADR/0069-actor-observability-and-tracing.md
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([
    %% Lifecycle
    enable/0,
    disable/0,
    isEnabled/0,
    enableStats/0,
    disableStats/0,
    isStatsEnabled/0,
    clear/0,
    %% Trace context
    setContext/1,
    context/0,
    clearContext/0,
    %% Trace queries
    traces/0,
    traces/1,
    tracesFor/1,
    tracesFor/2,
    %% Export
    exportTraces/1,
    %% Aggregate stats
    stats/0,
    statsFor/1,
    %% Analysis
    slowMethods/1,
    hotMethods/1,
    errorMethods/1,
    bottlenecks/1,
    %% Profiling one run (BT-6061)
    profile/1,
    profile/2,
    run_profiled/2,
    profile_json/1,
    profile_text/1,
    profileText/1,
    default_profile_top/0,
    %% Live health
    healthFor/1,
    systemHealth/0,
    %% Configuration
    maxEvents/0,
    maxEvents/1
]).

%%====================================================================
%% Lifecycle
%%====================================================================

-doc """
Enable trace event capture.
Logs a warning if telemetry handlers are not attached (e.g. telemetry
not on the code path), since tracing will be enabled but non-functional.
Always returns nil — the warning is advisory, not fatal.
""".
-spec enable() -> nil.
enable() ->
    call_trace_store(fun beamtalk_trace_store:enable/0),
    case beamtalk_trace_store:telemetry_attached() of
        true ->
            nil;
        false ->
            ?LOG_WARNING(
                "Tracing enabled but telemetry handlers are not attached. "
                "Traces and stats will be empty. This usually means the Beamtalk "
                "installation is incomplete — try reinstalling or updating.",
                [],
                #{domain => [beamtalk, runtime]}
            ),
            nil
    end.

-doc "Disable trace event capture.".
-spec disable() -> nil.
disable() ->
    call_trace_store(fun beamtalk_trace_store:disable/0),
    nil.

-doc """
Record the per-class aggregates (BT-5984): exact counts and durations, no
per-actor rows and no trace events. `enable/0` implies this. Off by default,
so an actor send does no tracing work until this or `enable/0` is called (or
the app env `{beamtalk_runtime, tracing_stats, true}` is set).
""".
-spec enableStats() -> nil.
enableStats() ->
    call_trace_store(fun beamtalk_trace_store:enable_stats/0),
    nil.

-doc """
Stop recording the per-class aggregates. While stats are off `stats`,
`statsFor:`, `slowMethods:`, `hotMethods:` and `errorMethods:` answer empty.
Does not stop trace capture.
""".
-spec disableStats() -> nil.
disableStats() ->
    call_trace_store(fun beamtalk_trace_store:disable_stats/0),
    nil.

-doc "Check whether the per-class aggregates are recorded.".
-spec isStatsEnabled() -> boolean().
isStatsEnabled() ->
    beamtalk_trace_store:stats_enabled().

-doc "Check whether trace capture is active.".
-spec isEnabled() -> boolean().
isEnabled() ->
    %% is_enabled reads persistent_term directly, no gen_server call needed.
    %% Safe even when trace store is not running.
    beamtalk_trace_store:is_enabled().

-doc "Clear all trace events and aggregate stats.".
-spec clear() -> nil.
clear() ->
    call_trace_store(fun beamtalk_trace_store:clear/0),
    nil.

%%====================================================================
%% Trace context
%%====================================================================

-doc """
Set application-level trace context (merges with existing).
Context propagates across actor boundaries automatically.
FFI: (Erlang beamtalk_tracing) setContext: ctx
""".
-spec setContext(map()) -> nil.
setContext(Ctx) when is_map(Ctx) ->
    beamtalk_actor_ctx:set_trace_context(Ctx),
    nil;
setContext(Other) ->
    error(#beamtalk_error{
        kind = type_error,
        class = 'Tracing',
        selector = 'setContext:',
        message = beamtalk_primitive:string_from_binary(
            beamtalk_error:chars_to_binary(
                io_lib:format("setContext: requires a Dictionary, got: ~tp", [
                    beamtalk_value_redaction:redact(Other)
                ])
            )
        ),
        hint = beamtalk_primitive:string_from_binary(
            <<"Pass a dictionary, e.g. Tracing setContext: #{#workflowId => \"wf-123\"}">>
        ),
        details = #{}
    }).

-doc """
Get the current application-level trace context.
Returns #{} when no context has been set.
""".
-spec context() -> map().
context() ->
    beamtalk_actor_ctx:get_trace_context().

-doc """
Clear the application-level trace context.
Removes all trace context keys from the process and logger metadata.
""".
-spec clearContext() -> nil.
clearContext() ->
    beamtalk_actor_ctx:clear_trace_context(),
    nil.

%%====================================================================
%% Trace event queries
%%====================================================================

-doc """
All captured trace events, newest first.
Returns [] when not enabled or store not running.
""".
-spec traces() -> [map()].
traces() ->
    call_trace_store_default(fun beamtalk_trace_store:get_traces/0, []).

-doc """
Trace events with opts map filter, newest first.
Opts supports: actor, selector, class, outcome, min_duration_ns.
""".
-spec traces(map()) -> [map()].
traces(Opts) when is_map(Opts) ->
    call_trace_store_default(fun() -> beamtalk_trace_store:get_traces(Opts) end, []).

-doc """
Trace events for a specific actor.
FFI: (Erlang beamtalk_tracing) tracesFor: actor
""".
-spec tracesFor(term()) -> [map()].
tracesFor(Actor) ->
    Pid = extract_pid(Actor),
    call_trace_store_default(fun() -> beamtalk_trace_store:get_traces(#{actor => Pid}) end, []).

-doc """
Trace events for a specific actor + selector.
FFI: (Erlang beamtalk_tracing) tracesFor: actor selector: sel
""".
-spec tracesFor(term(), Selector :: atom()) -> [map()].
tracesFor(Actor, Selector) ->
    Pid = extract_pid(Actor),
    call_trace_store_default(
        fun() -> beamtalk_trace_store:get_traces(#{actor => Pid, selector => Selector}) end, []
    ).

-doc """
Export trace events to a JSON file with optional filters.
Opts is a map with optional keys: path, actor (pid), selector (atom), class,
outcome, min_duration_ns, limit (integer).
""".
-spec exportTraces(map()) -> {ok, map()} | {error, term()}.
exportTraces(Opts) ->
    call_trace_store_default(
        fun() -> beamtalk_trace_store:export_traces(Opts) end,
        {error, trace_store_not_running}
    ).

%%====================================================================
%% Aggregate stats
%%====================================================================

-doc "Per-actor, per-method aggregate stats.".
-spec stats() -> map().
stats() ->
    call_trace_store_default(fun beamtalk_trace_store:get_stats/0, #{}).

-doc """
Aggregate stats for a specific actor.
Returns #{} for unknown actors.
FFI: (Erlang beamtalk_tracing) statsFor: actor
""".
-spec statsFor(term()) -> map().
statsFor(Actor) ->
    Pid = extract_pid(Actor),
    call_trace_store_default(fun() -> beamtalk_trace_store:get_stats(Pid) end, #{}).

%%====================================================================
%% Analysis
%%====================================================================

-doc """
Top N methods by average duration (descending).
FFI: (Erlang beamtalk_tracing) slowMethods: limit
""".
-spec slowMethods(integer()) -> [map()].
slowMethods(Limit) when is_integer(Limit), Limit > 0 ->
    call_trace_store_default(fun() -> beamtalk_trace_store:slow_methods(Limit) end, []);
slowMethods(Limit) ->
    positive_integer_error(
        'slowMethods:', Limit, <<"Pass a positive integer, e.g. Tracing slowMethods: 10">>
    ).

-doc """
Top N methods by call count (descending).
FFI: (Erlang beamtalk_tracing) hotMethods: limit
""".
-spec hotMethods(integer()) -> [map()].
hotMethods(Limit) when is_integer(Limit), Limit > 0 ->
    call_trace_store_default(fun() -> beamtalk_trace_store:hot_methods(Limit) end, []);
hotMethods(Limit) ->
    positive_integer_error(
        'hotMethods:', Limit, <<"Pass a positive integer, e.g. Tracing hotMethods: 10">>
    ).

-doc """
Top N methods by error + timeout rate (descending).
FFI: (Erlang beamtalk_tracing) errorMethods: limit
""".
-spec errorMethods(integer()) -> [map()].
errorMethods(Limit) when is_integer(Limit), Limit > 0 ->
    call_trace_store_default(fun() -> beamtalk_trace_store:error_methods(Limit) end, []);
errorMethods(Limit) ->
    positive_integer_error(
        'errorMethods:', Limit, <<"Pass a positive integer, e.g. Tracing errorMethods: 5">>
    ).

-doc """
Top N actors by message queue length (live snapshot).
FFI: (Erlang beamtalk_tracing) bottlenecks: limit
""".
-spec bottlenecks(integer()) -> [map()].
bottlenecks(Limit) when is_integer(Limit), Limit > 0 ->
    call_trace_store_default(fun() -> beamtalk_trace_store:bottlenecks(Limit) end, []);
bottlenecks(Limit) ->
    positive_integer_error(
        'bottlenecks:', Limit, <<"Pass a positive integer, e.g. Tracing bottlenecks: 5">>
    ).

%%====================================================================
%% Profiling (BT-6061)
%%====================================================================

%% Rows `Tracing profile:` reports when the caller names no count.
-define(DEFAULT_PROFILE_TOP, 10).

-doc "How many rows a profile report holds when the caller names no count.".
-spec default_profile_top() -> pos_integer().
default_profile_top() ->
    ?DEFAULT_PROFILE_TOP.

-doc """
Profile one run, with the default row count (`default_profile_top/0`).
FFI: (Erlang beamtalk_tracing) profile: block
""".
-spec profile(term()) -> map().
profile(Block) ->
    profile(Block, ?DEFAULT_PROFILE_TOP).

-doc """
Profile one run: turn the per-class stats on for the duration of `Block`, run it,
put the stats flag back (also when it raises, which then re-raises), and answer
a report of the slowest methods.

The one runtime entry point behind `Tracing profile:`/`profile:top:`, the MCP
`profile` tool, the REPL `profile` op, and the test runs of the MCP `run-tests`
tool and `beamtalk test --profile` (`run_profiled/2`), so they cannot drift.

The result is `#{value => Value, wall_ms => Float, methods => [Row]}`. A row is
`#{class, selector, calls, total_us, mean_us, errors}` (`class` a binary here,
a Beamtalk String from `profile/2`), at most `Top` of them,
ordered by total time then call count. `errors` counts errors and timeouts.
Only what ran during the block is counted: the report is the difference between
the counters before and after, so earlier activity is left out and an already
enabled stats window is not reset.
FFI: (Erlang beamtalk_tracing) profile: block top: n
""".
-spec profile(term(), term()) -> map().
profile(Block, Top) when is_function(Block, 0), is_integer(Top), Top > 0 ->
    %% The class names go out as Beamtalk Strings; `run_profiled/2` keeps them
    %% raw binaries for the JSON surfaces.
    #{methods := Rows} = Report = run_profiled(Block, Top),
    Report#{
        methods := [
            Row#{class := beamtalk_primitive:string_from_binary(maps:get(class, Row))}
         || Row <- Rows
        ]
    };
profile(Block, _Top) when not is_function(Block, 0) ->
    beamtalk_error:raise_type_error(
        'Tracing',
        'profile:',
        <<"Pass a zero-argument block, e.g. Tracing profile: [Counter spawn]">>,
        #{got => Block}
    );
profile(_Block, Top) ->
    positive_integer_error(
        'profile:top:', Top, <<"Pass a positive integer, e.g. Tracing profile: [...] top: 5">>
    ).

-doc """
Run `Fun` under a profile window and answer the report (see `profile/2`).
Unlike `profile/2` the value is whatever `Fun` answers, of any kind; `Top` is
the row cap. A raise in `Fun` closes the window, then propagates unchanged.
When the trace store is not running `Fun` still runs and the report has no
rows.
""".
-spec run_profiled(fun(() -> term()), pos_integer()) -> map().
run_profiled(Fun, Top) ->
    Window = call_trace_store_default(fun beamtalk_trace_store:profile_begin/0, unavailable),
    T0 = erlang:monotonic_time(microsecond),
    Outcome =
        try
            {ok, Fun()}
        catch
            Class:Reason:Stack -> {raise, Class, Reason, Stack}
        end,
    WallUs = erlang:monotonic_time(microsecond) - T0,
    Rows =
        case Window of
            {Token, Baseline} ->
                call_trace_store_default(
                    fun() -> beamtalk_trace_store:profile_end(Token, Baseline) end, []
                );
            unavailable ->
                []
        end,
    case Outcome of
        {ok, Value} ->
            #{
                value => Value,
                wall_ms => WallUs / 1000,
                methods => profile_methods(Rows, Top)
            };
        {raise, C, R, St} ->
            erlang:raise(C, R, St)
    end.

-doc """
The report as JSON-ready data with binary keys, `value` left out:
`#{<<"wall_ms">>, <<"methods">> => [#{<<"class">>, <<"selector">>, <<"calls">>,
<<"total_us">>, <<"mean_us">>, <<"errors">>}]}`. The one encoding of a report
for the MCP `profile` tool, the test runs of the MCP `test` tool and
`beamtalk test --profile`. Rows' `class` may be a binary or a Beamtalk String.
""".
-spec profile_json(map()) -> map().
profile_json(#{wall_ms := WallMs, methods := Rows}) ->
    #{
        <<"wall_ms">> => WallMs,
        <<"methods">> => [
            #{
                <<"class">> => profile_class(Class),
                <<"selector">> => atom_to_binary(Selector, utf8),
                <<"calls">> => Calls,
                <<"total_us">> => TotalUs,
                <<"mean_us">> => MeanUs,
                <<"errors">> => Errors
            }
         || #{
                class := Class,
                selector := Selector,
                calls := Calls,
                total_us := TotalUs,
                mean_us := MeanUs,
                errors := Errors
            } <- Rows
        ]
    }.

-doc """
The report as text, the one rendering of it: a wall-time line (with the value
when the report has one), then one row per method, most expensive first.

    Profile: 1.234 ms wall, value 3
      method                 calls  total us  mean us  errors
      Counter>>increment         3        30   10.000       0

Rows' `class` may be a binary or a Beamtalk String. Used by the REPL print of a
`TracingProfile` and by `beamtalk test --profile`.
""".
-spec profile_text(map()) -> binary().
profile_text(#{wall_ms := WallMs, methods := Rows} = Report) ->
    Head = unicode:characters_to_binary(
        io_lib:format("Profile: ~.3f ms wall", [WallMs * 1.0]) ++
            case Report of
                #{value := Value} ->
                    io_lib:format(", value ~ts", [beamtalk_primitive:print_string(Value)]);
                _ ->
                    ""
            end
    ),
    case Rows of
        [] ->
            <<Head/binary, "\n  (no actor methods ran)">>;
        _ ->
            Names = [profile_method_name(Row) || Row <- Rows],
            Width = lists:max([30 | [string:length(N) + 2 || N <- Names]]),
            Header = io_lib:format("  ~-*ts~8ts~12ts~12ts~8ts", [
                Width, "method", "calls", "total us", "mean us", "errors"
            ]),
            Lines = [
                io_lib:format("  ~-*ts~8B~12B~12.3f~8B", [
                    Width, Name, Calls, TotalUs, MeanUs * 1.0, Errors
                ])
             || {Name, #{calls := Calls, total_us := TotalUs, mean_us := MeanUs, errors := Errors}} <-
                    lists:zip(Names, Rows)
            ],
            unicode:characters_to_binary(lists:join("\n", [Head, Header | Lines]))
    end.

-doc "`profile_text/1` as a Beamtalk String. FFI: (Erlang beamtalk_tracing) profileText: report".
-spec profileText(map()) -> {beamtalk_string, binary()}.
profileText(Report) ->
    beamtalk_primitive:string_from_binary(profile_text(Report)).

profile_method_name(#{class := Class, selector := Selector}) ->
    <<(profile_class(Class))/binary, ">>", (atom_to_binary(Selector, utf8))/binary>>.

-spec profile_class(binary() | {beamtalk_string, binary()}) -> binary().
profile_class({beamtalk_string, Bin}) -> Bin;
profile_class(Bin) when is_binary(Bin) -> Bin.

-doc "The report rows: top `Top` by total time, then call count, then name.".
-spec profile_methods([map()], pos_integer()) -> [map()].
profile_methods(Rows, Top) ->
    Sorted = lists:sort(
        fun(A, B) ->
            profile_sort_key(A) =< profile_sort_key(B)
        end,
        Rows
    ),
    [profile_row(Row) || Row <- lists:sublist(Sorted, Top)].

profile_sort_key(#{total_ns := Total, calls := Calls, class := Class, selector := Selector}) ->
    {-Total, -Calls, Class, Selector}.

profile_row(#{class := Class, selector := Selector, calls := Calls, errors := Errors} = Row) ->
    TotalNs = maps:get(total_ns, Row),
    #{
        class => Class,
        selector => Selector,
        calls => Calls,
        total_us => TotalNs div 1000,
        mean_us => round(TotalNs / Calls) / 1000,
        errors => Errors
    }.

%%====================================================================
%% Live process health
%%====================================================================

-doc """
Live process health for a specific actor.
FFI: (Erlang beamtalk_tracing) healthFor: actor
""".
-spec healthFor(term()) -> map().
healthFor(Actor) ->
    Pid = extract_pid(Actor),
    call_trace_store_default(
        fun() -> beamtalk_trace_store:actor_health(Pid) end,
        #{pid => Pid, status => dead, error => <<"process not alive">>}
    ).

-doc "VM overview: scheduler count, memory, process count, run queue lengths.".
-spec systemHealth() -> map().
systemHealth() ->
    call_trace_store_default(fun beamtalk_trace_store:system_health/0, #{}).

%%====================================================================
%% Configuration
%%====================================================================

-doc "Current ring buffer capacity.".
-spec maxEvents() -> integer().
maxEvents() ->
    beamtalk_trace_store:max_events().

-doc """
Set ring buffer capacity.
FFI: (Erlang beamtalk_tracing) maxEvents: size
""".
-spec maxEvents(integer()) -> nil.
maxEvents(Size) when is_integer(Size), Size > 0 ->
    call_trace_store(fun() -> beamtalk_trace_store:max_events(Size) end),
    nil;
maxEvents(Size) ->
    positive_integer_error(
        'maxEvents:', Size, <<"Pass a positive integer, e.g. Tracing maxEvents: 50000">>
    ).

%%====================================================================
%% Internal helpers
%%====================================================================

-doc "Extract a pid from a beamtalk_object record, a raw pid, or a dead reference.".
-spec extract_pid(term()) -> pid().
extract_pid(#beamtalk_object{pid = Pid}) ->
    Pid;
extract_pid({?BT_CLASS_OBJECT_TAG, _Name, Pid}) ->
    Pid;
extract_pid(Pid) when is_pid(Pid) -> Pid;
extract_pid(Other) ->
    error(#beamtalk_error{
        kind = type_error,
        class = 'Tracing',
        selector = undefined,
        message = beamtalk_primitive:string_from_binary(
            beamtalk_error:chars_to_binary(
                io_lib:format("Expected an actor or pid, got: ~tp", [
                    beamtalk_value_redaction:redact(Other)
                ])
            )
        ),
        hint = beamtalk_primitive:string_from_binary(
            <<"Pass an actor instance, e.g. Tracing tracesFor: myActor">>
        ),
        details = #{}
    }).

-doc """
Call the trace store, ignoring errors if not running.
Used for fire-and-forget operations (enable, disable, clear).
""".
-spec call_trace_store(fun(() -> term())) -> ok.
call_trace_store(Fun) ->
    beamtalk_call_failure:tolerate_gone(
        fun() ->
            Fun(),
            ok
        end,
        ok,
        #{stopping => true}
    ).

-doc """
Call the trace store, returning a default value if not running.
Used for query operations where we need a meaningful fallback.
""".
-spec call_trace_store_default(fun(() -> T), T) -> T when T :: term().
call_trace_store_default(Fun, Default) ->
    beamtalk_call_failure:tolerate_gone(Fun, Default, #{stopping => true}).

-doc "Raise a type_error for a selector that requires a positive integer.".
-spec positive_integer_error(Selector :: atom(), Value :: term(), Hint :: binary()) -> no_return().
positive_integer_error(Selector, Value, Hint) ->
    error(#beamtalk_error{
        kind = type_error,
        class = 'Tracing',
        selector = Selector,
        message = beamtalk_primitive:string_from_binary(
            beamtalk_error:chars_to_binary(
                io_lib:format("~ts requires a positive Integer, got: ~tp", [
                    atom_to_list(Selector), beamtalk_value_redaction:redact(Value)
                ])
            )
        ),
        hint = beamtalk_primitive:string_from_binary(Hint),
        details = #{}
    }).
