%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_perf).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Op handlers for tracing and performance operations (ADR 0069 Phase 4).

Provides REPL protocol ops for the MCP tracing workflow:
- enable-stats / disable-stats: record the per-class aggregates only (BT-5984)
- profile: run an expression under `Tracing profile:` and answer the report (BT-6061)
- enable-tracing: start trace event capture
- disable-tracing: stop trace event capture
- get-traces: query trace events with filtering
- actor-stats: query aggregate actor statistics
- export-traces: export trace events to a JSON file

Delegates to beamtalk_tracing which wraps beamtalk_trace_store.

See also: beamtalk_tracing
See also: docs/ADR/0069-actor-observability-and-tracing.md
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% The reply warning of `actor-stats` while stats are off (BT-5984). The MCP
%% `actor_stats` tool recognises it by its "stats are off" prefix.
-define(STATS_OFF_HINT,
    <<"stats are off; run `Tracing enableStats` (MCP: enable-stats) or `Tracing enable`">>
).
-export([handle/4, handle_term/4, describe_ops/0]).

-doc """
Handle enable-tracing/disable-tracing/get-traces/actor-stats/export-traces ops
for the WebSocket transport — encodes the term result to JSON at the edge.
""".
-spec handle(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) -> binary().
handle(Op, Params, Msg, SessionPid) ->
    beamtalk_repl_ops:encode(handle_term(Op, Params, Msg, SessionPid), Msg).

-doc """
Term-returning handler for the tracing/performance ops.

Returns `{ok, Value, Output, Warnings}` for the status/read ops
(enable/disable-tracing, get-traces, actor-stats) and `{value, JsonValue}` for
`export-traces` (whose payload is already a wire-shaped map). Invalid filter
arguments and export failures are returned as `{error, #beamtalk_error{}}` — the
internal filter/export helpers raise a structured `#beamtalk_error{}` and this
wrapper normalises it into the term contract, so dist clients always receive an
`op_result()`.
""".
-spec handle_term(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
handle_term(<<"profile">>, Params, _Msg, SessionPid) ->
    %% BT-6061: its own clause, so the op table's `code` is read where the
    %% table says (`beamtalk_repl_op_table_tests`). `profile_expression/2` answers
    %% every failure as a term.
    profile_expression(Params, SessionPid);
handle_term(Op, Params, Msg, SessionPid) ->
    try
        do_handle_term(Op, Params, Msg, SessionPid)
    catch
        error:(#beamtalk_error{} = Err) ->
            {error, Err}
    end.

-spec do_handle_term(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
do_handle_term(<<"enable-tracing">>, _Params, _Msg, _SessionPid) ->
    beamtalk_tracing:enable(),
    {ok, <<"Tracing enabled">>, <<>>, []};
do_handle_term(<<"disable-tracing">>, _Params, _Msg, _SessionPid) ->
    beamtalk_tracing:disable(),
    {ok, <<"Tracing disabled">>, <<>>, []};
do_handle_term(<<"enable-stats">>, _Params, _Msg, _SessionPid) ->
    beamtalk_tracing:enableStats(),
    {ok, <<"Stats enabled">>, <<>>, []};
do_handle_term(<<"disable-stats">>, _Params, _Msg, _SessionPid) ->
    beamtalk_tracing:disableStats(),
    {ok, <<"Stats disabled">>, <<>>, []};
do_handle_term(<<"get-traces">>, Params, _Msg, _SessionPid) ->
    Limit = maps:get(<<"limit">>, Params, undefined),
    Opts = build_trace_filter_opts(Params),
    Traces = beamtalk_tracing:traces(Opts),
    Limited = apply_limit(Traces, Limit),
    {ok, Limited, <<>>, []};
do_handle_term(<<"actor-stats">>, Params, _Msg, _SessionPid) ->
    Actor = maps:get(<<"actor">>, Params, undefined),
    Stats = get_stats(Actor),
    %% BT-5984: an empty map from a store that is not recording is not "nothing
    %% was called": say so, so no surface mistakes the one for the other.
    Warnings =
        case beamtalk_tracing:isStatsEnabled() of
            true -> [];
            false -> [?STATS_OFF_HINT]
        end,
    {ok, Stats, <<>>, Warnings};
do_handle_term(<<"export-traces">>, Params, _Msg, _SessionPid) ->
    Opts = build_export_opts(Params),
    case beamtalk_tracing:exportTraces(Opts) of
        {ok, #{path := Path, count := Count}} ->
            %% Result is already a JSON-shaped map with binary keys; the
            %% `value` tag encodes it with identity (no term_to_json).
            {value, #{
                <<"path">> => iolist_to_binary(Path),
                <<"count">> => Count
            }};
        {error, Reason} ->
            ErrMsg = beamtalk_error:chars_to_binary(
                io_lib:format("Failed to export traces: ~tp", [Reason])
            ),
            error(#beamtalk_error{
                kind = io_error,
                class = 'Tracing',
                message = beamtalk_primitive:string_from_binary(ErrMsg),
                hint = beamtalk_primitive:string_from_binary(
                    <<"Check file path and permissions.">>
                ),
                details = #{}
            })
    end.

%%% Internal helpers

-doc """
The `profile` op (BT-6061): evaluate `(Tracing profile: [ <code> ]) asDictionary`
in the session, so it is `Tracing profile:` itself that runs, with the same
entry point as the REPL and the other surfaces. Answers
`{value, #{<<"value">>, <<"wall_ms">>, <<"methods">>}}`: the report as
`beamtalk_tracing:profile_json/1` encodes it, plus the block's value as `eval`
would show it. An error in `code` is the eval error. The optional `top` is the
row count. The evaluation's own output and warnings are not part of the reply.
""".
-spec profile_expression(map(), pid()) -> beamtalk_repl_ops:op_result().
profile_expression(Params, SessionPid) ->
    case {maps:get(<<"code">>, Params, <<>>), maps:get(<<"top">>, Params, undefined)} of
        {Code, _Top} when is_binary(Code), Code =/= <<>> ->
            case balanced(Code) of
                true -> profile_balanced(Code, maps:get(<<"top">>, Params, undefined), SessionPid);
                false -> {error, unbalanced_error()}
            end;
        _ ->
            {error, beamtalk_repl_errors:empty_expression(<<"Enter an expression to profile.">>)}
    end.

-spec profile_balanced(binary(), term(), pid()) -> beamtalk_repl_ops:op_result().
profile_balanced(Code, Top, SessionPid) ->
    case Top of
        undefined ->
            eval_profile(
                io_lib:format("(Tracing profile: [~ts~n]) asDictionary", [Code]), SessionPid
            );
        N when is_integer(N), N > 0 ->
            eval_profile(
                io_lib:format("(Tracing profile: [~ts~n] top: ~b) asDictionary", [Code, N]),
                SessionPid
            );
        _ ->
            {error,
                beamtalk_repl_errors:make(
                    invalid_argument,
                    'Tracing',
                    <<"'top' must be a positive integer">>
                )}
    end.

-doc """
Whether `Code`'s `[]` and `()` pair up, outside string literals and `//`
comments. `code` is spliced into a block, so a stray closer would end the block
early and run the rest outside the profile window without an error.
""".
-spec balanced(binary()) -> boolean().
balanced(Code) ->
    balanced(binary_to_list(Code), []).

balanced([], Stack) ->
    Stack =:= [];
balanced([$" | Rest], Stack) ->
    balanced(skip_string(Rest), Stack);
balanced([$/, $/ | Rest], Stack) ->
    balanced(lists:dropwhile(fun(C) -> C =/= $\n end, Rest), Stack);
balanced([C | Rest], Stack) when C =:= $[; C =:= $( -> balanced(Rest, [C | Stack]);
balanced([$] | Rest], [$[ | Stack]) ->
    balanced(Rest, Stack);
balanced([$) | Rest], [$( | Stack]) ->
    balanced(Rest, Stack);
balanced([C | _], _) when C =:= $]; C =:= $) -> false;
balanced([_ | Rest], Stack) ->
    balanced(Rest, Stack).

%% Past the closing quote; a backslash escapes the next character.
skip_string([$\\, _ | Rest]) -> skip_string(Rest);
skip_string([$" | Rest]) -> Rest;
skip_string([_ | Rest]) -> skip_string(Rest);
skip_string([]) -> [].

-spec unbalanced_error() -> #beamtalk_error{}.
unbalanced_error() ->
    beamtalk_repl_errors:make(
        invalid_argument,
        'Tracing',
        <<"'code' must be an expression with balanced brackets">>
    ).

-spec eval_profile(io_lib:chars(), pid()) -> beamtalk_repl_ops:op_result().
eval_profile(Expression, SessionPid) ->
    case beamtalk_repl_shell:eval(SessionPid, lists:flatten(Expression)) of
        {ok, #{value := Value, wall_ms := _, methods := _} = Report, _Output, _Warnings} ->
            {value, (beamtalk_tracing:profile_json(Report))#{
                <<"value">> => beamtalk_repl_json:term_to_json(Value)
            }};
        {ok, _Other, Output, Warnings} ->
            %% A `^` or an unbalanced bracket in `code` escaped the profiled block.
            {error,
                beamtalk_repl_errors:make(
                    invalid_argument,
                    'Tracing',
                    <<"'code' must be an expression; a `^` or unbalanced bracket escaped the profiled block">>
                ),
                Output, Warnings};
        {script_exit, _Code, _Output, _Warnings} = Exit ->
            Exit;
        {error, Reason, Output, Warnings} ->
            {error, beamtalk_repl_errors:ensure_structured_error(Reason), Output, Warnings}
    end.

-doc """
Build export options map from REPL params.
Reuses build_trace_filter_opts for filter params, adds path and limit.
""".
-spec build_export_opts(map()) -> map().
build_export_opts(Params) ->
    FilterOpts = build_trace_filter_opts(Params),
    Opts1 =
        case maps:get(<<"path">>, Params, undefined) of
            undefined -> FilterOpts;
            PathBin -> FilterOpts#{path => PathBin}
        end,
    case maps:get(<<"limit">>, Params, undefined) of
        undefined -> Opts1;
        Limit when is_integer(Limit) -> Opts1#{limit => Limit};
        _ -> Opts1
    end.

-doc """
Build trace filter opts map from REPL protocol params.
Supports: actor, selector, class, outcome, min_duration_ns.
""".
-spec build_trace_filter_opts(map()) -> map().
build_trace_filter_opts(Params) ->
    Opts0 = #{},
    Opts1 =
        case maps:get(<<"actor">>, Params, undefined) of
            undefined -> Opts0;
            ActorBin -> Opts0#{actor => parse_pid(ActorBin)}
        end,
    Opts2 =
        case maps:get(<<"selector">>, Params, undefined) of
            undefined -> Opts1;
            SelectorBin -> Opts1#{selector => parse_selector(SelectorBin)}
        end,
    Opts3 =
        case maps:get(<<"class">>, Params, undefined) of
            undefined -> Opts2;
            ClassBin -> Opts2#{class => parse_class(ClassBin)}
        end,
    Opts4 =
        case maps:get(<<"outcome">>, Params, undefined) of
            undefined -> Opts3;
            OutcomeBin -> Opts3#{outcome => parse_outcome(OutcomeBin)}
        end,
    case maps:get(<<"min_duration_ns">>, Params, undefined) of
        undefined ->
            Opts4;
        MinNs when is_integer(MinNs), MinNs >= 0 -> Opts4#{min_duration_ns => MinNs};
        BadNs ->
            error(#beamtalk_error{
                kind = invalid_argument,
                class = 'Tracing',
                message = beamtalk_primitive:string_from_binary(
                    beamtalk_error:chars_to_binary(
                        io_lib:format("Invalid min_duration_ns: ~tp", [BadNs])
                    )
                ),
                hint = beamtalk_primitive:string_from_binary(
                    <<"min_duration_ns must be a non-negative integer (nanoseconds).">>
                ),
                details = #{}
            })
    end.

-doc "Get stats with optional actor filter.".
-spec get_stats(binary() | undefined) -> map().
get_stats(undefined) ->
    beamtalk_tracing:stats();
get_stats(ActorBin) ->
    Pid = parse_pid(ActorBin),
    beamtalk_tracing:statsFor(Pid).

-doc "Apply optional limit to trace results.".
-spec apply_limit([map()], integer() | undefined) -> [map()].
apply_limit(Traces, undefined) ->
    Traces;
apply_limit(Traces, Limit) when is_integer(Limit), Limit > 0 ->
    lists:sublist(Traces, Limit);
apply_limit(Traces, _) ->
    Traces.

-doc """
Parse a PID string (e.g. <<"<0.123.0>">>) to an Erlang pid.
Raises a structured beamtalk_error on invalid input.
""".
-spec parse_pid(binary() | beamtalk_string:t()) -> pid().
parse_pid({beamtalk_string, PidBin}) when is_binary(PidBin) ->
    %% BT-4173: pid strings from the REPL protocol arrive tagged.
    parse_pid(PidBin);
parse_pid(PidBin) when is_binary(PidBin) ->
    try
        list_to_pid(binary_to_list(PidBin))
    catch
        error:badarg ->
            error(#beamtalk_error{
                kind = invalid_argument,
                class = 'Tracing',
                message = beamtalk_primitive:string_from_binary(
                    iolist_to_binary([<<"Invalid actor PID: ">>, PidBin])
                ),
                hint = beamtalk_primitive:string_from_binary(
                    <<"Use list-actors to find valid PIDs, e.g. \"<0.123.0>\"">>
                ),
                details = #{}
            })
    end.

-doc """
Parse a selector binary to an existing atom.
Uses `beamtalk_text:to_existing_atom/1` to avoid atom table exhaustion from user
input; an empty name counts as unknown.
Raises a structured beamtalk_error if the selector is unknown.
""".
-spec parse_selector(binary()) -> atom().
parse_selector(SelectorBin) ->
    case beamtalk_text:to_existing_atom(SelectorBin) of
        {ok, Selector} ->
            Selector;
        error ->
            error(#beamtalk_error{
                kind = invalid_argument,
                class = 'Tracing',
                message = beamtalk_primitive:string_from_binary(
                    iolist_to_binary(
                        [<<"Unknown selector: ">>, SelectorBin]
                    )
                ),
                hint = beamtalk_primitive:string_from_binary(
                    <<"The selector must match an existing method name.">>
                ),
                details = #{}
            })
    end.

-doc """
Parse a class filter binary to an existing atom.
Uses `beamtalk_text:to_existing_atom/1` to avoid atom table exhaustion from user
input; an empty name counts as unknown.
Raises a structured beamtalk_error if the class name is unknown.
""".
-spec parse_class(binary()) -> atom().
parse_class(ClassBin) ->
    case beamtalk_text:to_existing_atom(ClassBin) of
        {ok, Class} ->
            Class;
        error ->
            error(beamtalk_repl_errors:class_not_found(ClassBin, tracing))
    end.

-doc """
Parse an outcome filter binary to one of the valid outcome atoms.
Valid outcomes: ok, error, timeout.
Raises a structured beamtalk_error for invalid values.
""".
-spec parse_outcome(binary()) -> ok | error | timeout.
parse_outcome(<<"ok">>) ->
    ok;
parse_outcome(<<"error">>) ->
    error;
parse_outcome(<<"timeout">>) ->
    timeout;
parse_outcome(OutcomeBin) ->
    error(#beamtalk_error{
        kind = invalid_argument,
        class = 'Tracing',
        message = beamtalk_primitive:string_from_binary(
            iolist_to_binary(
                [<<"Invalid outcome: ">>, OutcomeBin]
            )
        ),
        hint = beamtalk_primitive:string_from_binary(<<"Valid outcomes are: ok, error, timeout.">>),
        details = #{}
    }).

%%====================================================================
%% Op descriptors for dynamic describe
%%====================================================================

-doc "Return op descriptors for the tracing/performance operations.".
-spec describe_ops() -> map().
describe_ops() ->
    beamtalk_repl_op_table:describe_for(?MODULE).
