%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_json).

%%% **DDD Context:** REPL Session Context

-moduledoc """
JSON formatting for REPL protocol responses.

Pure formatting logic extracted from beamtalk_repl_server.
Converts Erlang terms to JSON-encodable values and builds
JSON response/error binaries for the REPL protocol.
Uses OTP `json` module (OTP 27+) for encoding/decoding.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

%% ADR 0094, Critical Risk #3: short timeout for the printString dispatch on a
%% live actor before falling back to the tuple-derived label. Kept small so the
%% REPL never visibly stalls on a wedged actor.
-define(ACTOR_PRINT_TIMEOUT_MS, 250).

%% BT-5763: one time budget for the whole result, not per actor. The first
%% `term_to_json/1` call on a result stamps a deadline in the process
%% dictionary; every live actor nested anywhere in that result draws its
%% `printString` timeout from what is left of it (capped at
%% ?ACTOR_PRINT_TIMEOUT_MS). Once spent, remaining actors render their
%% tuple-derived label without any message round-trip.
-define(RESULT_PRINT_BUDGET_MS, 250).
%% BT-5906: heap cap (words) for a value object's printString worker (~64 MB).
-define(VALUE_PRINT_MAX_HEAP_WORDS, 8_000_000).
-define(PRINT_DEADLINE_KEY, '$beamtalk_repl_json_print_deadline').

-export([
    format_error/1,
    term_to_json/1,
    value_type/1,
    element_to_json/1,
    format_error_message/1,
    parse_json/1,
    encode_error/2, encode_error/4, encode_error/5
]).

-ifdef(TEST).
-export([print_string_reply_text/1]).
-endif.

%%% JSON Parsing

-doc "Parse JSON binary into an Erlang term (maps, lists, binaries, etc.).".
-spec parse_json(binary()) -> {ok, term()} | {error, term()}.
parse_json(Data) ->
    try
        Decoded = json:decode(Data),
        {ok, Decoded}
    catch
        Class:Reason:Stack ->
            ?LOG_DEBUG("JSON parse failed", #{
                class => Class,
                reason => Reason,
                stack => lists:sublist(Stack, 3),
                data => Data,
                domain => [beamtalk, runtime]
            }),
            {error, not_json}
    end.

%%% Response Formatting

-doc "Format an error response as JSON.".
-spec format_error(term()) -> binary().
format_error(Reason) ->
    try
        Message = format_error_message(Reason),
        iolist_to_binary(json:encode(#{<<"type">> => <<"error">>, <<"message">> => Message}))
    catch
        Class:FormatError:Stack ->
            ?LOG_DEBUG("Failed to format error", #{
                class => Class,
                reason => FormatError,
                stack => lists:sublist(Stack, 5),
                original_reason => Reason,
                domain => [beamtalk, runtime]
            }),
            iolist_to_binary(
                json:encode(#{
                    <<"type">> => <<"error">>,
                    <<"message">> => beamtalk_error:chars_to_binary(
                        io_lib:format("Error: ~tp", [Reason])
                    )
                })
            )
    end.

-doc """
Encode an error response using the REPL error formatter. The reply carries
`error_kind` (the `#beamtalk_error{}` kind, e.g. `selector_not_found`) beside
the formatted `error` text, so a client can tell refusals apart without
matching the message (BT-5802).
""".
-spec encode_error(term(), beamtalk_repl_protocol:protocol_msg()) -> binary().
encode_error(Err, Msg) ->
    encode_error(Err, Msg, <<>>, [], #{}).

-doc "Encode an error response with captured stdout and warnings using the REPL error formatter.".
-spec encode_error(
    term(), beamtalk_repl_protocol:protocol_msg(), binary(), [beamtalk_repl_protocol:warning()]
) -> binary().
encode_error(Err, Msg, Output, Warnings) ->
    encode_error(Err, Msg, Output, Warnings, #{}).

-doc """
Encode an error response with captured stdout, warnings, and extra metadata fields
using the REPL error formatter.
""".
-spec encode_error(
    term(),
    beamtalk_repl_protocol:protocol_msg(),
    binary(),
    [beamtalk_repl_protocol:warning()],
    map()
) -> binary().
encode_error(Err, Msg, Output, Warnings, Metadata) ->
    beamtalk_repl_protocol:encode_error(
        Err,
        Msg,
        fun format_error_message/1,
        Output,
        Warnings,
        maps:merge(error_kind_metadata(Err), Metadata)
    ).

-doc """
The `error_kind` field of an error reply: the kind of the `#beamtalk_error{}`
`beamtalk_repl_errors:ensure_structured_error/1` reduces the reason to (an
unrecognised reason is its generic `internal_error`). A reason that cannot be
reduced adds nothing; the reply keeps its `error` text.
""".
-spec error_kind_metadata(term()) -> map().
error_kind_metadata(Reason) ->
    try beamtalk_repl_errors:ensure_structured_error(Reason) of
        #beamtalk_error{kind = Kind} when is_atom(Kind), Kind =/= undefined ->
            #{<<"error_kind">> => atom_to_binary(Kind, utf8)};
        _ ->
            #{}
    catch
        _:_ -> #{}
    end.

%%% Term-to-JSON Conversion

-doc """
Convert an Erlang term to a JSON-encodable value.

Rule for a live actor nested anywhere in a result (BT-5763, ADR 0094): it
renders through its `printString` (so an override is honoured), degrading to
the `Actor(Class, pid)` label on timeout / error / dead process. All actors in
one result share a single `?RESULT_PRINT_BUDGET_MS` budget.
""".
-spec term_to_json(term()) -> term().
term_to_json(Value) ->
    case erlang:get(?PRINT_DEADLINE_KEY) of
        undefined ->
            erlang:put(
                ?PRINT_DEADLINE_KEY,
                erlang:monotonic_time(millisecond) + ?RESULT_PRINT_BUDGET_MS
            ),
            try
                render_term(Value)
            after
                erlang:erase(?PRINT_DEADLINE_KEY)
            end;
        _ ->
            render_term(Value)
    end.

%% Milliseconds of the result's print budget left, capped per actor.
-spec print_timeout_ms() -> non_neg_integer().
print_timeout_ms() ->
    case erlang:get(?PRINT_DEADLINE_KEY) of
        undefined ->
            ?ACTOR_PRINT_TIMEOUT_MS;
        Deadline ->
            max(0, min(?ACTOR_PRINT_TIMEOUT_MS, Deadline - erlang:monotonic_time(millisecond)))
    end.

-spec render_term(term()) -> term().
render_term(Value) when is_integer(Value); is_boolean(Value) ->
    Value;
render_term(Value) when is_float(Value) ->
    %% Convert floats to explicit decimal strings so JSX cannot
    %% strip the ".0" from whole-number floats (e.g. 6.0 → "6").
    %% beamtalk_primitive:print_string/1 is the single canonical
    %% float renderer, shared with format_result/1 — this used to carry its
    %% own separate `~p` + ".0"-append copy.
    beamtalk_runtime_api:print_string(Value);
render_term(Value) when is_atom(Value) ->
    atom_to_binary(Value, utf8);
render_term({beamtalk_string, Bin}) when is_binary(Bin) ->
    %% BT-4167: Strings display quoted + escaped (ADR 0138 spelling via
    %% print_string), same as the bare-binary clause below. `ensure_utf8/1`
    %% re-checks first, containing even `asStringUnchecked`-smuggled bytes.
    beamtalk_runtime_api:print_string(
        {beamtalk_string, beamtalk_primitive:ensure_utf8(Bin)}
    );
render_term(Value) when is_binary(Value) ->
    %% BT-4167: Strings display quoted + escaped (ADR 0138 spelling via
    %% print_string), Binaries (non-UTF-8) as <<AB CD>> hex — distinct from
    %% each other and from bare class names. Previously both showed bare.
    beamtalk_runtime_api:print_string(Value);
render_term(Value) when is_bitstring(Value) ->
    %% ADR 0141: an unaligned Bitstring displays in Erlang notation
    %% (`<<10:5>>`) on one line, as its printString does — not the `~p`
    %% fallback below, which breaks a long value across lines.
    beamtalk_runtime_api:print_string(Value);
render_term(Value) when is_list(Value) ->
    case Value of
        [] ->
            [];
        _ ->
            case io_lib:printable_list(Value) of
                true ->
                    case unicode:characters_to_binary(Value) of
                        Bin when is_binary(Bin) -> Bin;
                        {error, _, _} -> list_to_binary(io_lib:format("~p", [Value]));
                        {incomplete, _, _} -> list_to_binary(io_lib:format("~p", [Value]))
                    end;
                false ->
                    [element_to_json(E) || E <- Value]
            end
    end;
render_term({beamtalk_future, Pid}) when is_pid(Pid) ->
    %% Tagged future — display based on the underlying process state.
    term_to_json_future_pid(Pid);
render_term(Value) when is_pid(Value) ->
    %% beamtalk_primitive:pid_label/1 is the single canonical
    %% liveness-probed pid renderer, shared with format_result/1 — this used
    %% to carry its own separate copy of the same Actor/Dead/Future logic.
    beamtalk_runtime_api:pid_label(Value);
render_term(Value) when is_function(Value) ->
    %% beamtalk_primitive:block_label/1 is the single canonical
    %% `Block/N` renderer, shared with format_result/1 — this used to carry
    %% its own separate copy of the same erlang:fun_info/2 + format logic.
    beamtalk_runtime_api:block_label(Value);
render_term(Value) when is_map(Value) ->
    %% For tagged value objects (user-defined classes), dispatch Beamtalk printString
    %% so that class overrides (e.g. TestResult) are used. Untagged maps fall back
    %% to the Erlang formatter which produces proper #{...} syntax.
    case beamtalk_runtime_api:tagged_map_class_of(Value) of
        undefined ->
            beamtalk_runtime_api:print_string(Value);
        ClassName ->
            value_object_label_with_fallback(Value, ClassName)
    end;
render_term(#beamtalk_error{} = Error) ->
    iolist_to_binary(beamtalk_error:format(Error));
render_term({beamtalk_character, CP}) when is_integer(CP) ->
    %% BT-4167: Character-typed REPL results (tagged by beamtalk_repl_ops_eval
    %% via resolve_completion_type) display as $X, distinct from Integers.
    %% Invalid scalars fall back to Integer display rather than crashing.
    case CP >= 0 andalso CP =< 16#10FFFF andalso not (CP >= 16#D800 andalso CP =< 16#DFFF) of
        true -> beamtalk_runtime_api:character_print_string(CP);
        false -> beamtalk_runtime_api:print_string(CP)
    end;
render_term(Value) when is_tuple(Value) ->
    case Value of
        {beamtalk_supervisor, _Class, _Module, _Pid} = Sup ->
            %% ADR 0094: Supervisor instances render kind-headed and positional —
            %% Supervisor(Class, pid) / DynamicSupervisor(Class, pid) by ancestry.
            %% Supervisors dispatch in-process (no gen_server:call), so a direct
            %% tuple-derived label is both safe and canonical.
            beamtalk_runtime_api:process_label(Sup);
        #beamtalk_object{class = 'Metaclass', pid = Pid} ->
            %% ADR 0036: Metaclass objects display as "ClassName class" (e.g. "Integer class").
            ClassName = beamtalk_runtime_api:class_name(Pid),
            iolist_to_binary([atom_to_binary(ClassName, utf8), <<" class">>]);
        #beamtalk_object{class = Class} = Obj ->
            case beamtalk_runtime_api:is_class_name(Class) of
                true ->
                    %% Class object — bare class name (ADR 0094).
                    beamtalk_runtime_api:class_display_name(Class);
                false ->
                    %% ADR 0094 / Critical Risk #3: live actor instance. Attempt a
                    %% printString dispatch with a short timeout so custom overrides
                    %% are honoured, and fall back to the tuple-derived
                    %% `Actor(ClassName, pid)` label (no message round-trip) on
                    %% timeout/error/dead-process. The REPL never hangs on a wedged
                    %% actor.
                    actor_label_with_fallback(Obj, Class)
            end;
        {future_timeout, {beamtalk_future, Pid}} when is_pid(Pid) ->
            PidStr = pid_to_list(Pid),
            Inner = lists:sublist(PidStr, 2, length(PidStr) - 2),
            iolist_to_binary([<<"#Future<timeout,">>, Inner, <<">">>]);
        {future_timeout, Pid} when is_pid(Pid) ->
            PidStr = pid_to_list(Pid),
            Inner = lists:sublist(PidStr, 2, length(PidStr) - 2),
            iolist_to_binary([<<"#Future<timeout,">>, Inner, <<">">>]);
        {future_rejected, Reason} ->
            iolist_to_binary([<<"#Future<rejected: ">>, format_rejection_reason(Reason), <<">">>]);
        _ ->
            ElementStrs = [beamtalk_runtime_api:print_string(E) || E <- tuple_to_list(Value)],
            iolist_to_binary([<<"{">>, lists:join(<<", ">>, ElementStrs), <<"}">>])
    end;
render_term(Value) ->
    beamtalk_primitive:ensure_utf8(
        beamtalk_error:chars_to_binary(io_lib:format("~tp", [Value]))
    ).

-doc """
Classify a raw eval result for the optional top-level `value_type` tag
(BT-4912), so a client can colour the rendered `value` without guessing from
its text (a user `printString` answering `3.14` is an `object`, not a
`float`).

The tag names the kind of the *value*, not the text `term_to_json/1` produced:
`string`, `integer`, `float`, `boolean`, `nil`, `symbol`, `character`, `list`,
`block`, `actor`, `future`, `class`, `error`, `object` (a tagged value
object). Shapes with no useful tag (plain Dictionary, tuple, bitstring) answer
`undefined` and the field is omitted. The set is open: a
client treats an unknown tag as absent and falls back to its heuristic.
Element types inside a `list` are not tagged (they would change the shape of
`value`).
""".
-spec value_type(term()) -> binary() | undefined.
value_type(nil) ->
    <<"nil">>;
value_type(Value) when is_boolean(Value) -> <<"boolean">>;
value_type(Value) when is_atom(Value) -> <<"symbol">>;
value_type(Value) when is_integer(Value) -> <<"integer">>;
value_type(Value) when is_float(Value) -> <<"float">>;
value_type({beamtalk_string, Bin}) when is_binary(Bin) -> <<"string">>;
value_type(Value) when is_binary(Value) ->
    case unicode:characters_to_binary(Value, utf8, utf8) of
        Bin when is_binary(Bin) -> <<"string">>;
        %% A non-UTF-8 Binary renders as `<<AB CD>>` hex; no useful tag.
        _ -> undefined
    end;
value_type({beamtalk_character, _}) ->
    <<"character">>;
value_type([]) ->
    <<"list">>;
value_type(Value) when is_list(Value) ->
    %% `term_to_json/1` renders a printable Erlang charlist as a string.
    case io_lib:printable_list(Value) of
        true -> <<"string">>;
        false -> <<"list">>
    end;
value_type(Value) when is_function(Value) -> <<"block">>;
value_type({beamtalk_future, Pid}) when is_pid(Pid) -> <<"future">>;
value_type({future_timeout, _}) ->
    <<"future">>;
value_type({future_rejected, _}) ->
    <<"future">>;
value_type(Value) when is_pid(Value) ->
    case beamtalk_runtime_api:pid_label(Value) of
        <<"#Future", _/binary>> -> <<"future">>;
        _ -> <<"actor">>
    end;
value_type(#beamtalk_error{}) ->
    <<"error">>;
value_type(#beamtalk_object{class = 'Metaclass'}) ->
    <<"class">>;
value_type(#beamtalk_object{class = Class}) ->
    case beamtalk_runtime_api:is_class_name(Class) of
        true -> <<"class">>;
        false -> <<"actor">>
    end;
value_type({beamtalk_supervisor, _, _, _}) ->
    <<"actor">>;
value_type(#{?BT_CLASS_TAG_KEY := _, error := #beamtalk_error{}}) ->
    %% A caught exception: `ensure_wrapped/1` wraps the record in a tagged map,
    %% which the generic clause below would call an `object`.
    <<"error">>;
value_type(Value) when is_map(Value) ->
    %% Only tagged value objects (user classes, which `term_to_json/1`
    %% renders through their `printString`) are `object`. A plain Dictionary
    %% and the remaining shapes (tuples, bitstrings) are left untagged so the
    %% client keeps colouring their text as before.
    case beamtalk_runtime_api:tagged_map_class_of(Value) of
        undefined -> undefined;
        _ -> <<"object">>
    end;
value_type(_) ->
    undefined.

-doc """
Render an element nested inside a List (BT-4203).

Elements become JSON strings inside a JSON array, so a String element must
not be pre-quoted by `print_string` (the JSON encoder already quotes it:
`["a","b"]`, not `["\\"a\\""]`). Only the top-level value is quoted
(BT-4167). Strings arrive as tagged `{beamtalk_string, Bin}` tuples
(BT-4173) and render bare, as do UTF-8 Binaries; non-UTF-8 Binaries keep the `<<AB CD>>`
hex form so they stay distinguishable. Nested lists recurse; everything else
uses the normal rendering.

Accepted tradeoff: a bare String element is indistinguishable from a class or
Symbol element rendered by `print_string`, so `#(Integer, "Integer")` shows as
`["Integer","Integer"]`. Bare elements match the pre-#4569 display and the
learning guide, and were chosen explicitly; pinned in
`tests/repl-protocol/cases/repl_value_display.btscript` so it is not "fixed"
back by accident.
""".
-spec element_to_json(term()) -> term().
element_to_json({beamtalk_string, Bin}) when is_binary(Bin) ->
    %% Wave 3 (BT-4173): String elements are tagged; render bare (unquoted).
    %% ensure_utf8/1 contains `asStringUnchecked`-smuggled bytes, as at top level.
    beamtalk_primitive:ensure_utf8(Bin);
element_to_json(Value) when is_binary(Value) ->
    case unicode:characters_to_binary(Value, utf8, utf8) of
        Bin when is_binary(Bin) -> Bin;
        _ -> beamtalk_runtime_api:print_string(Value)
    end;
element_to_json(Value) ->
    term_to_json(Value).

-doc "Format a tagged future's underlying pid for display.".
-spec term_to_json_future_pid(pid()) -> binary().
term_to_json_future_pid(Pid) ->
    case is_process_alive(Pid) of
        true ->
            case process_info(Pid, current_function) of
                {current_function, {beamtalk_future, pending, _}} ->
                    iolist_to_binary(<<"#Future<pending>">>);
                {current_function, {beamtalk_future, resolved, _}} ->
                    iolist_to_binary(<<"#Future<resolved>">>);
                {current_function, {beamtalk_future, rejected, _}} ->
                    iolist_to_binary(<<"#Future<rejected>">>);
                _ ->
                    iolist_to_binary(<<"#Future<unknown>">>)
            end;
        false ->
            iolist_to_binary(<<"#Future<completed>">>)
    end.

-doc """
Render a live actor instance for REPL display (ADR 0094, Critical Risk #3).

Attempts a `printString` dispatch with a short timeout so a custom override is
honoured when the actor is responsive, and falls back to the tuple-derived
`Actor(ClassName, pid)` label (read directly from the `#beamtalk_object{}`
tuple, no message round-trip) on timeout / error / dead-process. The REPL
therefore never hangs on a wedged actor and never shows stale state.
""".
-spec actor_label_with_fallback(#beamtalk_object{}, atom()) -> binary().
actor_label_with_fallback(#beamtalk_object{pid = Pid} = Obj, _Class) when is_pid(Pid) ->
    %% is_process_alive/1 raises badarg for remote pids, so probe defensively —
    %% a non-local or otherwise unreachable actor degrades to the tuple label.
    case is_local_process_alive(Pid) of
        false ->
            %% Dead/unreachable actor — never message it; use the tuple-derived label.
            beamtalk_runtime_api:process_label(Obj);
        true ->
            case print_timeout_ms() of
                0 ->
                    %% Result budget spent — label only, no message.
                    beamtalk_runtime_api:process_label(Obj);
                Timeout ->
                    actor_print_string(Obj, Timeout)
            end
    end;
actor_label_with_fallback(Obj, _Class) ->
    %% Name-resolving proxy ({registered, Name}) or malformed identity slot:
    %% no live pid to message, so use the tuple-derived label directly.
    beamtalk_runtime_api:process_label(Obj).

-doc """
Render a tagged value object through its `printString` under the result's
print budget (BT-5906).

The dispatch runs in a throwaway process with a heap cap, so a `printString`
that loops, allocates without bound or crashes can neither wedge the caller
(the WebSocket handler, or a dist client's `render/2`) nor survive the
timeout: the worker is killed. On timeout, a spent budget, a heap kill, an
error or a non-text reply the value falls back to the default
`print_string/1` label, as an actor falls back to its `Actor(...)` label.
Output for a `printString` that returns in time is unchanged.

The worker is a fresh process: a `printString` that reads the caller's process
dictionary or `self()` sees the worker's. Values draw on the one result budget,
so in a very large collection the values after the budget is spent render with
the default label (as actors do).
""".
-spec value_object_label_with_fallback(map(), atom()) -> term().
value_object_label_with_fallback(Value, ClassName) ->
    case print_timeout_ms() of
        0 ->
            beamtalk_runtime_api:print_string(Value);
        Timeout ->
            case bounded_print_dispatch(Value, ClassName, Timeout) of
                {ok, Reply} ->
                    case print_string_reply_text(Reply) of
                        {ok, Text} -> Text;
                        error -> beamtalk_runtime_api:print_string(Value)
                    end;
                error ->
                    beamtalk_runtime_api:print_string(Value)
            end
    end.

-spec bounded_print_dispatch(map(), atom(), pos_integer()) -> {ok, term()} | error.
bounded_print_dispatch(Value, ClassName, Timeout) ->
    Caller = self(),
    Tag = make_ref(),
    {Pid, Ref} = spawn_opt(
        fun() ->
            Result =
                try
                    beamtalk_runtime_api:dispatch_lookup(
                        'printString', [], Value, Value, ClassName
                    )
                of
                    {reply, Reply, _} -> {ok, Reply};
                    _ -> error
                catch
                    _:_ -> error
                end,
            Caller ! {Tag, Result}
        end,
        [
            monitor,
            {max_heap_size, #{
                size => ?VALUE_PRINT_MAX_HEAP_WORDS, kill => true, error_logger => false
            }}
        ]
    ),
    receive
        {Tag, Result} ->
            erlang:demonitor(Ref, [flush]),
            Result;
        {'DOWN', Ref, process, Pid, _Reason} ->
            %% Heap-killed or crashed before replying.
            error
    after Timeout ->
        erlang:demonitor(Ref, [flush]),
        exit(Pid, kill),
        %% A reply that raced the kill must not linger in the caller's mailbox.
        receive
            {Tag, _} -> ok
        after 0 -> ok
        end,
        error
    end.

-spec actor_print_string(#beamtalk_object{}, pos_integer()) -> binary().
actor_print_string(Obj, Timeout) ->
    try beamtalk_runtime_api:message_send(Obj, 'printString', [], Timeout) of
        Reply ->
            case print_string_reply_text(Reply) of
                {ok, Text} ->
                    Text;
                error ->
                    %% Non-text override result — fall back to the canonical label.
                    beamtalk_runtime_api:process_label(Obj)
            end
    catch
        _:_ ->
            %% Timeout / error / mid-call — degrade to the tuple-derived label.
            beamtalk_runtime_api:process_label(Obj)
    end.

-doc """
The display text of a `printString` reply, shared by the value-object and actor
paths of `term_to_json/1`.

Since BT-4170 `printString` answers a tagged String (`{beamtalk_string, Bin}`);
BT-5649 fixed the actor path, which only accepted a bare binary and so always
showed `Actor(Class, pid)`. A bare binary (a Binary, or a legacy primitive's
reply) is still accepted. Both go through `ensure_utf8/1`, so non-UTF-8 bytes
render as Binary print-string text and never reach the JSON encoder raw.
Any other reply is `error`, and the caller uses its own fallback.
""".
-spec print_string_reply_text(term()) -> {ok, binary()} | error.
print_string_reply_text({beamtalk_string, Bin}) when is_binary(Bin) ->
    {ok, beamtalk_primitive:ensure_utf8(Bin)};
print_string_reply_text(Bin) when is_binary(Bin) ->
    {ok, beamtalk_primitive:ensure_utf8(Bin)};
print_string_reply_text(_) ->
    error.

-doc "Liveness probe that treats remote/unreachable pids as not alive (never raises).".
-spec is_local_process_alive(pid()) -> boolean().
is_local_process_alive(Pid) ->
    try
        is_process_alive(Pid)
    catch
        _:_ -> false
    end.

%%% Error Formatting

-doc """
Format an error reason as a human-readable message.

This is a thin wrapper over `beamtalk_repl_errors:ensure_structured_error/1`
— the single canonical raw-error-tuple dispatch table — plus `beamtalk_error:format/1`.
Previously this function carried its own duplicate dispatch table that had drifted
from `ensure_structured_error/1` (some tuples handled only here, some only there,
each silently falling through to a raw `~p` dump on the other path). The only
cases still handled directly below are the two exception-map shapes that need a
"ClassName: " prefix prepended in front of the formatted message — a JSON-REPL
display concern `ensure_structured_error/1` deliberately doesn't apply, since
its callers want the bare `#beamtalk_error{}` for programmatic use.
""".
-spec format_error_message(term()) -> binary().
format_error_message(#{?BT_CLASS_TAG_KEY := Class, error := Error}) ->
    ClassName = atom_to_binary(Class, utf8),
    iolist_to_binary([ClassName, <<": ">>, beamtalk_error:format(Error)]);
format_error_message({eval_error, _Class, #{?BT_CLASS_TAG_KEY := ExClass, error := Error}}) ->
    ClassName = atom_to_binary(ExClass, utf8),
    iolist_to_binary([ClassName, <<": ">>, beamtalk_error:format(Error)]);
format_error_message(Reason) ->
    Error = beamtalk_repl_errors:ensure_structured_error(Reason),
    beamtalk_error:format(Error).

%%% Internal Helpers

-doc "Format a rejection reason for display in #Future<rejected: ...>.".
-spec format_rejection_reason(term()) -> binary().
format_rejection_reason(#beamtalk_error{} = Error) ->
    beamtalk_error:format(Error);
format_rejection_reason(Reason) ->
    beamtalk_error:chars_to_binary(io_lib:format("~tp", [Reason])).
