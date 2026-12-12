%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_protocol).

%%% **DDD Context:** REPL Session Context

-moduledoc """
REPL message protocol encoder/decoder

Implements the nREPL-inspired message protocol for REPL communication
(op/id/session):

  Request:  {"op": "eval", "id": "msg-001", "session": "s1", "code": "1 + 2"}
  Response: {"id": "msg-001", "session": "s1", "value": "3", "status": ["done"]}

A raw non-JSON line is accepted as an eval expression for robustness
(manual testing via netcat and similar tools); the response uses the
standard protocol shape. The pre-0.5.0 legacy format ("type" field
requests, "type"-keyed responses) has been removed.
""".

-include_lib("beamtalk_runtime/include/beamtalk_sentinel_tags.hrl").

-export([
    decode/1,
    decode_map/1,
    encode_result/3, encode_result/4, encode_result/5, encode_result/6,
    encode_script_exit/4,
    encode_error/3, encode_error/4, encode_error/5, encode_error/6,
    frames_metadata/1,
    encode_status/3,
    encode_out/3,
    encode_need_input/2,
    encode_loaded/3, encode_loaded/4,
    encode_actors/3,
    encode_sessions/3,
    encode_inspect/2, encode_inspect/3,
    encode_docs/2,
    encode_describe/3,
    encode_test_results/2,
    encode_trace_result/5,
    encode_completions/2,
    encode_diagnostics/2,
    encode_codegen/3,
    encode_methods/3,
    encode_inherited_methods/2,
    encode_class_list/2,
    encode_health/3,
    encode_load_project/5,
    %% Per-finding encoder for the `reload-findings` op response,
    %% shared with `beamtalk_ws_handler`'s `reload_check` push frame so the
    %% two wire shapes can never drift apart.
    encode_reload_finding/1,
    %% The one place a warning list becomes JSON (BT-4449), shared with
    %% `beamtalk_repl_json`'s warning-carrying encoders.
    maybe_add_warnings/2,
    undefined_to_null/1,
    get_op/1,
    get_id/1,
    get_session/1,
    get_params/1,
    to_binary/1
]).

%% Exported for white-box tests only (no production caller).
-ifdef(TEST).
-export([base_response/1]).
-endif.

%% Protocol request record
-record(protocol_msg, {
    %% Operation name
    op :: binary(),
    %% Message correlation ID
    id :: binary() | undefined,
    %% Session ID
    session :: binary() | undefined,
    %% Operation-specific parameters
    params :: map()
}).

-type protocol_msg() :: #protocol_msg{}.
-export_type([protocol_msg/0]).

%% A warning a response carries. The compiler port sends structured
%% `#{message, hint?}` maps (BT-4449: the diagnostic's hint kept as its own
%% field); warnings the runtime raises itself (class collisions, ...) are
%% plain message binaries.
-type warning() :: binary() | beamtalk_compiler_port:warning().
-export_type([warning/0]).

%%% Decoding

-doc """
Decode a raw binary message into a protocol message.
Requests must carry an `op` field; a raw non-JSON line is accepted as an
eval expression.
""".
-spec decode(binary()) -> {ok, protocol_msg()} | {error, term()}.
decode(Data) when is_binary(Data) ->
    Trimmed = string:trim(Data),
    case beamtalk_repl_json:parse_json(Trimmed) of
        {ok, Map} when is_map(Map) ->
            decode_map(Map);
        {ok, _NonMap} ->
            {error, {invalid_request, non_object_json}};
        {error, _} ->
            %% Not JSON - treat as raw eval expression
            case Trimmed of
                <<>> ->
                    {error, empty_expression};
                _ ->
                    {ok, #protocol_msg{
                        op = <<"eval">>,
                        id = undefined,
                        session = undefined,
                        params = #{<<"code">> => Trimmed}
                    }}
            end
    end.

-doc "Get the operation name from a protocol message.".
-spec get_op(protocol_msg()) -> binary().
get_op(#protocol_msg{op = Op}) -> Op.

-doc "Get the message correlation ID.".
-spec get_id(protocol_msg()) -> binary() | undefined.
get_id(#protocol_msg{id = Id}) -> Id.

-doc "Get the session identifier.".
-spec get_session(protocol_msg()) -> binary() | undefined.
get_session(#protocol_msg{session = Session}) -> Session.

-doc "Get the operation-specific parameters.".
-spec get_params(protocol_msg()) -> map().
get_params(#protocol_msg{params = Params}) -> Params.

%%% Encoding

-doc "Encode a successful result response.".
-spec encode_result(term(), protocol_msg(), fun((term()) -> term())) -> binary().
encode_result(Value, Msg, TermToJson) ->
    encode_result(Value, Msg, TermToJson, <<>>, []).

-doc "Encode a successful result response with captured stdout.".
-spec encode_result(term(), protocol_msg(), fun((term()) -> term()), binary()) -> binary().
encode_result(Value, Msg, TermToJson, Output) ->
    encode_result(Value, Msg, TermToJson, Output, []).

-doc "Encode a successful result response with captured stdout and warnings.".
-spec encode_result(term(), protocol_msg(), fun((term()) -> term()), binary(), [warning()]) ->
    binary().
encode_result(Value, Msg, TermToJson, Output, Warnings) ->
    encode_result(Value, Msg, TermToJson, Output, Warnings, fun(_) -> undefined end).

-doc """
Encode a successful result response carrying the optional top-level
`value_type` tag (BT-4912).

`ValueType` classifies the raw (pre-`TermToJson`) value as a binary tag such
as `<<"string">>` or `<<"float">>`; clients use it to colour or format the
rendered `value` without guessing from its text. The field is additive and
optional: when `ValueType` returns `undefined` it is omitted, and clients
fall back to inspecting `value`.
""".
-spec encode_result(
    term(),
    protocol_msg(),
    fun((term()) -> term()),
    binary(),
    [warning()],
    fun((term()) -> binary() | undefined)
) -> binary().
encode_result(Value, Msg, TermToJson, Output, Warnings, ValueType) ->
    JsonValue = TermToJson(Value),
    Base = base_response(Msg),
    Full = maybe_add_value_type(
        Base#{<<"value">> => JsonValue, <<"status">> => [<<"done">>]}, ValueType(Value)
    ),
    iolist_to_binary(
        json:encode(maybe_add_warnings(maybe_add_output(Full, Output), Warnings))
    ).

-spec maybe_add_value_type(map(), binary() | undefined) -> map().
maybe_add_value_type(Resp, undefined) -> Resp;
maybe_add_value_type(Resp, Type) when is_binary(Type) -> Resp#{<<"value_type">> => Type}.

-doc """
Encode a connected-session `Program exit:` response(ADR 0099 §3).

A successful `done` response (NOT an error) that additionally carries the POSIX
exit status in a dedicated `exit_code` field, so the connecting client can adopt
it as its own process exit code. `value` is `null` — `Program exit:` does not
return a value. The session shell has already terminated by the time this is
encoded; the shared node stays up.
""".
-spec encode_script_exit(non_neg_integer(), protocol_msg(), binary(), [warning()]) -> binary().
encode_script_exit(Code, Msg, Output, Warnings) ->
    Base = base_response(Msg),
    Full = Base#{
        <<"value">> => null,
        <<"status">> => [<<"done">>],
        <<"exit_code">> => Code
    },
    iolist_to_binary(
        json:encode(maybe_add_warnings(maybe_add_output(Full, Output), Warnings))
    ).

-doc "Encode an error response.".
-spec encode_error(term(), protocol_msg(), fun((term()) -> binary())) -> binary().
encode_error(Reason, Msg, FormatError) ->
    encode_error(Reason, Msg, FormatError, <<>>, []).

-doc "Encode an error response with captured stdout.".
-spec encode_error(term(), protocol_msg(), fun((term()) -> binary()), binary()) -> binary().
encode_error(Reason, Msg, FormatError, Output) ->
    encode_error(Reason, Msg, FormatError, Output, []).

-doc "Encode an error response with captured stdout and warnings.".
-spec encode_error(term(), protocol_msg(), fun((term()) -> binary()), binary(), [warning()]) ->
    binary().
encode_error(Reason, Msg, FormatError, Output, Warnings) ->
    encode_error(Reason, Msg, FormatError, Output, Warnings, #{}).

-doc """
Encode an error response with captured stdout, warnings, and extra metadata fields.
Metadata may include `<<"line">>' and `<<"hint">>' for compile errors.
""".
-spec encode_error(
    term(), protocol_msg(), fun((term()) -> binary()), binary(), [warning()], map()
) -> binary().
encode_error(Reason, Msg, FormatError, Output, Warnings, Metadata) ->
    Message = FormatError(Reason),
    Base = base_response(Msg),
    Full0 = Base#{<<"error">> => Message, <<"status">> => [<<"done">>, <<"error">>]},
    Full = maps:merge(Full0, Metadata),
    iolist_to_binary(
        json:encode(maybe_add_warnings(maybe_add_output(Full, Output), Warnings))
    ).

-doc """
The `frames` metadata for an eval error (ADR 0139, decision 4), taken from the
*raw* reason (`{eval_error, Class, ExObj}`) before `ensure_structured_error/1`
reduces it to a bare `#beamtalk_error{}`, which carries no stacktrace. One
`beamtalk_stack_frame:structured_frame/1` map per frame: display string and raw
MFA together, hidden frames flagged rather than removed. Callers pass the result
as `encode_error` metadata. Errors without a captured stacktrace add nothing.
""".
-spec frames_metadata(term()) -> map().
frames_metadata({eval_error, _Class, ExObj}) when is_map(ExObj) ->
    %% The whole build is protected: a frame that cannot be rendered must cost
    %% the `frames`, never the error response.
    try
        [beamtalk_stack_frame:structured_frame(F) || F <- beamtalk_exception_handler:frames(ExObj)]
    of
        [] -> #{};
        Frames -> #{<<"frames">> => Frames}
    catch
        _:_ -> #{}
    end;
frames_metadata(_Reason) ->
    #{}.

-doc "Encode a status-only response (e.g., for clear, close).".
-spec encode_status(atom(), protocol_msg(), fun((term()) -> term())) -> binary().
encode_status(Status, Msg, TermToJson) ->
    Base = base_response(Msg),
    iolist_to_binary(
        json:encode(Base#{<<"value">> => TermToJson(Status), <<"status">> => [<<"done">>]})
    ).

-doc """
Encode a streaming stdout chunk.
Sent as an intermediate message during eval before the final done message.
""".
-spec encode_out(binary(), protocol_msg(), binary()) -> binary().
encode_out(Chunk, Msg, Stream) ->
    Base = base_response(Msg),
    %% A chunk with invalid UTF-8 (`asStringUnchecked`, a binary write) would make
    %% `json:encode/1` raise and take the connection down (BT-5018).
    iolist_to_binary(json:encode(Base#{Stream => beamtalk_primitive:ensure_utf8(Chunk)})).

-doc """
Encode a need-input status message.
Sent when eval code requests stdin input (e.g. io:get_line).
""".
-spec encode_need_input(binary(), protocol_msg()) -> binary().
encode_need_input(Prompt, Msg) ->
    Base = base_response(Msg),
    iolist_to_binary(
        json:encode(Base#{<<"status">> => [<<"need-input">>], <<"prompt">> => Prompt})
    ).

-doc "Encode a loaded file response.".
-spec encode_loaded([map()], protocol_msg(), fun((term()) -> term())) -> binary().
encode_loaded(Classes, Msg, TermToJson) ->
    encode_loaded(Classes, Msg, TermToJson, []).

-doc """
Encode a loaded file response with warnings.
Warnings are class collision warnings from loading classes that
shadow classes already registered from a different module.
""".
-spec encode_loaded([map()], protocol_msg(), fun((term()) -> term()), [warning()]) -> binary().
encode_loaded(Classes, Msg, _TermToJson, Warnings) ->
    ClassNames = [list_to_binary(maps:get(name, C, "")) || C <- Classes],
    Base = base_response(Msg),
    Full = Base#{<<"classes">> => ClassNames, <<"status">> => [<<"done">>]},
    iolist_to_binary(json:encode(maybe_add_warnings(Full, Warnings))).

-doc "Encode an actors list response.".
-spec encode_actors([map()], protocol_msg(), fun((term()) -> term())) -> binary().
encode_actors(Actors, Msg, _TermToJson) ->
    JsonActors = [
        add_system_flag(
            #{
                <<"pid">> => list_to_binary(pid_to_list(Pid)),
                <<"class">> => atom_to_binary(Class, utf8),
                <<"module">> => atom_to_binary(Module, utf8),
                <<"spawned_at">> => SpawnedAt
            },
            Actor
        )
     || #{pid := Pid, class := Class, module := Module, spawned_at := SpawnedAt} = Actor <- Actors
    ],
    Base = base_response(Msg),
    iolist_to_binary(
        json:encode(Base#{<<"actors">> => JsonActors, <<"status">> => [<<"done">>]})
    ).

%% BT-4960: a runtime-started actor (`TranscriptStream`) carries `"system": true`.
%% The key is absent for a user actor, so their output is unchanged.
-spec add_system_flag(map(), map()) -> map().
add_system_flag(Json, #{system := true}) -> Json#{<<"system">> => true};
add_system_flag(Json, _Actor) -> Json.

-doc "Encode a sessions list response.".
-spec encode_sessions([map()], protocol_msg(), fun((term()) -> term())) -> binary().
encode_sessions(Sessions, Msg, _TermToJson) ->
    JsonSessions = [
        case S of
            #{connections := N} -> #{<<"id">> => maps:get(id, S), <<"connections">> => N};
            _ -> #{<<"id">> => maps:get(id, S)}
        end
     || S <- Sessions
    ],
    Base = base_response(Msg),
    iolist_to_binary(
        json:encode(Base#{<<"sessions">> => JsonSessions, <<"status">> => [<<"done">>]})
    ).

-doc "Encode an actor inspect response with a pre-formatted string.".
-spec encode_inspect(binary(), protocol_msg()) -> binary().
encode_inspect(InspectStr, Msg) ->
    Base = base_response(Msg),
    iolist_to_binary(
        json:encode(Base#{<<"state">> => InspectStr, <<"status">> => [<<"done">>]})
    ).

-doc "Encode an actor inspect response.".
-spec encode_inspect(map(), protocol_msg(), fun((term()) -> term())) -> binary().
encode_inspect(ActorState, Msg, TermToJson) ->
    JsonState = maps:fold(
        fun(K, V, Acc) ->
            Acc#{to_binary(K) => TermToJson(V)}
        end,
        #{},
        ActorState
    ),
    Base = base_response(Msg),
    iolist_to_binary(
        json:encode(Base#{<<"state">> => JsonState, <<"status">> => [<<"done">>]})
    ).

-doc "Encode a documentation response.".
-spec encode_docs(binary(), protocol_msg()) -> binary().
encode_docs(DocText, Msg) ->
    Base = base_response(Msg),
    iolist_to_binary(
        json:encode(Base#{<<"docs">> => DocText, <<"status">> => [<<"done">>]})
    ).

-doc "Encode a describe response with ops, versions, and capabilities.".
-spec encode_describe(map(), map(), protocol_msg()) -> binary().
encode_describe(Ops, Versions, Msg) ->
    Base = base_response(Msg),
    iolist_to_binary(
        json:encode(Base#{
            <<"ops">> => Ops,
            <<"versions">> => Versions,
            %% BT-5933 (W8): what this server offers an `auth` message to opt in to.
            <<"capabilities">> => #{<<"request_jobs">> => true},
            <<"status">> => [<<"done">>]
        })
    ).

-doc """
Encode a test results response.

Uses `["done", "test-error"]` status when any tests failed, `["done"]`
otherwise. The `results` field contains a JSON map with `passed`,
`failed`, `total`, `duration`, and `tests` keys, and a `profile` key (the
`beamtalk_tracing:profile_json/1` document) when the run was profiled
(BT-6061).
""".
-spec encode_test_results(map(), protocol_msg()) -> binary().
encode_test_results(
    #{
        ?BT_CLASS_TAG_KEY := 'TestResult',
        total := Total,
        passed := Passed,
        failed := Failed,
        skipped := Skipped,
        duration := Duration,
        tests := Tests
    } = Result,
    Msg
) ->
    Status =
        case Failed > 0 of
            true -> [<<"done">>, <<"test-error">>];
            false -> [<<"done">>]
        end,
    ResultMap0 = #{
        <<"passed">> => Passed,
        <<"failed">> => Failed,
        <<"skipped">> => Skipped,
        <<"total">> => Total,
        <<"duration">> => Duration,
        <<"tests">> => [encode_test_entry(T) || T <- Tests]
    },
    %% BT-6061: a profiled run carries its report, encoded as everywhere else.
    ResultMap =
        case Result of
            #{profile := Report} ->
                ResultMap0#{<<"profile">> => beamtalk_tracing:profile_json(Report)};
            _ ->
                ResultMap0
        end,
    Base = base_response(Msg),
    iolist_to_binary(json:encode(Base#{<<"status">> => Status, <<"results">> => ResultMap})).

-spec encode_test_entry(map()) -> map().
encode_test_entry(#{name := Name, status := pass} = Entry) ->
    maybe_add_class(
        #{<<"name">> => atom_to_binary(Name, utf8), <<"status">> => <<"pass">>},
        Entry
    );
encode_test_entry(#{name := Name, status := fail, error := Error} = Entry) ->
    ErrorBin =
        case is_binary(Error) of
            true -> Error;
            false -> beamtalk_error:chars_to_binary(io_lib:format("~tp", [Error]))
        end,
    maybe_add_class(
        #{
            <<"name">> => atom_to_binary(Name, utf8),
            <<"status">> => <<"fail">>,
            <<"error">> => ErrorBin
        },
        Entry
    );
encode_test_entry(#{name := Name, status := skip} = Entry) ->
    Base0 = #{
        <<"name">> => atom_to_binary(Name, utf8),
        <<"status">> => <<"skip">>
    },
    Base =
        % elp:fixme W0032 maps:find with complex branch logic
        case maps:find(reason, Entry) of
            {ok, Reason} when is_binary(Reason) ->
                Base0#{<<"reason">> => Reason};
            {ok, Reason} ->
                Base0#{
                    <<"reason">> => beamtalk_error:chars_to_binary(io_lib:format("~tp", [Reason]))
                };
            error ->
                Base0
        end,
    maybe_add_class(Base, Entry);
encode_test_entry(Entry) ->
    %% Fallback for unexpected shapes
    Name = maps:get(name, Entry, unknown),
    maybe_add_class(
        #{<<"name">> => atom_to_binary(Name, utf8), <<"status">> => <<"unknown">>},
        Entry
    ).

-doc "Add class name to encoded test entry if available.".
-spec maybe_add_class(map(), map()) -> map().
maybe_add_class(Encoded, #{class := ClassName}) when is_atom(ClassName) ->
    Encoded#{<<"class">> => atom_to_binary(ClassName, utf8)};
maybe_add_class(Encoded, _Entry) ->
    Encoded.

-doc """
Encode a trace result response.

`Steps' is `[{SourceBin, Value}]' — one entry per top-level statement.
The response includes a `steps' array where each entry has `src' and `value' fields.
""".
-spec encode_trace_result(
    [{binary(), term()}], protocol_msg(), fun((term()) -> term()), binary(), [warning()]
) -> binary().
encode_trace_result(Steps, Msg, TermToJson, Output, Warnings) ->
    JsonSteps = [
        #{<<"src">> => Src, <<"value">> => TermToJson(Val)}
     || {Src, Val} <- Steps
    ],
    Base = base_response(Msg),
    Full = Base#{<<"steps">> => JsonSteps, <<"status">> => [<<"done">>]},
    iolist_to_binary(
        json:encode(maybe_add_warnings(maybe_add_output(Full, Output), Warnings))
    ).

-doc """
Encode a completions response.

The base response with a `completions` array and a `done` status. Used by
the `complete` and `erlang-complete` ops.
""".
-spec encode_completions([binary()], protocol_msg()) -> binary().
encode_completions(Completions, Msg) ->
    Base = base_response(Msg),
    iolist_to_binary(
        json:encode(Base#{
            <<"completions">> => Completions, <<"status">> => [<<"done">>]
        })
    ).

-doc """
Encode a diagnostics response.

Carries the parse-only diagnostics for an editor buffer: a list of maps, each
with `message`, `severity`, `start`, and `end` (byte offsets into the buffer).
`diagnostics` is consumed by the cockpit CodeMirror editors. The cockpit
consumes the `{diagnostics, _}`
TERM directly over distribution (`dispatch/4`); this JSON encoder exists only
for the browser WebSocket transport edge, mirroring `encode_completions/2`.
""".
-spec encode_diagnostics([map()], protocol_msg()) -> binary().
encode_diagnostics(Diagnostics, Msg) ->
    %% Diagnostic maps carry atom keys (message/severity/start/end); project to
    %% the binary-keyed wire shape so the JSON encoder emits stable string keys.
    Wire = [
        #{
            <<"message">> => maps:get(message, D, <<>>),
            <<"severity">> => maps:get(severity, D, <<"error">>),
            <<"start">> => maps:get(start, D, 0),
            <<"end">> => maps:get('end', D, 0)
        }
     || D <- Diagnostics
    ],
    Base = base_response(Msg),
    iolist_to_binary(
        json:encode(Base#{<<"diagnostics">> => Wire, <<"status">> => [<<"done">>]})
    ).

-doc """
Encode one `beamtalk_recheck:finding()` map for the `reload_check` push
frame (`beamtalk_ws_handler:encode_reload_check_event/1`) and the
`reload-findings` op response (`beamtalk_repl_ops_dev:handle_term/4`)
— the one shared wire shape both surfaces rely on, so a client that
reads the initial snapshot via the op and then applies live `reload_check`
pushes never sees the two disagree on shape.
""".
-spec encode_reload_finding(map()) -> map().
encode_reload_finding(Finding) ->
    #{
        <<"owner">> => maps:get(owner, Finding, <<>>),
        <<"changedClass">> => maps:get(changed_class, Finding, <<>>),
        <<"selector">> => maps:get(selector, Finding, <<>>),
        <<"classification">> => atom_to_binary(maps:get(classification, Finding, removal), utf8),
        <<"severity">> => maps:get(severity, Finding, <<"hint">>),
        <<"category">> => undefined_to_null(maps:get(category, Finding, undefined)),
        <<"message">> => maps:get(message, Finding, <<>>),
        <<"note">> => undefined_to_null(maps:get(note, Finding, undefined)),
        <<"sites">> => [encode_reload_site(S) || S <- maps:get(sites, Finding, [])],
        <<"start">> => maps:get(start, Finding, 0),
        <<"end">> => maps:get('end', Finding, 0)
    }.

-doc "Encode one call-site reference (`#{method, line}`) for a reload finding.".
-spec encode_reload_site(map()) -> map().
encode_reload_site(Site) ->
    #{
        <<"method">> => maps:get(method, Site, <<>>),
        <<"line">> => maps:get(line, Site, 0)
    }.

-doc """
Map the Erlang "missing value" idiom `undefined` (used by `beamtalk_recheck`'s
optional finding fields — `category`, `note`, `cap_note` — none of which are
Beamtalk-side `nil`) to JSON `null`.
""".
-spec undefined_to_null(term()) -> term().
undefined_to_null(undefined) -> null;
undefined_to_null(Value) -> Value.

-doc """
Encode a show-codegen response.

Carries the generated Core Erlang source and any compiler warnings for the
`show-codegen` op.
""".
-spec encode_codegen(binary(), [warning()], protocol_msg()) -> binary().
encode_codegen(CoreErlang, Warnings, Msg) ->
    Base = base_response(Msg),
    Result = Base#{<<"core_erlang">> => CoreErlang, <<"status">> => [<<"done">>]},
    iolist_to_binary(json:encode(maybe_add_warnings(Result, Warnings))).

-doc """
Encode a methods response.

`Methods` and `StateVars` are both lists of descriptor maps for the `methods`
op — `StateVars` entries carry `name` and `line` (`line` is `null`
when the class predates line tracking or was built via `ClassBuilder`).
""".
-spec encode_methods([map()], [map()], protocol_msg()) -> binary().
encode_methods(Methods, StateVars, Msg) ->
    Base = base_response(Msg),
    iolist_to_binary(
        json:encode(Base#{
            <<"methods">> => Methods,
            <<"state_vars">> => StateVars,
            <<"status">> => [<<"done">>]
        })
    ).

-doc """
Encode an inherited-methods response.

`Methods` is the list of inherited method descriptors (each carrying a
`defining_class`) for the sidebar's lazily-fetched "Inherited" tree groups.
""".
-spec encode_inherited_methods([map()], protocol_msg()) -> binary().
encode_inherited_methods(Methods, Msg) ->
    Base = base_response(Msg),
    iolist_to_binary(
        json:encode(Base#{
            <<"methods">> => Methods,
            <<"status">> => [<<"done">>]
        })
    ).

-doc """
Encode a list-classes response.

`ClassList` is the sorted list of class-info maps for the `list-classes` op.
""".
-spec encode_class_list([map()], protocol_msg()) -> binary().
encode_class_list(ClassList, Msg) ->
    Base = base_response(Msg),
    iolist_to_binary(
        json:encode(Base#{<<"class_list">> => ClassList, <<"status">> => [<<"done">>]})
    ).

-doc """
Encode a health response.

Carries the workspace identifier and the connection nonce for the `health` op.
""".
-spec encode_health(binary(), binary(), protocol_msg()) -> binary().
encode_health(WorkspaceId, Nonce, Msg) ->
    Base = base_response(Msg),
    iolist_to_binary(
        json:encode(Base#{
            <<"workspace_id">> => WorkspaceId,
            <<"nonce">> => Nonce,
            <<"status">> => [<<"done">>]
        })
    ).

-doc """
Encode a load-project response.

`Classes` is the list of loaded class-name binaries, `Errors` the combined
per-file and dependency-activation error maps, `Summary` the human-readable
reload summary, and `Warnings` any class-collision warnings.
""".
-spec encode_load_project([binary()], [map()], binary(), [warning()], protocol_msg()) -> binary().
encode_load_project(Classes, Errors, Summary, Warnings, Msg) ->
    Base = base_response(Msg),
    Response = Base#{
        <<"status">> => [<<"done">>],
        <<"classes">> => Classes,
        <<"errors">> => Errors,
        <<"summary">> => Summary
    },
    iolist_to_binary(json:encode(maybe_add_warnings(Response, Warnings))).

%%% Utilities

%% Delegates to the canonical `beamtalk_text:to_binary/1` — kept as a
%% local re-export since it is part of this module's public API and used
%% across the workspace app.
-doc "Normalise an atom, binary, list, or arbitrary term to a binary.".
-spec to_binary(term()) -> binary().
to_binary(Name) ->
    beamtalk_text:to_binary(Name).

%%% Internal functions

-doc "Decode a parsed JSON map into a protocol message.".
-spec decode_map(map()) -> {ok, protocol_msg()} | {error, term()}.
decode_map(#{<<"op">> := Op} = Map) ->
    {ok, #protocol_msg{
        op = Op,
        id = maps:get(<<"id">>, Map, undefined),
        session = maps:get(<<"session">>, Map, undefined),
        params = maps:without([<<"op">>, <<"id">>, <<"session">>], Map)
    }};
decode_map(_) ->
    {error, {invalid_request, missing_op}}.

-doc "Build base response map with id and session fields.".
-spec base_response(protocol_msg()) -> map().
base_response(#protocol_msg{id = Id, session = Session}) ->
    M0 = #{},
    M1 =
        case Id of
            undefined -> M0;
            _ -> M0#{<<"id">> => Id}
        end,
    case Session of
        undefined -> M1;
        _ -> M1#{<<"session">> => Session}
    end.

-doc "Add output field to response map only when non-empty.".
-spec maybe_add_output(map(), binary()) -> map().
maybe_add_output(Map, <<>>) ->
    Map;
maybe_add_output(Map, Output) when is_binary(Output) ->
    Map#{<<"output">> => Output}.

-doc """
Add the warning fields to a response map, only when there are warnings.

`warnings` is always the list of message strings, so a client that only
reads messages keeps working. When any warning carries a hint (BT-4449),
`warning_details` is added too: one `{"message", "hint"?}` object per
warning, in the same order as `warnings`. Hint *rendering* is each client's
job; this only carries the field.
""".
-spec maybe_add_warnings(map(), [warning()]) -> map().
maybe_add_warnings(Map, []) ->
    Map;
maybe_add_warnings(Map, Warnings) ->
    WithMessages = Map#{<<"warnings">> => [warning_message(W) || W <- Warnings]},
    case lists:any(fun warning_has_hint/1, Warnings) of
        true -> WithMessages#{<<"warning_details">> => [warning_detail(W) || W <- Warnings]};
        false -> WithMessages
    end.

-spec warning_message(warning()) -> binary().
warning_message(#{message := Message}) -> Message;
warning_message(Message) when is_binary(Message) -> Message.

-spec warning_has_hint(warning()) -> boolean().
warning_has_hint(#{hint := _}) -> true;
warning_has_hint(_) -> false.

-spec warning_detail(warning()) -> map().
warning_detail(#{message := Message, hint := Hint}) ->
    #{<<"message">> => Message, <<"hint">> => Hint};
warning_detail(W) ->
    #{<<"message">> => warning_message(W)}.
