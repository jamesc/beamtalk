%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_compiler_port).

%%% **DDD Context:** Compilation (Anti-Corruption Layer)

-moduledoc """
OTP Port interface to the Rust compiler binary (ADR 0022, Phase 0).

Spawns `beamtalk-compiler-port` as an OTP port with `{packet, 4}' framing
and ETF-encoded requests/responses.

Phase 0 is a wire check — no supervisor, no backend dispatch. Manual
verification that BEAM can invoke the Rust compiler via a port.
""".

-export([
    reply_atoms/0,
    unexpected_port_response/2,
    unexpected_diag_response/2,
    open/0, open/1,
    start/0,
    compile_expression/4, compile_expression/5,
    compile_expression_trace/4, compile_expression_trace/5,
    resolve_completion_type/3,
    find_all_sends_in_source/2,
    find_names_in_source/2,
    statement_texts/2,
    input_finished/2,
    find_field_readers_in_source/3,
    find_field_writers_in_source/3,
    find_ffi_sites_in_source/5,
    find_announce_sites_in_source/2,
    resolve_method_span/5,
    resolve_class_span/3,
    is_method_of_source/6,
    class_definition_source/3,
    resolve_method_insertion/3,
    parse_errors/2,
    format_source/4,
    categorize_methods/3,
    leading_class_definition/2,
    replace_class_definition/4,
    reindent_method_source/3,
    reindent_method_source/4,
    reshape_method_source/4,
    complete_method_source/4,
    find_selector_send_spans/5,
    find_class_reference_spans/3,
    find_declaration_uses/5,
    find_uses_outside_classes/3,
    find_definition_selector_spans/6,
    build_class_module_index_in_source/4,
    module_name_for_path/4,
    outline_source/2,
    scan_source_dependencies/2,
    project_alias_declarations/2,
    check_min_beamtalk/2,
    dependency_state/2,
    unaffected_files/3,
    batch_interfaces/3,
    batch_known/2,
    cli_binary/0,
    close/1,
    port_roundtrip/6,
    add_compile_options/2
]).

-export_type([source_outline/0]).
-export_type([class_replacement/0, class_hierarchy/0]).

-ifdef(TEST).
-export([
    start/1,
    handle_response/1,
    handle_complete_method_response/1,
    find_compiler_binary/0,
    find_project_root/0,
    to_binary/1
]).
-endif.

-include_lib("kernel/include/logger.hrl").

%% Default per-request budget for a port round trip.
-define(PORT_TIMEOUT_MS, 30000).
%% The classes of a request: themselves, themselves with a number under which the port is to keep
%% them, or the number of those it was last given to keep.
-type class_hierarchy() ::
    #{atom() => map()}
    | {keep, pos_integer(), #{atom() => map()}}
    | {kept, pos_integer()}.

%% The compiler binary, and the variable that names another one.
-define(COMPILER_BIN, "beamtalk-compiler-port").
-define(COMPILER_BIN_ENV, "BEAMTALK_COMPILER_PORT_BIN").
%% Completion lookups run on the REPL keystroke path, so they get a shorter
%% budget — latency budget per ADR 0045.
-define(COMPLETION_TIMEOUT_MS, 5000).
%% Re-indenting a single method body is a small, bounded request.
-define(REINDENT_TIMEOUT_MS, 5000).

%% A compiler warning as the port sends it (BT-4449): the diagnostic's
%% message, plus its hint as a separate field when it has one. Never folded
%% into one string here — each REPL surface renders the hint itself. A file
%% compile's warning has its `line` too, and `file` when that is the line of
%% another file: a protocol's, for a method the class has from it. `subject' says
%% what the warning is about, as a diagnostic's `subject' does.
-type warning() :: #{
    message := binary(),
    hint => binary(),
    line => pos_integer(),
    file => binary(),
    subject => #{kind := atom(), atom() => binary() | [binary()]}
}.
-type expression_info() :: #{
    assigned_var := binary() | none,
    step_assignments := [binary() | none],
    step_classes := [binary() | none]
}.
%% What `compile_expression/4,5' and `compile_expression_trace/4,5' answer:
%% one shape for both commands (BT-5790).
-type expression_result() ::
    {ok, binary(), [warning()], expression_info()}
    | {ok, class_definition, map()}
    | {ok, method_definition, map()}
    | {ok, protocol_definition, map()}
    | {ok, type_alias_definition, map()}
    | {error, [map()]}.
-export_type([warning/0, expression_info/0, expression_result/0, source_scan/0]).

-type transport_failure() :: malformed | exited | timeout | unavailable.
-type shape() :: diag | port | unknown | fun((transport_failure()) -> term()).

%%% ----------------------------------------------------------------------
%%% Shared port transport
%%% ----------------------------------------------------------------------

-doc """
Send `Request' to the compiler port and decode the reply.

Owns the whole transport: ETF-encode, `port_command', receive, safe decode,
timeout, closing the port on timeout (so a late response cannot poison the
next request) and logging. `Tag' names the command in log messages.
`HandleFun' maps the decoded response to the command's result. `Shape' picks
how transport failures are reported to the caller:

* `diag'    — `{error, [#{message => Msg}]}'
* `port'    — `{error, port_error, Msg}'
* `unknown' — `{error, type_unknown}'
* a fun   — called with the failure kind (`malformed | exited | timeout |
  unavailable') to build a bespoke result
""".
-spec port_roundtrip(port(), map(), term(), timeout(), fun((term()) -> term()), shape()) -> term().
port_roundtrip(Port, Request, Tag, TimeoutMs, HandleFun, Shape) ->
    try port_command(Port, term_to_binary(Request)) of
        true ->
            receive
                {Port, {data, ResponseBin}} ->
                    try binary_to_term(ResponseBin, [safe]) of
                        Response -> HandleFun(Response)
                    catch
                        error:badarg:Stack ->
                            ?LOG_ERROR("Compiler port decode error", #{
                                domain => [beamtalk, runtime],
                                command => Tag,
                                port => Port,
                                response_size => byte_size(ResponseBin),
                                stacktrace => Stack
                            }),
                            transport_error(Shape, malformed)
                    end;
                {Port, {exit_status, Status}} ->
                    ?LOG_ERROR("Compiler port exited", #{
                        domain => [beamtalk, runtime], command => Tag, status => Status
                    }),
                    transport_error(Shape, exited)
            after TimeoutMs ->
                ?LOG_ERROR("Compiler port timeout", #{
                    domain => [beamtalk, runtime], command => Tag, port => Port
                }),
                %% Close the port so any late response cannot poison the next request.
                close(Port),
                transport_error(Shape, timeout)
            end
    catch
        error:badarg:Stack ->
            ?LOG_ERROR("Compiler port not available", #{
                domain => [beamtalk, runtime], command => Tag, port => Port, stacktrace => Stack
            }),
            transport_error(Shape, unavailable)
    end.

-spec transport_error(shape(), transport_failure()) -> term().
transport_error(Fun, Failure) when is_function(Fun, 1) -> Fun(Failure);
transport_error(diag, Failure) -> {error, [#{message => transport_message(Failure)}]};
transport_error(port, Failure) -> {error, port_error, transport_message(Failure)};
transport_error(unknown, _Failure) -> {error, type_unknown}.

-spec transport_message(transport_failure()) -> binary().
transport_message(malformed) -> <<"Compiler port response is malformed">>;
transport_message(exited) -> <<"Compiler port exited unexpectedly">>;
transport_message(timeout) -> <<"Compiler port timed out">>;
transport_message(unavailable) -> <<"Compiler port is not available">>.

-doc """
Shared `#{status := error, reason := R}' tail for `{error, Reason, Message}'
handlers: the message defaults to the reason's name.
""".
-spec reason_error(#{status := error, reason := atom(), _ => _}) -> {error, atom(), binary()}.
reason_error(#{status := error, reason := Reason} = Resp) ->
    {error, Reason, maps:get(message, Resp, atom_to_binary(Reason, utf8))}.

-doc "Shared \"Unexpected response\" tail for `{error, port_error, Message}' handlers.".
-spec unexpected_port_response(term(), term()) -> {error, port_error, binary()}.
unexpected_port_response(Fmt, Other) ->
    log_unexpected(Fmt, Other),
    {error, port_error, <<"Unexpected compiler response">>}.

-doc "Shared \"Unexpected response\" tail for `{error, [Diagnostic]}' handlers.".
-spec unexpected_diag_response(term(), term()) -> {error, [map()]}.
unexpected_diag_response(Fmt, Other) ->
    log_unexpected(Fmt, Other),
    {error, [#{message => <<"Unexpected compiler response">>}]}.

log_unexpected({Fmt, Args}, Other) ->
    ?LOG_ERROR(Fmt, Args, #{domain => [beamtalk, runtime], response => summarize_response(Other)});
log_unexpected(Fmt, Other) ->
    ?LOG_ERROR(Fmt, #{domain => [beamtalk, runtime], response => summarize_response(Other)}).

%% A bounded description of an unexpected port response (BT-5046): the decoded
%% response can be a large map (a whole compile result), so log its shape — keys
%% and size — never its contents.
-spec summarize_response(term()) -> map().
summarize_response(Resp) when is_map(Resp) ->
    #{type => map, size => map_size(Resp), keys => lists:sort(maps:keys(Resp))};
summarize_response(Resp) when is_list(Resp) ->
    #{type => list, length => length(Resp)};
summarize_response(Resp) when is_binary(Resp) ->
    #{type => binary, size => byte_size(Resp)};
summarize_response(Resp) when is_tuple(Resp) ->
    #{type => tuple, size => tuple_size(Resp)};
summarize_response(Resp) ->
    #{type => term, value => Resp}.

-doc """
Open a port to the compiler binary.
Finds the binary relative to the project root or via PATH.
""".
-spec open() -> port().
open() ->
    open(find_compiler_binary()).

-doc """
Open a port and wait until the compiler answers, so a binary that is missing,
can't be run or ends at once is noticed here and not at the first compile
(BT-6928). `{error, Text}' says which binary was tried and what is wrong with it.
The caller must trap exits.
""".
-spec start() -> {ok, port()} | {error, binary()}.
start() ->
    case find_binary(?COMPILER_BIN_ENV, ?COMPILER_BIN) of
        {ok, Path} -> start(Path);
        error -> {error, not_found_text()}
    end.

-spec start(file:filename()) -> {ok, port()} | {error, binary()}.
start(Path) ->
    try open(Path) of
        Port ->
            case probe(Port) of
                ok ->
                    {ok, Port};
                {error, What} ->
                    close(Port),
                    {error, start_error_text(Path, What)}
            end
    catch
        error:Reason ->
            {error, start_error_text(Path, ["can't be run: ", file:format_error(Reason)])}
    end.

%% Not `port_roundtrip/6': a program that ends without reading its input makes the
%% write fail, which arrives as an `EXIT' of the port and not as an exit status.
-spec probe(port()) -> ok | {error, iodata()}.
probe(Port) ->
    _ =
        try
            port_command(Port, term_to_binary(#{command => version}))
        catch
            %% Already closed: its exit status is in the mailbox.
            error:badarg -> closed
        end,
    receive
        {Port, {data, Reply}} ->
            try binary_to_term(Reply, [safe]) of
                #{status := ok} -> ok;
                _ -> {error, "is not a Beamtalk compiler"}
            catch
                error:badarg -> {error, "is not a Beamtalk compiler"}
            end;
        {Port, {exit_status, Status}} ->
            {error, io_lib:format("ended at once with status ~b", [Status])};
        {'EXIT', Port, _} ->
            {error, "ended at once"}
    after ?PORT_TIMEOUT_MS ->
        {error, io_lib:format("did not answer within ~b s", [?PORT_TIMEOUT_MS div 1000])}
    end.

-spec start_error_text(file:filename(), iodata()) -> binary().
start_error_text(Path, What) ->
    unicode:characters_to_binary(["The compiler '", Path, "' ", What, "."]).

-spec not_found_text() -> binary().
not_found_text() ->
    Tried = [["'", Path, "', "] || Path <- candidates(?COMPILER_BIN_ENV, ?COMPILER_BIN)],
    unicode:characters_to_binary([
        "The compiler '", ?COMPILER_BIN, "' was not found. Tried: ", Tried, "PATH."
    ]).

-doc "Open a port to the compiler binary at the given path.".
-spec open(file:filename_all()) -> port().
open(BinaryPath) ->
    ?LOG_INFO("Opening compiler port", #{domain => [beamtalk, runtime], binary => BinaryPath}),
    open_port({spawn_executable, BinaryPath}, [
        {packet, 4},
        binary,
        exit_status,
        use_stdio
    ]).

-doc """
Compile a REPL expression through the port.

Sends an ETF-encoded request and receives an ETF-encoded response.
Returns `{ok, CoreErlang, Warnings, ExprInfo}' on success,
`{ok, class_definition, ClassInfo}' for inline class definitions,
`{ok, method_definition, MethodInfo}' for standalone method definitions,
`{ok, protocol_definition, ProtocolInfo}' for protocol definitions,
or `{error, Diagnostics}' on failure, where each diagnostic is a map with
`message', `line' (1-based), and optionally `hint'.
""".
-spec compile_expression(port(), binary(), binary(), [binary()]) ->
    expression_result().
compile_expression(Port, Source, ModuleName, KnownVars) ->
    compile_expression(Port, Source, ModuleName, KnownVars, #{}).

-doc """
Compile a REPL expression with optional compilation options.

Options:
  class_superclass_index => #{binary() => binary()} — cross-file superclass info
  class_module_index => #{binary() => binary()} — cross-directory module name mapping
  known_type_aliases => [binary()] — ADR 0108 Phase 8: reparseable
    `type Name = <expansion>` lines for aliases declared in earlier turns of
    this REPL session, so `::` annotations in the current turn resolve them

When provided, these indexes are forwarded to the compiler port so that
inline class definitions correctly resolve inherited types and module names
from already-loaded files.
""".
-spec compile_expression(port(), binary(), binary(), [binary()], map()) ->
    expression_result().
compile_expression(Port, Source, ModuleName, KnownVars, Options) ->
    expression_roundtrip(compile_expression, Port, Source, ModuleName, KnownVars, Options).

%% The one request builder behind `compile_expression/5' and
%% `compile_expression_trace/5' (BT-5790): both commands send the same fields,
%% so a traced compile sees the same aliases, indexes and module-name override
%% as a plain one and answers definitions the same way.
expression_roundtrip(Command, Port, Source, ModuleName, KnownVars, Options) ->
    Request0 = #{
        command => Command,
        source => Source,
        module => ModuleName,
        known_vars => KnownVars
    },
    %% Forward module_name override for inline class definitions
    %% so package-mode produces consistent module names across all paths.
    Request =
        case maps:get(module_name, Options, undefined) of
            undefined ->
                add_compile_options(Request0, Options);
            ModuleNameOverride ->
                (add_compile_options(Request0, Options))#{module_name => ModuleNameOverride}
        end,
    port_roundtrip(
        Port, Request, Command, ?PORT_TIMEOUT_MS, fun handle_response/1, diag
    ).

%% Forward the optional compile-time context shared by `compile_expression/5',
%% `compile_expression_trace/5' and the server's file/method compiles. Each field rides along only when
%% non-empty, keeping the protocol backward-compatible with older port
%% binaries:
%%   class_superclass_index / class_module_index — cross-file inheritance and
%%     cross-directory module names;
%%   class_hierarchy (ADR 0050 Phase 4) / protocol_registry — the ambient
%%     caches (see `beamtalk_compiler_server:inject_ambient/3');
%%   protocol_sources (ADR 0127 §10a) — the text, the `.bt` path and the dependency of
%%     each protocol, for the `uses:` of a class in another file;
%%   project_root (BT-6925) — the project the workspace runs, whose Erlang modules
%%     every compile may call, and whose dependencies' order decides between
%%     protocols of one name (BT-6949);
%%   known_type_aliases (ADR 0108 Phase 8) — aliases declared in earlier turns.
%% `constructor_check' (ADR 0167 §4) comes from the application environment, not from
%% `Options': a development workspace sets it for all its compiles
%% (`beamtalk_workspace_sup:init/1').
-spec add_compile_options(map(), map()) -> map().
add_compile_options(Request0, Options) ->
    Request =
        case application:get_env(beamtalk_compiler, constructor_check, false) of
            true -> Request0#{constructor_check => true};
            false -> Request0
        end,
    lists:foldl(
        fun({Key, Empty}, Acc) ->
            case maps:get(Key, Options, Empty) of
                Empty -> Acc;
                Value -> Acc#{Key => Value}
            end
        end,
        Request,
        [
            {class_superclass_index, #{}},
            {class_module_index, #{}},
            {class_hierarchy, #{}},
            {protocol_registry, #{}},
            {protocol_sources, []},
            {project_root, undefined},
            {known_type_aliases, []}
        ]
    ).

-doc """
Compile a REPL expression in trace mode.

Same request format and options as `compile_expression/5' but sends the
`compile_expression_trace' command. Definitions answer exactly as for
`compile_expression/5'; a plain expression's Core Erlang module `eval/1'
returns `{[{<<"src0">>, Val0}, ...], FinalState}' instead of
`{Result, FinalState}'.
""".
-spec compile_expression_trace(port(), binary(), binary(), [binary()]) ->
    expression_result().
compile_expression_trace(Port, Source, ModuleName, KnownVars) ->
    compile_expression_trace(Port, Source, ModuleName, KnownVars, #{}).

-doc "Compile in trace mode with optional compilation options.".
-spec compile_expression_trace(port(), binary(), binary(), [binary()], map()) ->
    expression_result().
compile_expression_trace(Port, Source, ModuleName, KnownVars, Options) ->
    expression_roundtrip(compile_expression_trace, Port, Source, ModuleName, KnownVars, Options).

-doc """
Resolve the type of an expression for REPL completion fallback.

Sends an ETF-encoded `resolve_completion_type' request and returns
`{ok, ClassName}' when the type is statically known, or
`{error, type_unknown}' when the type cannot be determined.

`ClassHierarchy' are the accumulated classes of `beamtalk_compiler_server'
(ADR 0050 Phase 4).
""".
-spec resolve_completion_type(port(), binary(), class_hierarchy()) ->
    {ok, atom()} | {error, type_unknown}.
resolve_completion_type(Port, Expression, ClassHierarchy) ->
    Request0 = #{
        command => resolve_completion_type,
        expression => Expression
    },
    Request =
        case ClassHierarchy of
            None when None =:= #{} -> Request0;
            _ -> Request0#{class_hierarchy => ClassHierarchy}
        end,
    port_roundtrip(
        Port,
        Request,
        completion_type,
        ?COMPLETION_TIMEOUT_MS,
        fun handle_resolve_response/1,
        unknown
    ).

-doc """
Find every message send within a single method's source.

Returns EVERY send. Sends an ETF-encoded
`find_all_sends_in_source' request and returns `{ok, [Send]}' on success or
`{error, [Diagnostic]}' on failure. Each `Send' is a map
`#{selector := binary(), line := pos_integer(), recv := self | self_after | super | erlang_ffi | other}'.

Used by `SelectorAudit unimplementedSelectors' via `beamtalk_interface' to
compute `allSentSelectors − allDefinedSelectors' (the classic typo-finder).
""".
-spec find_all_sends_in_source(port(), binary()) ->
    {ok, [map()]} | {error, [map()]}.
find_all_sends_in_source(Port, Source) when is_binary(Source) ->
    Request = #{
        command => find_all_sends_in_source,
        source => Source
    },
    port_roundtrip(
        Port, Request, all_sends, ?PORT_TIMEOUT_MS, fun handle_all_sends_response/1, diag
    );
find_all_sends_in_source(_Port, _Source) ->
    {error, [
        #{
            message =>
                <<"find_all_sends_in_source: source must be a binary">>
        }
    ]}.

-doc """
Find every place in a single method's source that names a class or a sent
selector.

Returns `{ok, [Name]}' in source order and without overlap, or
`{error, [Diagnostic]}'. Each `Name' is a map `#{from := non_neg_integer(),
to := pos_integer(), kind := class | selector, name := binary()}': `from' and
`to' are 0-based byte offsets (`to' exclusive), and each part of a keyword send
carries the whole selector. Calls into Erlang are left out.
""".
-spec find_names_in_source(port(), binary()) ->
    {ok, [map()]} | {error, [map()]}.
find_names_in_source(Port, Source) when is_binary(Source) ->
    Request = #{
        command => find_names_in_source,
        source => Source
    },
    port_roundtrip(
        Port, Request, names, ?PORT_TIMEOUT_MS, fun handle_names_response/1, diag
    );
find_names_in_source(_Port, _Source) ->
    {error, [
        #{
            message =>
                <<"find_names_in_source: source must be a binary">>
        }
    ]}.

-doc """
The statements of a text typed to be run, in order: evaluating them one after the
other in one session does what evaluating the text does.

A text that does not parse is one part, and so is a class definition. Returns
`{ok, [Text]}', never empty, or `{error, [Diagnostic]}'.
""".
-spec statement_texts(port(), binary()) -> {ok, [binary()]} | {error, [map()]}.
statement_texts(Port, Source) when is_binary(Source) ->
    port_roundtrip(
        Port,
        #{command => statement_texts, source => Source},
        statement_texts,
        ?PORT_TIMEOUT_MS,
        fun handle_statements_response/1,
        diag
    );
statement_texts(_Port, _Source) ->
    {error, [#{message => <<"statement_texts: source must be a binary">>}]}.

-doc """
Whether a text typed to be run needs no further line: it is complete, or ends in
the blank line that submits a definition. Returns `{ok, Finished}' or
`{error, [Diagnostic]}'.
""".
-spec input_finished(port(), binary()) -> {ok, boolean()} | {error, [map()]}.
input_finished(Port, Source) when is_binary(Source) ->
    port_roundtrip(
        Port,
        #{command => input_finished, source => Source},
        input_finished,
        ?PORT_TIMEOUT_MS,
        fun handle_input_finished_response/1,
        diag
    );
input_finished(_Port, _Source) ->
    {error, [#{message => <<"input_finished: source must be a binary">>}]}.

-doc """
Find every `announce:' emission within a single method's source.

Backs `SystemNavigation announcementsSentBy:' — the static dual of
`AnnouncementNavigation'. Sends an ETF-encoded `find_announce_sites_in_source'
request and returns `{ok, [Site]}' on success or `{error, [Diagnostic]}' on
failure. Each `Site' is a map `#{selector := binary(), line := pos_integer(),
announcement_class := binary()}', where `announcement_class' is the
syntactically-resolved announcement class name (empty binary `<<>>' when the
event argument is unresolvable). The maps are passed through unchanged.
""".
-spec find_announce_sites_in_source(port(), binary()) ->
    {ok, [map()]} | {error, [map()]}.
find_announce_sites_in_source(Port, Source) when is_binary(Source) ->
    Request = #{
        command => find_announce_sites_in_source,
        source => Source
    },
    port_roundtrip(
        Port, Request, announce_sites, ?PORT_TIMEOUT_MS, fun handle_announce_sites_response/1, diag
    );
find_announce_sites_in_source(_Port, _Source) ->
    {error, [
        #{
            message =>
                <<"find_announce_sites_in_source: source must be a binary">>
        }
    ]}.

-doc """
Find reads of an field in a single method's source.

Sends an ETF-encoded `find_field_readers_in_source' request and returns
`{ok, [Line]}' on success or `{error, [Diagnostic]}' on failure. Each line is
a 1-based line number relative to `Source' where the named slot is read
(`self.x' outside an assignment target).

Used by `SystemNavigation fieldReadersOf:in:' via `beamtalk_interface' to
power System Browser-style "which methods read this slot?" navigation.
""".
-spec find_field_readers_in_source(port(), binary(), atom() | binary()) ->
    {ok, [pos_integer()]} | {error, [map()]}.
find_field_readers_in_source(Port, Source, Field) ->
    field_access_query(Port, find_field_readers_in_source, Source, Field, <<"field readers">>).

-doc """
Find writes of an field in a single method's source.

Sends an ETF-encoded `find_field_writers_in_source' request and returns
`{ok, [Line]}' on success or `{error, [Diagnostic]}' on failure. Each line is
a 1-based line number relative to `Source' where the named slot is written
(`self.x := ...', the assignment target).

Used by `SystemNavigation fieldWritersOf:in:' via `beamtalk_interface' to
power System Browser-style "which methods write this slot?" navigation.
""".
-spec find_field_writers_in_source(port(), binary(), atom() | binary()) ->
    {ok, [pos_integer()]} | {error, [map()]}.
find_field_writers_in_source(Port, Source, Field) ->
    field_access_query(Port, find_field_writers_in_source, Source, Field, <<"field writers">>).

-doc """
Shared driver for the field reader/writer queries.

Both queries take a `Source' binary and an field name and return a
list of 1-based line numbers, so they share the request/response plumbing.
`Command' selects the port command atom; `Label' is used only in log messages.
""".
-spec field_access_query(port(), atom(), binary(), atom() | binary(), binary()) ->
    {ok, [pos_integer()]} | {error, [map()]}.
field_access_query(Port, Command, Source, Field, Label) when
    is_atom(Field) orelse is_binary(Field)
->
    IVarBin =
        case Field of
            A when is_atom(A) -> atom_to_binary(A, utf8);
            B when is_binary(B) -> B
        end,
    Request = #{
        command => Command,
        source => Source,
        field => IVarBin
    },
    port_roundtrip(
        Port,
        Request,
        Label,
        ?PORT_TIMEOUT_MS,
        fun(Response) -> handle_field_response(Response, Label) end,
        diag
    );
field_access_query(_Port, Command, _Source, _IVar, _Label) ->
    {error, [
        #{
            message =>
                iolist_to_binary([
                    atom_to_binary(Command, utf8),
                    <<": field name must be an atom or binary">>
                ])
        }
    ]}.

-doc """
Find Erlang FFI call sites in a single method's source.

Sends an ETF-encoded `find_ffi_sites_in_source' request and returns
`{ok, [Line]}' on success or `{error, [Diagnostic]}' on failure. Each line is
a 1-based line number relative to `Source' where the named Erlang function
(`Module':`Function', optionally constrained to `Arity') is invoked through the
`Erlang' FFI bridge. `Arity' is either a non-negative integer (match only that
argument count) or the atom `any' (match any arity).

Used by `SystemNavigation ffiSitesFor:' via `beamtalk_interface' to power
System Browser-style "who calls this Erlang function?" navigation.
""".
-spec find_ffi_sites_in_source(
    port(), binary(), atom() | binary(), atom() | binary(), non_neg_integer() | any
) ->
    {ok, [pos_integer()]} | {error, [map()]}.
find_ffi_sites_in_source(Port, Source, Module, Function, Arity) when
    is_binary(Source),
    (is_atom(Module) orelse is_binary(Module)),
    (is_atom(Function) orelse is_binary(Function)),
    (Arity =:= any orelse (is_integer(Arity) andalso Arity >= 0))
->
    ModuleBin = to_binary(Module),
    FunctionBin = to_binary(Function),
    BaseRequest = #{
        command => find_ffi_sites_in_source,
        source => Source,
        module => ModuleBin,
        function => FunctionBin
    },
    %% `any' means "match any arity" — omit the field entirely so the Rust side
    %% sees it as absent. A non-negative integer constrains the match.
    Request =
        case Arity of
            any -> BaseRequest;
            N when is_integer(N), N >= 0 -> BaseRequest#{arity => N}
        end,
    port_roundtrip(
        Port, Request, ffi_sites, ?PORT_TIMEOUT_MS, fun handle_ffi_sites_response/1, diag
    );
find_ffi_sites_in_source(_Port, _Source, _Module, _Function, _Arity) ->
    {error, [
        #{
            message =>
                <<
                    "find_ffi_sites_in_source: source must be a binary, "
                    "module/function must be atoms or binaries, and arity "
                    "must be any or a non-negative integer"
                >>
        }
    ]}.

-doc """
Resolve the byte span of a method definition in `Source' (ADR 0082 Phase 1).

Given the current on-disk source of a `.bt' file and a target
`(ClassName, Selector, Side)', returns the exact byte span of that method's
definition plus the bytes currently occupying it (`prev_source'). The
live-patch install hook uses both to record a flushable ChangeEntry:
`span'/`prev_source' let a later `Workspace flush' splice the patched body back
into the file by byte-span replacement, and let restart detect disk drift.

`Side' is `instance' or `class'. Returns
`{ok, #{start := S, end := E}, PrevSource}' on success. Resolution failures
(class not found, selector not found, ambiguous) come back as
`{error, Reason, Message}' with `Reason' an atom — the hook downgrades to a
memory-only patch rather than failing the install. Transport failures (port
down, timeout) return `{error, port_error, Message}'.
""".
-spec resolve_method_span(port(), binary(), atom() | binary(), atom() | binary(), instance | class) ->
    {ok, #{start := non_neg_integer(), 'end' := non_neg_integer()}, binary()}
    | {error, atom(), binary()}.
resolve_method_span(Port, Source, ClassName, Selector, Side) when
    is_binary(Source),
    (is_atom(ClassName) orelse is_binary(ClassName)),
    (is_atom(Selector) orelse is_binary(Selector)),
    (Side =:= instance orelse Side =:= class)
->
    Request = #{
        command => resolve_method_span,
        source => Source,
        class_name => to_binary(ClassName),
        selector => to_binary(Selector),
        side => Side
    },
    port_roundtrip(
        Port, Request, method_span, ?PORT_TIMEOUT_MS, fun handle_method_span_response/1, port
    );
resolve_method_span(_Port, _Source, _ClassName, _Selector, _Side) ->
    {error, bad_argument, <<
        "resolve_method_span: source/class/selector must be binary or atom, "
        "side instance or class"
    >>}.

-spec handle_method_span_response(map()) ->
    {ok, #{start := non_neg_integer(), 'end' := non_neg_integer()}, binary()}
    | {error, atom(), binary()}.
handle_method_span_response(#{
    status := ok, span := #{start := Start, 'end' := End}, prev_source := PrevSource
}) when is_integer(Start), is_integer(End), is_binary(PrevSource) ->
    {ok, #{start => Start, 'end' => End}, PrevSource};
handle_method_span_response(#{status := error, reason := _} = Resp) ->
    reason_error(Resp);
handle_method_span_response(Other) ->
    unexpected_port_response("Unexpected method-span response", Other).

-doc """
Resolve the byte span of a class's header + state declarations in `Source'
(ADR 0082 extension) — never its methods.

Given the current on-disk source of a `.bt' file and a target `ClassName',
returns the byte span of that class's declaration line through its last
`state:'/`field:' declaration, plus the bytes currently occupying it
(`prev_source'). Backs the CHANGES dock's disk-vs-memory diff for a
`'class-def'' entry (the cockpit `:def' tab's redefinition of an *existing*
class) — see `beamtalk_core::source_analysis::resolve_class_span''s module
doc for why the span must stop before any method.

Returns `{ok, #{start := S, end := E}, PrevSource}' on success. Resolution
failures (class not found, ambiguous) come back as `{error, Reason, Message}'
with `Reason' an atom — the hook downgrades to a memory-only patch rather than
failing the install. Transport failures (port down, timeout) return
`{error, port_error, Message}'.
""".
-spec resolve_class_span(port(), binary(), atom() | binary()) ->
    {ok, #{start := non_neg_integer(), 'end' := non_neg_integer()}, binary()}
    | {error, atom(), binary()}.
resolve_class_span(Port, Source, ClassName) when
    is_binary(Source), (is_atom(ClassName) orelse is_binary(ClassName))
->
    Request = #{
        command => resolve_class_span,
        source => Source,
        class_name => to_binary(ClassName)
    },
    port_roundtrip(
        Port, Request, class_span, ?PORT_TIMEOUT_MS, fun handle_method_span_response/1, port
    );
resolve_class_span(_Port, _Source, _ClassName) ->
    {error, bad_argument, <<"resolve_class_span: source/class must be binary or atom">>}.

-doc """
Whether `MethodSource' is the method that the file text `Source' defines as
`(ClassName, Selector, Side)' (BT-6972). Both are laid out the same way first, so
only a change of the method itself counts, not its indentation or line breaks.
Errors as for `resolve_method_span/5'.
""".
-spec is_method_of_source(
    port(), binary(), atom() | binary(), atom() | binary(), instance | class, binary()
) -> {ok, boolean()} | {error, atom(), binary()}.
is_method_of_source(Port, Source, ClassName, Selector, Side, MethodSource) when
    is_binary(Source),
    (is_atom(ClassName) orelse is_binary(ClassName)),
    (is_atom(Selector) orelse is_binary(Selector)),
    (Side =:= instance orelse Side =:= class),
    is_binary(MethodSource)
->
    Request = #{
        command => is_method_of_source,
        source => Source,
        class_name => to_binary(ClassName),
        selector => to_binary(Selector),
        side => Side,
        method_source => MethodSource
    },
    port_roundtrip(
        Port,
        Request,
        method_of_source,
        ?PORT_TIMEOUT_MS,
        fun handle_method_of_source_response/1,
        port
    );
is_method_of_source(_Port, _Source, _ClassName, _Selector, _Side, _MethodSource) ->
    {error, bad_argument, <<
        "is_method_of_source: sources must be binary, class/selector binary or atom, "
        "side instance or class"
    >>}.

-spec handle_method_of_source_response(term()) ->
    {ok, boolean()} | {error, atom(), binary()}.
handle_method_of_source_response(#{status := ok, same := Same}) when is_boolean(Same) ->
    {ok, Same};
handle_method_of_source_response(#{status := error, reason := _} = Resp) ->
    reason_error(Resp);
handle_method_of_source_response(Other) ->
    unexpected_port_response("Unexpected method-of-source response", Other).

-doc """
The definition of `ClassName' as `Source' writes it (BT-6973): the header with its
clauses and the `state:'/`field:' declarations, with their comments, and no method.
Also each field with the text of its default value, or `none', in source order, and
the `///' comment above the class without its marks, or `none'.
Errors as for `resolve_class_span/3'.
""".
-spec class_definition_source(port(), binary(), atom() | binary()) ->
    {ok, binary(), [{binary(), binary() | none}], binary() | none} | {error, atom(), binary()}.
class_definition_source(Port, Source, ClassName) when
    is_binary(Source), (is_atom(ClassName) orelse is_binary(ClassName))
->
    Request = #{
        command => class_definition_source,
        source => Source,
        class_name => to_binary(ClassName)
    },
    port_roundtrip(
        Port,
        Request,
        class_definition,
        ?PORT_TIMEOUT_MS,
        fun handle_class_definition_source_response/1,
        port
    );
class_definition_source(_Port, _Source, _ClassName) ->
    {error, bad_argument, <<"class_definition_source: source/class must be binary or atom">>}.

-spec handle_class_definition_source_response(term()) ->
    {ok, binary(), [{binary(), binary() | none}], binary() | none} | {error, atom(), binary()}.
handle_class_definition_source_response(#{
    status := ok, definition := Definition, fields := Fields, comment := Comment
}) when is_binary(Definition), is_list(Fields), is_binary(Comment) orelse Comment =:= none ->
    {ok, Definition, Fields, Comment};
handle_class_definition_source_response(#{status := error, reason := _} = Resp) ->
    reason_error(Resp);
handle_class_definition_source_response(Other) ->
    unexpected_port_response("Unexpected class-definition response", Other).

-doc """
The byte offset in `Source' at which a new method of the class or protocol
`ClassName' goes (BT-6940): the end of its body, before whatever follows it.
Errors as for `resolve_class_span/3'.
""".
-spec resolve_method_insertion(port(), binary(), atom() | binary()) ->
    {ok, non_neg_integer()} | {error, atom(), binary()}.
resolve_method_insertion(Port, Source, ClassName) when
    is_binary(Source), (is_atom(ClassName) orelse is_binary(ClassName))
->
    Request = #{
        command => resolve_method_insertion,
        source => Source,
        class_name => to_binary(ClassName)
    },
    port_roundtrip(
        Port,
        Request,
        method_insertion,
        ?PORT_TIMEOUT_MS,
        fun handle_method_insertion_response/1,
        port
    );
resolve_method_insertion(_Port, _Source, _ClassName) ->
    {error, bad_argument, <<"resolve_method_insertion: source/class must be binary or atom">>}.

-spec handle_method_insertion_response(term()) ->
    {ok, non_neg_integer()} | {error, atom(), binary()}.
handle_method_insertion_response(#{status := ok, offset := Offset}) when is_integer(Offset) ->
    {ok, Offset};
handle_method_insertion_response(#{status := error, reason := Reason} = Resp) ->
    {error, Reason, maps:get(message, Resp, atom_to_binary(Reason, utf8))};
handle_method_insertion_response(Other) ->
    unexpected_port_response("Unexpected method-insertion response", Other).

-doc """
The syntax errors in `Source', each as `Line N: ...' (BT-6940), for a caller that
is about to write it to a file. Only the parser runs: an unknown class or a type
error is not reported.
""".
-spec parse_errors(port(), binary()) -> {ok, [binary()]} | {error, atom(), binary()}.
parse_errors(Port, Source) when is_binary(Source) ->
    port_roundtrip(
        Port,
        #{command => parse_errors, source => Source},
        parse_errors,
        ?PORT_TIMEOUT_MS,
        fun handle_parse_errors_response/1,
        port
    );
parse_errors(_Port, _Source) ->
    {error, bad_argument, <<"parse_errors: source must be a binary">>}.

-spec handle_parse_errors_response(term()) -> {ok, [binary()]} | {error, atom(), binary()}.
handle_parse_errors_response(#{status := ok, errors := Errors}) when is_list(Errors) ->
    {ok, Errors};
handle_parse_errors_response(Other) ->
    unexpected_port_response("Unexpected parse-errors response", Other).

-doc """
`Source' as `beamtalk fmt' lays it out, at the `[format] line-length' of the project of
`SourceFile' (BT-7486).

`Was' is the text that the file has now, or `undefined' for a new one. When that isn't
formatted, `Source' comes back as it is, so an edit of such a file changes nothing else in
it. A text that the formatter refuses gives `refused', one with syntax errors
`parse_errors', with the reason as the message: the caller keeps the text it has.
""".
-spec format_source(port(), binary(), binary() | undefined, binary() | undefined) ->
    {ok, binary()} | {error, atom(), binary()}.
format_source(Port, Source, SourceFile, Was) when
    is_binary(Source),
    (is_binary(SourceFile) orelse SourceFile =:= undefined),
    (is_binary(Was) orelse Was =:= undefined)
->
    Optional = #{K => V || K := V <- #{source_path => SourceFile, was => Was}, is_binary(V)},
    port_roundtrip(
        Port,
        Optional#{command => format_source, source => Source},
        format_source,
        ?PORT_TIMEOUT_MS,
        fun handle_format_source_response/1,
        port
    );
format_source(_Port, _Source, _SourceFile, _Was) ->
    {error, bad_argument, <<"format_source: source must be a binary">>}.

-spec handle_format_source_response(term()) -> {ok, binary()} | {error, atom(), binary()}.
handle_format_source_response(#{status := error, reason := _} = Resp) ->
    reason_error(Resp);
handle_format_source_response(Other) ->
    handle_reindent_response(Other).

-doc """
Resolve the exact byte span(s) of every self/super-directed send of
`OldSelector' within `MethodSource' (ADR 0114).

Backs `Behaviour>>renameSelector:to:''s reference-site rewrite:
`beamtalk_xref:senders_of/1' only carries a *line* number per sending
method, and a whole-method span is too coarse to splice a single send's
selector token(s) without corrupting the rest of the body — see
`beamtalk_core::queries::selector_rename_query::find_selector_send_spans''s
module doc for the full "why not regex" rationale (a multi-keyword
selector like `at:put:' can have arbitrary nested expressions between its
keyword parts). `MethodSource' is expected to be the OWNING method's own
body text, already sliced via `resolve_method_span/5' — the caller
translates the spans this returns back to absolute file offsets by adding
that method's own span start.

`InActor' says that it is an instance method of an actor. There a send to
`self after: ms' goes to `self' too (ADR 0172 §2).

Returns `{ok, Occurrences}' where `Occurrences' is a list of lists — one
inner list per matched self/super send (a keyword selector contributes one
`#{start := S, 'end' := E, new_text := NewText}' map per keyword part, in
keyword-part order; unary/binary contribute a single-element inner list).
An empty outer list means no matching send was found, `MethodSource'
didn't parse, or a match's keyword arity mismatched `NewSelector''s.
`{error, invalid_selector, Message}' when `NewSelector' is not a selector
(BT-5728): it would be spliced into source as the replacement text. Otherwise
an error is a transport failure (port down, timeout) or a bad argument.
""".
-spec find_selector_send_spans(
    port(), binary(), atom() | binary(), atom() | binary(), boolean()
) ->
    {ok, [[#{start := non_neg_integer(), 'end' := non_neg_integer(), new_text := binary()}]]}
    | {error, atom(), binary()}.
find_selector_send_spans(Port, MethodSource, OldSelector, NewSelector, InActor) when
    is_binary(MethodSource),
    is_boolean(InActor),
    (is_atom(OldSelector) orelse is_binary(OldSelector)),
    (is_atom(NewSelector) orelse is_binary(NewSelector))
->
    Request = #{
        command => find_selector_send_spans,
        method_source => MethodSource,
        old_selector => to_binary(OldSelector),
        new_selector => to_binary(NewSelector),
        in_actor => InActor
    },
    port_roundtrip(
        Port,
        Request,
        selector_send_spans,
        ?PORT_TIMEOUT_MS,
        fun handle_selector_send_spans_response/1,
        port
    );
find_selector_send_spans(_Port, _MethodSource, _OldSelector, _NewSelector, _InActor) ->
    {error, bad_argument, <<
        "find_selector_send_spans: method_source must be binary, "
        "old_selector/new_selector must be atom or binary"
    >>}.

-spec handle_selector_send_spans_response(map()) ->
    {ok, [[#{start := non_neg_integer(), 'end' := non_neg_integer(), new_text := binary()}]]}
    | {error, atom(), binary()}.
handle_selector_send_spans_response(#{status := ok, occurrences := Occurrences}) when
    is_list(Occurrences)
->
    {ok, [decode_selector_send_spans(Spans) || Spans <- Occurrences]};
handle_selector_send_spans_response(#{status := error, reason := _} = Resp) ->
    reason_error(Resp);
handle_selector_send_spans_response(Other) ->
    unexpected_port_response("Unexpected selector-send-spans response", Other).

-doc """
Resolve the exact byte span of every reference to class `ClassName' within
`MethodSource' (BT-6233), from the syntax tree.

Backs `Behaviour>>renameTo:''s reference-site rewrite. A text match for the
class name cannot tell code from text, so it also finds the name inside a
string literal, a comment or a `#Name' symbol; this command reports only the
references the LSP class rename rewrites
(`beamtalk_language_service::queries::references_provider::find_class_reference_spans').
`MethodSource' is the OWNING method's own text, already sliced via
`resolve_method_span/5'; the caller adds that method's span start to turn the
returned spans into file offsets.

Returns `{ok, Spans}' — `Spans' a list of `#{start := S, 'end' := E}' maps in
source order, empty when the method has no reference. A method that does not
parse and mentions `ClassName' returns `{error, method_parse_error, Message}'
(BT-6248): the tree is missing parts of it, so "no references" would be a guess.
Transport failures return `{error, port_error | noproc | timeout, Message}'.
""".
-spec find_class_reference_spans(port(), binary(), atom() | binary()) ->
    {ok, [#{start := non_neg_integer(), 'end' := non_neg_integer()}]}
    | {error, atom(), binary()}.
find_class_reference_spans(Port, MethodSource, ClassName) when
    is_binary(MethodSource), (is_atom(ClassName) orelse is_binary(ClassName))
->
    Request = #{
        command => find_class_reference_spans,
        method_source => MethodSource,
        class_name => to_binary(ClassName)
    },
    port_roundtrip(
        Port,
        Request,
        class_reference_spans,
        ?PORT_TIMEOUT_MS,
        fun handle_class_reference_spans_response/1,
        port
    );
find_class_reference_spans(_Port, _MethodSource, _ClassName) ->
    {error, bad_argument, <<
        "find_class_reference_spans: method_source must be binary, "
        "class_name must be atom or binary"
    >>}.

-spec handle_class_reference_spans_response(map()) ->
    {ok, [#{start := non_neg_integer(), 'end' := non_neg_integer()}]}
    | {error, atom(), binary()}.
handle_class_reference_spans_response(#{status := ok, spans := Spans}) when is_list(Spans) ->
    {ok, [
        #{start => Start, 'end' => End}
     || #{start := Start, 'end' := End} <- Spans, is_integer(Start), is_integer(End)
    ]};
handle_class_reference_spans_response(#{status := error, reason := _} = Resp) ->
    reason_error(Resp);
handle_class_reference_spans_response(Other) ->
    unexpected_port_response("Unexpected class-reference-spans response", Other).

-doc """
The uses of `Name' in the declaration of `ClassName' in `Source', outside its methods
(BT-6990). `Kind' says what `Name' is: for a `class' each span is the bare name in the
superclass, its type arguments, a `uses:' line, or the type or default value of a field;
for a `selector' it is the whole declaration of a field whose default value sends it.

`Start' is where the declaration starts, as `resolve_class_span/3' answers it. Errors as
for `resolve_class_span/3', and `declaration_parse_error' for a source that does not
parse and mentions the class.
""".
-spec find_declaration_uses(port(), binary(), binary(), binary(), class | selector) ->
    {ok, #{
        start := non_neg_integer(),
        spans := [#{start := non_neg_integer(), 'end' := non_neg_integer()}]
    }}
    | {error, atom(), binary()}.
find_declaration_uses(Port, Source, ClassName, Name, Kind) ->
    Request = #{
        command => find_declaration_uses,
        source => Source,
        class_name => ClassName,
        name => Name,
        kind => atom_to_binary(Kind)
    },
    port_roundtrip(
        Port,
        Request,
        declaration_uses,
        ?PORT_TIMEOUT_MS,
        fun handle_declaration_uses_response/1,
        port
    ).

-spec handle_declaration_uses_response(map()) ->
    {ok, #{
        start := non_neg_integer(),
        spans := [#{start := non_neg_integer(), 'end' := non_neg_integer()}]
    }}
    | {error, atom(), binary()}.
handle_declaration_uses_response(#{status := ok, start := Start, spans := Spans}) when
    is_integer(Start), is_list(Spans)
->
    {ok, #{start => Start, spans => Spans}};
handle_declaration_uses_response(#{status := error, reason := _} = Resp) ->
    reason_error(Resp);
handle_declaration_uses_response(Other) ->
    unexpected_port_response("Unexpected declaration-uses response", Other).

-doc """
The protocols and type aliases in `Source' that refer to the class `Name' (BT-6990), as
`<<"protocol P">>' and `<<"type T">>'. `declaration_parse_error' for a source that does not
parse and mentions the class.
""".
-spec find_uses_outside_classes(port(), binary(), binary()) ->
    {ok, [binary()]} | {error, atom(), binary()}.
find_uses_outside_classes(Port, Source, Name) ->
    port_roundtrip(
        Port,
        #{command => find_uses_outside_classes, source => Source, name => Name},
        uses_outside_classes,
        ?PORT_TIMEOUT_MS,
        fun handle_uses_outside_classes_response/1,
        port
    ).

-spec handle_uses_outside_classes_response(map()) ->
    {ok, [binary()]} | {error, atom(), binary()}.
handle_uses_outside_classes_response(#{status := ok, uses := Uses}) when is_list(Uses) ->
    {ok, Uses};
handle_uses_outside_classes_response(#{status := error, reason := _} = Resp) ->
    reason_error(Resp);
handle_uses_outside_classes_response(Other) ->
    unexpected_port_response("Unexpected uses-outside-classes response", Other).

-doc """
Resolve `ClassName''s `(OldSelector, Side)' method DEFINITION's own bare
selector-token span(s) within `Source' (ADR 0114) — the narrow
rewrite counterpart to `find_selector_send_spans/5' for the definition site
itself: a `'rename-method'' ChangeLog entry's `sites[0]' must be a narrow
selector-token splice, never the whole method body, or a rewrite would
corrupt the method's own parameter names/logic. See
`beamtalk_core::queries::selector_rename_query::find_definition_selector_spans''s
module doc for the full resolution strategy (exact `KeywordPart' spans for
a keyword selector; a small modifier-skipping re-lex for unary/binary,
which the parser gives no dedicated span at all).

Returns `{ok, Spans}' — `Spans' a list of `#{start := S, 'end' := E,
new_text := NewText}' maps, one per keyword part for a keyword selector, or
a single-element list for unary/binary. An empty list means
`OldSelector'/`NewSelector' differ in keyword arity (never a panic).
Resolution failures (class not found, selector not found, ambiguous) come
back as `{error, Reason, Message}' exactly like `resolve_method_span/5', and
a `NewSelector' that is not a selector as `{error, invalid_selector, Message}'
(BT-5728).
Transport failures (port down, timeout) return `{error, port_error,
Message}'.
""".
-spec find_definition_selector_spans(
    port(), binary(), atom() | binary(), atom() | binary(), atom() | binary(), instance | class
) ->
    {ok, [#{start := non_neg_integer(), 'end' := non_neg_integer(), new_text := binary()}]}
    | {error, atom(), binary()}.
find_definition_selector_spans(Port, Source, ClassName, OldSelector, NewSelector, Side) when
    is_binary(Source),
    (is_atom(ClassName) orelse is_binary(ClassName)),
    (is_atom(OldSelector) orelse is_binary(OldSelector)),
    (is_atom(NewSelector) orelse is_binary(NewSelector)),
    (Side =:= instance orelse Side =:= class)
->
    Request = #{
        command => find_definition_selector_spans,
        source => Source,
        class_name => to_binary(ClassName),
        old_selector => to_binary(OldSelector),
        new_selector => to_binary(NewSelector),
        side => Side
    },
    port_roundtrip(
        Port,
        Request,
        definition_selector_spans,
        ?PORT_TIMEOUT_MS,
        fun handle_definition_selector_spans_response/1,
        port
    );
find_definition_selector_spans(
    _Port, _Source, _ClassName, _OldSelector, _NewSelector, _Side
) ->
    {error, bad_argument, <<
        "find_definition_selector_spans: source must be binary, class_name/"
        "old_selector/new_selector must be atom or binary, side instance or class"
    >>}.

-spec handle_definition_selector_spans_response(map()) ->
    {ok, [#{start := non_neg_integer(), 'end' := non_neg_integer(), new_text := binary()}]}
    | {error, atom(), binary()}.
handle_definition_selector_spans_response(#{status := ok, spans := Spans}) when is_list(Spans) ->
    {ok, decode_selector_send_spans(Spans)};
handle_definition_selector_spans_response(#{status := error, reason := _} = Resp) ->
    reason_error(Resp);
handle_definition_selector_spans_response(Other) ->
    unexpected_port_response("Unexpected definition-selector-spans response", Other).

%% Shared decoder for both selector-rename span commands' `#{start, 'end',
%% new_text}' map lists — filters out any malformed element defensively
%% rather than crashing (mirrors this module's other `[safe]'-decoded list
%% responses).
-spec decode_selector_send_spans([map()]) ->
    [#{start := non_neg_integer(), 'end' := non_neg_integer(), new_text := binary()}].
decode_selector_send_spans(Spans) when is_list(Spans) ->
    [
        #{start => Start, 'end' => End, new_text => NewText}
     || #{start := Start, 'end' := End, new_text := NewText} <- Spans,
        is_integer(Start),
        is_integer(End),
        is_binary(NewText)
    ].

-doc """
Group a class's methods by its `// === Name ===' section dividers.

Given the current on-disk source of a `.bt' file and a target `ClassName',
returns the class's methods grouped by the divider comments that precede
them, in source order — the same recognition rules
`beamtalk_core::source_analysis::categorize_methods_in_source' locks down
for every surface (see that module's doc). This is the bridge that lets
Erlang surfaces reach it without a second, drift-prone implementation of
the divider grammar (AGENTS.md's "No duplicate implementations" rule):
`beamtalk_interface:format_class_help/2' (REPL/MCP `:help'/`docs')
and the Cockpit System Browser's grouped method view + `save-section'.

Returns `{ok, Categories}' on success, where each category is `#{name :=
binary() | undefined, divider_span := #{start := S, 'end' := E} |
undefined, methods := [#{selector := binary(), side := instance | class,
span := #{start := S, 'end' := E}}]}'. `name'/`divider_span' are always
present — using `undefined' as the "absent" sentinel, never an omitted key
— for the implicit leading (unnamed) category, matching
`MethodCategory.name: Option<String>' on the Rust side. `divider_span`/each
method's `span` are a later addition over the original shape: the
Cockpit's `save-section` write path needs a divider's or method's exact
byte range to splice a rename/insert; the REPL/MCP path ignores
them. Resolution failures (class not found, ambiguous) come back as
`{error, Reason, Message}' with `Reason' an atom. Transport failures (port
down, timeout) return `{error, port_error, Message}'.
""".
-spec categorize_methods(port(), binary(), atom() | binary()) ->
    {ok, [map()]} | {error, atom(), binary()}.
categorize_methods(Port, Source, ClassName) when
    is_binary(Source), (is_atom(ClassName) orelse is_binary(ClassName))
->
    Request = #{
        command => categorize_methods,
        source => Source,
        class_name => to_binary(ClassName)
    },
    port_roundtrip(
        Port,
        Request,
        categorize_methods,
        ?PORT_TIMEOUT_MS,
        fun handle_categorize_methods_response/1,
        port
    );
categorize_methods(_Port, _Source, _ClassName) ->
    {error, bad_argument, <<"categorize_methods: source/class must be binary or atom">>}.

-spec handle_categorize_methods_response(map()) -> {ok, [map()]} | {error, atom(), binary()}.
handle_categorize_methods_response(#{status := ok, categories := Categories}) when
    is_list(Categories)
->
    normalize_categories(Categories);
handle_categorize_methods_response(#{status := error, reason := _} = Resp) ->
    reason_error(Resp);
handle_categorize_methods_response(Other) ->
    unexpected_port_response("Unexpected categorize-methods response", Other).

%% A category or method map missing an expected key (or carrying an
%% unrecognized `side`) must not raise `function_clause` — that would crash
%% the calling `beamtalk_compiler_server` `gen_server:call` for every caller
%% sharing that process. Wrapping the comprehension in a `try` and giving
%% both normalizers a catch-all that throws a tagged term converts that
%% crash into the same `{error, port_error, _}` shape
%% `handle_categorize_methods_response/1`'s own catch-all already returns.
-spec normalize_categories([map()]) -> {ok, [map()]} | {error, port_error, binary()}.
normalize_categories(Categories) ->
    try
        {ok, [normalize_category(C) || C <- Categories]}
    catch
        error:{malformed_categorize_methods_response, Malformed} ->
            %% The malformed term is a single small category/method map, and its
            %% contents (e.g. an unrecognised `side`) are what debugging needs.
            ?LOG_ERROR("Malformed categorize-methods category/method", #{
                domain => [beamtalk, runtime], malformed => Malformed
            }),
            {error, port_error, <<"Unexpected compiler response">>}
    end.

%% Reshape one raw decoded category map into its canonical Erlang-side
%% contract: `#{name := binary() | undefined, divider_span := #{start :=
%% non_neg_integer(), 'end' := non_neg_integer()} | undefined, methods :=
%% [#{selector := binary(), side := instance | class, span := #{...},
%% divider_start := non_neg_integer() | undefined}]}'.
%%
%% Pattern-matching every key here — rather than passing the decoded map
%% through opaquely, as the previous version of this function did — keeps
%% `name'/`divider_span'/`selector'/`side'/`methods' resident in THIS
%% module's own compiled literal table. `binary_to_term(_, [safe])' (the
%% caller, above) requires every atom in the decoded term to already exist
%% in the receiving node's atom table; none of those atoms otherwise appear
%% anywhere in `beamtalk_compiler''s own source (only in `beamtalk_workspace',
%% the one caller today), so a future caller that links `beamtalk_compiler'
%% without `beamtalk_workspace' ever loaded would otherwise hit a `badarg'
%% decode failure the first time a category carried a name.
-spec normalize_category(map()) -> map().
normalize_category(#{name := Name, divider_span := DividerSpan, methods := Methods}) ->
    #{
        name => Name,
        divider_span => normalize_span(DividerSpan),
        methods => [normalize_categorized_method(M) || M <- Methods]
    };
normalize_category(Other) ->
    error({malformed_categorize_methods_response, Other}).

-spec normalize_span(map() | undefined) -> map() | undefined.
normalize_span(undefined) ->
    undefined;
normalize_span(#{start := Start, 'end' := End}) ->
    #{start => Start, 'end' => End}.

-spec normalize_categorized_method(map()) -> map().
normalize_categorized_method(#{
    selector := Selector, side := Side, span := Span, divider_start := DividerStart
}) when
    Side =:= instance; Side =:= class
->
    #{
        selector => Selector,
        side => Side,
        span => normalize_span(Span),
        divider_start => DividerStart
    };
normalize_categorized_method(Other) ->
    error({malformed_categorize_methods_response, Other}).

-doc """
The class whose header and fields `Source' begins with, and the byte offset where
they end (BT-6973). `none' when the class has a method, when anything but
expressions follows, or for a syntax error.
""".
-spec leading_class_definition(port(), binary()) ->
    {ok, {binary(), non_neg_integer()} | none} | {error, atom(), binary()}.
leading_class_definition(Port, Source) when is_binary(Source) ->
    port_roundtrip(
        Port,
        #{command => leading_class_definition, source => Source},
        leading_class_definition,
        ?PORT_TIMEOUT_MS,
        fun handle_leading_class_definition_response/1,
        port
    );
leading_class_definition(_Port, _Source) ->
    {error, bad_argument, <<"leading_class_definition: source must be binary">>}.

-spec handle_leading_class_definition_response(term()) ->
    {ok, {binary(), non_neg_integer()} | none} | {error, atom(), binary()}.
handle_leading_class_definition_response(#{status := ok, class_name := none}) ->
    {ok, none};
handle_leading_class_definition_response(#{status := ok, class_name := Name, 'end' := End}) when
    is_binary(Name), is_integer(End)
->
    {ok, {Name, End}};
handle_leading_class_definition_response(#{status := error, reason := _} = Resp) ->
    reason_error(Resp);
handle_leading_class_definition_response(Other) ->
    unexpected_port_response("Unexpected leading-class-definition response", Other).

%% What replacing a class's definition in a source gives.
-type class_replacement() :: #{
    %% The whole source with the new definition and the class's own methods.
    merged := binary(),
    %% Where the old definition stood, its text, and what stands there now.
    span := #{start := non_neg_integer(), 'end' := non_neg_integer()},
    prev_source := binary(),
    replacement := binary(),
    %% The whole old and new definition, each with the class's `///' comment.
    previous := binary(),
    current := binary(),
    %% The source also declares a field below a method, which `span' leaves out.
    state_below_a_method := boolean(),
    %% How many methods the class keeps, both sides.
    methods := non_neg_integer(),
    %% The parts of the old definition the new one leaves out, for a reader.
    missing := [binary()]
}.

-doc """
Replace the header and fields of `ClassName' in `Source' with `Definition', a text
`leading_class_definition/2' accepts for that class; its methods stay (BT-6973).
Errors as for `resolve_class_span/3'.
""".
-spec replace_class_definition(port(), binary(), atom() | binary(), binary()) ->
    {ok, class_replacement()} | {error, atom(), binary()}.
replace_class_definition(Port, Source, ClassName, Definition) when
    is_binary(Source),
    (is_atom(ClassName) orelse is_binary(ClassName)),
    is_binary(Definition)
->
    Request = #{
        command => replace_class_definition,
        source => Source,
        class_name => to_binary(ClassName),
        definition => Definition
    },
    port_roundtrip(
        Port,
        Request,
        class_replacement,
        ?PORT_TIMEOUT_MS,
        fun handle_replace_class_definition_response/1,
        port
    );
replace_class_definition(_Port, _Source, _ClassName, _Definition) ->
    {error, bad_argument, <<
        "replace_class_definition: sources must be binary, class binary or atom"
    >>}.

-spec handle_replace_class_definition_response(term()) ->
    {ok, class_replacement()} | {error, atom(), binary()}.
handle_replace_class_definition_response(
    #{
        status := ok,
        merged := _,
        span := _,
        prev_source := _,
        replacement := _,
        previous := _,
        current := _,
        state_below_a_method := _,
        methods := _,
        missing := _
    } = Resp
) ->
    {ok, maps:remove(status, Resp)};
handle_replace_class_definition_response(#{status := error, reason := _} = Resp) ->
    reason_error(Resp);
handle_replace_class_definition_response(Other) ->
    unexpected_port_response("Unexpected class-replacement response", Other).

-doc """
What `outline_source/2` answers. `complete` is false when the file has an error, so that something
may be missing. `shared` is true when it has more than classes, which other files can need without
naming a class of it, and `references` are the classes that this names. `definition` is the text of the class without its methods. Every line is one of the
file.
""".
-type source_outline() :: #{
    complete := boolean(),
    shared := boolean(),
    references := [binary()],
    classes := [
        #{
            name := binary(),
            superclass => binary(),
            line := pos_integer(),
            abstract := boolean(),
            definition := binary(),
            comment := binary(),
            references := [binary()],
            methods := [
                #{
                    selector := binary(),
                    class_side := boolean(),
                    line := pos_integer(),
                    source := binary(),
                    sends := [#{selector := binary(), line := pos_integer()}]
                }
            ]
        }
    ]
}.

-doc "The classes and methods in `Source`, and what they send and refer to, without a compile (BT-7374).".
-spec outline_source(port(), binary()) ->
    {ok, source_outline()} | {error, atom(), binary()}.
outline_source(Port, Source) when is_binary(Source) ->
    port_roundtrip(
        Port,
        #{command => outline_source, source => Source},
        outline_source,
        ?PORT_TIMEOUT_MS,
        fun handle_outline_source_response/1,
        port
    );
outline_source(_Port, _Source) ->
    {error, bad_argument, <<"outline_source: source must be a binary">>}.

-spec handle_outline_source_response(term()) ->
    {ok, source_outline()} | {error, atom(), binary()}.
handle_outline_source_response(#{
    status := ok,
    complete := Complete,
    shared := Shared,
    references := References,
    classes := Classes
}) when
    is_boolean(Complete), is_boolean(Shared), is_list(References), is_list(Classes)
->
    {ok, #{
        complete => Complete, shared => Shared, references => References, classes => Classes
    }};
handle_outline_source_response(#{status := error, reason := Reason} = Resp) ->
    Message = maps:get(message, Resp, atom_to_binary(Reason, utf8)),
    {error, Reason, Message};
handle_outline_source_response(Other) ->
    unexpected_port_response("Unexpected outline-source response", Other).

-doc "What `scan_source_dependencies/2` reports of a source file.".
-type source_scan() :: #{
    classes := [map()],
    protocols := [binary()],
    native_refs := [binary()],
    class_refs := [binary()]
}.

-doc """
Parse `Source' with the real grammar and report what the load-project
ordering and native-module dependency scan need (BT-4861): every declared
class with its (unqualified) superclass, the name of every declared protocol
(BT-6949), and every Erlang module the file
references via a `native: module' class header or an `Erlang module' FFI
receiver. Unlike the whole-file regexes this replaces, nothing inside a `///'
doc comment or a string literal is reported, and a file declaring several
classes reports all of them.

Returns `{ok, #{classes := [#{name := binary(), superclass => binary(), uses => [binary()]}],
protocols := [binary()], native_refs := [binary()], class_refs := [binary()]}}'.
`class_refs' are the classes and protocols that the code names, not those of type annotations only. `superclass' is absent for a root class and for
a package-qualified superclass. Transport failures return
`{error, port_error, Message}'.
""".
-spec scan_source_dependencies(port(), binary()) ->
    {ok, source_scan()} | {error, atom(), binary()}.
scan_source_dependencies(Port, Source) when is_binary(Source) ->
    port_roundtrip(
        Port,
        #{command => scan_source_dependencies, source => Source},
        scan_source_dependencies,
        ?PORT_TIMEOUT_MS,
        fun handle_scan_source_dependencies_response/1,
        port
    );
scan_source_dependencies(_Port, _Source) ->
    {error, bad_argument, <<"scan_source_dependencies: source must be a binary">>}.

-spec handle_scan_source_dependencies_response(term()) ->
    {ok, source_scan()} | {error, atom(), binary()}.
handle_scan_source_dependencies_response(
    #{
        status := ok,
        classes := Classes,
        protocols := Protocols,
        native_refs := NativeRefs,
        class_refs := ClassRefs
    }
) when is_list(Classes), is_list(Protocols), is_list(NativeRefs), is_list(ClassRefs) ->
    {ok, #{
        classes => Classes,
        protocols => Protocols,
        native_refs => NativeRefs,
        class_refs => ClassRefs
    }};
handle_scan_source_dependencies_response(#{status := error, reason := Reason} = Resp) ->
    Message = maps:get(message, Resp, atom_to_binary(Reason, utf8)),
    {error, Reason, Message};
handle_scan_source_dependencies_response(Other) ->
    unexpected_port_response("Unexpected scan-source-dependencies response", Other).

-doc """
The `type` aliases declared by the source files of the project at `ProjectRoot`
(BT-6589), for `:help <Alias>` on an alias from a loaded file.

Each row is `#{name, params, recursive, expansion, source_file, internal}` plus
`doc` when the alias has a doc comment — the same derivation `beamtalk build`
writes into the `.app` file's `type_aliases` key. Transport failures return
`{error, port_error, Message}'.
""".
-spec project_alias_declarations(port(), binary()) ->
    {ok, [map()]} | {error, atom(), binary()}.
project_alias_declarations(Port, ProjectRoot) when is_binary(ProjectRoot) ->
    port_roundtrip(
        Port,
        #{command => project_alias_declarations, project_root => ProjectRoot},
        project_alias_declarations,
        ?PORT_TIMEOUT_MS,
        fun handle_project_alias_declarations_response/1,
        port
    );
project_alias_declarations(_Port, _ProjectRoot) ->
    {error, bad_argument, <<"project_alias_declarations: project root must be a binary">>}.

-spec handle_project_alias_declarations_response(term()) ->
    {ok, [map()]} | {error, atom(), binary()}.
handle_project_alias_declarations_response(#{status := ok, aliases := Aliases}) when
    is_list(Aliases)
->
    {ok, Aliases};
handle_project_alias_declarations_response(#{status := error, reason := Reason} = Resp) ->
    Message = maps:get(message, Resp, atom_to_binary(Reason, utf8)),
    {error, Reason, Message};
handle_project_alias_declarations_response(Other) ->
    unexpected_port_response("Unexpected project-alias-declarations response", Other).

-doc """
Whether this toolchain supports the project at `ProjectRoot` and its
dependencies on disk, by their `min-beamtalk` (BT-6837).

`{refused, Message}' names every package that needs a newer Beamtalk;
`{allowed, Message}' is the same when `BEAMTALK_ALLOW_OLDER_TOOLCHAIN=1' is set
in this node's environment. Transport failures return
`{error, port_error, Message}'.
""".
-spec check_min_beamtalk(port(), binary()) ->
    supported | {refused | allowed, binary()} | {error, atom(), binary()}.
check_min_beamtalk(Port, ProjectRoot) when is_binary(ProjectRoot) ->
    port_roundtrip(
        Port,
        #{command => check_min_beamtalk, project_root => ProjectRoot},
        check_min_beamtalk,
        ?PORT_TIMEOUT_MS,
        fun handle_check_min_beamtalk_response/1,
        port
    );
check_min_beamtalk(_Port, _ProjectRoot) ->
    {error, bad_argument, <<"check_min_beamtalk: project root must be a binary">>}.

-spec handle_check_min_beamtalk_response(term()) ->
    supported | {refused | allowed, binary()} | {error, atom(), binary()}.
handle_check_min_beamtalk_response(#{status := ok, verdict := supported}) ->
    supported;
handle_check_min_beamtalk_response(#{status := ok, verdict := Verdict, message := Message}) when
    Verdict =:= refused orelse Verdict =:= allowed, is_binary(Message)
->
    {Verdict, Message};
handle_check_min_beamtalk_response(#{status := error, reason := _} = Resp) ->
    reason_error(Resp);
handle_check_min_beamtalk_response(Other) ->
    unexpected_port_response("Unexpected check-min-beamtalk response", Other).

-doc """
Whether the compiled dependencies of the project at `ProjectRoot` were built from
what is on disk now (BT-6888), and those dependencies, each after the ones it
depends on, with the Erlang modules of its `native/` directory. Compares file
sizes and times; builds nothing.
""".
-spec dependency_state(port(), binary()) ->
    {ok, beamtalk_compiler:dependency_state()} | {error, atom(), binary()}.
dependency_state(Port, ProjectRoot) when is_binary(ProjectRoot) ->
    port_roundtrip(
        Port,
        #{command => dependency_state, project_root => ProjectRoot},
        dependency_state,
        ?PORT_TIMEOUT_MS,
        fun handle_dependency_state_response/1,
        port
    );
dependency_state(_Port, _ProjectRoot) ->
    {error, bad_argument, <<"dependency_state: project root must be a binary">>}.

-spec handle_dependency_state_response(term()) ->
    {ok, beamtalk_compiler:dependency_state()} | {error, atom(), binary()}.
handle_dependency_state_response(#{
    status := ok, current := Current, dependencies := Dependencies, packages := Packages
}) when is_boolean(Current), is_list(Dependencies), is_list(Packages) ->
    {ok, #{current => Current, dependencies => Dependencies, packages => Packages}};
handle_dependency_state_response(#{status := error, reason := _} = Resp) ->
    reason_error(Resp);
handle_dependency_state_response(Other) ->
    unexpected_port_response("Unexpected dependency-state response", Other).

-doc """
Have the port read the files that a project load is about to compile, so that every `compile` with
the option `project_batch => Batch` sees the new version of the others (BT-7240).
""".
-spec batch_interfaces(port(), binary(), [beamtalk_compiler:batch_file()]) ->
    ok | {error, atom(), binary()}.
batch_interfaces(Port, Batch, Files) when is_binary(Batch), is_list(Files) ->
    port_roundtrip(
        Port,
        #{command => batch_interfaces, project_batch => Batch, files => Files},
        batch_interfaces,
        ?PORT_TIMEOUT_MS,
        fun handle_batch_interfaces_response/1,
        port
    ).

-spec handle_batch_interfaces_response(term()) -> ok | {error, atom(), binary()}.
handle_batch_interfaces_response(#{status := ok}) ->
    ok;
handle_batch_interfaces_response(#{status := error, reason := _} = Resp) ->
    reason_error(Resp);
handle_batch_interfaces_response(Other) ->
    unexpected_port_response("Unexpected batch-interfaces response", Other).

-doc """
Whether the port still has the files of `batch_interfaces/3` for the project load `Batch`: then it had
them for every compile of that load. A port that was started again has not.
""".
-spec batch_known(port(), binary()) -> boolean() | {error, atom(), binary()}.
batch_known(Port, Batch) when is_binary(Batch) ->
    port_roundtrip(
        Port,
        #{command => batch_known, project_batch => Batch},
        batch_known,
        ?PORT_TIMEOUT_MS,
        fun handle_batch_known_response/1,
        port
    ).

-spec handle_batch_known_response(term()) -> boolean() | {error, atom(), binary()}.
handle_batch_known_response(#{status := ok, known := Known}) when is_boolean(Known) ->
    Known;
handle_batch_known_response(#{status := error, reason := _} = Resp) ->
    reason_error(Resp);
handle_batch_known_response(Other) ->
    unexpected_port_response("Unexpected batch-known response", Other).

-doc """
Which files of a project a change of its dependencies cannot have reached (BT-7365), by the
record that the last build left in `BuildDir`: each is still as it was built, and its compile
looked up nothing that changed. Answers them, and the `names` with those of the `sources`.
""".
-spec unaffected_files(port(), binary(), beamtalk_compiler:unaffected_request()) ->
    {ok, [binary()], [binary()]} | {error, atom(), binary()}.
unaffected_files(
    Port, BuildDir, #{since := _, names := _, sources := _, files := _} = Request
) ->
    port_roundtrip(
        Port,
        Request#{command => unaffected_files, build_dir => BuildDir},
        unaffected_files,
        ?PORT_TIMEOUT_MS,
        fun handle_unaffected_files_response/1,
        port
    ).

-spec handle_unaffected_files_response(term()) ->
    {ok, [binary()], [binary()]} | {error, atom(), binary()}.
handle_unaffected_files_response(#{status := ok, files := Files, names := Names}) when
    is_list(Files), is_list(Names)
->
    {ok, Files, Names};
handle_unaffected_files_response(#{status := error, reason := _} = Resp) ->
    reason_error(Resp);
handle_unaffected_files_response(Other) ->
    unexpected_port_response("Unexpected unaffected-files response", Other).

-doc """
Build the class→module-name index for a single `src/**/*.bt` file.

Backs the REPL/workspace cold-load fallback for `class_module_index' (ADR
0050) — `beamtalk_workspace_native_build:build_source_class_module_index/2' calls
this once per project source file instead of independently re-parsing class
declarations with a regex and re-deriving the module-name casing rule in
Erlang. `Source' is the file's raw text, `RelativePath' is its path relative
to `src/' (extension included, `/'-joined — e.g. `<<"util/http_response.bt">>'),
and `PackageName' is the project's package name (e.g. `<<"web">>'). The
compiler port parses `Source' with the real grammar and computes the module
name via the same shared leaf (`relative_module_segments') the CLI's own
`build_class_module_index'/`compute_relative_module' use, so the result is
byte-identical to what a full `beamtalk build' would produce for the same
file.

Returns `{ok, ModuleName, ClassNames}' on success (`ClassNames' may be
empty for a file that declares no class). `RelativePath' is always derived
from a real on-disk project file, never client input, but a path segment
outside `[A-Za-z0-9_]' comes back as `{error, invalid_path_segment,
Message}' rather than a crash — the caller skips that file's contribution
to the cold-load index (see that function's doc for the "never crash"
fallback contract). Transport failures (port down, timeout) return
`{error, port_error, Message}'.
""".
-spec build_class_module_index_in_source(port(), binary(), binary(), binary()) ->
    {ok, binary(), [binary()]} | {error, atom(), binary()}.
build_class_module_index_in_source(Port, Source, RelativePath, PackageName) when
    is_binary(Source), is_binary(RelativePath), is_binary(PackageName)
->
    Request = #{
        command => build_class_module_index_in_source,
        source => Source,
        relative_path => RelativePath,
        package_name => PackageName
    },
    port_roundtrip(
        Port,
        Request,
        build_class_module_index,
        ?PORT_TIMEOUT_MS,
        fun handle_build_class_module_index_in_source_response/1,
        port
    );
build_class_module_index_in_source(_Port, _Source, _RelativePath, _PackageName) ->
    {error, bad_argument, <<
        "build_class_module_index_in_source: source/relative_path/package_name must be binaries"
    >>}.

-spec handle_build_class_module_index_in_source_response(term()) ->
    {ok, binary(), [binary()]} | {error, atom(), binary()}.
handle_build_class_module_index_in_source_response(
    #{status := ok, module_name := ModuleName, classes := Classes}
) when is_binary(ModuleName), is_list(Classes) ->
    {ok, ModuleName, Classes};
handle_build_class_module_index_in_source_response(#{status := error, reason := _} = Resp) ->
    reason_error(Resp);
handle_build_class_module_index_in_source_response(Other) ->
    unexpected_port_response("Unexpected class-module-index response", Other).

-doc """
The module name of the source file at `Path` — the REPL loader's one path
to the shared naming rule (BT-4868).

`RootKind' says what `Path' is relative to: `src' (the package's `src/`,
giving `bt@{Package}@{path}'), `test' (its `test/`, giving
`bt@{Package}@test@{path}'), or `none' (a file under neither root, giving
`bt@{stem}' from the file name alone; `Package' is ignored). The port builds
it with the same Rust function `beamtalk build' and `beamtalk test' call, so
no second copy of the casing/validation rule lives in Erlang. No source is
read or parsed.

Returns `{ok, ModuleName}', `{error, invalid_path_segment, Message}' for a
segment outside `[A-Za-z0-9_]' or `{error, reserved_test_directory, Message}' for a `src/test/` path, or `{error, port_error, Message}' on a
transport failure.
""".
-spec module_name_for_path(port(), binary(), binary(), src | test | none) ->
    {ok, binary()} | {error, atom(), binary()}.
module_name_for_path(Port, Path, PackageName, RootKind) when
    is_binary(Path),
    is_binary(PackageName),
    (RootKind =:= src orelse RootKind =:= test orelse RootKind =:= none)
->
    Request = #{
        command => module_name_for_path,
        path => Path,
        package_name => PackageName,
        root_kind => atom_to_binary(RootKind)
    },
    port_roundtrip(
        Port,
        Request,
        module_name_for_path,
        ?PORT_TIMEOUT_MS,
        fun handle_module_name_for_path_response/1,
        port
    );
module_name_for_path(_Port, _Path, _PackageName, _RootKind) ->
    {error, bad_argument, <<
        "module_name_for_path: path/package_name must be binaries and root_kind src | test | none"
    >>}.

-spec handle_module_name_for_path_response(term()) ->
    {ok, binary()} | {error, atom(), binary()}.
handle_module_name_for_path_response(#{status := ok, module_name := ModuleName}) when
    is_binary(ModuleName)
->
    {ok, ModuleName};
handle_module_name_for_path_response(#{status := error, reason := _} = Resp) ->
    reason_error(Resp);
handle_module_name_for_path_response(Other) ->
    unexpected_port_response("Unexpected module-name-for-path response", Other).

-doc """
Every atom the Rust compiler port (`crates/beamtalk-compiler-port`) can put in
a reply: status values, error reasons, map keys and enum-like values.

`port_roundtrip/6` decodes replies with `binary_to_term(Bin, [safe])`, which
refuses any atom the VM has never seen, so each of these has to exist in the
atom table before the first reply is decoded. Listing them in the body of an
exported function puts them in this module's literal table, which the
compiler cannot merge or drop the way it does identical function clauses;
loading the module (which `port_roundtrip/6` needs anyway) interns them all
(BT-4938).

The list is pinned in both directions to the shared fixture
`test/fixtures/compiler_port_reply_atoms.json`: the Rust port's test fails if
the port emits an atom the fixture lacks, and `beamtalk_compiler_port_atoms_tests`
fails if an atom in the fixture does not exist in a fresh VM once this module is loaded.
""".
-spec reply_atoms() -> [atom()].
reply_atoms() ->
    [
        abstract,
        alias_name,
        aliases,
        allowed,
        ambiguous,
        announcement_class,
        commented_method_source,
        assigned_var,
        before,
        categories,
        category,
        class,
        class_definition,
        class_name,
        class_not_found,
        class_refs,
        class_side,
        classes,
        comment,
        complete,
        core_erlang,
        current,
        declaration_parse_error,
        definition,
        dependencies,
        diagnostics,
        divider_span,
        divider_start,
        doc,
        doc_comment,
        'end',
        erlang_ffi,
        error,
        errors,
        expansion,
        'false',
        fields,
        file,
        files,
        finished,
        from,
        hint,
        in_method,
        instance,
        internal,
        invalid_path_segment,
        invalid_selector,
        invalid_span,
        is_class_method,
        kept_as_typed,
        key,
        kind,
        known,
        line,
        lines,
        lints,
        match_scrutinee,
        merged,
        merged_class_source,
        message,
        method_definition,
        method_parse_error,
        method_source,
        header_warnings,
        methods,
        missing,
        missing_header,
        module_name,
        name,
        names,
        native_modules,
        native_refs,
        new_text,
        none,
        not_found,
        occurrences,
        offset,
        ok,
        other,
        packages,
        param_types,
        params,
        parse_errors,
        references,
        pre_loaded_alias_collision,
        prev_source,
        previous,
        protocol_definition,
        protocols,
        reason,
        recursive,
        recv,
        referenced_aliases,
        refused,
        replacement,
        reserved_test_directory,
        return_type,
        same,
        rule,
        selector,
        shared,
        selector_not_found,
        self,
        self_after,
        sends,
        severity,
        side,
        sites,
        source,
        source_file,
        span,
        spans,
        start,
        state_below_a_method,
        state_key,
        statements,
        status,
        step_assignments,
        step_classes,
        subject,
        super,
        superclass,
        supported,
        target_module,
        to,
        trailing_core_erlang,
        'true',
        type_alias_definition,
        undefined,
        unknown_selector,
        unresolved_class,
        uses,
        verdict,
        version,
        warnings
    ].

-doc """
Re-indent a canonical (column-0) method body to `BaseIndent'.

Shifts the compiler's canonical `unparse_method' output (column 0, 2-space
relative steps) so its least-indented line sits at `BaseIndent', producing the
on-disk byte-span shape. The live-patch install hook calls this so the stored
ChangeEntry `source' is a drop-in for `disk[span]' — flush then splices it
verbatim with no reshaping. Pure string transform: returns `{ok, Source}' or,
on a transport failure, `{error, port_error, Message}'.
""".
-spec reindent_method_source(port(), binary(), binary()) ->
    {ok, binary()} | {error, port_error | bad_argument, binary()}.
reindent_method_source(Port, Source, BaseIndent) ->
    reindent_method_source(Port, Source, BaseIndent, undefined).

-doc """
[reindent_method_source/3] for the file `SourceFile' (BT-6344): the port lays
the body out to the `[format] line-length' of that file's project, the width
`beamtalk fmt' wrote the file at. `undefined' uses the default width.
""".
-spec reindent_method_source(port(), binary(), binary(), binary() | undefined) ->
    {ok, binary()} | {error, port_error | bad_argument, binary()}.
reindent_method_source(Port, Source, BaseIndent, SourceFile) when
    is_binary(Source),
    is_binary(BaseIndent),
    (is_binary(SourceFile) orelse SourceFile =:= undefined)
->
    Request0 = #{
        command => reindent_method_source,
        source => Source,
        base_indent => BaseIndent
    },
    Request =
        case SourceFile of
            undefined -> Request0;
            _ -> Request0#{source_path => SourceFile}
        end,
    port_roundtrip(
        Port, Request, reindent, ?REINDENT_TIMEOUT_MS, fun handle_reindent_response/1, port
    );
reindent_method_source(_Port, _Source, _BaseIndent, _SourceFile) ->
    {error, bad_argument, <<"reindent_method_source: source and base_indent must be binary">>}.

-doc """
Lay out the method in `Source' as a drop-in for `Replaced', the text of the
definition it replaces in `SourceFile' (BT-6940).

The result has the indentation of `Replaced'. If that is written outside the class
body, as `Thing >> size => ...', the result has the same header; without it the
method would no longer belong to the class. `Source' can have such a header too,
so an empty `Replaced' gives the method alone.
""".
-spec reshape_method_source(port(), binary(), binary(), binary() | undefined) ->
    {ok, binary()} | {error, port_error | bad_argument, binary()}.
reshape_method_source(Port, Source, Replaced, SourceFile) when
    is_binary(Source),
    is_binary(Replaced),
    (is_binary(SourceFile) orelse SourceFile =:= undefined)
->
    Request0 = #{command => reshape_method_source, source => Source, replaced => Replaced},
    Request =
        case SourceFile of
            undefined -> Request0;
            _ -> Request0#{source_path => SourceFile}
        end,
    port_roundtrip(
        Port, Request, reshape, ?REINDENT_TIMEOUT_MS, fun handle_reindent_response/1, port
    );
reshape_method_source(_Port, _Source, _Replaced, _SourceFile) ->
    {error, bad_argument, <<"reshape_method_source: source and replaced must be binary">>}.

-doc """
The complete method definition for `Source' patching `Selector' (BT-4911).

`Source' is a full definition (returned unchanged) or a bare method body, in
which case the compiler synthesises the `Selector => ' header in front of it
(after any leading comments). The same rule `compile_method' applies, exposed
for callers that splice the definition into a file themselves rather than
compiling it. With `Standing', the text of the method that is replaced and whether
`Source' is all there is to the new one, the result keeps the old one's `///' comment and
`@expect' as `compile_method' does (`whole_method', BT-7103).
Pure text transform: parse problems are not reported here, except
that a keyword or binary method without its header has no complete definition
and is `{error, missing_header, Message}` (BT-6902).
""".
-spec complete_method_source(port(), binary(), binary(), {binary(), boolean()} | undefined) ->
    {ok, binary()} | {error, missing_header | port_error | bad_argument, binary()}.
complete_method_source(Port, Source, Selector, Standing) when
    is_binary(Source), is_binary(Selector)
->
    Request0 = #{command => complete_method_source, source => Source, selector => Selector},
    Request =
        case Standing of
            undefined -> Request0;
            {Text, Whole} -> Request0#{standing => Text, whole_method => Whole}
        end,
    port_roundtrip(
        Port,
        Request,
        complete_method_source,
        ?REINDENT_TIMEOUT_MS,
        fun handle_complete_method_response/1,
        port
    );
complete_method_source(_Port, _Source, _Selector, _Standing) ->
    {error, bad_argument, <<"complete_method_source: source and selector must be binary">>}.

-spec handle_reindent_response(map()) -> {ok, binary()} | {error, port_error, binary()}.
handle_reindent_response(#{status := ok, source := Source}) when is_binary(Source) ->
    {ok, Source};
handle_reindent_response(Other) ->
    unexpected_port_response("Unexpected reindent response", Other).

-spec handle_complete_method_response(map()) ->
    {ok, binary()} | {error, missing_header | port_error, binary()}.
handle_complete_method_response(#{
    status := error, reason := missing_header, diagnostics := [#{message := Message} | _]
}) ->
    {error, missing_header, Message};
handle_complete_method_response(#{status := error, diagnostics := [#{message := Message} | _]}) ->
    {error, port_error, Message};
handle_complete_method_response(Other) ->
    handle_reindent_response(Other).

%% Normalise an atom-or-binary identifier to a binary.
%%
%% This is the same two-clause shape as `beamtalk_text:to_binary/1`
%% (the runtime-side canonical helper covering atom/binary/list/other), but it
%% deliberately stays local rather than delegating: `beamtalk_compiler` is a
%% peer of `beamtalk_runtime`, not a dependent (ADR 0022 — "the compiler has
%% no dependency on the runtime"), so it cannot reach `beamtalk_text` without
%% breaking that boundary. Every call site here guards
%% `is_atom(X) orelse is_binary(X)` before calling this, so the list/other
%% case `beamtalk_text:to_binary/1` handles can never actually be reached from
%% this module — this is a narrower, correctly-scoped function, not an
%% incomplete copy of the wider one. Pinned by
%% `beamtalk_compiler_port_tests:to_binary_test_/0` so a future edit can't
%% silently narrow or widen it.
-spec to_binary(atom() | binary()) -> binary().
to_binary(A) when is_atom(A) -> atom_to_binary(A, utf8);
to_binary(B) when is_binary(B) -> B.

-doc "Close the compiler port. One whose program has ended may be closed already.".
-spec close(port()) -> true.
close(Port) ->
    try
        port_close(Port)
    catch
        error:badarg -> true
    end.

%%% Internal functions

-doc """
Handle ETF response from the compiler port.
Handles class_definition, method_definition, and type_alias_definition
responses (ADR 0108 Phase 8). Diagnostics in error responses are maps with
`message', `line', and optional `hint'.
""".
-spec handle_response(map()) ->
    {ok, binary(), [warning()], expression_info()}
    | {ok, class_definition, map()}
    | {ok, method_definition, map()}
    | {ok, protocol_definition, map()}
    | {ok, type_alias_definition, map()}
    | {error, [map()]}.
handle_response(
    #{
        status := ok,
        kind := class_definition,
        core_erlang := CoreErlang,
        module_name := ModuleName,
        classes := Classes,
        warnings := Warnings
    } = Response
) ->
    PrettyCore = maybe_pretty_core(CoreErlang),
    %% ADR 0108 hot-reload re-check trigger: the alias names this REPL-inline
    %% class definition's annotations transitively referenced — `[]` when
    %% omitted (an older compiler-port binary predating this field). Forwarded
    %% so `beamtalk_repl_compiler` can register `beamtalk_alias_xref`
    %% dependency edges for it, mirroring
    %% `beamtalk_compiler_server:handle_compile_response/1`'s identical field.
    ReferencedAliases = maps:get(referenced_aliases, Response, []),
    BaseInfo = #{
        core_erlang => PrettyCore,
        module_name => ModuleName,
        classes => Classes,
        warnings => Warnings,
        referenced_aliases => ReferencedAliases
    },
    %% Forward trailing_core_erlang when present (inline class + trailing expressions)
    ClassInfo =
        % elp:fixme W0032 maps:find with complex branch logic
        case maps:find(trailing_core_erlang, Response) of
            {ok, TrailingCoreErlang} ->
                %% The trailing statements' facts, as for a plain
                %% expression (BT-5833, BT-5834).
                BaseInfo#{
                    trailing_core_erlang => TrailingCoreErlang,
                    trailing_expression_info => expression_info(Response)
                };
            error ->
                BaseInfo
        end,
    {ok, class_definition, ClassInfo};
handle_response(
    #{
        status := ok,
        kind := method_definition,
        class_name := ClassName,
        selector := Selector,
        is_class_method := IsClassMethod,
        method_source := MethodSource,
        warnings := Warnings
    } = Response
) ->
    %% ADR 0105 Phase 1: return_type/param_types carry the compiled
    %% method's declared signature so the workspace can capture it into the
    %% signature-generation store before the patch installs. Defaulted so an
    %% older compiler-port binary that omits these keys still decodes.
    ReturnType = maps:get(return_type, Response, <<"Dynamic">>),
    ParamTypes = maps:get(param_types, Response, []),
    {ok, method_definition, #{
        class_name => ClassName,
        selector => Selector,
        is_class_method => IsClassMethod,
        method_source => MethodSource,
        commented_method_source => maps:get(commented_method_source, Response, MethodSource),
        header_warnings => maps:get(header_warnings, Response, []),
        return_type => ReturnType,
        param_types => ParamTypes,
        warnings => Warnings
    }};
%% Protocol definition response
handle_response(
    #{
        status := ok,
        kind := protocol_definition,
        core_erlang := CoreErlang,
        module_name := ModuleName,
        protocols := Protocols,
        warnings := Warnings
    } = Response
) ->
    PrettyCore = maybe_pretty_core(CoreErlang),
    %% ADR 0108 hot-reload re-check trigger: see the class-definition clause above's identical field —
    %% a REPL-inline protocol definition's own method-signature annotations
    %% get the same forwarding so `beamtalk_repl_compiler` can register the
    %% same `beamtalk_alias_xref` dependency edges a class-defining compile
    %% gets.
    ReferencedAliases = maps:get(referenced_aliases, Response, []),
    {ok, protocol_definition, #{
        core_erlang => PrettyCore,
        module_name => ModuleName,
        protocols => Protocols,
        warnings => Warnings,
        referenced_aliases => ReferencedAliases
    }};
%% ADR 0108 Phase 8: type alias definition response — no
%% core_erlang, since an alias erases entirely at resolution time and has no
%% runtime representation to compile (ADR 0108 Semantics).
handle_response(
    #{
        status := ok,
        kind := type_alias_definition,
        alias_name := AliasName,
        expansion := Expansion,
        doc_comment := DocComment,
        warnings := Warnings
    } = Response
) ->
    %% `DocComment` decodes as the atom `undefined` (Rust's `None`) or a
    %% binary (Rust's `Some(text)`) — passed through as-is. `params` (ADR
    %% 0164) is the declared type parameter names; a compiler that predates
    %% it sends none, which reads as no parameters. `recursive` (BT-6625) is
    %% whether the alias is in a cycle of the alias reference graph, decided by
    %% the compiler over the turn's registry; absent reads as not recursive.
    {ok, type_alias_definition, #{
        alias_name => AliasName,
        params => maps:get(params, Response, []),
        recursive => maps:get(recursive, Response, false) =:= true,
        expansion => Expansion,
        doc_comment => DocComment,
        warnings => Warnings
    }};
handle_response(#{status := ok, core_erlang := CoreErlang, warnings := Warnings} = Response) ->
    PrettyCore = maybe_pretty_core(CoreErlang),
    {ok, PrettyCore, Warnings, expression_info(Response)};
handle_response(#{status := error, diagnostics := Diagnostics}) ->
    {error, normalize_diagnostics(Diagnostics)};
handle_response(Other) ->
    unexpected_diag_response("Unexpected compiler response", Other).

%% BT-4911: what the compiler learned about the source's top-level statements,
%% so the workspace never re-parses it. The same keys for `compile_expression'
%% and `compile_expression_trace': `assigned_var' (plain only) is the binary
%% name of the variable a single `name := ...' statement assigns, or `none';
%% `step_assignments' is one such entry per statement (BT-5833) and
%% `step_classes' the static class name of each statement's value, or `none'
%% (BT-5834). A response from an older port binary that omits a key decodes as
%% "no assignment" / no statements.
-spec expression_info(map()) -> expression_info().
expression_info(Response) ->
    #{
        assigned_var => maps:get(assigned_var, Response, none),
        step_assignments => maps:get(step_assignments, Response, []),
        step_classes => maps:get(step_classes, Response, [])
    }.

-doc """
Handle ETF response from a resolve_completion_type request.
Returns `{ok, ClassName}' when the class name is a known existing atom,
or `{error, type_unknown}' for not-found or malformed responses.
""".
-spec handle_resolve_response(map()) -> {ok, atom()} | {error, type_unknown}.
handle_resolve_response(#{status := ok, class_name := ClassName}) when is_binary(ClassName) ->
    try binary_to_existing_atom(ClassName, utf8) of
        Atom -> {ok, Atom}
    catch
        error:badarg -> {error, type_unknown}
    end;
handle_resolve_response(_) ->
    {error, type_unknown}.

-doc """
Handle ETF response from a find_all_sends_in_source request.
Returns `{ok, [Send]}' on success (each `Send' a
`#{selector := binary(), line := pos_integer(), recv := atom(),
target_module := binary()}' map, passed through unchanged — `target_module' is
the native module an `erlang_ffi' send targets, `<<>>' otherwise),
`{error, [Diagnostic]}' on failure.
""".
-spec handle_all_sends_response(map()) -> {ok, [map()]} | {error, [map()]}.
handle_all_sends_response(#{status := ok, sends := Sends}) when is_list(Sends) ->
    {ok, Sends};
handle_all_sends_response(#{status := error, diagnostics := Diagnostics}) ->
    {error, normalize_diagnostics(Diagnostics)};
handle_all_sends_response(Other) ->
    unexpected_diag_response("Unexpected all-sends response", Other).

-doc """
Handle ETF response from a find_names_in_source request.
Returns `{ok, [Name]}' on success (each `Name' passed through unchanged),
`{error, [Diagnostic]}' on failure.
""".
-spec handle_names_response(map()) -> {ok, [map()]} | {error, [map()]}.
handle_names_response(#{status := ok, names := Names}) when is_list(Names) ->
    {ok, Names};
handle_names_response(#{status := error, diagnostics := Diagnostics}) ->
    {error, normalize_diagnostics(Diagnostics)};
handle_names_response(Other) ->
    unexpected_diag_response("Unexpected names response", Other).

-doc "Handle ETF response from a statement_texts request.".
-spec handle_statements_response(map()) -> {ok, [binary()]} | {error, [map()]}.
handle_statements_response(#{status := ok, statements := [_ | _] = Statements}) ->
    {ok, Statements};
handle_statements_response(#{status := error, diagnostics := Diagnostics}) ->
    {error, normalize_diagnostics(Diagnostics)};
handle_statements_response(Other) ->
    unexpected_diag_response("Unexpected statements response", Other).

-doc "Handle ETF response from an input_finished request.".
-spec handle_input_finished_response(map()) -> {ok, boolean()} | {error, [map()]}.
handle_input_finished_response(#{status := ok, finished := Finished}) when is_boolean(Finished) ->
    {ok, Finished};
handle_input_finished_response(#{status := error, diagnostics := Diagnostics}) ->
    {error, normalize_diagnostics(Diagnostics)};
handle_input_finished_response(Other) ->
    unexpected_diag_response("Unexpected input-finished response", Other).

-doc """
Handle ETF response from a find_announce_sites_in_source request.
Returns `{ok, [Site]}' on success (each `Site' a
`#{selector := binary(), line := pos_integer(), announcement_class := binary()}'
map, passed through unchanged), `{error, [Diagnostic]}' on failure.
""".
-spec handle_announce_sites_response(map()) -> {ok, [map()]} | {error, [map()]}.
handle_announce_sites_response(#{status := ok, sites := Sites}) when is_list(Sites) ->
    {ok, Sites};
handle_announce_sites_response(#{status := error, diagnostics := Diagnostics}) ->
    {error, normalize_diagnostics(Diagnostics)};
handle_announce_sites_response(Other) ->
    unexpected_diag_response("Unexpected announce-sites response", Other).

-doc """
Handle ETF response from a find_field_readers/writers_in_source request.
Returns `{ok, [Line]}' on success, `{error, [Diagnostic]}' on
failure. `Label' is used only to disambiguate the unexpected-response log line.
""".
-spec handle_field_response(map(), binary()) -> {ok, [pos_integer()]} | {error, [map()]}.
handle_field_response(#{status := ok, lines := Lines}, _Label) when is_list(Lines) ->
    {ok, Lines};
handle_field_response(#{status := error, diagnostics := Diagnostics}, _Label) ->
    {error, normalize_diagnostics(Diagnostics)};
handle_field_response(Other, Label) ->
    unexpected_diag_response({"Unexpected ~ts response", [Label]}, Other).

-doc """
Handle ETF response from a find_ffi_sites_in_source request.
Returns `{ok, [Line]}' on success, `{error, [Diagnostic]}' on failure.
""".
-spec handle_ffi_sites_response(map()) -> {ok, [pos_integer()]} | {error, [map()]}.
handle_ffi_sites_response(#{status := ok, lines := Lines}) when is_list(Lines) ->
    {ok, Lines};
handle_ffi_sites_response(#{status := error, diagnostics := Diagnostics}) ->
    {error, normalize_diagnostics(Diagnostics)};
handle_ffi_sites_response(Other) ->
    unexpected_diag_response("Unexpected ffi-sites response", Other).

-doc """
Normalize a list of diagnostics to a uniform list of maps. The port
returns maps with `message', `line', `hint'.
Plain binaries (legacy/protocol errors) are wrapped as `#{message => Bin}'.
""".
-spec normalize_diagnostics([term()]) -> [map()].
normalize_diagnostics(Diagnostics) when is_list(Diagnostics) ->
    [normalize_diagnostic(D) || D <- Diagnostics].

-spec normalize_diagnostic(term()) -> map().
normalize_diagnostic(D) when is_map(D) ->
    %% Ensure `message` is present and binary
    Msg0 = maps:get(message, D, <<"Unknown diagnostic">>),
    MsgBin = ensure_binary(Msg0),
    D#{message := MsgBin};
normalize_diagnostic(D) when is_binary(D) -> #{message => D};
normalize_diagnostic(D) ->
    #{message => iolist_to_binary(io_lib:format("~p", [D]))}.

-spec ensure_binary(term()) -> binary().
ensure_binary(B) when is_binary(B) -> B;
ensure_binary(Other) -> iolist_to_binary(io_lib:format("~p", [Other])).

%% Try to pretty-print textual Core Erlang using Erlang's core parser/pretty-printer.
%% Falls back to the original Core Erlang text on any failure.
-spec maybe_pretty_core(binary()) -> binary().
maybe_pretty_core(CoreErlang) when is_binary(CoreErlang) ->
    try
        {ok, CoreModule} = beamtalk_core_text:parse(CoreErlang),
        Formatted = core_pp:format(CoreModule),
        %% Halve indentation from 4-space to 2-space and return binary.
        halve_indent(iolist_to_binary(Formatted))
    catch
        _:_ -> CoreErlang
    end;
maybe_pretty_core(Other) when not is_binary(Other) -> erlang:error(badarg).

-doc "Reduce Core Erlang indentation from 4 spaces per level to 2 spaces per level.".
-spec halve_indent(binary()) -> binary().
halve_indent(Bin) ->
    Lines = binary:split(Bin, <<"\n">>, [global]),
    Normalized = [halve_leading_spaces(Line) || Line <- Lines],
    iolist_to_binary(lists:join(<<"\n">>, Normalized)).

-spec halve_leading_spaces(binary()) -> binary().
halve_leading_spaces(Line) ->
    {N, Rest} = count_leading_spaces(Line, 0),
    Indent = binary:copy(<<" ">>, N div 2),
    <<Indent/binary, Rest/binary>>.

-spec count_leading_spaces(binary(), non_neg_integer()) -> {non_neg_integer(), binary()}.
count_leading_spaces(<<" ", Rest/binary>>, N) -> count_leading_spaces(Rest, N + 1);
count_leading_spaces(Rest, N) -> {N, Rest}.

-doc """
Find the compiler binary.
Looks for the binary in the cargo target directory first (development),
then falls back to PATH.
""".
find_compiler_binary() ->
    case find_binary(?COMPILER_BIN_ENV, ?COMPILER_BIN) of
        {ok, Path} -> Path;
        error -> error({compiler_not_found, not_found_text()})
    end.

-doc """
The `beamtalk` command of this toolchain, found as the compiler binary is: the
command that started the workspace names itself in `BEAMTALK_CLI_BIN`.
""".
-spec cli_binary() -> {ok, file:filename()} | error.
cli_binary() ->
    find_binary("BEAMTALK_CLI_BIN", "beamtalk").

-spec find_binary(string(), string()) -> {ok, file:filename()} | error.
find_binary(EnvVar, Name) ->
    case lists:search(fun filelib:is_regular/1, candidates(EnvVar, Name)) of
        {value, Path} ->
            {ok, Path};
        false ->
            case os:find_executable(Name) of
                false -> error;
                Path -> {ok, Path}
            end
    end.

-doc "Where `find_binary/2' looks before PATH.".
-spec candidates(string(), string()) -> [file:filename()].
candidates(EnvVar, Name) ->
    %% The environment (set by the CLI for installed mode), then the release this node
    %% runs, then the cargo target directory (development mode), then PATH.
    ExeName =
        case os:type() of
            {win32, _} -> Name ++ ".exe";
            _ -> Name
        end,
    Target = filename:join(find_project_root(), "target"),
    [Path || Path <- [os:getenv(EnvVar, "")], Path =/= ""] ++
        [filename:join(Dir, ExeName) || Name =:= ?COMPILER_BIN, Dir <- release_bin_dirs()] ++
        [
            filename:join([Target, "debug", ExeName]),
            filename:join([Target, "release", ExeName])
        ].

-doc """
The `bin` directory of the release that this application is in, where `beamtalk release`
puts the compiler (BT-5166). Nothing else tells a node of a release where it is.
""".
-spec release_bin_dirs() -> [file:filename()].
release_bin_dirs() ->
    case code:lib_dir(beamtalk_compiler) of
        {error, bad_name} ->
            [];
        %% <release>/lib/beamtalk_compiler-<version>
        LibDir ->
            Root = filename:dirname(filename:dirname(LibDir)),
            [filename:join(Root, "bin")]
    end.

-doc "Find the project root by looking for Cargo.toml.".
find_project_root() ->
    Cwd = filename:absname(""),
    find_project_root(Cwd).

find_project_root(Dir) ->
    %% Check if we've reached the filesystem root (portable: works on "/" and "C:\")
    case filename:dirname(Dir) of
        Dir ->
            %% dirname(Dir) == Dir means we're at the root — fallback to cwd
            filename:absname("");
        Parent ->
            case filelib:is_regular(filename:join(Dir, "Cargo.toml")) of
                true -> Dir;
                false -> find_project_root(Parent)
            end
    end.
