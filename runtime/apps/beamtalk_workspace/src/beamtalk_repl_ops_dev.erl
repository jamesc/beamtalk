%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_dev).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Op handlers for complete, describe, and show-codegen operations.

Extracted from beamtalk_repl_server.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([handle/4, handle_term/4, run_tests/1, tested_with_unsaved_files/1]).

-include_lib("kernel/include/logger.hrl").

%% How long the `statements` op waits for the compiler.
-define(STATEMENTS_TIMEOUT_MS, 5000).

%% The same for `input-finished`: someone has pressed Enter and waits.
-define(INPUT_FINISHED_TIMEOUT_MS, 1000).

%% Export internals for white-box testing of the binding-lookup pipeline.
-ifdef(TEST).
-export([
    get_session_bindings/1,
    get_session_alias_names/1,
    validate_selector_if_present/3,
    %% White-box test of the diagnostics `mode` normalisation that
    %% mirrors the Elixir facade at the Erlang op boundary.
    normalize_diagnostics_mode/1,
    %% White-box test of the diagnostics side-effect-free compile path.
    diagnostics_for/3,
    base_protocol_response/1,
    list_class_methods_for_ws/1,
    list_inherited_methods_for_ws/1
]).
-endif.

-doc """
Handle complete/describe/statements/input-finished/show-codegen/methods/inherited-methods/list-classes/
test/test-all/cancel-tests/erlang-help/erlang-complete ops for the WebSocket transport —
encodes the term result to JSON at the edge.
""".
-spec handle(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) -> binary().
handle(Op, Params, Msg, SessionPid) ->
    beamtalk_repl_ops:encode(handle_term(Op, Params, Msg, SessionPid), Msg).

-doc """
Term-returning handler for the developer read-surface ops (ADR 0085).

Returns `{completions, [binary()]}`, `{docs, binary()}`,
`{codegen, CoreErlang, Warnings}`, `{methods, Methods, StateVars}`,
`{inherited_methods, Methods}`, `{class_list, [ClassInfo]}`,
`{test_results, TestResult}`, `{describe, Ops, Versions}`, `{value, JsonValue}`
(`list-tests`, `reload-findings`, `statements`, `input-finished`), or `{error, #beamtalk_error{}}` —
no JSON in this path.
""".
-spec handle_term(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
handle_term(<<"complete">>, Params, Msg, SessionPid) ->
    handle_complete(Params, Msg, SessionPid);
handle_term(<<"hover">>, Params, Msg, SessionPid) ->
    handle_hover(Params, Msg, SessionPid);
handle_term(<<"diagnostics">>, Params, Msg, SessionPid) ->
    handle_diagnostics(Params, Msg, SessionPid);
handle_term(<<"statements">>, Params, _Msg, _SessionPid) ->
    {value, #{<<"statements">> => statements(maps:get(<<"code">>, Params, <<>>))}};
handle_term(<<"input-finished">>, Params, _Msg, _SessionPid) ->
    handle_input_finished(maps:get(<<"code">>, Params, <<>>));
handle_term(<<"reload-findings">>, _Params, _Msg, _SessionPid) ->
    handle_reload_findings();
handle_term(<<"erlang-complete">>, Params, _Msg, _SessionPid) ->
    handle_erlang_complete(Params);
handle_term(<<"erlang-help">>, Params, _Msg, _SessionPid) ->
    handle_erlang_help(Params);
handle_term(<<"show-codegen">>, Params, _Msg, SessionPid) ->
    handle_show_codegen(Params, SessionPid);
handle_term(<<"methods">>, Params, _Msg, _SessionPid) ->
    %% Return instance and class-side methods for a loaded class.
    ClassBin = maps:get(<<"class">>, Params, <<>>),
    Methods = list_class_methods_for_ws(ClassBin),
    StateVars = list_state_vars_for_ws(ClassBin),
    {methods, Methods, StateVars};
handle_term(<<"inherited-methods">>, Params, _Msg, _SessionPid) ->
    %% Return inherited (non-local) instance and class-side methods
    %% for a loaded class, each attributed to its defining class. Kept as a
    %% separate op (rather than a flag on "methods") so the sidebar's eager
    %% per-class-item fetch — already paid via "methods" on first expand —
    %% is unaffected; this op is only called when the sidebar's new lazy
    %% "Inherited" group is itself expanded.
    ClassBin = maps:get(<<"class">>, Params, <<>>),
    Methods = list_inherited_methods_for_ws(ClassBin),
    {inherited_methods, Methods};
handle_term(<<"list-classes">>, Params, _Msg, _SessionPid) ->
    handle_list_classes(Params);
handle_term(<<"test">>, Params, _Msg, _SessionPid) ->
    %% BT-5728: with a `run` id the run is stoppable through `cancel-tests`.
    beamtalk_repl_test_runs:run(run_param(Params), fun() ->
        tested_with_unsaved_files(run_tests(Params))
    end);
handle_term(<<"test-all">>, Params, _Msg, _SessionPid) ->
    beamtalk_repl_test_runs:run(run_param(Params), fun() ->
        property_options(Params, fun() ->
            tested_with_unsaved_files(
                profiled(Params, fun() ->
                    case maps:get(replay, beamtalk_test_case:property_options()) of
                        undefined -> run_test_op(undefined);
                        Token -> run_replay_op(Token)
                    end
                end)
            )
        end)
    end);
handle_term(<<"cancel-tests">>, Params, _Msg, SessionPid) ->
    %% BT-5934: an alias of `interrupt {target}` for a run id; a connection that
    %% did not opt in to request jobs has none registered, so only the run is stopped.
    Run = run_param(Params),
    case maps:get(<<"leave">>, Params, false) of
        true when is_binary(Run) -> leave_run(Run, SessionPid);
        _ -> beamtalk_repl_test_runs:cancel(Run, SessionPid)
    end;
handle_term(<<"list-tests">>, _Params, _Msg, _SessionPid) ->
    %% Discover loaded TestCase subclasses + their selectors for the
    %% cockpit's test-runner pane. Pure reflection over the class registry — runs
    %% NO test code — so it is a `:read` op (the Observer may list tests). The
    %% discovery maps are projected to the binary-keyed wire shape so the result
    %% travels as a `{value, _}` term (consumed live over distribution, or encoded
    %% as JSON identity at the WebSocket edge).
    Discovered = beamtalk_test_runner:discover_tests(),
    Classes = [
        #{
            <<"class">> => maps:get(class, T),
            <<"selectors">> => maps:get(selectors, T)
        }
     || T <- Discovered
    ],
    {value, #{<<"classes">> => Classes}};
handle_term(<<"load-tests">>, Params, _Msg, _SessionPid) ->
    case Params of
        #{<<"class">> := Class} when not is_binary(Class) ->
            {error,
                beamtalk_repl_errors:make(
                    argument_error, 'TestRunner', <<"load-tests: `class` must be a class name">>
                )};
        #{<<"background">> := true} ->
            with_project_tests(fun() ->
                load_tests_in_background(run_param(Params), maps:get(<<"class">>, Params, all))
            end);
        #{<<"class">> := Class} ->
            with_project_tests(fun() ->
                beamtalk_repl_test_runs:run(run_param(Params), fun() -> handle_load_tests(Class) end)
            end);
        #{} ->
            beamtalk_repl_test_runs:run(run_param(Params), fun() -> handle_load_tests(all) end)
    end;
handle_term(<<"describe">>, _Params, _Msg, _SessionPid) ->
    Ops = describe_ops(),
    BeamtalkVsnBin = beamtalk_version:app_vsn(beamtalk_workspace),
    Versions = #{
        %% Bumped to 2.0 — removed deprecated ops docs/load-file/reload/modules.
        %% Shared with beamtalk_version:get/0 via the ?PROTOCOL_VERSION
        %% macro (beamtalk.hrl) — no more hand-synced literals.
        <<"protocol">> => ?PROTOCOL_VERSION,
        <<"beamtalk">> => BeamtalkVsnBin
    },
    {describe, Ops, Versions}.

-spec handle_complete(map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
handle_complete(Params, Msg, SessionPid) ->
    Code = maps:get(<<"code">>, Params, <<>>),
    %% New protocol includes "cursor" field — Code is the full line up to cursor.
    %% Old protocol omits "cursor" — Code is a bare prefix (backward compat).
    Completions =
        case maps:is_key(<<"cursor">>, Params) of
            true ->
                %% Completions run on a separate WebSocket session with no user bindings.
                %% If the client passes its main session ID, resolve bindings from that session
                %% so instance-method completions work for bound actor variables.
                %% Session is decoded into Msg by the protocol layer and stripped
                %% from Params — use get_session(Msg), NOT maps:get(<<"session">>, Params).
                BindingPid = binding_pid(Msg, SessionPid),
                Bindings = eval_bindings(BindingPid),
                %% This session's live type alias names (cross-turn carried-over
                %% + current-turn `type Name = ...` declarations), offered alongside
                %% class/protocol names in type-annotation position.
                AliasNames = get_session_alias_names(BindingPid),
                beamtalk_repl_ops_dev_complete:get_context_completions(
                    Code, Bindings, AliasNames, self_context(Params)
                );
            false ->
                beamtalk_repl_ops_dev_complete:get_completions(Code)
        end,
    {completions, Completions}.

-spec handle_hover(map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
handle_hover(Params, Msg, SessionPid) ->
    %% Live-image hover for the cockpit CodeMirror editors. `code` is
    %% the editor line up to (and including) the hovered token; the optional
    %% `before` (lines above it) and `suffix` (text after it) let a hovered
    %% keyword part (`fetch:` in `X fetch: a options: b`, possibly split across
    %% lines) resolve the FULL keyword selector (BT-4343). We resolve the token against the LIVE class registry — a bare
    %% class name → its docs, a `Receiver selector` pair (unary, or every
    %% keyword of the send) → that method's docs — and format signature +
    %% doc-comment markdown via beamtalk_repl_docs, the SAME live doc engine the
    %% REPL `:help` uses (no forked hover engine; the static LSP path in
    %% hover_provider.rs reads on-disk ASTs and so cannot see REPL-defined or
    %% live-patched classes — this can). Pure reflection, runs no user code, so
    %% it is a `:read` op (the Observer may hover).
    Code = maps:get(<<"code">>, Params, <<>>),
    Before = binary_param(<<"before">>, Params),
    Suffix = binary_param(<<"suffix">>, Params),
    SelfCtx = self_context(Params),
    case Code of
        <<>> ->
            {docs, <<>>};
        _ ->
            %% Resolve bindings the same way `complete` does so an instance
            %% receiver that is a bound variable classifies. Hover is
            %% answered on a side WebSocket session with no user bindings, so we
            %% resolve the caller's main session via the protocol-decoded id.
            Bindings = eval_bindings(binding_pid(Msg, SessionPid)),
            {docs,
                beamtalk_repl_ops_dev_complete:hover_docs(Before, Code, Suffix, Bindings, SelfCtx)}
    end.

-spec handle_diagnostics(map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
handle_diagnostics(Params, Msg, SessionPid) ->
    %% Parse-only diagnostics for the cockpit CodeMirror editors. `code`
    %% is the FULL editor buffer (not a line prefix). We run the compiler's
    %% side-effect-free `diagnostics/2` path — parse + semantic check via the
    %% Rust port's `diagnostics` command — which compiles for DIAGNOSIS ONLY: it
    %% emits no module, installs nothing, never touches the image or the
    %% ChangeLog, and runs no user code. That makes it safe to fire on every
    %% keystroke and a `:read` op (the Observer may see diagnostics). Each entry
    %% carries byte-offset `start`/`end` spans + a `severity` + a `message`; the
    %% client maps spans to editor positions and severities to squiggles.
    %% `mode` selects the parse grammar: <<"expression">> (default,
    %% top-level script — the Workspace + REPL editors) or <<"method">> (a bare
    %% method body — the System Browser method editor, where the `=>` body
    %% separator is not a valid top-level token).
    Code = maps:get(<<"code">>, Params, <<>>),
    %% Normalise an unknown-binary `mode` to <<"expression">> here, at
    %% the Erlang op boundary, mirroring the Elixir `BtAttach.Facade` (which maps
    %% anything but "method" to "expression"). Without this, an unknown binary
    %% (e.g. <<"foo">>) flowed straight to the Rust port, which only special-cases
    %% "method" and treats everything else as expression mode — so the runtime
    %% behaviour was already correct, but the Erlang boundary was more permissive
    %% than the facade. A non-binary `mode` is passed through unchanged so it
    %% still degrades to `[]` via the `diagnostics_for/3` catch-all.
    Mode = normalize_diagnostics_mode(maps:get(<<"mode">>, Params, <<"expression">>)),
    %% Optional `source_path` (BT-4583): the file a file-backed editor buffer
    %% edits. The compiler checks the buffer under that file's project scope
    %% (its `beamtalk.toml` `[diagnostics]` table, cross-file type aliases, FFI
    %% registry) — the scope `load-project` compiles the same file with. Scratch
    %% buffers and REPL input send no path and keep the port-process scope.
    SourcePath = binary_param(<<"source_path">>, Params),
    Options =
        case {Mode, SourcePath} of
            %% A buffer an eval would compile (BT-6877): check it against the
            %% names that eval would have.
            {<<"expression">>, <<>>} when is_binary(Code) ->
                session_options(Code, binding_pid(Msg, SessionPid));
            {_, <<>>} ->
                #{};
            _ ->
                #{source_path => SourcePath}
        end,
    {diagnostics, diagnostics_for(Code, Mode, Options)}.

%% The session whose names a request is about: the one the message names (a
%% client's side connection), else the connection's own.
-spec binding_pid(beamtalk_repl_protocol:protocol_msg(), pid()) -> pid().
binding_pid(Msg, SessionPid) ->
    beamtalk_session_table:resolve_pid(beamtalk_repl_protocol:get_session(Msg), SessionPid).

%% The bindings an eval in this session sees. Session locals shadow workspace
%% `bind:as:` entries.
-spec eval_bindings(pid()) -> map().
eval_bindings(SessionPid) ->
    maps:merge(get_workspace_bindings(), get_session_bindings(SessionPid)).

%% The compiler options that give a diagnostics check of `Code` the session context
%% an eval passes to the compiler: binding names (never values) and the type
%% aliases declared in earlier turns.
-spec session_options(binary(), pid()) -> map().
session_options(Code, SessionPid) ->
    #{
        known_vars => beamtalk_repl_compiler:known_vars(Code, eval_bindings(SessionPid)),
        known_type_aliases => get_session_alias_sources(SessionPid)
    }.

%% The parts of `Code` to `eval` one after the other. All of it as one part when the
%% compiler gives no answer: the `eval` of it then says what is wrong.
-spec statements(binary()) -> [binary()].
statements(Code) ->
    case beamtalk_compiler:statement_texts(Code, ?STATEMENTS_TIMEOUT_MS) of
        {ok, Statements} -> Statements;
        {error, _} -> [Code]
    end.

-spec handle_input_finished(term()) -> beamtalk_repl_ops:op_result().
handle_input_finished(Code) ->
    case beamtalk_compiler:input_finished(Code, ?INPUT_FINISHED_TIMEOUT_MS) of
        {ok, Finished} ->
            {value, #{<<"finished">> => Finished}};
        {error, [#{message := Message} | _]} ->
            {error, beamtalk_repl_errors:make(compile_error, 'REPL', Message)}
    end.

-spec handle_reload_findings() -> beamtalk_repl_ops:op_result().
handle_reload_findings() ->
    %% (ADR 0105 surface-parity gap): request/response snapshot read
    %% of the live reload-induced findings store, mirroring the
    %% workspace/cockpit UI's dist-attached `reload_findings` initial-mount
    %% read (`editors/liveview/lib/bt_attach/workspace.ex:reload_findings/0`,
    %% a raw `:rpc.call/4` to `beamtalk_workspace_findings_store:all/0`). This
    %% is the curated op-layer equivalent for surfaces that are *not*
    %% dist-attached (LSP) so they can seed pre-existing findings on attach
    %% instead of only ever receiving new ones via the `reload_check` push —
    %% see `beamtalk_workspace_findings_store`'s moduledoc for why the store
    %% is the sole source of truth every surface publishes from.
    %%
    %% Projected to the binary-keyed wire shape up front (like `list-tests`)
    %% so the result travels as a `{value, _}` term — consumed live
    %% over distribution, or encoded as JSON identity at the WebSocket edge —
    %% reusing `encode_reload_finding/1`, the exact per-finding shape the
    %% `reload_check` push frame's `findings` field already uses, so a client
    %% that reads this snapshot and then applies live pushes never sees the
    %% two disagree on shape.
    Findings = [
        beamtalk_repl_protocol:encode_reload_finding(F)
     || F <- beamtalk_workspace_findings_store:all()
    ],
    {value, #{<<"findings">> => Findings}}.

-spec handle_erlang_complete(map()) -> beamtalk_repl_ops:op_result().
handle_erlang_complete(Params) ->
    %% Tab completion for `:h Erlang <module>` and `:h Erlang <mod> <fn>`.
    Prefix = maps:get(<<"prefix">>, Params, <<>>),
    ModuleBin = beamtalk_repl_params:nonempty_or_undefined(
        maps:get(<<"module">>, Params, undefined)
    ),
    Completions =
        case ModuleBin of
            undefined ->
                %% Complete module names
                All = beamtalk_erlang_help:available_modules(),
                [M || M <- All, binary:match(M, Prefix) =:= {0, byte_size(Prefix)}];
            _ ->
                %% Complete function names within a module.
                %% Use beamtalk_erlang_help to avoid triggering module autoload during completion.
                case beamtalk_text:to_existing_atom(ModuleBin) of
                    {ok, Module} ->
                        %% get_object_code avoids autoload and on_load side effects.
                        case code:get_object_code(Module) of
                            {Module, _Binary, _Filename} ->
                                %% Module is already loaded; safe to get exports.
                                try Module:module_info(exports) of
                                    Exports ->
                                        Filtered = [
                                            atom_to_binary(F, utf8)
                                         || {F, _A} <- Exports,
                                            not beamtalk_reflection:is_predefined_function(F)
                                        ],
                                        Unique = lists:usort(Filtered),
                                        [
                                            F
                                         || F <- Unique,
                                            binary:match(F, Prefix) =:= {0, byte_size(Prefix)}
                                        ]
                                catch
                                    _:_ -> []
                                end;
                            error ->
                                %% Module not loaded; fall back to empty completions
                                %% to avoid triggering autoload during a read-only operation.
                                []
                        end;
                    error ->
                        []
                end
        end,
    {completions, Completions}.

-spec handle_erlang_help(map()) -> beamtalk_repl_ops:op_result().
handle_erlang_help(Params) ->
    %% `:help Erlang <module>` and `:help Erlang <module> <function>`
    %% Delegates to beamtalk_erlang_help for formatting.
    ModuleBin = maps:get(<<"module">>, Params, <<>>),
    FunctionBin = beamtalk_repl_params:nonempty_or_undefined(
        maps:get(<<"function">>, Params, undefined)
    ),
    case ModuleBin of
        <<>> ->
            {error,
                beamtalk_repl_errors:make(
                    invalid_argument,
                    'REPL',
                    <<"Module name required">>,
                    <<"Usage: :help Erlang <module>">>
                )};
        _ ->
            %% Use binary_to_existing_atom to prevent atom table exhaustion
            %% from repeated queries with typos (atoms are never GC'd).
            case beamtalk_text:to_existing_atom(ModuleBin) of
                {ok, Module} ->
                    Result =
                        case FunctionBin of
                            undefined ->
                                beamtalk_erlang_help:format_module_help(Module);
                            _ ->
                                beamtalk_erlang_help:format_function_help(Module, FunctionBin)
                        end,
                    case Result of
                        {ok, Text} ->
                            {docs, Text};
                        {error, not_found} ->
                            What =
                                case FunctionBin of
                                    undefined ->
                                        iolist_to_binary([
                                            <<"Erlang module '">>, ModuleBin, <<"'">>
                                        ]);
                                    _ ->
                                        iolist_to_binary([
                                            ModuleBin, <<":">>, FunctionBin
                                        ])
                                end,
                            Hint =
                                case FunctionBin of
                                    undefined ->
                                        <<"Check the module name and ensure it is available on the code path.">>;
                                    _ ->
                                        iolist_to_binary([
                                            <<"Use :help Erlang ">>,
                                            ModuleBin,
                                            <<" to see available functions and types.">>
                                        ])
                                end,
                            erlang_not_found_error(What, Hint)
                    end;
                error ->
                    erlang_not_found_error(
                        iolist_to_binary([
                            <<"Erlang module '">>, ModuleBin, <<"'">>
                        ]),
                        <<"Check the module name and ensure it is available on the code path.">>
                    )
            end
    end.

-spec handle_show_codegen(map(), pid()) -> beamtalk_repl_ops:op_result().
handle_show_codegen(Params, SessionPid) ->
    %% Compile expression and return Core Erlang source without evaluating.
    %% Also accepts class+selector to inspect a loaded class method.
    %% `class` takes priority when both are present; empty string is treated as absent.
    ClassBin = beamtalk_repl_params:nonempty_or_undefined(maps:get(<<"class">>, Params, undefined)),
    CodeBin = maps:get(<<"code">>, Params, undefined),
    SelectorBin = beamtalk_repl_params:nonempty_or_undefined(
        maps:get(<<"selector">>, Params, undefined)
    ),
    %% Reject orphaned selector at the Erlang boundary, mirroring the Rust MCP guard,
    %% so behaviour is consistent regardless of which entry point is used.
    case {SelectorBin, ClassBin} of
        {SB, undefined} when SB =/= undefined ->
            {error,
                beamtalk_repl_errors:make(
                    invalid_argument,
                    'REPL',
                    <<"'selector' requires 'class' to be specified">>,
                    <<"Provide 'class' along with 'selector' to inspect a specific method.">>
                )};
        _ ->
            case {ClassBin, CodeBin} of
                {CB, _} when CB =/= undefined ->
                    show_codegen_class_method(CB, SelectorBin);
                {undefined, CB} when CB =/= undefined ->
                    Code = binary_to_list(CB),
                    case Code of
                        [] ->
                            {error,
                                beamtalk_repl_errors:empty_expression(
                                    <<"Enter an expression to compile.">>
                                )};
                        _ ->
                            case beamtalk_repl_shell:show_codegen(SessionPid, Code) of
                                {ok, CoreErlang, Warnings} ->
                                    {codegen, CoreErlang, Warnings};
                                {error, ErrorReason, Warnings} ->
                                    WrappedReason = beamtalk_repl_errors:ensure_structured_error(
                                        ErrorReason
                                    ),
                                    {error, WrappedReason, <<>>, Warnings}
                            end
                    end;
                {undefined, undefined} ->
                    {error,
                        beamtalk_repl_errors:make(
                            empty_expression,
                            'REPL',
                            <<"Missing required parameter">>,
                            <<"Provide 'code' to compile an expression, or 'class' to inspect a loaded class.">>
                        )}
            end
    end.

-spec handle_list_classes(map()) -> beamtalk_repl_ops:op_result().
handle_list_classes(Params) ->
    %% List all available classes with one-line descriptions, built on the System
    %% Browser's `beamtalk_repl_ops_browse:class_row/2` (the same reflection).
    %% `source_file` / `actor_count` let editors (VS Code, LSP) drive class
    %% navigation without the deprecated `modules` op. `source_file` is resolved
    %% from workspace metadata; `actor_count` is a registry lookup for modules in
    %% workspace metadata's loaded set (ADR 0157), so it does not depend on a session.
    %% Validate the filter upfront: resolve a superclass name to an atom if needed.
    case validate_list_classes_filter(maps:get(<<"filter">>, Params, undefined)) of
        {error, BadFilter} ->
            {error,
                beamtalk_repl_errors:make(
                    argument_error,
                    'Object',
                    iolist_to_binary([
                        <<"Unknown filter: '">>,
                        BadFilter,
                        <<"'. Use 'stdlib', 'user', or a class name like 'Value' or 'Actor'.">>
                    ]),
                    other_package_hint(BadFilter)
                )};
        Filter ->
            try beamtalk_runtime_api:all_class_names() of
                Names ->
                    Loaded = beamtalk_repl_modules:loaded(),
                    Rows = lists:filtermap(
                        fun(Name) -> list_classes_row(Name, Loaded, Filter) end, Names
                    ),
                    {class_list,
                        lists:sort(
                            fun(A, B) -> maps:get(<<"name">>, A) =< maps:get(<<"name">>, B) end,
                            Rows
                        )}
            catch
                _:AllClassesErr ->
                    {error,
                        beamtalk_repl_errors:make(
                            runtime_error,
                            'Object',
                            beamtalk_error:format_text("Failed to list classes: ~tp", [
                                AllClassesErr
                            ]),
                            <<"Is the runtime started?">>
                        )}
            end
    end.

%% One `list-classes` row: the browser's `class_row/2` narrowed to the fields
%% list-classes has always carried (`comment` is its `doc`). `source_file` is
%% list-classes' own, resolved from the class's raw module, so it is null for a
%% protocol. `source_origin` and the filter take the module that defines the class,
%% as the browser does: every protocol has the same raw module (BT-6975). Falls back to an
%% empty `Loaded` tracker via `beamtalk_repl_modules:get_actor_count/2`.
-spec list_classes_row(atom(), term(), term()) -> {true, map()} | false.
list_classes_row(Name, Loaded, Filter) ->
    case beamtalk_repl_ops_browse:class_row(Name, sets:new()) of
        false ->
            false;
        {true, Row} ->
            try
                ModName = beamtalk_runtime_api:module_name(Name),
                DefinedIn = beamtalk_repl_ops_browse_origin:origin_module(Name, ModName),
                case should_include_class(Name, none, DefinedIn, Filter) of
                    false ->
                        false;
                    true ->
                        SourceFile = list_classes_source_file(ModName),
                        {true, (maps:with(
                            [
                                <<"name">>,
                                <<"superclass">>,
                                <<"sealed">>,
                                <<"abstract">>,
                                <<"internal">>
                            ],
                            Row
                        ))#{
                            <<"doc">> => maps:get(<<"comment">>, Row),
                            <<"source_file">> => SourceFile,
                            <<"actor_count">> => beamtalk_repl_modules:get_actor_count(
                                ModName, Loaded
                            ),
                            %% stdlib/project/dependency classification for the VS Code
                            %% Workspace Explorer's class filter (ADR 0096).
                            <<"source_origin">> =>
                                beamtalk_repl_row:source_origin_of(Name)
                        }}
                end
            catch
                %% Removed since the names were read.
                error:#{error := #beamtalk_error{kind = class_not_found}} ->
                    false;
                Class:Reason ->
                    ?LOG_WARNING(
                        "list-classes: skipping class ~p: ~p:~p",
                        [Name, Class, Reason],
                        #{domain => [beamtalk, runtime]}
                    ),
                    false
            end
    end.

%% The client doesn't want the run any more that it asked for with `start-tests` (BT-7497). When that
%% request has not come yet, its stop is recorded, and it is left once more: it may have come meanwhile.
-spec leave_run(binary(), pid()) -> beamtalk_repl_ops:op_result().
leave_run(Run, SessionPid) ->
    Told = fun(Stopped) -> {value, #{<<"stopped">> => length([yes || Stopped])}} end,
    case beamtalk_workspace_test_runs:leave(Run) of
        {left, Stopped} ->
            Told(Stopped);
        unknown ->
            Cancelled = beamtalk_repl_test_runs:cancel(Run, SessionPid),
            case beamtalk_workspace_test_runs:leave(Run) of
                {left, true} -> Told(true);
                _ -> Cancelled
            end
    end.

%% BT-5728: the `run` id a test op can be stopped by (`beamtalk_repl_test_runs`).
-spec run_param(map()) -> term().
run_param(Params) ->
    maps:get(<<"run">>, Params, undefined).

%% ADR 0163 decision 3 (BT-6454): `propertySeed`, `propertyCases` and
%% `propertyReplay` are the `--property-seed`, `--property-cases` and
%% `--property-replay` of `beamtalk test`. They are this request's alone: the run
%% and the tests it starts see them, and nothing else does. Without them the
%% defaults are the run's (base seed 0, each property's own count).
-spec property_options(map(), fun(() -> beamtalk_repl_ops:op_result())) ->
    beamtalk_repl_ops:op_result().
property_options(Params, Run) ->
    case property_overrides(Params) of
        {ok, Overrides} -> beamtalk_test_case:with_property_options(Overrides, Run);
        {error, _} = Error -> Error
    end.

-spec property_overrides(map()) -> {ok, map()} | {error, term()}.
property_overrides(Params) ->
    Checks = [
        {seed, <<"propertySeed">>, maps:find(<<"propertySeed">>, Params),
            fun(V) -> is_integer(V) andalso V >= 0 end, <<"a non-negative integer">>},
        {cases, <<"propertyCases">>, maps:find(<<"propertyCases">>, Params),
            fun(V) -> is_integer(V) andalso V >= 1 end, <<"a positive integer">>},
        {replay, <<"propertyReplay">>, maps:find(<<"propertyReplay">>, Params),
            fun(V) -> is_binary(V) andalso V =/= <<>> end,
            <<"a replay token (a non-empty string)">>}
    ],
    property_overrides(Checks, #{}).

property_overrides([], Acc) ->
    {ok, Acc};
property_overrides([{_Option, _Key, error, _Valid, _Expected} | Rest], Acc) ->
    property_overrides(Rest, Acc);
property_overrides([{Option, Key, {ok, Value}, Valid, Expected} | Rest], Acc) ->
    case Valid(Value) of
        true ->
            property_overrides(Rest, Acc#{Option => Value});
        false ->
            {error,
                beamtalk_repl_errors:make(
                    invalid_argument,
                    'TestRunner',
                    beamtalk_error:chars_to_binary([
                        <<"'">>,
                        Key,
                        <<"' must be ">>,
                        Expected,
                        <<", got: ">>,
                        io_lib:format("~tp", [beamtalk_value_redaction:redact(Value)])
                    ])
                )}
    end.

-doc """
`Result` with the files whose change isn't saved yet (BT-7490): the tests read a file from the disk.
Only the workspace knows them, not a second node that runs tests.
""".
-spec tested_with_unsaved_files(beamtalk_repl_ops:op_result()) -> beamtalk_repl_ops:op_result().
tested_with_unsaved_files({test_results, Result}) ->
    case beamtalk_workspace_text_files:waiting() of
        [] -> {test_results, Result};
        Files -> {test_results, Result#{unsaved_files => Files}}
    end;
tested_with_unsaved_files(Other) ->
    Other.

%% BT-6061: with `profile: true` the run is profiled and a `test_results` reply
%% carries the report (`beamtalk_test_runner:attach_profile/2`), the same table
%% `beamtalk test --profile` prints. Anything else (an error) is answered as is.
-spec profiled(map(), fun(() -> beamtalk_repl_ops:op_result())) -> beamtalk_repl_ops:op_result().
profiled(Params, Run) ->
    case maps:get(<<"profile">>, Params, false) of
        false ->
            Run();
        true ->
            Report = beamtalk_tracing:run_profiled(Run, beamtalk_tracing:default_profile_top()),
            case maps:get(value, Report) of
                {test_results, Result} ->
                    {test_results, beamtalk_test_runner:attach_profile(Result, Report)};
                Other ->
                    Other
            end;
        Other ->
            {error,
                beamtalk_repl_errors:make(
                    invalid_argument,
                    'TestRunner',
                    beamtalk_error:chars_to_binary([
                        <<"'profile' must be true or false, got: ">>,
                        io_lib:format("~tp", [beamtalk_value_redaction:redact(Other)])
                    ])
                )}
    end.

-doc "The work of the `test` op, in the calling process.".
-spec run_tests(map()) -> beamtalk_repl_ops:op_result().
run_tests(Params) ->
    property_options(Params, fun() ->
        profiled(Params, fun() -> handle_test(Params) end)
    end).

-spec handle_test(map()) -> beamtalk_repl_ops:op_result().
handle_test(Params) ->
    ClassName = maps:get(<<"class">>, Params, undefined),
    FilePath = maps:get(<<"file">>, Params, undefined),
    Replay = maps:get(replay, beamtalk_test_case:property_options()),
    case {ClassName, FilePath} of
        {CN0, FP0} when Replay =/= undefined, (CN0 =/= undefined orelse FP0 =/= undefined) ->
            {error,
                beamtalk_repl_errors:make(
                    invalid_argument,
                    'TestRunner',
                    <<"'propertyReplay' runs the one test its token names: give no 'class' or 'file'">>
                )};
        {undefined, undefined} when Replay =/= undefined ->
            run_replay_op(Replay);
        {CN, FP} when CN =/= undefined, FP =/= undefined ->
            {error,
                beamtalk_repl_errors:make(
                    invalid_argument, 'TestRunner', <<"'class' and 'file' are mutually exclusive">>
                )};
        {undefined, FP} when FP =/= undefined, not is_binary(FP) ->
            {error,
                beamtalk_repl_errors:make(
                    invalid_argument, 'TestRunner', <<"'file' must be a binary path">>
                )};
        {undefined, FP} when FP =/= undefined ->
            %% Running a test *file* compiles it first; running loaded test
            %% classes does not. The op name alone cannot tell the two apart,
            %% so the file form consults the capability check here
            %% (ADR 0125 §1.5).
            case
                beamtalk_capability:check(
                    test_file, 'TestRunner', <<"The 'test' operation's 'file'">>
                )
            of
                ok -> run_test_op_file(FP);
                {error, _} = Refusal -> Refusal
            end;
        _ ->
            run_test_op(ClassName)
    end.

%% These forms of `load-tests` use processes that only a workspace has, as `project-tests` does. The
%% op's name alone doesn't tell them from the others (ADR 0125 §1.5).
-spec with_project_tests(fun(() -> beamtalk_repl_ops:op_result())) -> beamtalk_repl_ops:op_result().
with_project_tests(Load) ->
    Subject = <<"The 'load-tests' operation with 'class' or 'background'">>,
    case beamtalk_capability:check(<<"project-tests">>, 'TestRunner', Subject) of
        ok -> Load();
        {error, _} = Refusal -> Refusal
    end.

%% The workspace's own load: it goes on without the one who asked. `project-tests` with the kind
%% `load` tells how far it is, `cancel-tests` with this `run` stops it.
-spec load_tests_in_background(term(), all | binary()) -> beamtalk_repl_ops:op_result().
load_tests_in_background(Run, Class) ->
    case beamtalk_repl_test_runs:run_id(Run) of
        {ok, RunId} ->
            Work = fun(Progress) -> load_tests(Class, Progress) end,
            case beamtalk_workspace_test_load:start(RunId, Class, Work) of
                stopped ->
                    {error, beamtalk_repl_test_runs:stopped_error()};
                Load ->
                    {value, #{<<"load">> => beamtalk_repl_ops_test_files:load_row(Load)}}
            end;
        none ->
            {error,
                beamtalk_repl_errors:make(
                    argument_error,
                    'TestRunner',
                    <<"load-tests: `background` needs a `run` id to stop it by">>
                )};
        {error, _} = Invalid ->
            Invalid
    end.

-spec handle_load_tests(all | binary()) -> beamtalk_repl_ops:op_result().
handle_load_tests(Class) ->
    {Result, _Left} = load_tests(Class, fun(_, _, _) -> continue end),
    Result.

%% The answer, and how many files were left because `Progress` said so. All tests, or those that the
%% test class needs.
-spec load_tests(all | binary(), beamtalk_workspace_project_sync:progress()) ->
    {beamtalk_repl_ops:op_result(), non_neg_integer()}.
load_tests(all, Progress) ->
    load_test_files(#{progress => Progress});
load_tests(Class, Progress) ->
    case beamtalk_workspace_test_index:files_for(Class) of
        {ok, Files} ->
            load_test_files(#{
                progress => Progress,
                test_files => [beamtalk_native_text:to_native(File) || File <- Files]
            });
        unknown ->
            Message = <<"No test file of the project has the class ", Class/binary>>,
            {{error, beamtalk_repl_errors:make(class_not_found, 'TestRunner', Message)}, 0};
        unreadable ->
            Message =
                <<"The project's test files can't be read now, as the compiler doesn't answer">>,
            Hint = <<"Try again in a few seconds.">>,
            {
                {error,
                    beamtalk_repl_errors:make(compiler_unavailable, 'TestRunner', Message, Hint)},
                0
            }
    end.

-spec load_test_files(map()) -> {beamtalk_repl_ops:op_result(), non_neg_integer()}.
load_test_files(Options) ->
    %% The same project as `project-tests` reads.
    Project =
        case beamtalk_repl_paths:project_root() of
            {ok, Root} -> beamtalk_native_text:to_native(Root);
            {error, _} -> "."
        end,
    %% Load the project's `test/` files into the live image so the
    %% cockpit test-runner pane (and the System Browser's "Tests" group) surface
    %% TestCase subclasses without a CLI `beamtalk test` round-trip. Plain
    %% `load-project` defaults to include_tests=false, so opening a project never
    %% loads test files and the runner shows an empty catalogue (the gap this op
    %% closes). Delegates to the shared `sync_project/2` with include_tests=true,
    %% scoped to the project root.
    %% Compiles + loads user test code (mutating the image), so the facade gates
    %% it `change` (Owner-only), mirroring `run_tests`/`eval`.
    %%
    %% No `session_pid` is threaded: this op is workspace-global (like `list-tests`
    %% / `test-all`), and the dist-attached caller passes its OWN pid as the
    %% `dispatch/4` SessionPid placeholder — a remote pid that is not a
    %% `beamtalk_repl_shell` gen_server. Passing it would route the load through
    %% the session-tracking path (`load_files_sequential` → `beamtalk_repl_shell`)
    %% against the wrong process. Omitting it selects the stateless load path
    %% (`load_files_stateless` → `beamtalk_repl_loader`), exactly as the
    %% `Workspace sync` primitive does.
    %%
    %% The stateless loads run in this process, so a protocol recheck queues its
    %% warning here (BT-5776): collect it, and return it with the sync's own
    %% collision warnings (BT-5839).
    case
        beamtalk_refactor_support:collect_changelog_warnings(fun() ->
            beamtalk_workspace_project_sync:sync_project(Project, Options#{include_tests => true})
        end)
    of
        {{ok, #{stopped := Left} = Result}, LoadWarnings} ->
            Value =
                beamtalk_repl_ops:with_warnings(
                    #{
                        <<"classes">> => maps:get(classes, Result, []),
                        %% Dependency activation errors too (BT-5848).
                        <<"errors">> => beamtalk_workspace_project_sync:sync_errors(Result),
                        <<"summary">> => maps:get(summary, Result, <<>>)
                    },
                    maps:get(warnings, Result, []) ++ LoadWarnings
                ),
            {{value, Value}, Left};
        {{error, Err}, _LoadWarnings} ->
            {{error, Err}, 0}
    end.

-doc """
Handle show-codegen for a loaded class method.

Looks up the class in the runtime, validates the selector (if given),
retrieves the authoritative live source from workspace metadata (falling back
to the on-disk file), re-compiles for codegen, and returns Core Erlang.

A class that is unloaded between the look-up and a later read of its row
answers a structured class_not_found error too.
""".
-spec show_codegen_class_method(
    binary(), binary() | undefined
) -> beamtalk_repl_ops:op_result().
show_codegen_class_method(ClassBin, SelectorBin) ->
    case beamtalk_runtime_api:find_class(ClassBin) of
        {ok, ClassAtom} ->
            try
                case
                    validate_selector_if_present(
                        ClassBin, ClassAtom, SelectorBin
                    )
                of
                    {error, Err} ->
                        {error, Err};
                    ok ->
                        compile_class_source(ClassBin, ClassAtom)
                end
            catch
                error:#{error := #beamtalk_error{kind = class_not_found}} ->
                    {error, beamtalk_repl_errors:class_not_found(ClassBin, repl)}
            end;
        _ ->
            {error, beamtalk_repl_errors:class_not_found(ClassBin, repl)}
    end.

-doc """
Retrieve the authoritative source for a loaded class and compile it for codegen.

Reads from workspace_meta first (updated by :load and method patching), falling
back to the on-disk file recorded in the beamtalk_source module attribute.
""".
-spec compile_class_source(
    binary(), atom()
) -> beamtalk_repl_ops:op_result().
compile_class_source(ClassBin, ClassAtom) ->
    ModuleName = beamtalk_runtime_api:module_name(ClassAtom),
    SourcePath = beamtalk_repl_modules:resolve_source_path(ModuleName),
    %% Prefer the live in-memory source over the on-disk file; the metadata is
    %% updated by handle_load and method-patching so it reflects the current state.
    CompilePath =
        if
            SourcePath =:= "unknown" -> undefined;
            true -> beamtalk_native_text:to_native(beamtalk_native_text:shown_path(SourcePath))
        end,
    SourceResult =
        case beamtalk_workspace_class_source:find(ClassBin) of
            undefined when SourcePath =:= "unknown" ->
                {error, no_source};
            undefined ->
                file:read_file(SourcePath);
            SrcStr when is_list(SrcStr) ->
                {ok, beamtalk_repl_loader_support:encode_source(SrcStr)}
        end,
    case SourceResult of
        {error, no_source} ->
            {error,
                beamtalk_repl_errors:make(
                    runtime_error,
                    ClassAtom,
                    iolist_to_binary([
                        <<"No source for ">>,
                        ClassBin,
                        <<". Class may have been defined inline.">>
                    ])
                )};
        {ok, SourceBin} ->
            case beamtalk_repl_compiler:compile_file_for_codegen(SourceBin, CompilePath) of
                {ok, CoreErlang, Warnings} ->
                    {codegen, CoreErlang, Warnings};
                {error, ErrorReason} ->
                    {error, beamtalk_repl_errors:ensure_structured_error(ErrorReason)}
            end;
        {error, Reason} ->
            {error,
                beamtalk_repl_errors:make(
                    runtime_error,
                    ClassAtom,
                    beamtalk_error:format_text("Cannot read source file ~ts: ~tp", [
                        beamtalk_native_text:shown_path(SourcePath), Reason
                    ])
                )}
    end.

-doc """
Validate that SelectorBin exists on the class (instance-side or class-side).
Returns ok when selector is undefined (no validation needed) or when found.
Returns `{error, #beamtalk_error{}}` when the selector is unknown (a
structured error term rather than a pre-encoded JSON binary).
""".
-spec validate_selector_if_present(
    binary(), atom(), binary() | undefined
) -> ok | {error, #beamtalk_error{}}.
validate_selector_if_present(_ClassBin, _ClassAtom, undefined) ->
    ok;
validate_selector_if_present(ClassBin, ClassAtom, SelectorBin) ->
    InstanceMethods = beamtalk_runtime_api:local_instance_methods(ClassAtom),
    ClassMethods = beamtalk_runtime_api:local_class_methods(ClassAtom),
    AllMethods = InstanceMethods ++ ClassMethods,
    SelectorFound =
        case beamtalk_repl_errors:safe_to_existing_atom(SelectorBin) of
            {error, badarg} -> false;
            {ok, SelectorAtom} -> lists:member(SelectorAtom, AllMethods)
        end,
    case SelectorFound of
        true ->
            ok;
        false ->
            {error,
                beamtalk_repl_errors:make(
                    not_found,
                    ClassAtom,
                    iolist_to_binary([
                        <<"Selector '">>, SelectorBin, <<"' not found on ">>, ClassBin
                    ]),
                    iolist_to_binary([
                        <<"Use :help ">>, ClassBin, <<" to see available selectors.">>
                    ])
                )}
    end.

%%% Test op helpers

-doc """
Execute a test run and encode the result.

When ClassName is undefined, runs all discovered TestCase subclasses.
When ClassName is a binary, runs tests for that specific class.
""".
-spec run_test_op(binary() | undefined) -> beamtalk_repl_ops:op_result().
run_test_op(undefined) ->
    try
        TestResult = beamtalk_test_runner:runAll(0),
        {test_results, TestResult}
    catch
        error:#{error := #beamtalk_error{} = Err} ->
            {error, Err};
        _Class:Reason ->
            ?LOG_ERROR("test-all op failed: ~p", [Reason], #{domain => [beamtalk, runtime]}),
            {error,
                beamtalk_repl_errors:make(
                    runtime_error,
                    'TestRunner',
                    beamtalk_error:format_text("Test run failed: ~tp", [
                        Reason
                    ])
                )}
    end;
run_test_op(ClassName) when is_binary(ClassName) ->
    case beamtalk_repl_errors:safe_to_existing_atom(ClassName) of
        {error, badarg} ->
            {error, beamtalk_repl_errors:class_not_found(ClassName, repl)};
        {ok, ClassAtom} ->
            try
                TestResult = beamtalk_test_runner:run_class_by_name(ClassAtom),
                {test_results, TestResult}
            catch
                error:#{error := #beamtalk_error{} = Err} ->
                    {error, Err};
                _Class:Reason ->
                    ?LOG_ERROR("test op failed for ~ts: ~p", [ClassName, Reason], #{
                        domain => [beamtalk, runtime]
                    }),
                    {error,
                        beamtalk_repl_errors:make(
                            runtime_error,
                            'TestRunner',
                            beamtalk_error:format_text("Test run failed for ~ts: ~tp", [
                                ClassName, Reason
                            ])
                        )}
            end
    end.

-doc """
Replay a property failure by its token: run the one test it names, once, on its
recorded case (`beamtalk_test_runner:run_replay/1`).
""".
-spec run_replay_op(binary()) -> beamtalk_repl_ops:op_result().
run_replay_op(Token) ->
    try
        {test_results, beamtalk_test_runner:run_replay(Token)}
    catch
        error:#{error := #beamtalk_error{} = Err} ->
            {error, Err};
        _Class:Reason ->
            ?LOG_ERROR("test replay failed: ~p", [Reason], #{domain => [beamtalk, runtime]}),
            {error,
                beamtalk_repl_errors:make(
                    runtime_error,
                    'TestRunner',
                    beamtalk_error:format_text("Test replay failed: ~tp", [
                        Reason
                    ])
                )}
    end.

-doc """
Execute a file-scoped test run and return the result term.

Discovers all TestCase subclasses whose beamtalk_source attribute matches
FilePath (by path suffix) and runs them. Returns an aggregated TestResult.

A file with no loaded TestCase subclass is an error, never a green run of
zero tests (BT-5412): `file_not_found` when FilePath is not a file, and
`no_tests` when it is one but none of its TestCase classes is loaded (a
test file not loaded yet, or one that defines no TestCase subclass).
""".
-spec run_test_op_file(binary()) -> beamtalk_repl_ops:op_result().
run_test_op_file(FilePath) ->
    try
        case beamtalk_test_runner:file_test_classes(FilePath) of
            [] ->
                {error, no_test_classes_error(FilePath)};
            Classes ->
                {test_results, beamtalk_test_runner:run_classes(Classes)}
        end
    catch
        error:#{error := #beamtalk_error{} = Err} ->
            {error, Err};
        _Class:Reason ->
            ?LOG_ERROR("test file op failed for ~ts: ~p", [FilePath, Reason], #{
                domain => [beamtalk, runtime]
            }),
            {error,
                beamtalk_repl_errors:make(
                    runtime_error,
                    'TestRunner',
                    beamtalk_error:format_text("Test run failed for file ~ts: ~tp", [
                        FilePath, Reason
                    ])
                )}
    end.

%%% Internal helpers

-doc """
The error for a `test` file with no loaded TestCase subclass: the file is
missing, or it is there but none of its TestCase classes is loaded.
""".
-spec no_test_classes_error(binary()) -> #beamtalk_error{}.
no_test_classes_error(FilePath) ->
    case filelib:is_regular(FilePath) of
        false ->
            beamtalk_repl_errors:make(
                file_not_found,
                'TestRunner',
                iolist_to_binary([<<"Test file not found: ">>, FilePath])
            );
        true ->
            beamtalk_repl_errors:make(
                no_tests,
                'TestRunner',
                iolist_to_binary([
                    <<"No loaded TestCase class comes from ">>,
                    FilePath,
                    <<": load the file into the workspace first, then run its tests ",
                        "(or the file defines no TestCase subclass)">>
                ])
            )
    end.

%% Only the tests call this (BT-5048).
-ifdef(TEST).
-spec base_protocol_response(term()) -> map().
base_protocol_response(Msg) ->
    Id = beamtalk_repl_protocol:get_id(Msg),
    Session = beamtalk_repl_protocol:get_session(Msg),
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
-endif.

-doc """
Compute parse-only diagnostics for an editor buffer, optionally under the
project scope of the file it edits.

`Code` is the full buffer source; `Mode` selects the parse grammar
(`<<"expression">>` for a top-level script, `<<"method">>` for a bare method
body).

Delegates to `beamtalk_compiler:diagnostics/3` — the side-effect-free
parse + semantic-check path (the Rust port's `diagnostics` command): it never
generates code, installs a module, mutates the image, or appends to the
ChangeLog. Each diagnostic is a map with `message`, `severity`, and byte-offset
`start`/`end` keys.

`Options` are the compiler's: `source_path` (BT-4583) for a file-backed editor
buffer, so a file under a `beamtalk.toml` is checked with that project's scope
(its `[diagnostics]` table, cross-file type aliases, FFI registry) — the scope
`load-project` gives the same file; or, for a scratch buffer or REPL input, the
session's `known_vars` and `known_type_aliases` (BT-6877). `"method"` mode
ignores them.

An empty buffer short-circuits to `[]` (nothing to diagnose). A compiler-port
failure (`{error, _}` — port down / timed out) also degrades to `[]`: diagnostics
are advisory and fire on every keystroke, so a transient port hiccup must not
surface an error to the editor.
""".
-spec diagnostics_for(term(), term(), map()) -> [map()].
diagnostics_for(<<>>, _Mode, _Options) ->
    [];
diagnostics_for(Code, Mode, Options) when is_binary(Code), is_binary(Mode) ->
    FullOptions = beamtalk_repl_compiler:with_image_context(Options),
    case beamtalk_compiler:diagnostics(Code, Mode, FullOptions) of
        {ok, Diagnostics} when is_list(Diagnostics) -> Diagnostics;
        {error, _Reason} -> []
    end;
%% A non-binary `code`/`mode` (a raw TCP/MCP client can send either as a JSON
%% number/bool, not just the LiveView surface) degrades to `[]` rather than
%% crashing the session — diagnostics are advisory and fire on every keystroke,
%% so this matches the `{error, _}` degradation above.
diagnostics_for(_, _, _) ->
    [].

-doc """
Normalise the `diagnostics` `mode` param at the Erlang op boundary.

Mirrors the Elixir `BtAttach.Facade` (`invoke(:diagnostics, ...)`): a binary
`mode` of <<"method">> is preserved; any other binary (e.g. <<"foo">>) is
normalised to the safe default <<"expression">>. A non-binary `mode` is passed
through unchanged so `diagnostics_for/3`'s catch-all still degrades it to `[]`
(the existing behaviour) rather than silently treating it as expression
mode.
""".
-spec normalize_diagnostics_mode(term()) -> term().
normalize_diagnostics_mode(<<"method">>) ->
    <<"method">>;
normalize_diagnostics_mode(Mode) when is_binary(Mode) ->
    <<"expression">>;
normalize_diagnostics_mode(Mode) ->
    Mode.

%% An optional binary op param; absent or non-binary reads as `<<>>`.
-spec binary_param(binary(), map()) -> binary().
binary_param(Key, Params) ->
    case maps:get(Key, Params, <<>>) of
        V when is_binary(V) -> V;
        _ -> <<>>
    end.

%% Decode the optional `class` / `side` hover params (sent only by method
%% editors). The class must already be an atom (it is a loaded class), so
%% client text never creates atoms.
-spec self_context(map()) -> beamtalk_repl_ops_dev_complete:self_context().
self_context(Params) ->
    case {maps:get(<<"class">>, Params, undefined), maps:get(<<"side">>, Params, undefined)} of
        {Class, Side} when
            is_binary(Class),
            Class =/= <<>>,
            (Side =:= <<"instance">> orelse Side =:= <<"class">>)
        ->
            case beamtalk_repl_errors:safe_to_existing_atom(Class) of
                {ok, ClassName} -> {ClassName, binary_to_existing_atom(Side)};
                {error, _} -> undefined
            end;
        _ ->
            undefined
    end.

-doc """
Get the session bindings map from a session PID.
Returns empty map if session is unavailable.
""".
-spec get_session_bindings(pid()) -> map().
get_session_bindings(SessionPid) ->
    try
        {ok, Bindings} = beamtalk_repl_shell:get_bindings(SessionPid),
        Bindings
    catch
        _:_ -> #{}
    end.

-doc """
Get this session's live type alias names (ADR 0108 Phase 8), for
type-annotation-position completion. Mirrors get_session_bindings/1:
returns [] if the session is unavailable.
""".
-spec get_session_alias_names(pid()) -> [binary()].
get_session_alias_names(SessionPid) ->
    try
        {ok, AliasTable} = beamtalk_repl_shell:get_alias_table(SessionPid),
        maps:keys(AliasTable)
    catch
        _:_ -> []
    end.

-doc """
The type alias declarations of this session's earlier turns, as source lines.
Returns [] if the session is unavailable.
""".
-spec get_session_alias_sources(pid()) -> [binary()].
get_session_alias_sources(SessionPid) ->
    try
        {ok, AliasTable} = beamtalk_repl_shell:get_alias_table(SessionPid),
        beamtalk_repl_state:alias_sources(AliasTable)
    catch
        _:_ -> []
    end.

-doc """
Get workspace-level global bindings (e.g. Transcript, Beamtalk, Workspace).
Uses get_session_bindings/0 to include singletons as well as bind:as: entries.
Returns empty map if workspace interface is unavailable.
""".
-spec get_workspace_bindings() -> map().
get_workspace_bindings() ->
    try
        beamtalk_workspace_interface_primitives:get_session_bindings()
    catch
        _:_ -> #{}
    end.

-doc """
Describe available protocol operations.

The deprecated ops `docs`, `load-file`, `reload`, and `modules` were removed
in protocol 2.0. See the module doc for migration guidance.
""".
-spec describe_ops() -> map().
describe_ops() ->
    beamtalk_repl_op_table:describe().

-doc """
Return a list of method descriptors for a class by name.

Collects local instance methods and local class-side methods for the named
class. Returns an empty list if the class name is unknown or not loaded.
Each entry is a map with <<"name">>, <<"selector">>, <<"side">>, <<"line">>,
<<"source_status">>, <<"signature">>, and <<"doc">> keys — see
`method_ws_entry/3`.
""".
-spec list_class_methods_for_ws(binary()) -> [map()].
list_class_methods_for_ws(ClassBin) when is_binary(ClassBin) ->
    case beamtalk_runtime_api:find_class(ClassBin) of
        {ok, ClassName} ->
            InstanceSelectors = lists:sort(
                beamtalk_runtime_api:local_instance_methods(ClassName)
            ),
            ClassSelectors = lists:sort(
                beamtalk_runtime_api:local_class_methods(ClassName)
            ),
            InstanceEntries = [
                method_ws_entry(ClassName, false, S)
             || S <- InstanceSelectors
            ],
            ClassEntries = [
                method_ws_entry(ClassName, true, S)
             || S <- ClassSelectors
            ],
            InstanceEntries ++ ClassEntries;
        _ ->
            []
    end.

-doc """
Collect inherited (non-local) instance and class-side methods for the named
class, each attributed to its defining class. Returns an empty
list if the class name is unknown or not loaded.

Reuses `beamtalk_hierarchy_docs:collect_flattened_methods/1` and
`collect_flattened_class_methods/1` — the same defining-class-attributed
hierarchy walk the `:help` REPL command already builds on — rather
than a new walk, then drops every selector whose defining class is the
receiver itself (those are already covered by the local `\"methods\"` op).

Each entry has the same shape as `method_ws_entry/3` plus a
<<"defining_class">> key; source/doc/signature are resolved against the
*defining* class, since that's where the method actually lives.
""".
-spec list_inherited_methods_for_ws(binary()) -> [map()].
list_inherited_methods_for_ws(ClassBin) when is_binary(ClassBin) ->
    case beamtalk_runtime_api:find_class(ClassBin) of
        {ok, ClassName} ->
            FlatInstance = beamtalk_hierarchy_docs:collect_flattened_methods(ClassName),
            FlatClass = beamtalk_hierarchy_docs:collect_flattened_class_methods(ClassName),
            InstanceEntries = inherited_ws_entries(ClassName, false, FlatInstance),
            ClassEntries = inherited_ws_entries(ClassName, true, FlatClass),
            InstanceEntries ++ ClassEntries;
        _ ->
            []
    end.

-doc """
Build inherited-method ws entries from a flattened hierarchy map.
`Flattened` is `#{Selector => {DefiningClass, MethodInfo}}` (instance side,
from `collect_flattened_methods/1`) or `#{Selector => DefiningClass}` (class
side, from `collect_flattened_class_methods/1`) — entries whose defining
class is `ClassName` itself are local, not inherited, and are dropped.
""".
-spec inherited_ws_entries(atom(), boolean(), map()) -> [map()].
inherited_ws_entries(ClassName, ClassSide, Flattened) ->
    Entries = maps:fold(
        fun(Selector, Value, Acc) ->
            DefiningClass =
                case Value of
                    {DC, _MethodInfo} -> DC;
                    DC when is_atom(DC) -> DC
                end,
            case DefiningClass of
                ClassName ->
                    Acc;
                _ ->
                    case beamtalk_runtime_api:class_exists(DefiningClass) of
                        false ->
                            Acc;
                        true ->
                            Entry = method_ws_entry(DefiningClass, ClassSide, Selector),
                            [
                                Entry#{
                                    <<"defining_class">> => atom_to_binary(DefiningClass, utf8)
                                }
                                | Acc
                            ]
                    end
            end
        end,
        [],
        Flattened
    ),
    lists:sort(
        fun(A, B) -> maps:get(<<"selector">>, A) =< maps:get(<<"selector">>, B) end, Entries
    ).

-doc """
Build one method descriptor for the `\"methods\"` ws op.

`line` is the real declaration line from `beamtalk_xref:method_info/3`, or
`null` when unregistered (e.g. an older `ClassBuilder`-built class compiled
before xref tracked this shape) — the same lookup the LiveView `browse-protocols` op and the
LSP `nav-query` op read from, instead of leaving `beamtalk.navigateToMethod`
(VS Code Workspace Explorer sidebar) to guess the position via source-text
regex.

`source_status` is the xref tag verbatim (`indexed` | `synthetic` |
`unindexed_runtime_fun`) via the shared `info_fields/1` helper op 2/3 already
use (`beamtalk_repl_ops_browse`) — so the sidebar can badge a `synthetic`
row (a `Value subclass:`'s compiler-generated field accessor) as visibly
distinct, the same honest fact the LiveView IDE method list already badges,
instead of a second `source_status`-shaping implementation.
`signature`/`doc` are resolved for `synthetic` rows only via the shared
`row_doc_signature/5` helper — a value accessor's sidebar hover
shows its generated signature instead of a blank tooltip.
""".
-spec method_ws_entry(atom(), boolean(), atom()) -> map().
method_ws_entry(ClassName, ClassSide, Selector) ->
    Info = beamtalk_xref:method_info(ClassName, ClassSide, Selector),
    {Line, SourceStatus, _Provenance} = beamtalk_repl_ops_browse:info_fields(Info),
    {Doc, Signature} = beamtalk_repl_ops_browse:row_doc_signature(
        beamtalk_runtime_api:class_exists(ClassName),
        ClassName,
        ClassSide,
        Selector,
        SourceStatus
    ),
    #{
        <<"name">> => atom_to_binary(Selector, utf8),
        <<"selector">> => atom_to_binary(Selector, utf8),
        <<"side">> => beamtalk_repl_ops_browse:side_to_binary(ClassSide),
        <<"line">> => Line,
        <<"source_status">> => atom_to_binary(SourceStatus, utf8),
        <<"signature">> => Signature,
        <<"doc">> => Doc
    }.

-spec list_state_vars_for_ws(binary()) -> [map()].
list_state_vars_for_ws(ClassBin) when is_binary(ClassBin) ->
    case beamtalk_runtime_api:find_class(ClassBin) of
        {ok, ClassName} ->
            IVars = lists:sort(beamtalk_runtime_api:instance_variables(ClassName)),
            [
                #{
                    <<"name">> => atom_to_binary(V, utf8),
                    %% Real declaration line when the class
                    %% was compiled with this feature (via
                    %% beamtalk_xref:register_state_vars/2); `null`
                    %% for a ClassBuilder-built class with no
                    %% compiler to derive one from, or a class
                    %% compiled before this feature landed —
                    %% `beamtalk.navigateToStateVar` falls back to
                    %% its source-text regex guess in that case.
                    <<"line">> =>
                        case beamtalk_xref:state_var_line(ClassName, V) of
                            undefined -> null;
                            Line -> Line
                        end
                }
             || V <- IVars
            ];
        _ ->
            []
    end.

-doc """
Resolve the per-class source file path for list-classes.

Returns a binary path when workspace metadata knows the class's source,
or `null` when it does not (e.g. bootstrap-only classes that haven't been
file-loaded). `beamtalk_repl_modules:resolve_source_path/1` returns the
literal string `"unknown"` in that case; we normalise to JSON null.
""".
-spec list_classes_source_file(atom()) -> binary() | null.
list_classes_source_file(ModName) ->
    case beamtalk_repl_modules:resolve_source_path(ModName) of
        "unknown" -> null;
        Path -> beamtalk_native_text:shown_path(Path)
    end.

-doc """
Validate and normalize the list-classes filter parameter.
Returns the filter in a form ready for should_include_class/4:
  undefined     → pass through
  <<"stdlib">>  → pass through
  <<"user">>    → pass through
  Other binary  → resolve to {superclass, Atom} or {error, FilterBin}
""".
-spec validate_list_classes_filter(term()) ->
    undefined | binary() | {superclass, atom()} | {error, binary()}.
validate_list_classes_filter(undefined) ->
    undefined;
validate_list_classes_filter(<<"stdlib">>) ->
    <<"stdlib">>;
validate_list_classes_filter(<<"user">>) ->
    <<"user">>;
validate_list_classes_filter(FilterBin) when is_binary(FilterBin) ->
    case beamtalk_runtime_api:find_class(FilterBin) of
        {ok, Class} -> {superclass, Class};
        _ -> {error, FilterBin}
    end;
validate_list_classes_filter(Other) ->
    {error, beamtalk_error:term_text(Other)}.

%% Why a filter such as `json@Integer` names no class, when only its package is wrong.
-spec other_package_hint(binary()) -> binary() | undefined.
other_package_hint(Filter) ->
    case beamtalk_runtime_api:find_class(Filter) of
        {other_package, Class, Package} ->
            beamtalk_class_lookup:not_from_package_hint(Class, Package);
        _ ->
            undefined
    end.

-doc """
Filter predicate for list-classes op.
Uses the pre-validated filter from validate_list_classes_filter/1.
""".
-spec should_include_class(
    atom(),
    atom() | none,
    atom(),
    undefined | binary() | {superclass, atom()}
) -> boolean().
should_include_class(_Name, _Super, _ModName, undefined) ->
    true;
should_include_class(_Name, _Super, ModName, <<"stdlib">>) ->
    beamtalk_class_registry:is_builtin_module(ModName);
should_include_class(_Name, _Super, ModName, <<"user">>) ->
    not beamtalk_class_registry:is_builtin_module(ModName);
should_include_class(Name, _Super, _ModName, {superclass, FilterAtom}) ->
    beamtalk_runtime_api:inherits_from(Name, FilterAtom).

%%% ============================================================================
%%% Erlang FFI Help
%%% ============================================================================

-doc "Build a \"not found\" error term for Erlang help lookups.".
-spec erlang_not_found_error(binary(), binary()) -> {error, #beamtalk_error{}}.
erlang_not_found_error(What, Hint) ->
    {error,
        beamtalk_repl_errors:make(
            does_not_understand, 'Erlang', iolist_to_binary([What, <<" not found">>]), Hint
        )}.
