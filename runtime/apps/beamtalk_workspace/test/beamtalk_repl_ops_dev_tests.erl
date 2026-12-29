%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_dev_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
EUnit tests for beamtalk_repl_ops_dev module.

Tests pure parsing functions (parse_receiver_and_prefix, tokenise_send_chain),
chain-resolution helpers (walk_chain, walk_chain_class, resolve_chain_type),
protocol helpers (base_protocol_response),
and handle/4 operations that do not require a running workspace.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%====================================================================
%% Helpers
%%====================================================================

%%====================================================================
%% parse_receiver_and_prefix/1
%%====================================================================

%%====================================================================
%% tokenise_send_chain/1
%%====================================================================

%%====================================================================
%% base_protocol_response/1
%%====================================================================

base_protocol_response_with_id_and_session_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"req-1">>, <<"sess-a">>),
    Result = beamtalk_repl_ops_dev:base_protocol_response(Msg),
    ?assertEqual(<<"req-1">>, maps:get(<<"id">>, Result)),
    ?assertEqual(<<"sess-a">>, maps:get(<<"session">>, Result)).

base_protocol_response_no_id_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, undefined, <<"sess-b">>),
    Result = beamtalk_repl_ops_dev:base_protocol_response(Msg),
    ?assertEqual(error, maps:find(<<"id">>, Result)),
    ?assertEqual(<<"sess-b">>, maps:get(<<"session">>, Result)).

base_protocol_response_no_session_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, <<"req-2">>, undefined),
    Result = beamtalk_repl_ops_dev:base_protocol_response(Msg),
    ?assertEqual(<<"req-2">>, maps:get(<<"id">>, Result)),
    ?assertEqual(error, maps:find(<<"session">>, Result)).

base_protocol_response_neither_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"eval">>, undefined, undefined),
    Result = beamtalk_repl_ops_dev:base_protocol_response(Msg),
    ?assertEqual(#{}, Result).

%%====================================================================
%% list_class_methods_for_ws/1 -- unknown class
%%====================================================================

list_class_methods_for_ws_unknown_atom_test() ->
    %% A class name that has never been loaded -- safe_to_existing_atom returns badarg
    Result = beamtalk_repl_ops_dev:list_class_methods_for_ws(
        <<"NonExistentClass99999">>
    ),
    ?assertEqual([], Result).

list_class_methods_for_ws_empty_binary_test() ->
    Result = beamtalk_repl_ops_dev:list_class_methods_for_ws(<<>>),
    ?assertEqual([], Result).

%%====================================================================
%% get_completions/1 -- empty path
%%====================================================================

get_completions_empty_returns_empty_test() ->
    ?assertEqual([], beamtalk_repl_ops_dev_complete:get_completions(<<>>)).

%%====================================================================
%% get_context_completions/1 and /2 -- empty paths
%%====================================================================

get_context_completions_empty_test() ->
    ?assertEqual([], beamtalk_repl_ops_dev_complete:get_context_completions(<<>>)).

get_context_completions_with_bindings_empty_test() ->
    ?assertEqual([], beamtalk_repl_ops_dev_complete:get_context_completions(<<>>, #{})).

%%====================================================================
%% handle/4 -- describe op (no runtime needed)
%%====================================================================

handle_describe_returns_ops_map_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"describe">>, <<"d-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(<<"describe">>, #{}, Msg, self()),
    Decoded = json:decode(Result),
    ?assert(maps:is_key(<<"ops">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

handle_describe_contains_eval_op_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"describe">>, <<"d-2">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(<<"describe">>, #{}, Msg, self()),
    Decoded = json:decode(Result),
    Ops = maps:get(<<"ops">>, Decoded),
    ?assert(maps:is_key(<<"eval">>, Ops)).

%% The load-tests op is advertised so clients can discover the
%% test-runner pane's "Load tests" affordance.
handle_describe_contains_load_tests_op_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"describe">>, <<"d-2b">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(<<"describe">>, #{}, Msg, self()),
    Decoded = json:decode(Result),
    Ops = maps:get(<<"ops">>, Decoded),
    ?assert(maps:is_key(<<"load-tests">>, Ops)).

%% BT-5848: load-tests reports the sync's dependency activation errors with its
%% file errors, as load-project does.
handle_load_tests_returns_dep_errors_test() ->
    FileErr = #{<<"path">> => <<"test/a.bt">>, <<"message">> => <<"bad">>},
    DepErr = #{
        <<"path">> => <<"dep_mod">>,
        <<"kind">> => <<"dep_activation_error">>,
        <<"message">> => <<"failed">>
    },
    meck:new(beamtalk_workspace_project_sync, [passthrough]),
    meck:expect(beamtalk_workspace_project_sync, sync_project, fun(".", _Options) ->
        {ok, #{
            classes => [],
            errors => [FileErr],
            dep_errors => [DepErr],
            stopped => 0,
            summary => <<"s">>
        }}
    end),
    try
        ?assertMatch(
            {value, #{<<"errors">> := [FileErr, DepErr]}},
            beamtalk_repl_ops_dev:handle_term(<<"load-tests">>, #{}, undefined, self())
        )
    after
        meck:unload(beamtalk_workspace_project_sync)
    end.

%% BT-5839: load-tests returns its sync's collision warnings and the warnings
%% its loads queued (a protocol recheck that kept a class on the old
%% provisions), as load-project does.
handle_load_tests_returns_load_warnings_test() ->
    Queued = <<"Loaded, but FooTest kept the old provisions of Greeting.">>,
    meck:new(beamtalk_workspace_project_sync, [passthrough]),
    meck:expect(beamtalk_workspace_project_sync, sync_project, fun(".", _Options) ->
        beamtalk_refactor_support:note_changelog_result({warning, Queued}),
        {ok, #{
            classes => [<<"FooTest">>],
            errors => [],
            stopped => 0,
            summary => <<"s">>,
            warnings => [<<"collision">>]
        }}
    end),
    try
        ?assertMatch(
            {value, #{
                <<"classes">> := [<<"FooTest">>], <<"warnings">> := [<<"collision">>, Queued]
            }},
            beamtalk_repl_ops_dev:handle_term(<<"load-tests">>, #{}, undefined, self())
        )
    after
        meck:unload(beamtalk_workspace_project_sync)
    end.

handle_describe_contains_versions_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"describe">>, <<"d-3">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(<<"describe">>, #{}, Msg, self()),
    Decoded = json:decode(Result),
    Versions = maps:get(<<"versions">>, Decoded),
    ?assert(maps:is_key(<<"protocol">>, Versions)),
    ?assert(maps:is_key(<<"beamtalk">>, Versions)).

%% `beamtalk_version:get/0` (the desktop-attach readiness
%% RPC target) and the "protocol" value describe reports here now both read
%% the single `?PROTOCOL_VERSION` macro (`beamtalk.hrl`) instead of two
%% independent "2.0" literals — a bump can no longer drift the two apart, but
%% this integration-level check stays as a golden test of the real wiring
%% (beamtalk_workspace already depends on beamtalk_runtime, so it can call
%% both sides directly).
handle_describe_protocol_version_matches_beamtalk_version_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"describe">>, <<"d-4">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(<<"describe">>, #{}, Msg, self()),
    Decoded = json:decode(Result),
    Versions = maps:get(<<"versions">>, Decoded),
    #{protocol_version := FromVersionModule} = beamtalk_version:get(),
    ?assertEqual(maps:get(<<"protocol">>, Versions), FromVersionModule).

%%====================================================================
%% handle/4 -- show-codegen with empty code
%%====================================================================

handle_show_codegen_empty_code_error_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"show-codegen">>, <<"sc-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"show-codegen">>, #{<<"code">> => <<>>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    ?assert(maps:is_key(<<"error">>, Decoded)),
    ?assertEqual([<<"done">>, <<"error">>], maps:get(<<"status">>, Decoded)).

handle_show_codegen_missing_code_error_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"show-codegen">>, <<"sc-2">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(<<"show-codegen">>, #{}, Msg, self()),
    Decoded = json:decode(Result),
    ?assert(maps:is_key(<<"error">>, Decoded)).

%%====================================================================
%% handle_term/4 + handle/4 -- diagnostics
%%
%% Only the empty-buffer + encoding paths are exercised here: they short-circuit
%% before the Rust compiler port (which a bare EUnit run does not start), so the
%% routing, the `{diagnostics, _}` term shape, and the JSON encoding are all
%% covered without a running workspace. The real parse path is covered by the
%% facade test (mock) and the browser e2e (live workspace).
%%====================================================================

diagnostics_empty_code_returns_empty_term_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"diagnostics">>, <<"dg-1">>, undefined),
    ?assertEqual(
        {diagnostics, []},
        beamtalk_repl_ops_dev:handle_term(
            <<"diagnostics">>, #{<<"code">> => <<>>}, Msg, self()
        )
    ).

diagnostics_missing_code_returns_empty_term_test() ->
    %% No `code` key at all defaults to an empty buffer -> no diagnostics, no port.
    Msg = beamtalk_test_repl:make_msg(<<"diagnostics">>, <<"dg-2">>, undefined),
    ?assertEqual(
        {diagnostics, []},
        beamtalk_repl_ops_dev:handle_term(<<"diagnostics">>, #{}, Msg, self())
    ).

diagnostics_non_binary_code_returns_empty_term_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"diagnostics">>, <<"dg-5">>, undefined),
    ?assertEqual(
        {diagnostics, []},
        beamtalk_repl_ops_dev:handle_term(
            <<"diagnostics">>, #{<<"code">> => 5}, Msg, self()
        )
    ).

diagnostics_non_binary_mode_returns_empty_term_test() ->
    %% A non-binary `mode` (a raw TCP/MCP client could send a JSON
    %% number) degrades to [] at the Erlang boundary via the diagnostics_for/3
    %% catch-all, rather than crashing the session. No compiler/port call is made,
    %% so this is covered without a running workspace.
    Msg = beamtalk_test_repl:make_msg(<<"diagnostics">>, <<"dg-4">>, undefined),
    ?assertEqual(
        {diagnostics, []},
        beamtalk_repl_ops_dev:handle_term(
            <<"diagnostics">>, #{<<"code">> => <<"x">>, <<"mode">> => 42}, Msg, self()
        )
    ).

diagnostics_empty_code_encodes_done_status_test() ->
    %% handle/4 runs the term through encode_diagnostics -> WebSocket JSON shape.
    Msg = beamtalk_test_repl:make_msg(<<"diagnostics">>, <<"dg-3">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(<<"diagnostics">>, #{<<"code">> => <<>>}, Msg, self()),
    Decoded = json:decode(Result),
    ?assertEqual([], maps:get(<<"diagnostics">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

%%====================================================================
%% normalize_diagnostics_mode/1 -- diagnostics mode normalisation
%%
%% The Erlang op boundary normalises an unknown-binary `mode` to
%% <<"expression">>, mirroring the Elixir BtAttach.Facade (anything but
%% "method" -> "expression"). A non-binary `mode` is passed through unchanged so
%% diagnostics_for/3's catch-all still degrades it to []. These are
%% white-box checks of the pure normaliser, so no compiler/port is needed.
%%====================================================================

diagnostics_unknown_binary_mode_normalised_to_expression_test() ->
    %% An unknown binary mode (e.g. <<"foo">>) is normalised to the safe
    %% default at the Erlang layer, not just in the Rust port.
    ?assertEqual(
        <<"expression">>,
        beamtalk_repl_ops_dev:normalize_diagnostics_mode(<<"foo">>)
    ).

diagnostics_method_mode_preserved_test() ->
    %% No behaviour change for the known <<"method">> mode.
    ?assertEqual(
        <<"method">>,
        beamtalk_repl_ops_dev:normalize_diagnostics_mode(<<"method">>)
    ).

diagnostics_expression_mode_preserved_test() ->
    %% No behaviour change for the known <<"expression">> mode.
    ?assertEqual(
        <<"expression">>,
        beamtalk_repl_ops_dev:normalize_diagnostics_mode(<<"expression">>)
    ).

diagnostics_empty_binary_mode_normalised_to_expression_test() ->
    %% An empty binary is "not method" and so normalises to expression.
    ?assertEqual(
        <<"expression">>,
        beamtalk_repl_ops_dev:normalize_diagnostics_mode(<<>>)
    ).

diagnostics_non_binary_mode_passed_through_unchanged_test() ->
    %% A non-binary mode is NOT normalised — it is passed through so the
    %% diagnostics_for/3 catch-all degrades it to [], rather than being
    %% silently coerced into expression mode.
    ?assertEqual(
        42,
        beamtalk_repl_ops_dev:normalize_diagnostics_mode(42)
    ),
    ?assertEqual(
        undefined,
        beamtalk_repl_ops_dev:normalize_diagnostics_mode(undefined)
    ).

%%====================================================================
%% diagnostics_for/3's `{ok, Diagnostics}` success branch: the
%% compiler port has to be running to answer at all (the `{error, _}`
%% degrade-to-`[]` branch above already covers the port-down case).
%%====================================================================

diagnostics_for_success_returns_diagnostics_list_test() ->
    ok = beamtalk_test_boot:compiler(),
    Result = beamtalk_repl_ops_dev:diagnostics_for(<<"1 + 1">>, <<"expression">>, #{}),
    %% Leave the app the way this test found it (mirrors
    %% beamtalk_repl_eval_tests.erl's eval_teardown/1 discipline) — later
    %% no-compiler-running tests in the shared EUnit node depend on it.
    _ = application:stop(beamtalk_compiler),
    ?assert(is_list(Result)).

%%====================================================================
%% `statements`: what to evaluate one after the other (BT-7041).
%%====================================================================

statements_op_test() ->
    Op = fun() ->
        beamtalk_repl_ops_dev:handle_term(
            <<"statements">>,
            #{<<"code">> => <<"a := 1\na + 1">>},
            beamtalk_test_repl:make_msg(<<"statements">>, <<"st-1">>, undefined),
            self()
        )
    end,
    ok = beamtalk_test_boot:compiler(),
    Split = Op(),
    _ = application:stop(beamtalk_compiler),
    ?assertEqual({value, #{<<"statements">> => [<<"a := 1">>, <<"a + 1">>]}}, Split),
    ?assertEqual({value, #{<<"statements">> => [<<"a := 1\na + 1">>]}}, Op()).

%%====================================================================
%% `input-finished`: whether a text needs another line (BT-7358).
%%====================================================================

input_finished_op_test() ->
    Op = fun(Code) ->
        beamtalk_repl_ops_dev:handle_term(
            <<"input-finished">>,
            #{<<"code">> => Code},
            beamtalk_test_repl:make_msg(<<"input-finished">>, <<"if-1">>, undefined),
            self()
        )
    end,
    ok = beamtalk_test_boot:compiler(),
    Answers = [Op(Code) || Code <- [<<"3 + 4">>, <<"3 +">>, not_a_text]],
    _ = application:stop(beamtalk_compiler),
    ?assertMatch(
        [
            {value, #{<<"finished">> := true}},
            {value, #{<<"finished">> := false}},
            {error, #beamtalk_error{kind = compile_error}}
        ],
        Answers
    ),
    %% Without the compiler nobody can tell, and a client then runs the text.
    ?assertMatch({error, #beamtalk_error{}}, Op(<<"3 + 4">>)).

%%====================================================================
%% BT-4583: the `diagnostics` op's optional `source_path` param checks the
%% buffer under that file's project scope. A project whose `beamtalk.toml`
%% sets `[diagnostics] type = "error"` turns a type mismatch the path-less
%% (scratch-buffer) request reports as a warning into an error — the same
%% severity `load-project` fails the file on.
%%====================================================================

diagnostics_op_source_path_applies_project_table_test() ->
    ok = beamtalk_test_boot:compiler(),
    Root = filename:join(
        binary_to_list(element(2, beamtalk_file:'tempDirectory'())),
        "bt4583_" ++ beamtalk_test_unique:id()
    ),
    SourcePath = filename:join([Root, "src", "bad.bt"]),
    ok = filelib:ensure_dir(SourcePath),
    Source = <<"typed Value subclass: Bad\n  field: n :: Integer = \"oops\"\n">>,
    try
        ok = file:write_file(
            filename:join(Root, "beamtalk.toml"),
            <<
                "[package]\nname = \"bt4583\"\nversion = \"0.1.0\"\n\n"
                "[diagnostics]\ntype = \"error\"\n"
            >>
        ),
        ok = file:write_file(SourcePath, Source),
        Msg = beamtalk_test_repl:make_msg(<<"diagnostics">>, <<"dg-sp">>, undefined),
        {diagnostics, Scoped} = beamtalk_repl_ops_dev:handle_term(
            <<"diagnostics">>,
            #{
                <<"code">> => Source,
                <<"source_path">> => unicode:characters_to_binary(SourcePath)
            },
            Msg,
            self()
        ),
        {diagnostics, Unscoped} = beamtalk_repl_ops_dev:handle_term(
            <<"diagnostics">>, #{<<"code">> => Source}, Msg, self()
        ),
        %% A non-binary path is ignored, like an absent one.
        {diagnostics, NonBinary} = beamtalk_repl_ops_dev:handle_term(
            <<"diagnostics">>, #{<<"code">> => Source, <<"source_path">> => 42}, Msg, self()
        ),
        ?assertEqual([<<"error">>], mismatch_severities(Scoped)),
        ?assertNotEqual([<<"error">>], mismatch_severities(Unscoped)),
        ?assertEqual(mismatch_severities(Unscoped), mismatch_severities(NonBinary))
    after
        file:del_dir_r(Root),
        _ = application:stop(beamtalk_compiler)
    end.

mismatch_severities(Diagnostics) ->
    [
        Severity
     || #{message := Message, severity := Severity} <- Diagnostics,
        binary:match(Message, <<"declared as Integer">>) =/= nomatch
    ].

%%====================================================================
%% handle/4 -- show-codegen class+selector
%%====================================================================

handle_show_codegen_class_not_found_error_test() ->
    %% Non-existent class name -> class not found error
    Msg = beamtalk_test_repl:make_msg(<<"show-codegen">>, <<"sc-3">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"show-codegen">>,
        #{<<"class">> => <<"NonExistentClass99999">>},
        Msg,
        self()
    ),
    Decoded = json:decode(Result),
    ?assert(maps:is_key(<<"error">>, Decoded)).

handle_show_codegen_class_with_selector_no_class_found_test() ->
    %% class+selector where class doesn't exist -> error
    Msg = beamtalk_test_repl:make_msg(<<"show-codegen">>, <<"sc-4">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"show-codegen">>,
        #{<<"class">> => <<"NonExistentClass99999">>, <<"selector">> => <<"someMethod">>},
        Msg,
        self()
    ),
    Decoded = json:decode(Result),
    ?assert(maps:is_key(<<"error">>, Decoded)).

handle_show_codegen_class_takes_priority_over_code_test() ->
    %% When both class and code are given, class takes priority and errors (non-existent class)
    Msg = beamtalk_test_repl:make_msg(<<"show-codegen">>, <<"sc-5">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"show-codegen">>,
        #{<<"class">> => <<"NonExistentClass99999">>, <<"code">> => <<"1 + 2">>},
        Msg,
        self()
    ),
    Decoded = json:decode(Result),
    %% class path taken, returns error for non-existent class
    ?assert(maps:is_key(<<"error">>, Decoded)).

handle_show_codegen_empty_class_falls_back_to_code_test() ->
    %% Empty class binary is treated as absent; falls back to code path.
    %% Use empty code so we get the "empty expression" error without calling a real session.
    Msg = beamtalk_test_repl:make_msg(<<"show-codegen">>, <<"sc-6">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"show-codegen">>,
        #{<<"class">> => <<>>, <<"code">> => <<>>},
        Msg,
        self()
    ),
    Decoded = json:decode(Result),
    %% Code path taken: error must say "Empty expression", not "class not found".
    ?assert(maps:is_key(<<"error">>, Decoded)),
    ErrorMsg = maps:get(<<"error">>, Decoded),
    ?assert(binary:match(ErrorMsg, <<"Empty expression">>) =/= nomatch).

handle_show_codegen_selector_without_class_test() ->
    %% Providing selector without class returns a specific "selector requires class" error,
    %% not the generic missing-parameter error — consistent with the Rust MCP boundary.
    Msg = beamtalk_test_repl:make_msg(<<"show-codegen">>, <<"sc-7">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"show-codegen">>,
        #{<<"selector">> => <<"greet">>},
        Msg,
        self()
    ),
    Decoded = json:decode(Result),
    ?assert(maps:is_key(<<"error">>, Decoded)),
    %% The error message must mention "selector" (not a generic missing-parameter message).
    ErrorMsg = maps:get(<<"error">>, Decoded),
    ?assert(binary:match(ErrorMsg, <<"selector">>) =/= nomatch).

validate_selector_undefined_returns_ok_test() ->
    %% When SelectorBin is undefined, no validation is needed.
    Result = beamtalk_repl_ops_dev:validate_selector_if_present(
        <<"SomeClass">>, 'SomeClass', undefined
    ),
    ?assertEqual(ok, Result).

-doc """
Unit test for compile_file_for_codegen/2 success path.

Tests that the compiler can take a Beamtalk class source binary and
return Core Erlang text without loading a module into the runtime.
This exercises the compilation side of show_codegen_class_method/3.
""".
compile_file_for_codegen_success_test() ->
    Source = <<"Object subclass: TestCodegenClass\n  greet => 42\n">>,
    Result = beamtalk_repl_compiler:compile_file_for_codegen(Source, undefined),
    case Result of
        {ok, CoreErlang, Warnings} ->
            ?assert(is_binary(CoreErlang)),
            ?assert(byte_size(CoreErlang) > 0),
            ?assert(is_list(Warnings));
        {error, {compile_error, Reason}} when is_binary(Reason) ->
            %% Tolerate only "compiler not available" — any other compile error is a real failure.
            case binary:match(Reason, <<"Compiler not available">>) of
                nomatch -> error({unexpected_compile_error, Reason});
                _ -> ok
            end;
        {error, OtherReason} ->
            error({unexpected_compile_error, OtherReason})
    end.

%%====================================================================
%% handle/4 -- hover
%%====================================================================

handle_hover_empty_code_test() ->
    %% Empty code short-circuits before any binding/registry lookup, so this
    %% needs no runtime: hover returns empty docs ("nothing to show"), which the
    %% client renders as no tooltip.
    Msg = beamtalk_test_repl:make_msg(<<"hover">>, undefined, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"hover">>, #{<<"code">> => <<>>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    ?assertEqual(<<>>, maps:get(<<"docs">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

%%====================================================================
%% hover_docs/4 (no context): every parse_receiver_and_prefix/1 shape
%% it dispatches on.
%%====================================================================

hover_docs_empty_trailing_token_is_empty_test() ->
    %% `{Receiver, <<>>}` — a line ending in whitespace. Defensive: the JS
    %% client never sends this shape, but the code path exists.
    ?assertEqual(<<>>, beamtalk_repl_ops_dev_complete:hover_docs(<<>>, <<"Integer ">>, <<>>, #{})).

hover_docs_multitoken_expression_hovers_the_trailing_word_test() ->
    %% `{expression, _, Word}` — a multi-token receiver expression; only the
    %% trailing word is offered for hover (full receiver inference is future
    %% work), and a lowercase word with no binding degrades to `<<>>`.
    ?assertEqual(
        <<>>, beamtalk_repl_ops_dev_complete:hover_docs(<<>>, <<"\"hello\" size c">>, <<>>, #{})
    ).

hover_docs_bare_class_name_test() ->
    %% `{undefined, Word}` where Word classifies as a class — hover_class/2's
    %% `{class, ClassName}` branch. Whatever format_class_docs/1 returns for
    %% the real bootstrap `Integer` class, the result is always a binary.
    Docs = beamtalk_repl_ops_dev_complete:hover_docs(<<>>, <<"Integer">>, <<>>, #{}),
    ?assert(is_binary(Docs)).

hover_docs_bare_lowercase_token_is_empty_test() ->
    %% A bare lowercase token (an instance/binding) is intentionally NOT
    %% hovered in v1 — hover_class/2's non-class fallback clause.
    ?assertEqual(<<>>, beamtalk_repl_ops_dev_complete:hover_docs(<<>>, <<"count">>, <<>>, #{})).

hover_docs_class_side_method_test() ->
    %% `{Receiver, Word}` with an uppercase class receiver — hover_method/3's
    %% `{class, ClassName}` branch (format_method_doc_class_side/2).
    Docs = beamtalk_repl_ops_dev_complete:hover_docs(<<>>, <<"Integer new">>, <<>>, #{}),
    ?assert(is_binary(Docs)).

hover_docs_instance_side_method_test() ->
    %% `{Receiver, Word}` with a lowercase binding receiver classifying to an
    %% instance — hover_method/3's `{instance, ClassName}` branch
    %% (format_method_doc/2), via classify_by_binding/2's primitive_class_of
    %% path.
    Docs = beamtalk_repl_ops_dev_complete:hover_docs(<<>>, <<"n printString">>, <<>>, #{n => 5}),
    ?assert(is_binary(Docs)).

hover_docs_unclassifiable_receiver_method_is_empty_test() ->
    %% hover_method/3's `undefined` branch: a lowercase receiver with no
    %% matching binding.
    ?assertEqual(
        <<>>,
        beamtalk_repl_ops_dev_complete:hover_docs(<<>>, <<"nosuchbinding printString">>, <<>>, #{})
    ).

%%====================================================================
%% hover_markdown/2: `:help` text → tooltip Markdown (BT-4344)
%%====================================================================

hover_markdown_method_keeps_doc_comment_markdown_test() ->
    %% The `:help` header block becomes an indented code block; the `///`
    %% doc-comment after the first blank line passes through untouched, so its
    %% `## Options` heading and bullets render in the tooltip.
    Help = <<
        "== Fetcher >> fetch:options: ==\n"
        "  fetch: url options: opts\n\n"
        "Fetch a URL.\n\n"
        "## Options\n"
        "- `timeout` - milliseconds"
    >>,
    ?assertEqual(
        <<
            "    == Fetcher >> fetch:options: ==\n"
            "      fetch: url options: opts\n\n"
            "Fetch a URL.\n\n"
            "## Options\n"
            "- `timeout` - milliseconds"
        >>,
        beamtalk_repl_ops_dev_complete:hover_markdown(method, Help)
    ).

hover_markdown_method_without_doc_is_all_preformatted_test() ->
    ?assertEqual(
        <<"    == Integer >> foo ==\n    (inherited from Number)\n      foo">>,
        beamtalk_repl_ops_dev_complete:hover_markdown(
            method, <<"== Integer >> foo ==\n(inherited from Number)\n  foo">>
        )
    ).

hover_markdown_class_is_all_preformatted_test() ->
    %% Class docs interleave the header, class comment and method listing line
    %% by line, so the whole text stays preformatted — blank lines stay blank.
    ?assertEqual(
        <<"    == Counter < Object ==\n    A counter.\n\n    More.\n    Instance methods:\n      increment">>,
        beamtalk_repl_ops_dev_complete:hover_markdown(
            class,
            <<"== Counter < Object ==\nA counter.\n\nMore.\nInstance methods:\n  increment">>
        )
    ).

hover_markdown_empty_is_empty_test() ->
    ?assertEqual(<<>>, beamtalk_repl_ops_dev_complete:hover_markdown(method, <<>>)),
    ?assertEqual(<<>>, beamtalk_repl_ops_dev_complete:hover_markdown(class, <<>>)).

hover_markdown_pins_the_help_method_layout_test() ->
    %% hover_markdown/2 relies on beamtalk_repl_docs:format_method_output/4
    %% laying out a header block with no blank line inside it (header, modifier
    %% and inherited lines, signature), then `\n\n` and the doc-comment. Feed
    %% it the real formatter's output with every optional header line present:
    %% the whole header is preformatted, the doc-comment passes through as is.
    DocText = <<"Fetch a URL.\n\n## Options\n- `timeout` - milliseconds">>,
    Help = beamtalk_repl_docs:format_method_output(
        'Fetcher',
        <<"fetch:options:">>,
        'Object',
        {<<"fetch: url options: opts">>, DocText, [internal, sealed]}
    ),
    Md = beamtalk_repl_ops_dev_complete:hover_markdown(method, Help),
    [Head, Doc] = binary:split(Md, <<"\n\n">>),
    HeadLines = binary:split(Head, <<"\n">>, [global]),
    ?assertEqual(4, length(HeadLines)),
    ?assert(lists:all(fun(L) -> binary:part(L, 0, 4) =:= <<"    ">> end, HeadLines)),
    ?assertEqual(DocText, Doc).

%%====================================================================
%% keyword_send_at/3 + hover_docs/4: keyword-selector hover (BT-4343)
%%====================================================================

kw(Code, Suffix) -> kw(<<>>, Code, Suffix).
kw(Before, Code, Suffix) -> beamtalk_repl_editor_context:keyword_send_at(Before, Code, Suffix).

keyword_send_first_keyword_resolves_full_selector_test() ->
    ?assertEqual(
        {ok, <<"Fetcher">>, <<"fetch:options:">>},
        kw(<<"Fetcher fetch:">>, <<" \"https://example.com\" options: #()">>)
    ).

keyword_send_later_keyword_resolves_full_selector_test() ->
    ?assertEqual(
        {ok, <<"Fetcher">>, <<"fetch:options:">>},
        kw(<<"Fetcher fetch: \"https://example.com\" options:">>, <<" #()">>)
    ).

keyword_send_single_keyword_test() ->
    ?assertEqual({ok, <<"Integer">>, <<"max:">>}, kw(<<"  3 max: 4. Integer max:">>, <<" 7">>)).

keyword_send_literal_receivers_test() ->
    ?assertEqual({ok, <<"3">>, <<"max:">>}, kw(<<"3 max:">>, <<" 4">>)),
    ?assertEqual(
        {ok, <<"\"a b\"">>, <<"includes:">>}, kw(<<"\"a b\" includes:">>, <<" \"b\"">>)
    ).

keyword_send_skips_nested_keywords_in_arguments_test() ->
    %% `at:` inside the parenthesised argument belongs to an inner send.
    ?assertEqual(
        {ok, <<"d">>, <<"at:put:">>},
        kw(<<"d at:">>, <<" (e at: 1) put: [:x | x foo: 2]">>)
    ),
    ?assertEqual(
        {ok, <<"d">>, <<"at:put:">>},
        kw(<<"d at: (e at: 1) put:">>, <<" #(a: b:) , #foo:bar:">>)
    ).

keyword_send_inside_parens_and_after_assignment_test() ->
    ?assertEqual({ok, <<"d">>, <<"at:put:">>}, kw(<<"x := (d at:">>, <<" 1 put: 2) size">>)),
    ?assertEqual({ok, <<"e">>, <<"at:">>}, kw(<<"d at: (e at:">>, <<" 1) put: 2">>)),
    ?assertEqual({ok, <<"Foo">>, <<"bar:">>}, kw(<<"^ Foo bar:">>, <<" 1">>)),
    ?assertEqual({ok, <<"y">>, <<"bar:">>}, kw(<<"[:x | y bar:">>, <<" x]">>)).

keyword_send_strings_and_comments_are_opaque_test() ->
    ?assertEqual(
        {ok, <<"t">>, <<"show:with:">>},
        kw(<<"t show:">>, <<" \"a. b: (\" with: $) // c: d">>)
    ).

keyword_send_unresolvable_receiver_is_none_test() ->
    %% Multi-token receiver expression (full receiver inference is future work).
    ?assertEqual(none, kw(<<"Fetcher new fetch:">>, <<" 1">>)),
    ?assertEqual(none, kw(<<"x > 0 ifTrue:">>, <<" [1]">>)),
    %% Cascade continuation: no receiver token in this segment.
    ?assertEqual(none, kw(<<"t show: 1; show:">>, <<" 2">>)),
    %% An unterminated interpolation makes the text unscannable.
    ?assertEqual(none, kw(<<"t show: \"{x with:">>, <<" 1">>)).

keyword_send_interpolated_strings_are_scanned_test() ->
    %% BT-4463: an interpolated string is one opaque lexeme, so every keyword
    %% of the send resolves — before, around, or after the string.
    ?assertEqual(
        {ok, <<"Transcript">>, <<"show:with:">>},
        kw(<<"Transcript show: \"Hi {name}\" with:">>, <<" x">>)
    ),
    ?assertEqual(
        {ok, <<"Transcript">>, <<"show:with:">>},
        kw(<<"Transcript show:">>, <<" \"Hi {name}\" with: x">>)
    ),
    %% Nested string and brace inside the interpolation.
    ?assertEqual(
        {ok, <<"t">>, <<"show:with:">>},
        kw(<<"t show:">>, <<" \"a {b at: \"k: \"} {c}\" with: 1">>)
    ),
    %% An interpolated string on an earlier line does not hide the send below.
    ?assertEqual(
        {ok, <<"d">>, <<"at:put:">>},
        kw(<<"x := \"{y}\".\nd at:">>, <<" 1 put: 2">>)
    ),
    %% A keyword-looking `…:` inside an interpolated string is not a send.
    ?assertEqual(none, kw(<<"t show: \"{x} a:">>, <<" b\"">>)).

keyword_send_non_keyword_tokens_test() ->
    ?assertEqual(not_keyword, kw(<<"Integer">>, <<>>)),
    ?assertEqual(not_keyword, kw(<<"42 factorial">>, <<" + 1">>)),
    ?assertEqual(not_keyword, kw(<<"\"{x}\" size">>, <<>>)),
    %% `x :=` / `x ::` are assignment / annotation, not keyword parts.
    ?assertEqual(not_keyword, kw(<<"x">>, <<" := 1">>)),
    ?assertEqual(not_keyword, kw(<<"x">>, <<":= 1">>)),
    ?assertEqual(not_keyword, kw(<<"x">>, <<":: Integer">>)),
    %% A symbol's colons are not a send's keywords: a `…:` inside one shows
    %% nothing, and the symbol itself is not a keyword token.
    ?assertEqual(none, kw(<<"#at:put:">>, <<>>)),
    ?assertEqual(not_keyword, kw(<<"#at:put">>, <<>>)),
    ?assertEqual(not_keyword, kw(<<>>, <<>>)).

keyword_send_overlong_line_is_not_scanned_test() ->
    Long = binary:copy(<<"a b: 1. ">>, 3000),
    ?assertEqual(none, kw(<<"Foo bar:">>, Long)),
    ?assertEqual(not_keyword, kw(<<"Foo bar">>, Long)).

keyword_send_split_across_lines_test() ->
    %% A line starting with a keyword part continues the send above it.
    ?assertEqual(
        {ok, <<"Fetcher">>, <<"fetch:options:">>},
        kw(<<"Fetcher fetch:">>, <<" url\n    options: o\nx := 1">>)
    ),
    ?assertEqual(
        {ok, <<"Fetcher">>, <<"fetch:options:">>},
        kw(<<"y := 0.\nFetcher fetch: url\n">>, <<"    options:">>, <<" o\nx := 1">>)
    ),
    %% Blank and comment lines between the parts do not break the send.
    ?assertEqual(
        {ok, <<"d">>, <<"at:put:">>},
        kw(<<"d at: 1\n\n  // value\n">>, <<"  put:">>, <<" 2">>)
    ),
    %% A newline NOT followed by a keyword ends the statement.
    ?assertEqual(
        {ok, <<"d">>, <<"at:">>},
        kw(<<"d at:">>, <<" 1\ne put: 2">>)
    ),
    ?assertEqual({ok, <<"e">>, <<"put:">>}, kw(<<"d at: 1\n">>, <<"e put:">>, <<" 2">>)).

keyword_send_field_access_is_not_a_boundary_test() ->
    %% `self.count max: 3` — the receiver is `self.count`, an expression.
    ?assertEqual(none, kw(<<"self.count max:">>, <<" 3">>)),
    %% A statement-ending `.` still separates.
    ?assertEqual({ok, <<"b">>, <<"max:">>}, kw(<<"a. b max:">>, <<" 3">>)).

keyword_send_binary_or_is_not_a_boundary_test() ->
    %% `flag | other foo: 1` parses as `(flag | other) foo: 1`.
    ?assertEqual(none, kw(<<"flag | other foo:">>, <<" 1">>)),
    %% ...but a block's parameter bar is a boundary.
    ?assertEqual({ok, <<"y">>, <<"bar:">>}, kw(<<"[:a :b | y bar:">>, <<" a]">>)).

keyword_in_string_or_comment_is_none_test() ->
    %% The client sends `…:` only for a keyword part; inside a string or a
    %% comment that must not fall back to a one-keyword lookup.
    ?assertEqual(none, kw(<<"x := \"Fetcher fetch:">>, <<" u\"">>)),
    ?assertEqual(none, kw(<<"// Foo bar:">>, <<" x">>)),
    %% BT-5229: `/*` is no comment, but a stray opener skips to the end of its line.
    ?assertEqual(none, kw(<<"/* Foo bar:">>, <<" x">>)).

hover_docs_keyword_send_unclassifiable_receiver_is_empty_test() ->
    ?assertEqual(
        <<>>,
        beamtalk_repl_ops_dev_complete:hover_docs(
            <<>>, <<"nosuchbinding at:">>, <<" 1 put: 2">>, #{}
        )
    ).

hover_docs_keyword_send_class_receiver_test() ->
    Docs = beamtalk_repl_ops_dev_complete:hover_docs(<<>>, <<"Integer max:">>, <<" 3">>, #{}),
    ?assert(is_binary(Docs)).

%%====================================================================
%% self / super receivers in a method editor (BT-4463)
%%====================================================================

classify_receiver_self_resolves_against_edited_class_test() ->
    ?assertEqual(
        {instance, 'Integer'},
        beamtalk_repl_ops_dev_complete:classify_receiver(<<"self">>, #{}, {'Integer', instance})
    ),
    ?assertEqual(
        {class, 'Integer'},
        beamtalk_repl_ops_dev_complete:classify_receiver(<<"self">>, #{}, {'Integer', class})
    ).

classify_receiver_super_resolves_against_superclass_test() ->
    %% Needs the real `Integer` class, not whatever an earlier module left (BT-4934).
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    Super = beamtalk_runtime_api:superclass('Integer'),
    ?assert(is_atom(Super) andalso Super =/= none),
    ?assertEqual(
        {instance, Super},
        beamtalk_repl_ops_dev_complete:classify_receiver(<<"super">>, #{}, {'Integer', instance})
    ),
    ?assertEqual(
        {class, Super},
        beamtalk_repl_ops_dev_complete:classify_receiver(<<"super">>, #{}, {'Integer', class})
    ).

classify_receiver_super_of_root_class_is_undefined_test() ->
    ?assertEqual(
        undefined,
        beamtalk_repl_ops_dev_complete:classify_receiver(
            <<"super">>, #{}, {'ProtoObject', instance}
        )
    ).

classify_receiver_self_without_context_is_an_ordinary_name_test() ->
    ?assertEqual(undefined, beamtalk_repl_ops_dev_complete:classify_receiver(<<"self">>, #{})),
    ?assertEqual(
        undefined, beamtalk_repl_ops_dev_complete:classify_receiver(<<"self">>, #{}, undefined)
    ).

hover_docs_negative_and_radix_literal_receivers_match_integer_test() ->
    %% Needs the real `Integer` class, not whatever an earlier module left (BT-4934).
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    %% BT-4927: hover shares the tokenizer, so `-5 factorial` / `16rFF factorial`
    %% hover exactly what `42 factorial` does.
    Expected = beamtalk_repl_ops_dev_complete:hover_docs(<<>>, <<"42 factorial">>, <<>>, #{}),
    ?assertNotEqual(<<>>, Expected),
    ?assertEqual(
        Expected, beamtalk_repl_ops_dev_complete:hover_docs(<<>>, <<"-5 factorial">>, <<>>, #{})
    ),
    ?assertEqual(
        Expected, beamtalk_repl_ops_dev_complete:hover_docs(<<>>, <<"16rFF factorial">>, <<>>, #{})
    ).

hover_docs_self_unary_and_keyword_match_a_literal_receiver_test() ->
    %% Needs the real `Integer` class, not whatever an earlier module left (BT-4934).
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    Ctx = {'Integer', instance},
    %% Unary: `self factorial` hovers exactly what `42 factorial` does.
    Expected = beamtalk_repl_ops_dev_complete:hover_docs(<<>>, <<"42 factorial">>, <<>>, #{}),
    ?assertNotEqual(<<>>, Expected),
    ?assertEqual(
        Expected,
        beamtalk_repl_ops_dev_complete:hover_docs(<<>>, <<"self factorial">>, <<>>, #{}, Ctx)
    ),
    %% Keyword: `self max:` resolves like `42 max:`.
    ExpectedKw = beamtalk_repl_ops_dev_complete:hover_docs(<<>>, <<"42 max:">>, <<" 3">>, #{}),
    ?assertEqual(
        ExpectedKw,
        beamtalk_repl_ops_dev_complete:hover_docs(<<>>, <<"self max:">>, <<" 3">>, #{}, Ctx)
    ),
    %% No editor class: `self` stays unresolved.
    ?assertEqual(
        <<>>, beamtalk_repl_ops_dev_complete:hover_docs(<<>>, <<"self factorial">>, <<>>, #{})
    ).

hover_docs_class_side_self_hovers_class_methods_test() ->
    Expected = beamtalk_repl_ops_dev_complete:hover_docs(<<>>, <<"Integer new">>, <<>>, #{}),
    ?assertEqual(
        Expected,
        beamtalk_repl_ops_dev_complete:hover_docs(
            <<>>, <<"self new">>, <<>>, #{}, {'Integer', class}
        )
    ).

%%====================================================================
%% classify_receiver/2's remaining branches: the empty receiver, an
%% uppercase token that names neither a class nor a binding, a lowercase
%% token that is not yet an interned atom, a digit-leading token that is not
%% a bare integer literal, and an unresolvable package-qualified name.
%%====================================================================

classify_receiver_empty_is_undefined_test() ->
    ?assertEqual(undefined, beamtalk_repl_ops_dev_complete:classify_receiver(<<>>, #{})).

classify_receiver_uppercase_unknown_and_unbound_is_undefined_test() ->
    ?assertEqual(
        undefined,
        beamtalk_repl_ops_dev_complete:classify_receiver(<<"NoSuchClassBt3337Dev">>, #{})
    ).

classify_receiver_lowercase_never_interned_is_undefined_test() ->
    %% safe_to_existing_atom/1's `{error, badarg}` branch: this exact binary
    %% has never been interned as an atom anywhere in the VM.
    ?assertEqual(
        undefined,
        beamtalk_repl_ops_dev_complete:classify_receiver(
            <<"__bt3337_never_interned_lowercase_token__">>, #{}
        )
    ).

classify_receiver_non_integer_digit_leading_is_undefined_test() ->
    %% Guards against a float literal (`3.14`) being misclassified as Integer
    %% — the whole token must be digits.
    ?assertEqual(undefined, beamtalk_repl_ops_dev_complete:classify_receiver(<<"3.14">>, #{})).

classify_receiver_unresolvable_qualified_name_is_undefined_test() ->
    ?assertEqual(
        undefined,
        beamtalk_repl_ops_dev_complete:classify_receiver(<<"nosuchpkg3337@Foo">>, #{})
    ).

%%====================================================================
%% handle/4 -- methods with unknown class
%%====================================================================

handle_methods_unknown_class_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"methods">>, <<"m-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"methods">>, #{<<"class">> => <<"NonExistentXyz9999">>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    ?assertEqual([], maps:get(<<"methods">>, Decoded)),
    ?assertEqual([], maps:get(<<"state_vars">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

%%====================================================================
%% resolve_chain_type/2 -- no runtime (all paths return undefined)
%%====================================================================

resolve_chain_type_no_registry_test() ->
    %% With no class registry running, all type lookups return undefined
    Result = beamtalk_repl_ops_dev_complete:resolve_chain_type(<<"x size">>, #{}),
    ?assertEqual(undefined, Result).

resolve_chain_type_keyword_send_test() ->
    %% Keyword sends cannot be parsed as unary chains
    Result = beamtalk_repl_ops_dev_complete:resolve_chain_type(<<"list inject: 0 into:">>, #{}),
    ?assertEqual(undefined, Result).

resolve_chain_type_single_token_test() ->
    Result = beamtalk_repl_ops_dev_complete:resolve_chain_type(<<"Integer">>, #{}),
    ?assertEqual(undefined, Result).

%%====================================================================
%% walk_chain/2 -- without running registry
%%====================================================================

%%====================================================================
%% walk_chain_class/2 -- without running registry
%%====================================================================

%%====================================================================
%% tokenise_binary_chain/1
%%====================================================================

%%====================================================================
%% walk_mixed_chain/2
%%====================================================================

%%====================================================================
%% walk_mixed_chain_class/2
%%====================================================================

%%====================================================================
%% resolve_chain_type/2 with binary chains
%%====================================================================

resolve_chain_type_binary_chain_no_registry_test() ->
    %% Binary chain parses OK but no registry → walk returns undefined
    Result = beamtalk_repl_ops_dev_complete:resolve_chain_type(<<"counter value + 1">>, #{}),
    ?assertEqual(undefined, Result).

%% The `docs` op was hard-removed from `beamtalk_repl_ops_dev:handle/4`.
%% Migration target: `Beamtalk help: ClassName` (or `selector: #sel`).
%% See `beamtalk_repl_server_tests:handle_op_docs_unknown_op_test/0` for the
%% surface-level confirmation that sending `op: "docs"` returns `unknown_op`.

%%====================================================================
%% parse_receiver_and_prefix/1 -- additional edge cases
%%====================================================================

%%====================================================================
%% parse_receiver_and_prefix/1 -- keyword sends mid-chain
%%====================================================================

%%====================================================================
%% handle/4 -- describe omits hard-removed ops
%%====================================================================

handle_describe_omits_removed_ops_test() ->
    %% The deprecated ops `docs`, `load-file`, `reload`, and `modules`
    %% were removed; describe must no longer advertise them.
    Msg = beamtalk_test_repl:make_msg(<<"describe">>, <<"d-dep">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(<<"describe">>, #{}, Msg, self()),
    Decoded = json:decode(Result),
    Ops = maps:get(<<"ops">>, Decoded),
    ?assertEqual(false, maps:is_key(<<"docs">>, Ops)),
    ?assertEqual(false, maps:is_key(<<"load-file">>, Ops)),
    ?assertEqual(false, maps:is_key(<<"reload">>, Ops)),
    ?assertEqual(false, maps:is_key(<<"modules">>, Ops)),
    %% Protocol version was bumped to 2.0 to mark the breaking change.
    %% Asserted through the shared ?PROTOCOL_VERSION macro so a
    %% future bump only requires editing beamtalk.hrl.
    Versions = maps:get(<<"versions">>, Decoded),
    ?assertEqual(?PROTOCOL_VERSION, maps:get(<<"protocol">>, Versions)).

handle_describe_contains_actors_op_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"describe">>, <<"d-actors">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(<<"describe">>, #{}, Msg, self()),
    Decoded = json:decode(Result),
    Ops = maps:get(<<"ops">>, Decoded),
    ?assert(maps:is_key(<<"actors">>, Ops)),
    ?assertEqual([], maps:get(<<"params">>, maps:get(<<"actors">>, Ops))).

handle_describe_contains_inspect_op_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"describe">>, <<"d-inspect">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(<<"describe">>, #{}, Msg, self()),
    Decoded = json:decode(Result),
    Ops = maps:get(<<"ops">>, Decoded),
    ?assert(maps:is_key(<<"inspect">>, Ops)),
    ?assertEqual([<<"actor">>], maps:get(<<"params">>, maps:get(<<"inspect">>, Ops))).

handle_describe_contains_kill_op_test() ->
    Msg = beamtalk_test_repl:make_msg(<<"describe">>, <<"d-kill">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(<<"describe">>, #{}, Msg, self()),
    Decoded = json:decode(Result),
    Ops = maps:get(<<"ops">>, Decoded),
    ?assert(maps:is_key(<<"kill">>, Ops)),
    ?assertEqual([<<"actor">>], maps:get(<<"params">>, maps:get(<<"kill">>, Ops))).

%%====================================================================
%% handle/4 -- complete new format with no cursor
%%====================================================================

handle_complete_new_format_empty_prefix_test() ->
    %% New format without cursor field falls back to get_completions
    Msg = beamtalk_test_repl:make_msg(<<"complete">>, <<"c-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"complete">>, #{<<"code">> => <<>>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    ?assertEqual([], maps:get(<<"completions">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

%%====================================================================
%% Chain walking with class registry (fixture-based)
%%====================================================================

chain_with_registry_test_() ->
    {setup, fun setup_chain_registry/0, fun teardown_chain_registry/1, [
        fun walk_mixed_chain_binary_plus_returns_integer/0,
        fun walk_mixed_chain_binary_lt_returns_boolean/0
    ]}.

setup_chain_registry() ->
    %% Start pg if not running
    beamtalk_test_boot:registry(),
    %% Register a minimal TestInteger class with return type annotations
    IntClass = beamtalk_test_class:start('TestChainInteger', #{
        name => 'TestChainInteger',
        module => 'bt@test@chain_integer',
        superclass => none,
        instance_methods => #{
            '+' => #{block => fun(_, _) -> 0 end, arity => 1},
            '<' => #{block => fun(_, _) -> false end, arity => 1}
        },
        method_return_types => #{
            '+' => 'TestChainInteger',
            '<' => 'TestChainBoolean'
        }
    }),
    BoolClass = beamtalk_test_class:start('TestChainBoolean', #{
        name => 'TestChainBoolean',
        module => 'bt@test@chain_boolean',
        superclass => none,
        instance_methods => #{}
    }),
    [IntClass, BoolClass].

teardown_chain_registry(Classes) ->
    lists:foreach(fun beamtalk_test_class:stop/1, Classes).

walk_mixed_chain_binary_plus_returns_integer() ->
    Result = beamtalk_repl_editor_context:walk_mixed_chain('TestChainInteger', [{binary, '+'}]),
    ?assertEqual({ok, 'TestChainInteger', instance}, Result).

walk_mixed_chain_binary_lt_returns_boolean() ->
    Result = beamtalk_repl_editor_context:walk_mixed_chain('TestChainInteger', [{binary, '<'}]),
    ?assertEqual({ok, 'TestChainBoolean', instance}, Result).

%%====================================================================
%% resolve_qualified_class_name/1
%%====================================================================

resolve_plain_class_name_test() ->
    %% Plain class name that exists as an atom — should resolve normally.
    ?assertEqual(
        {ok, 'Integer'}, beamtalk_repl_errors:resolve_qualified_class_name(<<"Integer">>)
    ).

resolve_plain_class_name_nonexistent_test() ->
    %% Plain class name that does not exist as an atom.
    ?assertEqual(
        {error, badarg},
        beamtalk_repl_errors:resolve_qualified_class_name(<<"XyzzyNonexistent99991">>)
    ).

resolve_qualified_class_nonexistent_package_test() ->
    %% Qualified class from a non-existent package.
    ?assertEqual(
        {error, badarg},
        beamtalk_repl_errors:resolve_qualified_class_name(<<"xyzzy@Parser">>)
    ).

resolve_qualified_class_stdlib_test() ->
    %% A stdlib class via package-qualified name: stdlib@Integer.
    %% The module atom `bt@stdlib@integer` should exist after stdlib is loaded.
    ?assertEqual(
        {ok, 'Integer'},
        beamtalk_repl_errors:resolve_qualified_class_name(<<"stdlib@Integer">>)
    ).

resolve_qualified_class_empty_class_test() ->
    %% "json@" — empty class name after @
    ?assertEqual(
        {error, badarg},
        beamtalk_repl_errors:resolve_qualified_class_name(<<"json@">>)
    ).

resolve_qualified_class_empty_package_test() ->
    %% "@Parser" — empty package before @
    ?assertEqual(
        {error, badarg},
        beamtalk_repl_errors:resolve_qualified_class_name(<<"@Parser">>)
    ).

%%====================================================================
%% parse_receiver_and_prefix with @
%%====================================================================

%% dedupe_keyword_aliases and format_beamtalk_signature tests moved to
%% beamtalk_erlang_help_tests.erl (these functions were extracted into their
%% own module).

%%====================================================================
%% handle/4 -- erlang-help op
%%====================================================================

erlang_help_missing_module_returns_error_test() ->
    %% Empty module binary -> "Module name required" error.
    Msg = beamtalk_test_repl:make_msg(<<"erlang-help">>, <<"eh-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"erlang-help">>, #{<<"module">> => <<>>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    ?assert(maps:is_key(<<"error">>, Decoded)),
    ErrMsg = maps:get(<<"error">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(ErrMsg, <<"Module name required">>)).

erlang_help_unknown_module_returns_not_found_test() ->
    %% A module name that is not an existing atom -> badarg -> not-found error.
    Msg = beamtalk_test_repl:make_msg(<<"erlang-help">>, <<"eh-2">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"erlang-help">>,
        #{<<"module">> => <<"no_such_erlang_module_xyz99999">>},
        Msg,
        self()
    ),
    Decoded = json:decode(Result),
    ?assert(maps:is_key(<<"error">>, Decoded)),
    ErrMsg = maps:get(<<"error">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(ErrMsg, <<"not found">>)).

erlang_help_known_module_returns_docs_test() ->
    %% `lists` is always loaded; format_module_help should succeed and return docs.
    Msg = beamtalk_test_repl:make_msg(<<"erlang-help">>, <<"eh-3">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"erlang-help">>, #{<<"module">> => <<"lists">>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    %% Success path encodes docs (no error key).
    ?assertEqual(false, maps:is_key(<<"error">>, Decoded)).

erlang_help_known_module_unknown_function_returns_error_test() ->
    %% Known module, function that does not exist -> function not-found error.
    Msg = beamtalk_test_repl:make_msg(<<"erlang-help">>, <<"eh-4">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"erlang-help">>,
        #{<<"module">> => <<"lists">>, <<"function">> => <<"no_such_fn_xyz99999">>},
        Msg,
        self()
    ),
    Decoded = json:decode(Result),
    ?assert(maps:is_key(<<"error">>, Decoded)),
    ErrMsg = maps:get(<<"error">>, Decoded),
    %% Hint mentions using :help Erlang <module> to list functions.
    ?assertNotEqual(nomatch, binary:match(ErrMsg, <<"not found">>)).

erlang_help_known_module_known_function_returns_docs_test() ->
    %% `lists:map/2` exists -> function help succeeds.
    Msg = beamtalk_test_repl:make_msg(<<"erlang-help">>, <<"eh-5">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"erlang-help">>,
        #{<<"module">> => <<"lists">>, <<"function">> => <<"map">>},
        Msg,
        self()
    ),
    Decoded = json:decode(Result),
    ?assertEqual(false, maps:is_key(<<"error">>, Decoded)).

%%====================================================================
%% handle/4 -- erlang-complete op
%%====================================================================

erlang_complete_module_prefix_test() ->
    %% No module param -> complete module names by prefix. "list" should match "lists".
    Msg = beamtalk_test_repl:make_msg(<<"erlang-complete">>, <<"ec-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"erlang-complete">>, #{<<"prefix">> => <<"list">>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    Completions = maps:get(<<"completions">>, Decoded),
    ?assert(is_list(Completions)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
    %% Every completion must start with the requested prefix.
    lists:foreach(
        fun(C) -> ?assertEqual({0, 4}, binary:match(C, <<"list">>)) end,
        Completions
    ).

erlang_complete_function_prefix_loaded_module_test() ->
    %% Module given + already loaded -> complete its exported function names.
    %% `lists` is loaded; functions like `map`, `member` start with "m".
    Msg = beamtalk_test_repl:make_msg(<<"erlang-complete">>, <<"ec-2">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"erlang-complete">>,
        #{<<"prefix">> => <<"m">>, <<"module">> => <<"lists">>},
        Msg,
        self()
    ),
    Decoded = json:decode(Result),
    Completions = maps:get(<<"completions">>, Decoded),
    ?assert(is_list(Completions)),
    %% module_info must be filtered out, and all results start with "m".
    ?assertEqual(false, lists:member(<<"module_info">>, Completions)),
    lists:foreach(
        fun(C) -> ?assertEqual({0, 1}, binary:match(C, <<"m">>)) end,
        Completions
    ),
    %% `map` is a well-known lists export.
    ?assert(lists:member(<<"map">>, Completions)).

erlang_complete_unknown_module_returns_empty_test() ->
    %% Module name that is not an existing atom -> badarg -> empty completions.
    Msg = beamtalk_test_repl:make_msg(<<"erlang-complete">>, <<"ec-3">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"erlang-complete">>,
        #{<<"prefix">> => <<"x">>, <<"module">> => <<"no_such_mod_xyz99999">>},
        Msg,
        self()
    ),
    Decoded = json:decode(Result),
    ?assertEqual([], maps:get(<<"completions">>, Decoded)).

erlang_complete_existing_atom_not_a_loaded_module_returns_empty_test() ->
    %% Distinct from the badarg case above — `ok` already exists as
    %% an atom (used throughout this suite) but names no loaded module, so
    %% `code:get_object_code/1`'s `error` branch is reached instead.
    Msg = beamtalk_test_repl:make_msg(<<"erlang-complete">>, <<"ec-4">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"erlang-complete">>,
        #{<<"prefix">> => <<"x">>, <<"module">> => <<"ok">>},
        Msg,
        self()
    ),
    Decoded = json:decode(Result),
    ?assertEqual([], maps:get(<<"completions">>, Decoded)).

%%====================================================================
%% handle/4 -- test / test-all op validation (BT no runtime)
%%====================================================================

handle_test_class_and_file_mutually_exclusive_test() ->
    %% Both class and file given -> mutually-exclusive error.
    Msg = beamtalk_test_repl:make_msg(<<"test">>, <<"t-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"test">>,
        #{<<"class">> => <<"FooTest">>, <<"file">> => <<"foo.bt">>},
        Msg,
        self()
    ),
    Decoded = json:decode(Result),
    ?assert(maps:is_key(<<"error">>, Decoded)),
    ErrMsg = maps:get(<<"error">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(ErrMsg, <<"mutually exclusive">>)).

handle_test_file_not_binary_test() ->
    %% file param that is not a binary -> "'file' must be a binary path" error.
    Msg = beamtalk_test_repl:make_msg(<<"test">>, <<"t-2">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"test">>, #{<<"file">> => 12345}, Msg, self()
    ),
    Decoded = json:decode(Result),
    ?assert(maps:is_key(<<"error">>, Decoded)),
    ErrMsg = maps:get(<<"error">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(ErrMsg, <<"binary path">>)).

handle_test_unknown_class_returns_class_not_found_test() ->
    %% A class name that has never been loaded as an atom -> class-not-found error.
    Msg = beamtalk_test_repl:make_msg(<<"test">>, <<"t-3">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"test">>, #{<<"class">> => <<"NoSuchTestClassXyz99999">>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    ?assert(maps:is_key(<<"error">>, Decoded)),
    ErrMsg = maps:get(<<"error">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(ErrMsg, <<"Unknown class">>)).

%%====================================================================
%% handle/4 -- list-classes filter validation
%%====================================================================

handle_list_classes_unknown_filter_returns_error_test() ->
    %% A filter that is not stdlib/user and not an existing atom -> argument error.
    Msg = beamtalk_test_repl:make_msg(<<"list-classes">>, <<"lc-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"list-classes">>,
        #{<<"filter">> => <<"NoSuchFilterClassXyz99999">>},
        Msg,
        self()
    ),
    Decoded = json:decode(Result),
    ?assert(maps:is_key(<<"error">>, Decoded)),
    ErrMsg = maps:get(<<"error">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(ErrMsg, <<"Unknown filter">>)).

%%====================================================================
%% encode helpers: {codegen, _, _} term via show-codegen success path
%%====================================================================

%% validate_list_classes_filter/1 is internal; its observable behaviour is
%% exercised through handle(<<"list-classes">>, ...). The success branch with
%% an empty registry is covered by the fixture-based list-classes tests below.

%%====================================================================
%% Fixture: a live class registry with real classes (exercises the
%% completion + reflection + show-codegen-class paths).
%%====================================================================

dev_runtime_test_() ->
    {setup, fun setup_dev_runtime/0, fun teardown_dev_runtime/1, fun(_) ->
        [
            {"complete without cursor with class prefix",
                fun complete_no_cursor_class_prefix_returns_class/0},
            {"get_completions matches registered class", fun get_completions_matches_class/0},
            {"get_completions includes builtin keyword", fun get_completions_includes_keyword/0},
            {"context completion: class receiver -> class methods",
                fun context_completion_class_receiver/0},
            {"context completion: class receiver empty prefix",
                fun context_completion_class_empty_prefix/0},
            {"context completion: integer literal receiver",
                fun context_completion_integer_literal/0},
            {"context completion: radix integer literal receiver",
                fun context_completion_radix_integer_literal/0},
            {"context completion: negative integer literal receiver",
                fun context_completion_negative_integer_literal/0},
            {"context completion: negative/radix floats stay unclassified",
                fun context_completion_floats_unclassified_negative_radix_integer/0},
            {"context completion: string literal receiver",
                fun context_completion_string_literal/0},
            {"context completion: binding receiver", fun context_completion_binding_receiver/0},
            {"context completion: unknown lowercase receiver -> empty",
                fun context_completion_unknown_lowercase/0},
            {"methods op returns instance + class methods", fun methods_op_returns_methods/0},
            {"methods op tags a synthetic method's source_status (BT-3444)",
                fun methods_op_tags_synthetic_source_status/0},
            {"methods op returns state vars", fun methods_op_returns_state_vars/0},
            {"methods op state vars carry a real line when xref-registered",
                fun methods_op_state_vars_carry_line_when_registered/0},
            {"list_class_methods_for_ws includes inherited side tags",
                fun list_class_methods_known_class/0},
            {"list-classes op returns the registered class", fun list_classes_op_returns_class/0},
            {"list-classes filter stdlib excludes non-stdlib class",
                fun list_classes_filter_stdlib/0},
            {"list-classes superclass filter", fun list_classes_superclass_filter/0},
            {"show-codegen class: selector not found error",
                fun show_codegen_class_selector_not_found/0},
            {"validate_selector_if_present known selector -> ok", fun validate_selector_known/0},
            {"validate_selector_if_present unknown selector -> error",
                fun validate_selector_unknown/0},
            {"classify class receiver via get_methods_for_receiver",
                fun get_methods_for_receiver_class/0},
            {"resolve_chain_type class side via registry", fun resolve_chain_type_class_side/0},
            {"show-codegen class without selector compiles source",
                fun show_codegen_class_compiles_source/0},
            {"cross-package internal class excluded from completions",
                fun completions_exclude_cross_package_internal/0},
            {"expression completion: class chain -> instance methods",
                fun context_completion_expression_instance_methods/0},
            {"expression completion: class-side chain -> class methods",
                fun context_completion_expression_class_methods/0},
            {"expression completion: unresolvable chain -> empty",
                fun context_completion_expression_unresolvable/0},
            {"methods op via package-qualified class name",
                fun list_class_methods_qualified_name/0},
            {"test op for a known (non-TestCase) class returns a response",
                fun test_op_known_class_returns_response/0},
            {"walk_chain follows instance return type", fun walk_chain_follows_return_type/0},
            {"walk_chain instance-then-class transition", fun walk_chain_instance_then_class/0},
            {"walk_chain_class first hop transitions to instance",
                fun walk_chain_class_first_hop_instance/0},
            {"walk_mixed_chain unary class transition",
                fun walk_mixed_chain_unary_class_transition/0},
            {"walk_mixed_chain_class first hop transitions to instance",
                fun walk_mixed_chain_class_first_hop_instance/0},
            {"resolve_chain_type instance chain via registry",
                fun resolve_chain_type_instance_chain/0},
            {"expression completion empty prefix lists all instance methods",
                fun context_completion_expression_empty_prefix/0},
            {"uppercase binding (non-class) classifies via binding",
                fun classify_uppercase_binding/0},
            {"qualified @ receiver classifies as class",
                fun context_completion_qualified_receiver/0},
            {"list-classes user filter includes user class",
                fun list_classes_user_filter_includes/0},
            {"single-line doc surfaces verbatim in list-classes",
                fun list_classes_single_line_doc/0},
            {"type-annotation position (space before ::) offers class names",
                fun type_annotation_completion_class_name_spaced/0},
            {"type-annotation position (no space before ::) offers class names",
                fun type_annotation_completion_class_name_attached/0},
            {"type-annotation position (no space, keyword-send receiver) offers class names",
                fun type_annotation_completion_class_name_attached_keyword_receiver/0},
            {"type-annotation position (space, keyword-send receiver) offers class names",
                fun type_annotation_completion_class_name_spaced_keyword_receiver/0},
            {"type-annotation position offers live alias names alongside classes",
                fun type_annotation_completion_alias_name/0},
            {"type-annotation position with empty prefix offers all candidates",
                fun type_annotation_completion_empty_prefix/0},
            {"single-colon keyword-selector prefix is not annotation position",
                fun single_colon_not_annotation_position/0},
            {"collect_all_methods dedups an overridden inherited selector",
                fun collect_all_methods_dedups_override/0},
            {"inherited-methods op returns only non-local methods, attributed to their class",
                fun inherited_methods_excludes_local_attributes_defining_class/0},
            {"inherited-methods op excludes a locally-overridden selector entirely",
                fun inherited_methods_excludes_shadowed_override/0},
            {"inherited-methods op on a root class (no superclass) returns nothing",
                fun inherited_methods_root_class_empty/0},
            {"inherited-methods ws op end-to-end via handle/4", fun inherited_methods_op_handle/0}
        ]
    end}.

collect_all_methods_dedups_override() ->
    %% Regression: WidgetDev overrides WidgetDevBase's inheritedGreet
    %% (see setup_dev_runtime/0). Local-overrides-wins shadowing means the
    %% overridden selector must appear exactly once — never once from
    %% WidgetDev's own local methods and again from WidgetDevBase's.
    Result = beamtalk_repl_ops_dev_complete:collect_all_methods('WidgetDev', 0),
    Occurrences = [S || S <- Result, S =:= 'inheritedGreet'],
    ?assertEqual(1, length(Occurrences)),
    %% Sanity: non-overridden local and inherited methods are still present.
    ?assert(lists:member('render', Result)),
    ?assert(lists:member('next', Result)).

inherited_methods_excludes_local_attributes_defining_class() ->
    %% WidgetDev's own methods (render/resize/next/inheritedGreet
    %% instance-side, create class-side) must not appear — only WidgetDevBase's
    %% never-shadowed baseOnly/baseClassOnly, each carrying its defining class.
    Result = beamtalk_repl_ops_dev:list_inherited_methods_for_ws(<<"WidgetDev">>),
    Names = [maps:get(<<"name">>, M) || M <- Result],
    ?assertEqual([<<"baseClassOnly">>, <<"baseOnly">>], lists:sort(Names)),
    lists:foreach(
        fun(Local) -> ?assertNot(lists:member(Local, Names)) end,
        [<<"render">>, <<"resize">>, <<"next">>, <<"inheritedGreet">>, <<"create">>]
    ),
    [InstanceRow] = [M || M <- Result, maps:get(<<"name">>, M) =:= <<"baseOnly">>],
    ?assertEqual(<<"instance">>, maps:get(<<"side">>, InstanceRow)),
    ?assertEqual(<<"WidgetDevBase">>, maps:get(<<"defining_class">>, InstanceRow)),
    [ClassRow] = [M || M <- Result, maps:get(<<"name">>, M) =:= <<"baseClassOnly">>],
    ?assertEqual(<<"class">>, maps:get(<<"side">>, ClassRow)),
    ?assertEqual(<<"WidgetDevBase">>, maps:get(<<"defining_class">>, ClassRow)).

inherited_methods_excludes_shadowed_override() ->
    %% WidgetDev overrides
    %% WidgetDevBase's inheritedGreet, so it is local now, not inherited —
    %% it must not appear in the inherited-methods result at all (neither
    %% attributed to WidgetDev nor, incorrectly, to WidgetDevBase).
    Result = beamtalk_repl_ops_dev:list_inherited_methods_for_ws(<<"WidgetDev">>),
    Names = [maps:get(<<"name">>, M) || M <- Result],
    ?assertNot(lists:member(<<"inheritedGreet">>, Names)).

inherited_methods_root_class_empty() ->
    %% WidgetDevBase has no superclass — nothing to inherit.
    ?assertEqual([], beamtalk_repl_ops_dev:list_inherited_methods_for_ws(<<"WidgetDevBase">>)).

inherited_methods_op_handle() ->
    Msg = beamtalk_test_repl:make_msg(<<"inherited-methods">>, <<"im-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"inherited-methods">>, #{<<"class">> => <<"WidgetDev">>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
    Methods = maps:get(<<"methods">>, Decoded),
    Names = [maps:get(<<"name">>, M) || M <- Methods],
    ?assertEqual([<<"baseClassOnly">>, <<"baseOnly">>], lists:sort(Names)),
    [
        beamtalk_test_wire_payloads:assert_row_shape(<<"inherited-methods">>, <<"methods">>, M)
     || M <- Methods
    ].

context_completion_expression_empty_prefix() ->
    %% "WidgetDev create " — resolved instance receiver with empty prefix returns
    %% all instance methods (filter_by_prefix empty-prefix usort branch).
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(<<"WidgetDev create ">>),
    ?assert(lists:member(<<"render">>, Result)),
    ?assert(lists:member(<<"resize">>, Result)),
    ?assert(lists:member(<<"next">>, Result)).

classify_uppercase_binding() ->
    %% `BtBindingProbe` is an existing atom but not a registered class, so the
    %% uppercase branch of classify_receiver falls back to the binding lookup.
    %% The binding holds an integer (primitive_class_of → 'Integer'), and the
    %% Integer fixture class is registered, so completion offers Integer methods.
    Bindings = #{'BtBindingProbe' => 99},
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(
        <<"BtBindingProbe ab">>, Bindings
    ),
    ?assert(lists:member(<<"abs">>, Result)).

context_completion_qualified_receiver() ->
    %% "test@WidgetDev re" — the @-qualified receiver resolves to WidgetDev (a
    %% class object), so class-side completions are offered. Exercises the
    %% resolve_qualified_class_name branch inside classify_receiver/2.
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(<<"test@WidgetDev cr">>),
    ?assert(lists:member(<<"create">>, Result)).

list_classes_user_filter_includes() ->
    %% With WidgetDev registered under a non-stdlib module, the "user" filter
    %% must include it (exercises should_include_class/4 not-stdlib branch).
    Msg = beamtalk_test_repl:make_msg(<<"list-classes">>, <<"lcui-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"list-classes">>, #{<<"filter">> => <<"user">>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    ClassList = maps:get(<<"class_list">>, Decoded),
    Names = [maps:get(<<"name">>, C) || C <- ClassList],
    ?assert(lists:member(<<"WidgetDev">>, Names)).

list_classes_single_line_doc() ->
    %% OneLineDocDev's doc has no newline; first_line/1 returns it verbatim.
    Msg = beamtalk_test_repl:make_msg(<<"list-classes">>, <<"lcd-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(<<"list-classes">>, #{}, Msg, self()),
    Decoded = json:decode(Result),
    ClassList = maps:get(<<"class_list">>, Decoded),
    [Row] = [C || C <- ClassList, maps:get(<<"name">>, C) =:= <<"OneLineDocDev">>],
    ?assertEqual(<<"Single line doc no newline">>, maps:get(<<"doc">>, Row)).

walk_chain_follows_return_type() ->
    %% next returns a WidgetDev instance, so walk_chain follows the hop.
    ?assertEqual(
        {ok, 'WidgetDev', instance},
        beamtalk_repl_editor_context:walk_chain('WidgetDev', [next])
    ).

walk_chain_instance_then_class() ->
    %% "next class" — follow next (→ WidgetDev instance) then transition to class.
    ?assertEqual(
        {ok, 'WidgetDev', class},
        beamtalk_repl_editor_context:walk_chain('WidgetDev', [next, class])
    ).

walk_chain_class_first_hop_instance() ->
    %% Class-side create returns a WidgetDev instance, so the chain switches
    %% to the instance side for the remaining (empty) hops.
    ?assertEqual(
        {ok, 'WidgetDev', instance},
        beamtalk_repl_editor_context:walk_chain_class('WidgetDev', [create])
    ).

walk_mixed_chain_unary_class_transition() ->
    %% {unary, class} after a resolvable hop transitions instance → class.
    ?assertEqual(
        {ok, 'WidgetDev', class},
        beamtalk_repl_editor_context:walk_mixed_chain('WidgetDev', [{unary, next}, {unary, class}])
    ).

walk_mixed_chain_class_first_hop_instance() ->
    %% Class-side create returns an instance; mixed-chain-class switches sides.
    ?assertEqual(
        {ok, 'WidgetDev', instance},
        beamtalk_repl_editor_context:walk_mixed_chain_class('WidgetDev', [{unary, create}])
    ).

resolve_chain_type_instance_chain() ->
    %% "WidgetDev create next" — class create → instance, then next → instance.
    ?assertEqual(
        {ok, 'WidgetDev', instance},
        beamtalk_repl_ops_dev_complete:resolve_chain_type(<<"WidgetDev create next">>, #{})
    ).

test_op_known_class_returns_response() ->
    %% WidgetDev is a real registered class atom (so safe_to_existing_atom
    %% succeeds), but it is not a TestCase subclass. run_test_op/2 therefore
    %% runs the runner branch: it either returns test results or a structured
    %% error — both are well-formed JSON with a status field. This exercises
    %% the run_class_by_name path rather than the early class-not-found return.
    Msg = beamtalk_test_repl:make_msg(<<"test">>, <<"tk-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"test">>, #{<<"class">> => <<"WidgetDev">>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    ?assert(is_map(Decoded)),
    ?assert(maps:is_key(<<"status">>, Decoded)).

setup_dev_runtime() ->
    beamtalk_test_boot:registry(),
    %% Base class (superclass) so the hierarchy walk has > 1 level.
    BaseClass = beamtalk_test_class:start('WidgetDevBase', #{
        name => 'WidgetDevBase',
        module => 'bt@test@widget_dev_base',
        superclass => none,
        instance_methods => #{
            'inheritedGreet' => #{block => fun(_, _) -> ok end, arity => 0},
            %% A genuinely-inherited (never shadowed) instance
            %% method, so `list_inherited_methods_for_ws('WidgetDev')` has
            %% something real to attribute back to WidgetDevBase.
            'baseOnly' => #{block => fun(_, _) -> ok end, arity => 0}
        },
        class_methods => #{
            %% Same, on the class side.
            'baseClassOnly' => #{block => fun(_, _) -> ok end, arity => 0}
        }
    }),
    %% Concrete class with instance + class methods, fields, and a doc string.
    WidgetClass = beamtalk_test_class:start('WidgetDev', #{
        name => 'WidgetDev',
        module => 'bt@test@widget_dev',
        superclass => 'WidgetDevBase',
        doc => <<"A widget for dev tests.\nSecond line ignored.">>,
        fields => [width, height],
        instance_methods => #{
            'render' => #{block => fun(_, _) -> ok end, arity => 0},
            'resize' => #{block => fun(_, _, _) -> ok end, arity => 2},
            'next' => #{block => fun(_, _) -> ok end, arity => 0},
            %% Overrides WidgetDevBase's inheritedGreet — regression fixture
            %% ensuring collect_all_methods does not return an overridden
            %% selector twice, once from LocalMethods and once from
            %% InheritedMethods.
            'inheritedGreet' => #{block => fun(_, _) -> ok end, arity => 0}
        },
        method_return_types => #{
            'next' => 'WidgetDev'
        },
        class_methods => #{
            'create' => #{block => fun(_, _) -> ok end, arity => 0}
        },
        class_method_return_types => #{
            'create' => 'WidgetDev'
        }
    }),
    %% A class named "Integer" so a binding holding an integer (whose
    %% primitive_class_of is 'Integer') classifies as an instance receiver,
    %% and "String" for string-literal classification.
    %% 'Integer'/'String' may already be registered by the runtime bootstrap (or
    %% by another test module in the shared EUnit node), so tolerate
    %% already_started and only kill the ones this fixture actually owns.
    {IntClass, IntOwned} = start_dev_class('Integer', #{
        name => 'Integer',
        module => 'bt@test@integer_dev',
        superclass => none,
        instance_methods => #{
            'abs' => #{block => fun(_, _) -> 0 end, arity => 0}
        }
    }),
    %% Use the real String method name 'uppercase' so the string-literal
    %% completion test passes whether this fixture's String is used (isolated
    %% run) or the bootstrap String is reused (combined run).
    {StrClass, StrOwned} = start_dev_class('String', #{
        name => 'String',
        module => 'bt@test@string_dev',
        superclass => none,
        instance_methods => #{
            'uppercase' => #{block => fun(_, _) -> ok end, arity => 0}
        }
    }),
    %% ADR 0071 Phase 5: an internal class in a *named* package (test) — the REPL
    %% runs in the implicit nil package, so this class must be filtered out of
    %% cross-package completions (exercises is_cross_package_internal/1 true path).
    HiddenClass = beamtalk_test_class:start('HiddenDevWidget', #{
        name => 'HiddenDevWidget',
        module => 'bt@test@hidden_dev_widget',
        superclass => none,
        is_internal => true,
        instance_methods => #{
            'secret' => #{block => fun(_, _) -> ok end, arity => 0}
        }
    }),
    %% A class whose doc has no newline, exercising first_line/1's no-split branch.
    OneLineClass = beamtalk_test_class:start('OneLineDocDev', #{
        name => 'OneLineDocDev',
        module => 'bt@test@one_line_doc_dev',
        superclass => none,
        doc => <<"Single line doc no newline">>,
        instance_methods => #{}
    }),
    [BaseClass, WidgetClass, HiddenClass, OneLineClass] ++
        [IntClass || IntOwned] ++ [StrClass || StrOwned].

%% Start a class for the dev-runtime fixture, tolerating a class already
%% registered by the runtime bootstrap or another module. Returns {Name, Owned}
%% where Owned is false for a reused registration (teardown must not kill it).
start_dev_class(Name, Spec) ->
    case beamtalk_class_registry:class_exists(Name) of
        false -> {beamtalk_test_class:start(Name, Spec), true};
        true -> {Name, false}
    end.

teardown_dev_runtime(Classes) ->
    lists:foreach(fun beamtalk_test_class:stop/1, Classes).

complete_no_cursor_class_prefix_returns_class() ->
    %% No "cursor" field: get_completions matches the class by prefix.
    Msg = beamtalk_test_repl:make_msg(<<"complete">>, undefined, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"complete">>, #{<<"code">> => <<"WidgetD">>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    Completions = maps:get(<<"completions">>, Decoded),
    ?assert(lists:member(<<"WidgetDev">>, Completions)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

get_completions_matches_class() ->
    Result = beamtalk_repl_ops_dev_complete:get_completions(<<"WidgetD">>),
    ?assert(lists:member(<<"WidgetDev">>, Result)),
    %% A non-matching prefix yields no class names.
    ?assertEqual(
        false,
        lists:member(<<"WidgetDev">>, beamtalk_repl_ops_dev_complete:get_completions(<<"Zzz">>))
    ).

get_completions_includes_keyword() ->
    %% "sel" should match the builtin keyword "self".
    Result = beamtalk_repl_ops_dev_complete:get_completions(<<"sel">>),
    ?assert(lists:member(<<"self">>, Result)).

context_completion_class_receiver() ->
    %% "WidgetDev cr" -> class-side method "create" plus ProtoObject methods.
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(<<"WidgetDev cr">>),
    ?assert(lists:member(<<"create">>, Result)).

context_completion_class_empty_prefix() ->
    %% "WidgetDev " (empty prefix) -> all class-side methods.
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(<<"WidgetDev ">>),
    ?assert(lists:member(<<"create">>, Result)).

context_completion_integer_literal() ->
    %% Integer literal receiver -> instance methods of Integer ("abs").
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(<<"42 ab">>),
    ?assert(lists:member(<<"abs">>, Result)).

context_completion_radix_integer_literal() ->
    %% BT-4927: a radix literal is an Integer, same as `42`.
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(<<"16r1F ab">>),
    ?assert(lists:member(<<"abs">>, Result)),
    ?assert(
        lists:member(
            <<"abs">>, beamtalk_repl_ops_dev_complete:get_context_completions(<<"2r1010 ">>)
        )
    ).

context_completion_negative_integer_literal() ->
    %% Needs the real `Integer` class, not whatever an earlier module left (BT-4934).
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    %% BT-4927: a negative literal is an Integer.
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(<<"-5 ab">>),
    ?assert(lists:member(<<"abs">>, Result)),
    %% ...and a send chain off it resolves through the same receiver.
    ?assert(
        lists:member(
            <<"abs">>, beamtalk_repl_ops_dev_complete:get_context_completions(<<"-5 abs ab">>)
        )
    ).

context_completion_floats_unclassified_negative_radix_integer() ->
    %% Floats are not classified (see completion_receiver_literal_corpus.json).
    lists:foreach(
        fun(Line) ->
            ?assertEqual([], beamtalk_repl_ops_dev_complete:get_context_completions(Line))
        end,
        [<<"-1.5 ab">>, <<"1e-3 ab">>]
    ),
    %% A negative radix literal is one Integer token (BT-5182).
    ?assert(
        lists:member(
            <<"abs">>, beamtalk_repl_ops_dev_complete:get_context_completions(<<"-16rFF ab">>)
        )
    ).

context_completion_string_literal() ->
    %% String literal receiver -> String instance methods ("uppercase").
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(<<"\"hi\" up">>),
    ?assert(lists:member(<<"uppercase">>, Result)).

context_completion_binding_receiver() ->
    %% A lowercase binding holding an integer classifies as Integer instance.
    Bindings = #{n => 7},
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(<<"n ab">>, Bindings),
    ?assert(lists:member(<<"abs">>, Result)).

context_completion_unknown_lowercase() ->
    %% A lowercase identifier with no binding -> no receiver classification -> [].
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(<<"undefinedvar re">>, #{}),
    ?assertEqual([], Result).

methods_op_returns_methods() ->
    Msg = beamtalk_test_repl:make_msg(<<"methods">>, <<"mm-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"methods">>, #{<<"class">> => <<"WidgetDev">>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    Methods = maps:get(<<"methods">>, Decoded),
    Names = [maps:get(<<"name">>, M) || M <- Methods],
    ?assert(lists:member(<<"render">>, Names)),
    ?assert(lists:member(<<"create">>, Names)),
    %% Side tags must distinguish instance from class methods.
    Sides = [maps:get(<<"side">>, M) || M <- Methods, maps:get(<<"name">>, M) =:= <<"create">>],
    ?assertEqual([<<"class">>], Sides),
    %% A live row has the keys and JSON types the shared wire fixture pins (BT-5049).
    [beamtalk_test_wire_payloads:assert_row_shape(<<"methods">>, <<"methods">>, M) || M <- Methods].

methods_op_tags_synthetic_source_status() ->
    %% The VS Code Workspace Explorer sidebar badges a compiler-
    %% generated method (no user-written declaration anywhere in source) as
    %% visibly distinct — the same `source_status = synthetic` fact the
    %% LiveView IDE method list already badges. WidgetDev's
    %% `render` isn't really synthetic (it's a plain hand-registered test
    %% fixture method), but xref doesn't know that — tagging its xref row
    %% `synthetic` here exercises the ws op's tagging path exactly as it
    %% would run against a real `Value subclass:`'s generated accessor.
    beamtalk_test_boot:ensure_server(beamtalk_xref),
    ok = beamtalk_xref:register_class('WidgetDev', [
        #{
            class_side => false,
            selector => render,
            line => 7,
            sends => [],
            references => [],
            source_status => synthetic,
            provenance => class_body
        }
    ]),
    Msg = beamtalk_test_repl:make_msg(<<"methods">>, <<"mm-4">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"methods">>, #{<<"class">> => <<"WidgetDev">>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    Methods = maps:get(<<"methods">>, Decoded),
    ByName = maps:from_list([{maps:get(<<"name">>, M), M} || M <- Methods]),
    RenderRow = maps:get(<<"render">>, ByName),
    ?assertEqual(<<"synthetic">>, maps:get(<<"source_status">>, RenderRow)),
    %% A synthetic row carries its signature for the hover.
    ?assertEqual(<<"render">>, maps:get(<<"signature">>, RenderRow)),
    %% `resize` carries no xref row at all — the honest "no source" default,
    %% never mistaken for `synthetic`.
    ResizeRow = maps:get(<<"resize">>, ByName),
    ?assertEqual(<<"unindexed_runtime_fun">>, maps:get(<<"source_status">>, ResizeRow)),
    %% Clean up so this fixture's xref rows don't leak into other tests that
    %% share the WidgetDev fixture (mirrors
    %% methods_op_state_vars_carry_line_when_registered's cleanup).
    ok = beamtalk_xref:register_class('WidgetDev', []).

methods_op_returns_state_vars() ->
    %% WidgetDev is built directly via beamtalk_object_class:start/2
    %% (setup_dev_runtime/0), not compiled — no state_var_xref was ever baked
    %% for it, so every entry's line is `null`. This is exactly the "class
    %% predates the feature / ClassBuilder-built" fallback case
    %% beamtalk.navigateToStateVar's regex fallback exists for.
    Msg = beamtalk_test_repl:make_msg(<<"methods">>, <<"mm-2">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"methods">>, #{<<"class">> => <<"WidgetDev">>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    StateVars = maps:get(<<"state_vars">>, Decoded),
    Names = [maps:get(<<"name">>, V) || V <- StateVars],
    ?assertEqual([<<"height">>, <<"width">>], Names),
    Lines = [maps:get(<<"line">>, V) || V <- StateVars],
    ?assertEqual([null, null], Lines),
    [
        beamtalk_test_wire_payloads:assert_row_shape(<<"methods">>, <<"state_vars">>, V)
     || V <- StateVars
    ].

methods_op_state_vars_carry_line_when_registered() ->
    %% Once beamtalk_xref has real rows for a class (as codegen bakes
    %% for a compiled class via register_class/0), the ws op surfaces them.
    %% beamtalk_xref is a beamtalk_runtime_sup worker; this app's eunit run
    %% doesn't necessarily boot that supervision tree, so stand one up
    %% on-demand exactly like beamtalk_xref_tests:setup/0 does.
    beamtalk_test_boot:ensure_server(beamtalk_xref),
    ok = beamtalk_xref:register_state_vars('WidgetDev', [
        #{name => width, line => 12},
        #{name => height, line => 13}
    ]),
    Msg = beamtalk_test_repl:make_msg(<<"methods">>, <<"mm-3">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"methods">>, #{<<"class">> => <<"WidgetDev">>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    StateVars = maps:get(<<"state_vars">>, Decoded),
    ByName = maps:from_list([
        {maps:get(<<"name">>, V), maps:get(<<"line">>, V)}
     || V <- StateVars
    ]),
    ?assertEqual(#{<<"width">> => 12, <<"height">> => 13}, ByName),
    %% Clean up so this fixture doesn't leak real lines into other tests that
    %% share the WidgetDev fixture (setup_dev_runtime/0's own state, not this
    %% test's registration, is the source of truth for what WidgetDev "is").
    ok = beamtalk_xref:register_state_vars('WidgetDev', []).

list_class_methods_known_class() ->
    Result = beamtalk_repl_ops_dev:list_class_methods_for_ws(<<"WidgetDev">>),
    Names = [maps:get(<<"name">>, M) || M <- Result],
    ?assert(lists:member(<<"render">>, Names)),
    ?assert(lists:member(<<"resize">>, Names)),
    ?assert(lists:member(<<"create">>, Names)).

list_classes_op_returns_class() ->
    Msg = beamtalk_test_repl:make_msg(<<"list-classes">>, <<"lc-2">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(<<"list-classes">>, #{}, Msg, self()),
    Decoded = json:decode(Result),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)),
    ClassList = maps:get(<<"class_list">>, Decoded),
    Names = [maps:get(<<"name">>, C) || C <- ClassList],
    ?assert(lists:member(<<"WidgetDev">>, Names)),
    %% The WidgetDev row must carry the first line of its doc and its superclass.
    [Row] = [C || C <- ClassList, maps:get(<<"name">>, C) =:= <<"WidgetDev">>],
    ?assertEqual(<<"A widget for dev tests.">>, maps:get(<<"doc">>, Row)),
    ?assertEqual(<<"WidgetDevBase">>, maps:get(<<"superclass">>, Row)),
    ?assertEqual(0, maps:get(<<"actor_count">>, Row)),
    %% Classification, reused (not re-derived) from the System
    %% Browser's `browse-classes` classifier — see `source_origin_of/2`.
    ?assert(
        lists:member(
            maps:get(<<"source_origin">>, Row), [<<"stdlib">>, <<"project">>, <<"dependency">>]
        )
    ),
    %% Every row has the keys and JSON types the shared wire fixture pins (BT-5049).
    [
        beamtalk_test_wire_payloads:assert_row_shape(<<"list-classes">>, <<"class_list">>, C)
     || C <- ClassList
    ].

list_classes_filter_stdlib() ->
    %% WidgetDev is registered with a non-stdlib module, so the stdlib filter
    %% must exclude it.
    Msg = beamtalk_test_repl:make_msg(<<"list-classes">>, <<"lc-3">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"list-classes">>, #{<<"filter">> => <<"stdlib">>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    ClassList = maps:get(<<"class_list">>, Decoded),
    Names = [maps:get(<<"name">>, C) || C <- ClassList],
    ?assertEqual(false, lists:member(<<"WidgetDev">>, Names)),
    %% Everything the "stdlib" filter lets through must carry the matching
    %% source_origin — the filter and the row-level classification must agree
    %% (vacuously true if no stdlib classes are loaded in this eunit sandbox).
    Origins = [maps:get(<<"source_origin">>, C) || C <- ClassList],
    ?assertEqual([], [O || O <- Origins, O =/= <<"stdlib">>]).

list_classes_superclass_filter() ->
    %% Filtering by superclass WidgetDevBase should include WidgetDev (which
    %% inherits from it) and exclude unrelated classes.
    Msg = beamtalk_test_repl:make_msg(<<"list-classes">>, <<"lc-4">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"list-classes">>, #{<<"filter">> => <<"WidgetDevBase">>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    %% Success (not an error) — the filter resolves to an existing atom.
    ?assertEqual(false, maps:is_key(<<"error">>, Decoded)),
    ClassList = maps:get(<<"class_list">>, Decoded),
    Names = [maps:get(<<"name">>, C) || C <- ClassList],
    ?assert(lists:member(<<"WidgetDev">>, Names)),
    ?assertEqual(false, lists:member(<<"Integer">>, Names)).

show_codegen_class_selector_not_found() ->
    %% Class exists, selector does not -> "Selector ... not found" error
    %% (exercises validate_selector_if_present failure branch).
    Msg = beamtalk_test_repl:make_msg(<<"show-codegen">>, <<"scc-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"show-codegen">>,
        #{<<"class">> => <<"WidgetDev">>, <<"selector">> => <<"noSuchSelectorXyz">>},
        Msg,
        self()
    ),
    Decoded = json:decode(Result),
    ?assert(maps:is_key(<<"error">>, Decoded)),
    ErrMsg = maps:get(<<"error">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(ErrMsg, <<"not found">>)).

validate_selector_known() ->
    Result = beamtalk_repl_ops_dev:validate_selector_if_present(
        <<"WidgetDev">>, 'WidgetDev', <<"render">>
    ),
    ?assertEqual(ok, Result).

validate_selector_unknown() ->
    %% validate_selector_if_present/3 returns a structured error term, not a
    %% pre-encoded JSON binary.
    Result = beamtalk_repl_ops_dev:validate_selector_if_present(
        <<"WidgetDev">>, 'WidgetDev', <<"noSuchSelectorXyz">>
    ),
    ?assertMatch({error, #beamtalk_error{}}, Result).

get_methods_for_receiver_class() ->
    %% A class-name receiver with empty prefix returns class-side methods plus
    %% ProtoObject instance methods, via get_context_completions.
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(<<"WidgetDev ">>),
    ?assert(lists:member(<<"create">>, Result)),
    %% Instance-only methods (render) must NOT appear for a class-object receiver.
    ?assertEqual(false, lists:member(<<"render">>, Result)).

resolve_chain_type_class_side() ->
    %% "WidgetDev create" — class-side send returning WidgetDev (instance).
    Result = beamtalk_repl_ops_dev_complete:resolve_chain_type(<<"WidgetDev create">>, #{}),
    ?assertEqual({ok, 'WidgetDev', instance}, Result).

completions_exclude_cross_package_internal() ->
    %% HiddenDevWidget is internal and lives in the named package "test"; the
    %% REPL's implicit nil package means it must be filtered from completions.
    %% WidgetDev (public, package "test") is still offered.
    Result = beamtalk_repl_ops_dev_complete:get_completions(<<"">>),
    %% Empty prefix short-circuits to []; use a matching prefix instead.
    ?assertEqual([], Result),
    Hidden = beamtalk_repl_ops_dev_complete:get_completions(<<"HiddenDev">>),
    ?assertEqual(false, lists:member(<<"HiddenDevWidget">>, Hidden)),
    %% Sanity: the public class with the same package prefix IS offered.
    Public = beamtalk_repl_ops_dev_complete:get_completions(<<"WidgetD">>),
    ?assert(lists:member(<<"WidgetDev">>, Public)).

context_completion_expression_instance_methods() ->
    %% Multi-token receiver "WidgetDev create" resolves (class-side create returns
    %% a WidgetDev instance) → complete_instance_methods filters by "re".
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(<<"WidgetDev create re">>),
    ?assert(lists:member(<<"render">>, Result)),
    ?assert(lists:member(<<"resize">>, Result)).

context_completion_expression_class_methods() ->
    %% "WidgetDev class cr" — `class` keeps the chain on the class side, so
    %% complete_class_methods offers the class-side selector "create".
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(<<"WidgetDev class cr">>),
    ?assert(lists:member(<<"create">>, Result)).

context_completion_expression_unresolvable() ->
    %% A multi-token receiver whose type cannot be resolved (unknown selector,
    %% no compiler) yields []. `WidgetDev render` — render has no return-type
    %% annotation, so the chain breaks → undefined → [].
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(<<"WidgetDev render xy">>),
    ?assertEqual([], Result).

type_annotation_completion_class_name_spaced() ->
    %% "policy :: Widg" (space before `::`) — parse_receiver_and_prefix returns
    %% {expression, <<"policy ::">>, <<"Widg">>}; ends_with_double_colon detects
    %% annotation position and class_name_completions offers WidgetDev, matching
    %% the static LSP path's class-name-in-annotation-position behaviour.
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(<<"policy :: Widg">>),
    ?assert(lists:member(<<"WidgetDev">>, Result)),
    %% Instance/class methods must NOT leak into annotation-position completions.
    ?assertEqual(false, lists:member(<<"create">>, Result)).

type_annotation_completion_class_name_attached() ->
    %% "policy ::Widg" (no space before the prefix) — parse_receiver_and_prefix
    %% returns {<<"policy">>, <<"::Widg">>}; type_annotation_prefix/1 strips the
    %% leading "::" via strip_double_colon_prefix/1.
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(<<"policy ::Widg">>),
    ?assert(lists:member(<<"WidgetDev">>, Result)).

type_annotation_completion_class_name_attached_keyword_receiver() ->
    %% "deposit: amount ::Widg" — a MULTI-TOKEN keyword-send receiver with an
    %% attached (no-space) "::" prefix. parse_receiver_and_prefix/1 returns
    %% {expression, <<"deposit: amount">>, <<"::Widg">>} — the receiver
    %% expression does NOT end in "::" here (the attached "::" landed in
    %% Prefix instead), so this exercises type_annotation_prefix/1's
    %% strip_double_colon_prefix/1 check on Prefix within the {expression, _,
    %% _} clause, not just ends_with_double_colon/1 on ReceiverExpr.
    %% Regression coverage for a gap an adversarial review pass caught: this
    %% previously fell through to resolve_chain_type/2 (which cannot resolve
    %% a keyword-send receiver) and silently returned [] instead of offering
    %% class names — exactly the annotation position a method's keyword
    %% parameter list types are declared in.
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(<<"deposit: amount ::Widg">>),
    ?assert(lists:member(<<"WidgetDev">>, Result)).

type_annotation_completion_class_name_spaced_keyword_receiver() ->
    %% "deposit: amount :: Widg" — a MULTI-TOKEN keyword-send receiver with a
    %% SPACED "::" (the fourth of the four parse shapes type_annotation_prefix/1
    %% documents). parse_receiver_and_prefix/1 returns
    %% {expression, <<"deposit: amount ::">>, <<"Widg">>} here — the receiver
    %% expression itself ends in "::", so this exercises ends_with_double_colon/1
    %% on a multi-token expression (previously only single-token "policy :: Widg"
    %% covered that path).
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(<<"deposit: amount :: Widg">>),
    ?assert(lists:member(<<"WidgetDev">>, Result)).

type_annotation_completion_alias_name() ->
    %% AliasNames threaded via get_context_completions/3 are offered in
    %% annotation position alongside class names — the live-REPL counterpart to
    %% completion_provider.rs's add_alias_name_completions.
    AliasNames = [<<"RestartStrategy">>, <<"OtherAlias">>],
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(
        <<"policy :: Restart">>, #{}, AliasNames
    ),
    ?assert(lists:member(<<"RestartStrategy">>, Result)),
    %% "OtherAlias" doesn't match the "Restart" prefix — must not leak in.
    ?assertEqual(false, lists:member(<<"OtherAlias">>, Result)).

type_annotation_completion_empty_prefix() ->
    %% "policy :: " (nothing typed yet) — empty prefix matches every class and
    %% every live alias name, not [] (unlike get_completions/1's <<>> short-circuit).
    AliasNames = [<<"RestartStrategy">>],
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(
        <<"policy :: ">>, #{}, AliasNames
    ),
    ?assert(lists:member(<<"WidgetDev">>, Result)),
    ?assert(lists:member(<<"RestartStrategy">>, Result)).

single_colon_not_annotation_position() ->
    %% "policy at:" — a single-colon keyword-selector-in-progress prefix must
    %% NOT be mistaken for annotation position; type_annotation_prefix/1 only
    %% fires on a literal double colon. Falls through to ordinary
    %% receiver-method completion, so the alias name must not appear.
    Result = beamtalk_repl_ops_dev_complete:get_context_completions(
        <<"policy at:">>, #{}, [<<"RestartStrategy">>]
    ),
    ?assertEqual(false, lists:member(<<"RestartStrategy">>, Result)).

list_class_methods_qualified_name() ->
    %% Package-qualified name "test@WidgetDev" resolves to the WidgetDev class
    %% (its module atom bt@test@widget_dev exists), exercising the qualified
    %% branch of list_class_methods_for_ws/1.
    Result = beamtalk_repl_ops_dev:list_class_methods_for_ws(<<"test@WidgetDev">>),
    Names = [maps:get(<<"name">>, M) || M <- Result],
    ?assert(lists:member(<<"render">>, Names)).

show_codegen_class_compiles_source() ->
    %% Class exists, no selector → compile_class_source/2 runs. The fixture
    %% class has a synthetic module not on disk and no workspace_meta source,
    %% so resolve_source_path returns "unknown" and we hit the no_source branch
    %% producing a "No source" runtime error (rather than a class-not-found).
    Msg = beamtalk_test_repl:make_msg(<<"show-codegen">>, <<"scs-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"show-codegen">>, #{<<"class">> => <<"WidgetDev">>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    ?assert(maps:is_key(<<"error">>, Decoded)),
    ErrMsg = maps:get(<<"error">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(ErrMsg, <<"No source">>)).

%%====================================================================
%% Live REPL session: show-codegen `code` path + {codegen, _, _} term
%%====================================================================

session_codegen_test_() ->
    {setup, fun setup_session/0, fun teardown_session/1, fun(Pid) ->
        [
            {"show-codegen code routes through the session code path", fun() ->
                session_show_codegen_code_path(Pid)
            end},
            {"show-codegen code compile error returns structured error", fun() ->
                session_show_codegen_code_error(Pid)
            end}
        ]
    end}.

setup_session() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    %% show_codegen compiles through the real compiler port (BT-4934).
    ok = beamtalk_test_boot:compiler(),
    {ok, Pid} = beamtalk_repl_shell:start_link(<<"ops-dev-codegen-session">>),
    Pid.

teardown_session(Pid) ->
    try
        beamtalk_repl_shell:stop(Pid)
    catch
        _:_ -> ok
    end,
    ok.

session_show_codegen_code_path(Pid) ->
    %% A non-empty `code` param with a live session routes handle/4 through the
    %% code branch and into beamtalk_repl_shell:show_codegen/2, which compiles
    %% through the real compiler port (started in setup_session/0). The
    %% response carries the generated Core Erlang and the done marker.
    Msg = beamtalk_test_repl:make_msg(<<"show-codegen">>, <<"scd-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"show-codegen">>, #{<<"code">> => <<"1 + 2">>}, Msg, Pid
    ),
    Decoded = json:decode(Result),
    ?assertNot(maps:is_key(<<"error">>, Decoded)),
    ?assertMatch(#{<<"core_erlang">> := Core} when byte_size(Core) > 0, Decoded),
    ?assert(lists:member(<<"done">>, maps:get(<<"status">>, Decoded))).

session_show_codegen_code_error(Pid) ->
    %% A syntactically invalid expression also flows through the code path's
    %% error branch and returns a structured error.
    Msg = beamtalk_test_repl:make_msg(<<"show-codegen">>, <<"scd-2">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"show-codegen">>, #{<<"code">> => <<"@@@ invalid syntax @@@">>}, Msg, Pid
    ),
    Decoded = json:decode(Result),
    ?assert(maps:is_key(<<"error">>, Decoded)).

%%====================================================================
%% diagnostics in a live session (BT-6877): the buffer is checked with the
%% session's and the workspace's names, as an eval compiles it
%%====================================================================

session_diagnostics_test_() ->
    {setup, fun setup_diagnostics_session/0, fun teardown_diagnostics_session/1, fun(Session) ->
        {inorder, [
            {"a session binding is not flagged", fun() ->
                diagnostics_session_binding(Session)
            end},
            {"a name bound after the text was typed stops being flagged", fun() ->
                diagnostics_name_bound_later(Session)
            end},
            {"a workspace binding is not flagged", fun() ->
                diagnostics_workspace_binding(Session)
            end},
            {"a session type alias is resolved", fun() ->
                diagnostics_session_alias(Session)
            end},
            {"a side connection names the session it edits for", fun() ->
                diagnostics_side_connection(Session)
            end},
            {"a file buffer does not see session names", fun() ->
                diagnostics_file_buffer(Session)
            end}
        ]}
    end}.

setup_diagnostics_session() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_boot:compiler(),
    SessionId = <<"ops-dev-diagnostics-session">>,
    {ok, Pid} = beamtalk_repl_shell:start_link(SessionId),
    {Pid, SessionId}.

teardown_diagnostics_session({Pid, _}) ->
    beamtalk_repl_shell:stop(Pid).

diagnostics_messages(Code, Params, Msg, Pid) ->
    {diagnostics, Diagnostics} = beamtalk_repl_ops_dev:handle_term(
        <<"diagnostics">>, Params#{<<"code">> => Code}, Msg, Pid
    ),
    [Message || #{message := Message} <- Diagnostics].

diagnostics_messages(Code, Pid) ->
    Msg = beamtalk_test_repl:make_msg(<<"diagnostics">>, <<"dgs">>, undefined),
    diagnostics_messages(Code, #{}, Msg, Pid).

diagnostics_session_binding({Pid, _}) ->
    ?assertMatch({ok, _, _, _}, beamtalk_repl_shell:eval(Pid, "greeting := \"Hello\"")),
    ?assertEqual([], diagnostics_messages(<<"greeting size">>, Pid)),
    ?assertEqual(
        [<<"Undefined variable: nosuchname">>],
        diagnostics_messages(<<"greeting size. nosuchname size">>, Pid)
    ).

diagnostics_name_bound_later({Pid, _}) ->
    ?assertEqual(
        [<<"Undefined variable: later">>], diagnostics_messages(<<"later size">>, Pid)
    ),
    ?assertMatch({ok, _, _, _}, beamtalk_repl_shell:eval(Pid, "later := \"x\"")),
    ?assertEqual([], diagnostics_messages(<<"later size">>, Pid)).

diagnostics_workspace_binding({Pid, _}) ->
    meck:new(beamtalk_workspace_interface_primitives, [passthrough]),
    try
        meck:expect(beamtalk_workspace_interface_primitives, get_session_bindings, fun() ->
            #{'sharedThing' => 1}
        end),
        ?assertEqual([], diagnostics_messages(<<"sharedThing + 1">>, Pid))
    after
        meck:unload(beamtalk_workspace_interface_primitives)
    end.

diagnostics_session_alias({Pid, _}) ->
    ?assertMatch({ok, _, _, _}, beamtalk_repl_shell:eval(Pid, "type DiagNum = Integer")),
    ?assertEqual([], diagnostics_messages(<<"y :: DiagNum := 1\ny + 1">>, Pid)).

diagnostics_side_connection({Pid, SessionId}) ->
    ok = beamtalk_session_table:new(),
    true = beamtalk_session_table:insert(SessionId, Pid),
    try
        Msg = beamtalk_test_repl:make_msg(<<"diagnostics">>, <<"dgs-side">>, SessionId),
        ?assertEqual([], diagnostics_messages(<<"greeting size">>, #{}, Msg, self()))
    after
        beamtalk_session_table:delete(SessionId)
    end.

diagnostics_file_buffer({Pid, _}) ->
    Msg = beamtalk_test_repl:make_msg(<<"diagnostics">>, <<"dgs-file">>, undefined),
    ?assertEqual(
        [<<"Undefined variable: greeting">>],
        diagnostics_messages(
            <<"greeting size">>, #{<<"source_path">> => <<"nosuchdir/a.bt">>}, Msg, Pid
        )
    ).

%%====================================================================
%% Additional coverage: cheap pure helpers + remaining handle branches
%%====================================================================

handle_complete_with_cursor_no_session_bindings_test() ->
    %% New protocol with a "cursor" field exercises the binding-merge branch.
    %% self() is not a real session, so get_session_bindings catches and returns
    %% #{}; the merge still produces context completions (here: bare prefix → []).
    Msg = beamtalk_test_repl:make_msg(<<"complete">>, <<"cc-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"complete">>,
        #{<<"code">> => <<>>, <<"cursor">> => 0},
        Msg,
        self()
    ),
    Decoded = json:decode(Result),
    ?assertEqual([], maps:get(<<"completions">>, Decoded)),
    ?assertEqual([<<"done">>], maps:get(<<"status">>, Decoded)).

get_session_bindings_dead_pid_returns_empty_test() ->
    %% A non-session pid (self) makes beamtalk_repl_shell:get_bindings throw,
    %% which the helper catches, returning an empty map.
    ?assertEqual(#{}, beamtalk_repl_ops_dev:get_session_bindings(self())).

get_session_alias_names_dead_pid_returns_empty_test() ->
    %% A non-session pid (self) makes beamtalk_repl_shell:get_alias_table throw,
    %% which the helper catches, returning [].
    ?assertEqual([], beamtalk_repl_ops_dev:get_session_alias_names(self())).

handle_test_all_returns_response_test() ->
    %% test-all runs the (possibly empty) TestCase suite. With no TestCase
    %% subclasses loaded it returns a structured test-results response; if the
    %% runner raises, a structured error is returned. Either way it is a
    %% well-formed JSON object — never a crash.
    Msg = beamtalk_test_repl:make_msg(<<"test-all">>, <<"ta-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(<<"test-all">>, #{}, Msg, self()),
    Decoded = json:decode(Result),
    ?assert(is_map(Decoded)),
    ?assert(maps:is_key(<<"status">>, Decoded)).

handle_test_profile_must_be_a_boolean_test() ->
    %% BT-6061: `profile` is true or false; anything else is an invalid_argument
    %% error, and no run starts.
    Msg = beamtalk_test_repl:make_msg(<<"test-all">>, <<"tp-1">>, undefined),
    Decoded = json:decode(
        beamtalk_repl_ops_dev:handle(<<"test-all">>, #{<<"profile">> => <<"yes">>}, Msg, self())
    ),
    ?assertNot(maps:is_key(<<"results">>, Decoded)),
    ?assertMatch(<<_/binary>>, maps:get(<<"error">>, Decoded)),
    ?assertNotEqual(nomatch, binary:match(maps:get(<<"error">>, Decoded), <<"'profile' must be">>)).

handle_test_profile_passes_an_error_through_test() ->
    %% BT-6061: a profiled run that fails to start answers the error as it is.
    Msg = beamtalk_test_repl:make_msg(<<"test">>, <<"tp-2">>, undefined),
    Decoded = json:decode(
        beamtalk_repl_ops_dev:handle(
            <<"test">>,
            #{<<"file">> => <<"test/no_such_test_xyz99999.bt">>, <<"profile">> => true},
            Msg,
            self()
        )
    ),
    ?assertNot(maps:is_key(<<"results">>, Decoded)),
    ?assert(maps:is_key(<<"error">>, Decoded)).

handle_test_missing_file_is_an_error_test() ->
    %% BT-5412: a test file that does not exist is an error naming the file,
    %% never a green run of zero tests.
    Msg = beamtalk_test_repl:make_msg(<<"test">>, <<"tf-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"test">>, #{<<"file">> => <<"test/no_such_test_xyz99999.bt">>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    ?assertNot(maps:is_key(<<"results">>, Decoded)),
    ErrMsg = maps:get(<<"error">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(ErrMsg, <<"Test file not found">>)),
    ?assertNotEqual(nomatch, binary:match(ErrMsg, <<"no_such_test_xyz99999.bt">>)).

handle_test_unloaded_file_is_an_error_test() ->
    %% BT-5412: a test file that exists but whose TestCase classes are not
    %% loaded is an error that says to load it, never a green run of zero.
    File = <<"bt5412_unloaded_test.bt">>,
    ok = file:write_file(File, <<"TestCase subclass: Bt5412UnloadedTest\n">>),
    try
        Msg = beamtalk_test_repl:make_msg(<<"test">>, <<"tf-2">>, undefined),
        Result = beamtalk_repl_ops_dev:handle(<<"test">>, #{<<"file">> => File}, Msg, self()),
        Decoded = json:decode(Result),
        ?assertNot(maps:is_key(<<"results">>, Decoded)),
        ErrMsg = maps:get(<<"error">>, Decoded),
        ?assertNotEqual(nomatch, binary:match(ErrMsg, <<"No loaded TestCase class">>)),
        ?assertNotEqual(nomatch, binary:match(ErrMsg, File)),
        ?assertNotEqual(nomatch, binary:match(ErrMsg, <<"load the file">>))
    after
        file:delete(File)
    end.

handle_list_tests_returns_classes_term_test() ->
    %% list-tests discovers TestCase subclasses via the live registry.
    %% The bare EUnit image loads no TestCase subclasses, so discovery returns an
    %% empty `classes` list — exercising the op routing + the `{value, _}` term
    %% shape without depending on any fixture class being present.
    Msg = beamtalk_test_repl:make_msg(<<"list-tests">>, <<"lt-1">>, undefined),
    {value, Value} = beamtalk_repl_ops_dev:handle_term(<<"list-tests">>, #{}, Msg, self()),
    ?assert(is_list(maps:get(<<"classes">>, Value))).

%% Lazily start `beamtalk_workspace_findings_store` for the
%% duration of `TestFun`, mirroring the `case whereis(...)` precedent used
%% by `beamtalk_repl_loader_recheck_tests.erl` for the same gen_server. This
%% file's tests otherwise don't require a running workspace (see the module
%% doc), so the reload-findings tests must bring their own dependency up —
%% and, critically, tear it back down in an `after` (even on assertion
%% failure) so a store *this helper* started never leaks into
%% `beamtalk_workspace_findings_store_tests.erl`'s own `setup/0`, which
%% unconditionally `start_link/0`s and badmatches on `{already_started, _}`
%% if a prior test in the same `rebar3 eunit` run left one behind. A store
%% that was already running (owned by some other test) is left alone.
with_findings_store(TestFun) ->
    {Kind, _} = beamtalk_test_boot:ensure_server(beamtalk_workspace_findings_store),
    Started = Kind =:= started,
    try
        TestFun()
    after
        case Started of
            true ->
                try
                    gen_server:stop(beamtalk_workspace_findings_store)
                catch
                    _:_ -> ok
                end;
            false ->
                ok
        end
    end.

handle_reload_findings_returns_empty_snapshot_test() ->
    with_findings_store(fun() ->
        %% reload-findings is a request/response snapshot read of
        %% `beamtalk_workspace_findings_store:all/0`. With no findings
        %% recorded (the store's initial state), the op still exercises op
        %% routing + the `{value, _}` term shape and returns an empty list,
        %% not an error.
        Msg = beamtalk_test_repl:make_msg(<<"reload-findings">>, <<"rf-1">>, undefined),
        {value, Value} = beamtalk_repl_ops_dev:handle_term(<<"reload-findings">>, #{}, Msg, self()),
        ?assertEqual([], maps:get(<<"findings">>, Value))
    end).

handle_reload_findings_returns_wire_shaped_finding_test() ->
    with_findings_store(fun() ->
        %% A recorded finding must round-trip through the op in the
        %% same wire shape `encode_reload_finding/1` produces for the
        %% `reload_check` push frame — binary keys, atom
        %% `classification`/`category` fields stringified, `undefined`
        %% optional fields mapped to `null`.
        Finding = #{
            owner => <<"Caller">>,
            changed_class => <<"Changed">>,
            selector => <<"foo">>,
            classification => removal,
            severity => <<"hint">>,
            category => undefined,
            message => <<"foo was removed">>,
            note => undefined,
            sites => [#{method => <<"bar">>, line => 3}],
            start => 0,
            'end' => 0
        },
        _ = beamtalk_workspace_findings_store:put_owner_origin(
            <<"Caller">>, <<"Changed">>, [Finding]
        ),
        Msg = beamtalk_test_repl:make_msg(<<"reload-findings">>, <<"rf-2">>, undefined),
        {value, Value} = beamtalk_repl_ops_dev:handle_term(<<"reload-findings">>, #{}, Msg, self()),
        [Wire] = maps:get(<<"findings">>, Value),
        ?assertEqual(<<"Caller">>, maps:get(<<"owner">>, Wire)),
        ?assertEqual(<<"Changed">>, maps:get(<<"changedClass">>, Wire)),
        ?assertEqual(<<"removal">>, maps:get(<<"classification">>, Wire)),
        ?assertEqual(null, maps:get(<<"category">>, Wire))
    end).

validate_list_classes_filter_user_test() ->
    %% list-classes with the "user" filter takes the not-stdlib branch and must
    %% include the (non-stdlib) WidgetDev fixture-free path: here we only assert
    %% the op succeeds and returns a class_list (the user filter resolves cheaply).
    Msg = beamtalk_test_repl:make_msg(<<"list-classes">>, <<"lcu-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"list-classes">>, #{<<"filter">> => <<"user">>}, Msg, self()
    ),
    Decoded = json:decode(Result),
    ?assertEqual(false, maps:is_key(<<"error">>, Decoded)),
    ?assert(is_list(maps:get(<<"class_list">>, Decoded))).

resolve_qualified_consecutive_uppercase_test() ->
    %% Class name with consecutive uppercase letters exercises the
    %% camel_to_snake conversion (PrevWasLower=false branch). The module atom
    %% bt@stdlib@a_b_c_widget does not exist, so the result is {error, badarg},
    %% but the conversion path is still walked.
    ?assertEqual(
        {error, badarg},
        beamtalk_repl_errors:resolve_qualified_class_name(<<"stdlib@ABCWidget">>)
    ).

handle_list_classes_non_binary_filter_test() ->
    %% A filter that is neither undefined nor a binary hits the catch-all clause
    %% of validate_list_classes_filter/1 → {error, FilterStr} → argument error.
    Msg = beamtalk_test_repl:make_msg(<<"list-classes">>, <<"lcn-1">>, undefined),
    Result = beamtalk_repl_ops_dev:handle(
        <<"list-classes">>, #{<<"filter">> => 12345}, Msg, self()
    ),
    Decoded = json:decode(Result),
    ?assert(maps:is_key(<<"error">>, Decoded)),
    ErrMsg = maps:get(<<"error">>, Decoded),
    ?assertNotEqual(nomatch, binary:match(ErrMsg, <<"Unknown filter">>)).

%%====================================================================
%% is_identifier_char/1 — shared word-boundary conformance corpus
%%====================================================================

%%====================================================================
%% builtin_keywords/0 — shared keyword-vocabulary conformance corpus
%%====================================================================

%% Conformance: every keyword in the shared corpus must be offered
%% here and by the Rust LSP's static `add_keyword_completions`
%% (`crates/beamtalk-core/src/queries/completion_provider.rs`). The corpus is
%% the single source of truth both implementations are pinned to; the Rust
%% side asserts the identical cases in
%% `completion_provider::tests::keyword_completions_cover_shared_vocabulary_corpus`.
builtin_keywords_covers_shared_vocabulary_corpus_test() ->
    Corpus = load_keyword_vocabulary_corpus(),
    ?assert(length(Corpus) > 0),
    Keywords = beamtalk_repl_ops_dev_complete:builtin_keywords(),
    lists:foreach(
        fun(Keyword) ->
            ?assert(
                lists:member(Keyword, Keywords),
                {corpus_keyword_missing_from_builtin_keywords, Keyword}
            )
        end,
        Corpus
    ).

%% Load the shared keyword-vocabulary conformance corpus from the repo tree.
load_keyword_vocabulary_corpus() ->
    beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_workspace",
        "test",
        "fixtures",
        "completion_keyword_vocabulary_corpus.json"
    ]).

%%====================================================================
%% Pipeline `|>` completion (ADR 0145, BT-4518)
%%====================================================================

%%====================================================================
%% BT-6286: an operator run is one binary selector, `//` inside it included
%%====================================================================

%% `+//` is one selector in the Rust lexer, so the `//` is not a comment and
%% the `put:` after it is a keyword send (`hover_tokens/4`). The `. c` makes
%% the receiver a plain token hover resolves.
keyword_send_after_operator_run_containing_slashes_test() ->
    ?assertEqual({ok, <<"c">>, <<"put:">>}, kw(<<"a +// b. c put:">>, <<" 1">>)),
    ?assertEqual({ok, <<"c">>, <<"put:">>}, kw(<<"a +/* b. c put:">>, <<" 1">>)).

%% A real comment still hides what follows it.
keyword_send_ignores_real_line_comments_test() ->
    ?assertEqual(none, kw(<<"a + b // x. c put:">>, <<" 1">>)),
    ?assertEqual(none, kw(<<"a // x. c put:">>, <<" 1">>)).

%% `skip_interpolation_chars/3`: a `}` after `+//` still closes the
%% interpolation, so the `put:` after the string is code.
keyword_send_after_interpolation_with_operator_run_test() ->
    ?assertEqual(
        {ok, <<"c">>, <<"put:">>},
        kw(<<"\"x {a +// b}\". c put:">>, <<" 1">>)
    ),
    %% A real comment inside the interpolation runs to end of line.
    ?assertEqual(none, kw(<<"\"x {a // b}\". c put:">>, <<" 1">>)).

%% `code_closes_every_string/1` (via `string_mode/1`): the run `+//` swallows
%% the `//`, so the `"` after it opens a string that never closes; after a
%% real comment the same `"` is hidden.
string_mode_operator_run_with_slashes_test() ->
    ?assertEqual(headers, beamtalk_repl_editor_context:string_mode("a +// \"b")),
    ?assertEqual(as_written, beamtalk_repl_editor_context:string_mode("a // \"b")),
    ?assertEqual(as_written, beamtalk_repl_editor_context:string_mode("a +// \"b\" put: 1")).

%% `skip_line_comment/1` is only ever entered at a comment's `//`; it still
%% spans to the end of the line.
skip_line_comment_still_spans_line_test() ->
    ?assertEqual("\nx", beamtalk_repl_editor_context:skip_line_comment("// c\nx")).

%% BT-6714: a class that is removed after `class_exists/1` found it has no row when its facts
%% are read, and `show-codegen` answers as for a class that was never there.
show_codegen_of_a_class_removed_after_the_look_up_test_() ->
    {setup,
        fun() ->
            beamtalk_test_boot:registry(),
            ok = meck:new(beamtalk_runtime_api, [passthrough, no_link]),
            ok = meck:expect(beamtalk_runtime_api, class_exists, fun(_Name) -> true end)
        end,
        fun(_) -> meck:unload(beamtalk_runtime_api) end, fun(_) ->
            _ = 'ReplDevGoneClass',
            ?_assertMatch(
                {error, #beamtalk_error{kind = class_not_found}},
                beamtalk_repl_ops_dev:handle_term(
                    <<"show-codegen">>,
                    #{<<"class">> => <<"ReplDevGoneClass">>},
                    beamtalk_test_repl:make_msg(<<"show-codegen">>, <<"gone-1">>, undefined),
                    self()
                )
            )
        end}.

%%% Names of packages (BT-7358)

package_names_complete_in_their_string_test() ->
    Complete = fun beamtalk_repl_ops_dev_complete:get_context_completions/1,
    All = lists:sort([Name || {beamtalk_string, Name} <- beamtalk_package:all()]),
    [First | _] = All,
    ?assertEqual(All, Complete(<<"Package classes: \"">>)),
    ?assertEqual(All, Complete(<<"p := Package  named:\"">>)),
    ?assert(lists:member(First, Complete(<<"Package named: \"", First/binary>>))),
    ?assertEqual([], Complete(<<"Package named: \"no_such_package">>)),
    %% The String is over, so what follows is a message.
    ?assertNotEqual(All, Complete(<<"Package classes: \"", First/binary, "\" ">>)).
