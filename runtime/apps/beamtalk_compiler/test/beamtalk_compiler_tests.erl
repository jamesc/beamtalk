%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_compiler_tests).

-moduledoc """
Tests for beamtalk_compiler (ADR 0022, Phase 1).

Tests the public API, backend dispatch, in-memory Core Erlang compilation,
and the compile (file) command.
""".

-include_lib("eunit/include/eunit.hrl").

%%% Setup / Teardown

%% Start the compiler application for integration tests.
setup() ->
    %% Ensure compiler app and dependencies are started
    beamtalk_test_boot:compiler().

teardown(_) ->
    ok.

compiler_test_() ->
    {setup, fun setup/0, fun teardown/1, [
        {"compile_expression succeeds", fun compile_expression_succeeds/0},
        {"compile_expression with known vars", fun compile_expression_known_vars/0},
        {"compile_expression with invalid source returns error", fun compile_expression_error/0},
        {"compile_expression with empty source returns error", fun compile_expression_empty/0},
        {"compile file succeeds", fun compile_file_succeeds/0},
        {"a tagged-receiver send compiles with no BEAM warnings (BT-5420)",
            fun compile_file_tagged_send_has_no_beam_warnings/0},
        {"a provably-Boolean conditional compiles with no BEAM warnings (BT-5590)",
            fun compile_file_boolean_conditional_has_no_beam_warnings/0},
        {"every stdlib module compiles with no BEAM shadow warnings (BT-5590)",
            {timeout, 300, fun stdlib_compiles_with_no_shadow_warnings/0}},
        {"compile file with stdlib mode", fun compile_file_stdlib_mode/0},
        {"compile file with invalid source returns error", fun compile_file_error/0},
        {"compile file with no class returns error", fun compile_file_no_class/0},
        {"diagnostics returns structured diagnostics", fun diagnostics_succeeds/0},
        {"diagnostics for invalid source includes errors", fun diagnostics_errors/0},
        {"diagnostics method mode accepts a bare method body",
            fun diagnostics_method_mode_accepts_bare_body/0},
        {"diagnostics method mode reports a broken body",
            fun diagnostics_method_mode_reports_broken_body/0},
        {"version returns binary", fun version_succeeds/0},
        {"compile_core_erlang in memory", fun compile_core_erlang_in_memory/0},
        {"compile_core_erlang with invalid source", fun compile_core_erlang_invalid/0},
        {"compile_core_erlang scan error", fun compile_core_erlang_scan_error/0},
        {"compile_core_erlang parse error", fun compile_core_erlang_parse_error/0},
        {"class_meta_from_core_erlang reads a real class compile's meta (BT-4285)",
            fun class_meta_from_core_erlang_reads_real_compile/0},
        {"types over 255 characters compile to BEAM (BT-6772)", fun long_types_compile_to_beam/0},
        {"class_meta_from_core_erlang not_available cases (BT-4285)",
            fun class_meta_from_core_erlang_not_available/0},
        {"multiple compiles on same server", fun multiple_compiles/0},
        {"compile file with default options", fun compile_file_default_options/0},
        {"compile_expression with class definition", fun compile_expression_class_def/0},
        {"compiler app module callbacks", fun compiler_app_callbacks/0},
        {"resolve_method_span instance method", fun resolve_method_span_instance/0},
        {"resolve_method_span class method", fun resolve_method_span_class/0},
        {"resolve_method_span selector not found", fun resolve_method_span_not_found/0},
        {"resolve_class_span header only", fun resolve_class_span_header_only/0},
        {"resolve_class_span class not found", fun resolve_class_span_not_found/0},
        {"categorize_methods class with no dividers is one unnamed category",
            fun categorize_methods_no_dividers/0},
        {"categorize_methods groups by divider", fun categorize_methods_groups_by_divider/0},
        {"categorize_methods class not found", fun categorize_methods_not_found/0},
        {"leading_class_definition names a bare definition",
            fun leading_class_definition_names_a_bare_definition/0},
        {"replace_class_definition keeps the methods",
            fun replace_class_definition_keeps_the_methods/0},
        {"build_class_module_index_in_source root file",
            fun build_class_module_index_in_source_root_file/0},
        {"build_class_module_index_in_source subdirectory with multiple classes",
            fun build_class_module_index_in_source_subdir_multi_class/0},
        {"build_class_module_index_in_source invalid path segment",
            fun build_class_module_index_in_source_invalid_path_segment/0},
        {"module_name_for_path matches the shared module-naming corpus (BT-4868)",
            fun module_name_for_path_matches_shared_corpus/0},
        {"command vocabulary corpus is recognized (BT-3095)",
            fun command_vocabulary_corpus_is_recognized/0}
    ]}.

%%% Tests

compile_expression_succeeds() ->
    {ok, CoreErlang, [], _} =
        beamtalk_compiler:compile_expression(<<"1 + 2">>, <<"test_mod">>, []),
    ?assert(is_binary(CoreErlang)),
    ?assert(byte_size(CoreErlang) > 0),
    %% The compiler emits `call 'erlang':'+'\n\t\t    (1, 2)`. Check both
    %% the qualified BIF and the literal operand pair so that operand-order
    %% regressions are still caught.
    ?assert(binary:match(CoreErlang, <<"'erlang':'+'">>) =/= nomatch),
    ?assert(binary:match(CoreErlang, <<"1, 2">>) =/= nomatch).

compile_expression_known_vars() ->
    {ok, CoreErlang, [], _} =
        beamtalk_compiler:compile_expression(<<"x + 1">>, <<"test_mod">>, [<<"x">>]),
    ?assert(is_binary(CoreErlang)),
    %% ADR 0081: REPL free identifiers now look up via `maps:find` with a
    %% `beamtalk_workspace:resolve_name/2` fallthrough (locals-first, then the
    %% lazy global resolver) instead of a bare `maps:get`. Assert the new
    %% lookup call and the `'x'` key so the test still guards variable lookup.
    ?assert(binary:match(CoreErlang, <<"'maps':'find'">>) =/= nomatch),
    ?assert(binary:match(CoreErlang, <<"'beamtalk_workspace':'resolve_name'">>) =/= nomatch),
    ?assert(binary:match(CoreErlang, <<"'x'">>) =/= nomatch).

compile_expression_error() ->
    {error, Diagnostics} =
        beamtalk_compiler:compile_expression(<<"+++">>, <<"test_mod">>, []),
    ?assert(is_list(Diagnostics)),
    ?assert(length(Diagnostics) > 0).

compile_expression_empty() ->
    {error, _} =
        beamtalk_compiler:compile_expression(<<"">>, <<"test_mod">>, []).

compile_file_succeeds() ->
    Source =
        <<"Actor subclass: TestCounter\n  state: count = 0\n  count => self.count\n  increment => self.count := self.count + 1">>,
    {ok, Result} = beamtalk_compiler:compile(Source, #{}),
    ?assert(is_map(Result)),
    ?assert(is_binary(maps:get(core_erlang, Result))),
    ?assert(is_binary(maps:get(module_name, Result))),
    ?assert(is_list(maps:get(classes, Result))),
    %% Module name should follow ADR 0016 naming
    ModuleName = maps:get(module_name, Result),
    ?assert(binary:match(ModuleName, <<"bt@">>) =/= nomatch),
    Classes = maps:get(classes, Result),
    ?assertMatch([#{name := <<"TestCounter">>}], Classes).

compile_file_stdlib_mode() ->
    Source = <<"Object subclass: StdlibTest\n  value => 42">>,
    {ok, Result} = beamtalk_compiler:compile(Source, #{stdlib_mode => true}),
    ModuleName = maps:get(module_name, Result),
    %% Stdlib mode should use bt@stdlib@ prefix
    ?assert(binary:match(ModuleName, <<"bt@stdlib@">>) =/= nomatch).

compile_file_error() ->
    {error, Diagnostics} =
        beamtalk_compiler:compile(<<"+++">>, #{}),
    ?assert(is_list(Diagnostics)),
    ?assert(length(Diagnostics) > 0).

compile_file_no_class() ->
    %% Source with no class definition
    {error, Diagnostics} =
        beamtalk_compiler:compile(<<"1 + 2">>, #{}),
    ?assert(is_list(Diagnostics)),
    ?assert(length(Diagnostics) > 0).

diagnostics_succeeds() ->
    {ok, Diagnostics} = beamtalk_compiler:diagnostics(<<"1 + 2">>),
    ?assert(is_list(Diagnostics)).

diagnostics_errors() ->
    {ok, Diagnostics} = beamtalk_compiler:diagnostics(<<"+++">>),
    ?assert(is_list(Diagnostics)),
    ?assert(length(Diagnostics) > 0),
    %% Check structured format
    [First | _] = Diagnostics,
    ?assert(is_map(First)),
    ?assert(is_binary(maps:get(message, First))),
    ?assert(is_binary(maps:get(severity, First))).

diagnostics_method_mode_accepts_bare_body() ->
    %% A bare method body is a false parse error under the default
    %% (expression) grammar — `=>` is not a valid top-level token — but parses
    %% clean in method mode.
    Body = <<"decrement => self.value := self.value - 1">>,
    {ok, ExprDiags} = beamtalk_compiler:diagnostics(Body, <<"expression">>),
    ?assert(length(ExprDiags) > 0),
    {ok, MethodDiags} = beamtalk_compiler:diagnostics(Body, <<"method">>),
    ?assertEqual([], MethodDiags).

diagnostics_method_mode_reports_broken_body() ->
    %% The parse-only method path still reports genuine errors (here `:=` with no
    %% right-hand side), so it is not a no-op.
    {ok, Diags} = beamtalk_compiler:diagnostics(<<"decrement => self.value :=">>, <<"method">>),
    ?assert(length(Diags) > 0).

version_succeeds() ->
    {ok, Version} = beamtalk_compiler:version(),
    ?assert(is_binary(Version)),
    ?assert(byte_size(Version) > 0).

compile_core_erlang_in_memory() ->
    %% First, get some Core Erlang from the compiler
    {ok, CoreErlang, [], _} =
        beamtalk_compiler:compile_expression(<<"42">>, <<"test_in_memory">>, []),
    %% Compile it in memory
    {ok, ModuleName, Binary} = beamtalk_compiler:compile_core_erlang(CoreErlang),
    ?assert(is_atom(ModuleName)),
    ?assert(is_binary(Binary)),
    ?assert(byte_size(Binary) > 0),
    %% Load and execute the module
    {module, ModuleName} = code:load_binary(ModuleName, "", Binary),
    Result = ModuleName:eval(#{}),
    %% Clean up
    beamtalk_test_module:unload(ModuleName),
    ?assertMatch({42, _}, Result).

compile_core_erlang_invalid() ->
    Result = beamtalk_compiler:compile_core_erlang(<<"this is not core erlang">>),
    ?assertMatch({error, _}, Result).

compile_core_erlang_scan_error() ->
    %% Binary that produces core_scan error
    Result = beamtalk_compiler:compile_core_erlang(<<"\x00\x01">>),
    ?assertMatch({error, _}, Result).

compile_core_erlang_parse_error() ->
    %% Scannable but invalid Core Erlang structure
    Result = beamtalk_compiler:compile_core_erlang(<<"module 'x' []\n">>),
    ?assertMatch({error, {core_parse_error, _}}, Result).

%% BT-4285: `beamtalk_repl_loader_methods:precheck_class_shape/2` reads a pending
%% compile's meta with this instead of loading the module (loading runs the
%% `on_load` registration). If codegen ever stopped emitting
%% `__beamtalk_meta/0` as a constant map, the precheck would silently report
%% nothing; this pins that it is readable from a real class compile.
class_meta_from_core_erlang_reads_real_compile() ->
    Source = <<
        "Actor subclass: MetaFromCoreTest\n"
        "  shapeVersion: 3\n"
        "  state: count :: Integer = 0\n"
        "  state: name :: String = \"\"\n"
    >>,
    {ok, #{core_erlang := CoreErlang}} = beamtalk_compiler:compile(Source, #{}),
    {ok, Meta} = beamtalk_compiler:class_meta_from_core_erlang(CoreErlang),
    ?assertEqual('MetaFromCoreTest', maps:get(class, Meta)),
    ?assertEqual([count, name], lists:sort(maps:keys(maps:get(field_types, Meta)))),
    ?assertEqual(3, maps:get(shape_version, Meta)).

%% BT-6772: a type over 255 characters, Erlang's atom limit, in every place
%% class metadata records one. As one flat atom the module does not even scan
%% (`core_scan_error`, illegal atom).
long_types_compile_to_beam() ->
    Long = lists:foldl(
        fun(_, Inner) -> <<"List(", Inner/binary, ")">> end, <<"Integer">>, lists:seq(1, 60)
    ),
    ?assert(byte_size(Long) > 255),
    Forms = [
        {"generic", Long},
        {"union", <<Long/binary, " | Nil">>},
        {"intersection", <<Long/binary, " & Printable">>},
        {"difference", <<"(", Long/binary, " | Nil) \\ Nil">>}
    ],
    [
        begin
            Source = iolist_to_binary([
                "Actor subclass: LongTypeTest\n",
                case Position of
                    field -> ["  state: x :: ", Type, " = nil\n"];
                    parameter -> ["  foo: x :: (", Type, ") -> Nil => nil\n"];
                    return -> ["  foo -> ", Type, " => nil\n"]
                end
            ]),
            {ok, #{core_erlang := CoreErlang}} = beamtalk_compiler:compile(Source, #{}),
            ?assertMatch(
                {_, _, {ok, _, _}},
                {Name, Position, beamtalk_compiler:compile_core_erlang(CoreErlang)}
            ),
            {ok, Meta} = beamtalk_compiler:class_meta_from_core_erlang(CoreErlang),
            Recorded =
                case Position of
                    field ->
                        maps:get(x, maps:get(field_types, Meta));
                    parameter ->
                        #{'foo:' := #{param_types := [P]}} = maps:get(method_info, Meta),
                        P;
                    return ->
                        #{foo := #{return_type := R}} = maps:get(method_info, Meta),
                        R
                end,
            ?assertMatch({_, _, true}, {Name, Position, is_tuple(Recorded)})
        end
     || {Name, Type} <- Forms, Position <- [field, parameter, return]
    ].

class_meta_from_core_erlang_not_available() ->
    ?assertEqual(
        not_available, beamtalk_compiler:class_meta_from_core_erlang(<<"not core erlang">>)
    ),
    NoMeta = <<"module 'x' ['f'/0] attributes []\n'f'/0 = fun () -> 'ok'\nend\n">>,
    ?assertEqual(not_available, beamtalk_compiler:class_meta_from_core_erlang(NoMeta)),
    NotConstant = <<
        "module 'x' ['__beamtalk_meta'/0] attributes []\n"
        "'__beamtalk_meta'/0 = fun () -> call 'erlang':'self'()\nend\n"
    >>,
    ?assertEqual(not_available, beamtalk_compiler:class_meta_from_core_erlang(NotConstant)).

multiple_compiles() ->
    {ok, _, [], _} = beamtalk_compiler:compile_expression(<<"1 + 2">>, <<"m1">>, []),
    {ok, _, [], _} = beamtalk_compiler:compile_expression(<<"3 * 4">>, <<"m2">>, []),
    {ok, _, [], _} = beamtalk_compiler:compile_expression(<<"5 - 1">>, <<"m3">>, []).

compile_file_default_options() ->
    Source = <<"Actor subclass: WsModeTest\n  value => 42">>,
    {ok, Result} = beamtalk_compiler:compile(Source, #{}),
    ?assert(is_map(Result)),
    ?assert(is_binary(maps:get(core_erlang, Result))).

compile_expression_class_def() ->
    %% Inline class definition should return class_definition tuple
    Source = <<"Actor subclass: InlineClassTest\n  value => 42">>,
    Result = beamtalk_compiler:compile_expression(Source, <<"inline_test">>, []),
    ?assertMatch({ok, class_definition, _}, Result).

compiler_app_callbacks() ->
    %% stop/1 returns ok
    ?assertEqual(ok, beamtalk_compiler_app:stop(undefined)).

%% --- resolve_method_span (ADR 0082 Phase 1) ---

%% Shared fixture: a small class with an instance and a class-side method.
span_fixture() ->
    <<
        "Object subclass: SpanCounter\n"
        "\n"
        "  increment => self.value := self.value + 1\n"
        "\n"
        "  class new => self basicNew\n"
    >>.

resolve_method_span_instance() ->
    Source = span_fixture(),
    {ok, #{start := Start, 'end' := End}, PrevSource} =
        beamtalk_compiler:resolve_method_span(Source, <<"SpanCounter">>, <<"increment">>, instance),
    %% Splicing PrevSource back over the span is a no-op — the load-bearing
    %% property of the byte-span splice strategy.
    ?assertEqual(PrevSource, binary:part(Source, Start, End - Start)),
    ?assert(binary:match(PrevSource, <<"increment =>">>) =/= nomatch).

resolve_method_span_class() ->
    Source = span_fixture(),
    {ok, _Span, PrevSource} =
        beamtalk_compiler:resolve_method_span(Source, <<"SpanCounter">>, <<"new">>, class),
    ?assert(binary:match(PrevSource, <<"class new =>">>) =/= nomatch).

resolve_method_span_not_found() ->
    Source = span_fixture(),
    Result =
        beamtalk_compiler:resolve_method_span(Source, <<"SpanCounter">>, <<"nope">>, instance),
    ?assertMatch({error, selector_not_found, _}, Result).

%% --- resolve_class_span (ADR 0082 extension) ---

resolve_class_span_header_only() ->
    Source = span_fixture(),
    {ok, #{start := Start, 'end' := End}, PrevSource} =
        beamtalk_compiler:resolve_class_span(Source, <<"SpanCounter">>),
    %% Splicing PrevSource back over the span is a no-op, same load-bearing
    %% property as the method-span resolver.
    ?assertEqual(PrevSource, binary:part(Source, Start, End - Start)),
    %% span_fixture()'s SpanCounter has no state declarations, so the span is
    %% just its header line — deliberately excluding every method
    %% (a class-def entry must never be able to reach a method's bytes).
    ?assertEqual(<<"Object subclass: SpanCounter\n">>, PrevSource),
    ?assertEqual(nomatch, binary:match(PrevSource, <<"increment =>">>)),
    ?assertEqual(nomatch, binary:match(PrevSource, <<"class new =>">>)).

resolve_class_span_not_found() ->
    Source = span_fixture(),
    Result = beamtalk_compiler:resolve_class_span(Source, <<"NoSuchClass">>),
    ?assertMatch({error, class_not_found, _}, Result).

%% --- categorize_methods ---

%% span_fixture()'s SpanCounter has no `// === Name ===` dividers, so it must
%% come back as a single, unnamed (implicit leading) category — the
%% `has_dividers` gate every consumer uses to fall back to a flat rendering.
categorize_methods_no_dividers() ->
    Source = span_fixture(),
    {ok, Categories} = beamtalk_compiler:categorize_methods(Source, <<"SpanCounter">>),
    ?assertMatch([#{name := undefined}], Categories).

divider_fixture() ->
    <<
        "Object subclass: SpanCounter\n"
        "\n"
        "  increment => self.value := self.value + 1\n"
        "\n"
        "  // === Construction ===\n"
        "\n"
        "  class new => self basicNew\n"
    >>.

categorize_methods_groups_by_divider() ->
    Source = divider_fixture(),
    {ok, Categories} = beamtalk_compiler:categorize_methods(Source, <<"SpanCounter">>),
    ?assertMatch(
        [
            #{name := undefined, methods := [#{selector := <<"increment">>, side := instance}]},
            #{
                name := <<"Construction">>,
                divider_span := #{start := _, 'end' := _},
                methods := [#{selector := <<"new">>, side := class}]
            }
        ],
        Categories
    ).

categorize_methods_not_found() ->
    Source = span_fixture(),
    Result = beamtalk_compiler:categorize_methods(Source, <<"NoSuchClass">>),
    ?assertMatch({error, class_not_found, _}, Result).

leading_class_definition_names_a_bare_definition() ->
    ?assertEqual(
        {ok, {<<"Bt6973">>, 34}},
        beamtalk_compiler:leading_class_definition(<<"Value subclass: Bt6973\n  field: x\n">>)
    ),
    ?assertEqual(
        {ok, {<<"Bt6973">>, 34}},
        beamtalk_compiler:leading_class_definition(
            <<"Value subclass: Bt6973\n  field: x\n\n1 + 1">>
        )
    ),
    ?assertEqual({ok, none}, beamtalk_compiler:leading_class_definition(span_fixture())).

replace_class_definition_keeps_the_methods() ->
    Source = <<"sealed Value subclass: Bt6973\n  field: x = 7\n\n  one => 1\n">>,
    ?assertMatch(
        {ok, #{
            merged := <<"Value subclass: Bt6973\n  field: y = 8\n\n  one => 1\n">>,
            span := #{start := 0, 'end' := 45},
            prev_source := <<"sealed Value subclass: Bt6973\n  field: x = 7\n">>,
            replacement := <<"Value subclass: Bt6973\n  field: y = 8\n">>,
            state_below_a_method := false,
            methods := 1,
            missing := [<<"sealed">>, <<"field x">>]
        }},
        beamtalk_compiler:replace_class_definition(
            Source, 'Bt6973', <<"Value subclass: Bt6973\n  field: y = 8">>
        )
    ),
    ?assertMatch(
        {error, class_not_found, _},
        beamtalk_compiler:replace_class_definition(
            Source, 'Other', <<"Value subclass: Other">>
        )
    ).

%% --- build_class_module_index_in_source ---

build_class_module_index_in_source_root_file() ->
    Result = beamtalk_compiler:build_class_module_index_in_source(
        <<"Object subclass: HttpResponse\n  ok -> Boolean => true\n">>,
        <<"HttpResponse.bt">>,
        <<"web">>
    ),
    ?assertEqual({ok, <<"bt@web@http_response">>, [<<"HttpResponse">>]}, Result).

%% Exercises the exact regression this ticket replaces the regex scanner to
%% close: a subdirectory path segment (module-name derivation) together with
%% more than one class declared in the same file (class extraction) — the
%% two things the previous hand-rolled scanner risked getting wrong.
build_class_module_index_in_source_subdir_multi_class() ->
    Result = beamtalk_compiler:build_class_module_index_in_source(
        <<"Object subclass: Alpha\n\nActor subclass: Beta\n  state: x = 0\n">>,
        <<"util/multi.bt">>,
        <<"web">>
    ),
    ?assertEqual(
        {ok, <<"bt@web@util@multi">>, [<<"Alpha">>, <<"Beta">>]}, Result
    ).

build_class_module_index_in_source_invalid_path_segment() ->
    Result = beamtalk_compiler:build_class_module_index_in_source(
        <<"Object subclass: Foo\n">>,
        <<"bad-segment.bt">>,
        <<"web">>
    ),
    ?assertMatch({error, invalid_path_segment, _}, Result).

%%% ---------------------------------------------------------------
%%% Command-vocabulary conformance corpus
%%% ---------------------------------------------------------------

%% Every command in the shared wire-vocabulary corpus
%% must dispatch successfully through `beamtalk_compiler`'s public API,
%% against the REAL compiled `beamtalk-compiler-port` binary (via
%% `beamtalk_compiler_server`'s port, opened by this file's `setup/0`). The
%% corpus is the single source of truth both implementations are pinned to;
%% the Rust side asserts the identical list against `handle_request`'s
%% dispatch in `tests::handle_request_recognizes_shared_command_vocabulary_corpus`
%% (`crates/beamtalk-compiler-port/src/main.rs`) — see that function's doc
%% comment, and `handle_request`'s, for the full rationale. A command
%% missing from either side therefore fails a build-time test instead of
%% surfacing only as a runtime "Unknown command" error wherever it's
%% invoked.
command_vocabulary_corpus_is_recognized() ->
    Corpus = load_command_vocabulary_corpus(),
    ?assert(length(Corpus) > 0),
    lists:foreach(fun assert_command_recognized/1, Corpus).

%% Exercise one corpus command through a minimal-but-successful call to
%% `beamtalk_compiler`'s public API. Each clause asserts an unambiguous
%% success shape — not just "didn't error" — so an "Unknown command"
%% mismatch can't hide behind a legitimate not-found/empty result.
%% `resolve_completion_type` needs an *exact* expected value rather than
%% just `{ok, _}`: its Erlang API collapses every failure shape (a
%% legitimate not-found result *and* an unrecognized command) into the same
%% `{error, type_unknown}`, so only a guaranteed-resolvable expression proves
%% the command actually dispatched.
assert_command_recognized(<<"compile_expression">>) ->
    ?assertMatch(
        {ok, _, _, _}, beamtalk_compiler:compile_expression(<<"1 + 2">>, <<"bt3095_ce">>, [])
    );
assert_command_recognized(<<"compile_expression_trace">>) ->
    ?assertMatch(
        {ok, _, _, _},
        beamtalk_compiler:compile_expression_trace(<<"1 + 2">>, <<"bt3095_cet">>, [])
    );
assert_command_recognized(<<"compile">>) ->
    Source = <<"Object subclass: Bt3095CompileTarget\n  value => 42">>,
    ?assertMatch({ok, _}, beamtalk_compiler:compile(Source, #{}));
assert_command_recognized(<<"reshape_method_source">>) ->
    ?assertEqual(
        {ok, <<"Thing >> size => 2\n">>},
        beamtalk_compiler:reshape_method_source(
            <<"size => 2\n">>, <<"Thing >> size => 1\n">>, undefined
        )
    );
assert_command_recognized(<<"resolve_method_insertion">>) ->
    ?assertEqual(
        {ok, 36},
        beamtalk_compiler:resolve_method_insertion(
            <<"Value subclass: Bt6940\n\n  size => 1\n  \ntype Sign = #plus\n">>, 'Bt6940'
        )
    );
assert_command_recognized(<<"parse_errors">>) ->
    ?assertEqual({ok, []}, beamtalk_compiler:parse_errors(<<"type Sign = #plus\n">>)),
    ?assertMatch({ok, [<<"Line 1: ", _/binary>> | _]}, beamtalk_compiler:parse_errors(<<"=> 3">>));
assert_command_recognized(<<"format_source">>) ->
    Laid = <<"Value subclass: Bt7486\n\n  one => 1\n">>,
    ?assertEqual(
        {ok, Laid},
        beamtalk_compiler:format_source(
            <<"Value   subclass: Bt7486\n one=>1">>, undefined, undefined
        )
    ),
    ?assertMatch(
        {error, parse_errors, _}, beamtalk_compiler:format_source(<<"=> 3">>, undefined, Laid)
    ),
    ?assertMatch(
        {error, refused, <<"cannot keep a comment", _/binary>>},
        beamtalk_compiler:format_source(<<"\"a{1 // why\n}\"">>, undefined, undefined)
    );
assert_command_recognized(<<"lint_source">>) ->
    Was = <<"Value subclass: Bt7491\n\n  one => 1\n">>,
    Now = <<"Value subclass: Bt7491\n\n  one =>\n    (1)\n">>,
    Method = #{class_name => <<"Bt7491">>, selector => <<"one">>},
    ?assertMatch(
        {ok, #{
            lints := [#{message := <<"unnecessary parentheses">>, line := 2, in_method := true}],
            before := 0
        }},
        beamtalk_compiler:lint_source(Now, Method#{was => Was})
    ),
    ?assertEqual(
        {ok, #{lints => [], before => 1}},
        beamtalk_compiler:lint_source(Now, Method#{was => Now})
    );
assert_command_recognized(<<"compile_method">>) ->
    ClassSource = <<"Object subclass: Bt3095MethodTarget\n  greet => 42">>,
    MethodSource = <<"greet => 43">>,
    ?assertMatch({ok, _}, beamtalk_compiler:compile_method(ClassSource, MethodSource, #{}));
assert_command_recognized(<<"diagnostics">>) ->
    ?assertMatch({ok, _}, beamtalk_compiler:diagnostics(<<"1 + 2">>));
assert_command_recognized(<<"version">>) ->
    ?assertMatch({ok, _}, beamtalk_compiler:version());
assert_command_recognized(<<"resolve_completion_type">>) ->
    %% "42" resolves deterministically to 'Integer' — see
    %% `completion_provider::tests::resolve_expression_type_integer_literal`.
    ?assertEqual({ok, 'Integer'}, beamtalk_compiler:resolve_completion_type(<<"42">>));
assert_command_recognized(<<"find_all_sends_in_source">>) ->
    ?assertMatch({ok, _}, beamtalk_compiler:find_all_sends_in_source(<<"x printNl">>));
assert_command_recognized(<<"find_names_in_source">>) ->
    ?assertMatch({ok, _}, beamtalk_compiler:find_names_in_source(<<"m => x printNl">>, 5000));
assert_command_recognized(<<"statement_texts">>) ->
    ?assertMatch({ok, [_]}, beamtalk_compiler:statement_texts(<<"1">>, 5000));
assert_command_recognized(<<"input_finished">>) ->
    ?assertEqual({ok, false}, beamtalk_compiler:input_finished(<<"1 +">>, 5000));
assert_command_recognized(<<"find_field_readers_in_source">>) ->
    ?assertMatch(
        {ok, _}, beamtalk_compiler:find_field_readers_in_source(<<"^ self.value">>, value)
    );
assert_command_recognized(<<"find_field_writers_in_source">>) ->
    ?assertMatch(
        {ok, _},
        beamtalk_compiler:find_field_writers_in_source(<<"self.value := 42">>, <<"value">>)
    );
assert_command_recognized(<<"find_ffi_sites_in_source">>) ->
    ?assertMatch(
        {ok, _},
        beamtalk_compiler:find_ffi_sites_in_source(
            <<"(Erlang lists) reverse: x">>, lists, reverse, any
        )
    );
assert_command_recognized(<<"find_announce_sites_in_source">>) ->
    ?assertMatch({ok, _}, beamtalk_compiler:find_announce_sites_in_source(<<"x printNl">>));
assert_command_recognized(<<"resolve_method_span">>) ->
    ?assertMatch(
        {ok, _, _},
        beamtalk_compiler:resolve_method_span(
            span_fixture(), <<"SpanCounter">>, <<"increment">>, instance
        )
    );
assert_command_recognized(<<"reindent_method_source">>) ->
    ?assertMatch({ok, _}, beamtalk_compiler:reindent_method_source(<<"greet => 42">>, <<"  ">>));
assert_command_recognized(<<"complete_method_source">>) ->
    ?assertEqual(
        {ok, <<"greet => 42">>},
        beamtalk_compiler:complete_method_source(<<"42">>, <<"greet">>, undefined)
    );
assert_command_recognized(<<"resolve_class_span">>) ->
    ?assertMatch(
        {ok, _, _},
        beamtalk_compiler:resolve_class_span(span_fixture(), <<"SpanCounter">>)
    );
assert_command_recognized(<<"categorize_methods">>) ->
    ?assertMatch(
        {ok, _},
        beamtalk_compiler:categorize_methods(span_fixture(), <<"SpanCounter">>)
    );
assert_command_recognized(<<"is_method_of_source">>) ->
    ?assertEqual(
        {ok, true},
        beamtalk_compiler:is_method_of_source(
            <<"Value subclass: Bt6972\n  one =>\n    1\n">>,
            'Bt6972',
            one,
            instance,
            <<"one => 1">>
        )
    );
assert_command_recognized(<<"class_definition_source">>) ->
    ?assertEqual(
        {ok, <<"Value subclass: Bt6973\n  field: x = 7\n  field: y">>,
            [{<<"x">>, <<"7">>}, {<<"y">>, none}], <<"Seven.">>},
        beamtalk_compiler:class_definition_source(
            <<"/// Seven.\nValue subclass: Bt6973\n  field: x = 7\n  field: y\n\n  one => 1\n">>,
            'Bt6973'
        )
    );
assert_command_recognized(<<"leading_class_definition">>) ->
    ?assertEqual({ok, none}, beamtalk_compiler:leading_class_definition(span_fixture()));
assert_command_recognized(<<"replace_class_definition">>) ->
    ?assertMatch(
        {ok, _},
        beamtalk_compiler:replace_class_definition(
            span_fixture(), <<"SpanCounter">>, <<"Actor subclass: SpanCounter">>
        )
    );
assert_command_recognized(<<"find_selector_send_spans">>) ->
    %% `self basicNew` (SpanCounter's `class new` body, span_fixture/0) is a
    %% real unary self-send — a non-empty result proves dispatch reached the
    %% actual resolver, not just an empty-because-unrecognized fallback.
    ?assertMatch(
        {ok, [[_ | _] | _]},
        beamtalk_compiler:find_selector_send_spans(<<"self basicNew">>, basicNew, newBasic, false)
    );
assert_command_recognized(<<"find_uses_outside_classes">>) ->
    ?assertEqual(
        {ok, [<<"type MaybeMaker">>]},
        beamtalk_compiler:find_uses_outside_classes(
            <<"type MaybeMaker = Maker | Nil\n">>, <<"Maker">>
        )
    );
assert_command_recognized(<<"find_declaration_uses">>) ->
    Source = <<"Value subclass: Bt6990\n  field: m :: Maker = Maker one\n">>,
    ?assertEqual(
        {ok, #{
            start => 0, spans => [#{start => 37, 'end' => 42}, #{start => 45, 'end' => 50}]
        }},
        beamtalk_compiler:find_declaration_uses(Source, <<"Bt6990">>, <<"Maker">>, class)
    ),
    ?assertEqual(
        {ok, #{start => 0, spans => [#{start => 25, 'end' => 54}]}},
        beamtalk_compiler:find_declaration_uses(Source, <<"Bt6990">>, <<"one">>, selector)
    ),
    ?assertMatch(
        {error, class_not_found, _},
        beamtalk_compiler:find_declaration_uses(Source, <<"Missing">>, <<"one">>, selector)
    ),
    ?assertMatch(
        {error, declaration_parse_error, _},
        beamtalk_compiler:find_declaration_uses(
            <<Source/binary, "  broken: => (\n">>, <<"Bt6990">>, <<"Maker">>, class
        )
    );
assert_command_recognized(<<"find_definition_selector_spans">>) ->
    ?assertMatch(
        {ok, [_ | _]},
        beamtalk_compiler:find_definition_selector_spans(
            span_fixture(), <<"SpanCounter">>, increment, bump, instance
        )
    );
assert_command_recognized(<<"build_class_module_index_in_source">>) ->
    ?assertMatch(
        {ok, <<"bt@bt3095pkg@bt3095_target">>, [<<"Bt3095Target">>]},
        beamtalk_compiler:build_class_module_index_in_source(
            <<"Object subclass: Bt3095Target\n">>,
            <<"bt3095_target.bt">>,
            <<"bt3095pkg">>
        )
    );
assert_command_recognized(<<"module_name_for_path">>) ->
    ?assertEqual(
        {ok, <<"bt@bt4868pkg@test@sample">>},
        beamtalk_compiler:module_name_for_path(<<"sample.bt">>, <<"bt4868pkg">>, test)
    );
assert_command_recognized(<<"outline_source">>) ->
    ?assertMatch(
        {ok, #{
            complete := true,
            shared := false,
            references := [],
            classes := [
                #{
                    name := <<"Bt7374Test">>,
                    superclass := <<"TestCase">>,
                    abstract := false,
                    references := [<<"Bt7374Target">>],
                    methods := [#{selector := <<"testIt">>, class_side := false, line := 2}]
                }
            ]
        }},
        beamtalk_compiler:outline_source(
            <<"TestCase subclass: Bt7374Test\n  testIt => Bt7374Target new\n">>
        )
    );
assert_command_recognized(<<"scan_source_dependencies">>) ->
    ?assertMatch(
        {ok, #{classes := [#{name := <<"Bt4861Target">>}], native_refs := []}},
        beamtalk_compiler:scan_source_dependencies(<<"Object subclass: Bt4861Target\n">>)
    );
assert_command_recognized(<<"project_alias_declarations">>) ->
    %% An empty project root: no source files, so no aliases.
    {ok, Cwd} = file:get_cwd(),
    Root = filename:join(Cwd, "bt6589_alias_root"),
    ok = filelib:ensure_path(filename:join(Root, "src")),
    try
        ?assertEqual(
            {ok, []},
            beamtalk_compiler:project_alias_declarations(unicode:characters_to_binary(Root))
        )
    after
        file:del_dir_r(Root)
    end;
assert_command_recognized(<<"check_min_beamtalk">>) ->
    %% No manifest in the directory: nothing to require a newer toolchain.
    {ok, Cwd} = file:get_cwd(),
    Root = filename:join(Cwd, "bt6837_no_project"),
    ?assertEqual(
        supported, beamtalk_compiler:check_min_beamtalk(unicode:characters_to_binary(Root))
    );
assert_command_recognized(<<"dependency_state">>) ->
    %% No manifest in the directory: no dependencies, so none is out of date.
    {ok, Cwd} = file:get_cwd(),
    Root = filename:join(Cwd, "bt6888_no_project"),
    ?assertEqual(
        {ok, #{current => true, dependencies => [], packages => []}},
        beamtalk_compiler:dependency_state(unicode:characters_to_binary(Root))
    );
assert_command_recognized(<<"batch_interfaces">>) ->
    Batch = integer_to_binary(beamtalk_test_unique:sequence()),
    ?assertEqual(
        ok,
        beamtalk_compiler:batch_interfaces(Batch, [
            #{path => <<"bt7240.bt">>, source => <<"Object subclass: Bt7240\n">>}
        ])
    );
assert_command_recognized(<<"batch_known">>) ->
    Batch = integer_to_binary(beamtalk_test_unique:sequence()),
    ?assertNot(beamtalk_compiler:batch_known(Batch)),
    ok = beamtalk_compiler:batch_interfaces(Batch, []),
    ?assert(beamtalk_compiler:batch_known(Batch));
assert_command_recognized(<<"unaffected_files">>) ->
    Request = #{
        since => 0,
        names => [],
        sources => [<<"Object subclass: Bt7365\n">>],
        files => [#{path => <<"bt7365.bt">>, module_name => <<"bt@bt7365">>}]
    },
    %% No build has left a record there.
    ?assertEqual(
        {ok, [], [<<"Bt7365">>]},
        beamtalk_compiler:unaffected_files(<<"bt7365_no_build">>, Request)
    );
assert_command_recognized(Command) ->
    %% A corpus entry with no dispatch clause is a test-authoring gap, not a
    %% vocabulary mismatch — fail loudly rather than silently skipping it.
    error({no_dispatch_table_entry_for_corpus_command, Command}).

%%% ---------------------------------------------------------------
%%% Module-naming conformance corpus (BT-4868)
%%% ---------------------------------------------------------------

%% Every case in the shared module-naming corpus
%% (`fixtures/module_naming_corpus.json`) through the real compiler port. The
%% Rust side runs the same file against the handler in
%% `module_name_for_path_matches_shared_corpus`
%% (`crates/beamtalk-compiler-port/src/tests/class_module_index_and_categorization.rs`),
%% and `beamtalk_repl_loader_tests` runs it through the loader's file-path
%% classification, so the three surfaces cannot name a file differently.
module_name_for_path_matches_shared_corpus() ->
    Corpus = load_module_naming_corpus(),
    ?assert(length(Corpus) >= 10),
    lists:foreach(
        fun(#{<<"path">> := Path, <<"package">> := Pkg, <<"root">> := Root} = Case) ->
            RootKind = binary_to_atom(Root),
            Result = beamtalk_compiler:module_name_for_path(Path, Pkg, RootKind),
            case Case of
                #{<<"module">> := Module} ->
                    ?assertEqual({ok, Module}, Result);
                #{<<"error">> := Reason} ->
                    ?assertMatch({error, _, _}, Result),
                    {error, Got, _Msg} = Result,
                    ?assertEqual(binary_to_atom(Reason), Got)
            end
        end,
        Corpus
    ).

load_module_naming_corpus() ->
    beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_compiler",
        "test",
        "fixtures",
        "module_naming_corpus.json"
    ]).

%% Load the shared compiler-port command-vocabulary conformance corpus
%% from the repo tree. `beamtalk_test_corpus` walks up
%% from the test CWD to the project root (the dir holding `Cargo.toml`),
%% then reads the fixture both surfaces share. `beamtalk_test_support` is a
%% test-only peer app (ADR 0022 — `beamtalk_compiler` has no dependency on
%% `beamtalk_runtime`), never listed in `beamtalk_compiler.app.src`.
load_command_vocabulary_corpus() ->
    beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_compiler",
        "test",
        "fixtures",
        "compiler_port_command_vocabulary_corpus.json"
    ]).

%% BT-5420: a send to a receiver typed as a tagged-map class (`Node current
%% name`), and the operator guards, lowered to `case is_map(R) of true -> ...; false -> ...; Other ->
%% error(case_clause)`. `is_map/1` answers a boolean, so the last clause can
%% never match and `sys_core_fold` warned on every live compile of such a
%% class ("no_file: Warning: this clause cannot match ...").
compile_file_tagged_send_has_no_beam_warnings() ->
    %% Also the operator guards built on the same boolean type-test `case`:
    %% a comparison on an untyped receiver, a number receiver against an
    %% untyped right operand, arithmetic coercion and a `String` comparison.
    Source = <<
        "Object subclass: Bt5420Crop\n"
        "  class grownOn => Node current name\n"
        "  class gt: x => x > 0\n"
        "  class lt: x => 3 < x\n"
        "  class plus: x => 1 + x\n"
        "  class before: x :: String => x < \"b\"\n"
    >>,
    {ok, #{core_erlang := Core}} = beamtalk_compiler:compile(Source, #{}),
    {ok, Tokens, _} = core_scan:string(binary_to_list(Core)),
    {ok, Forms} = core_parse:parse(Tokens),
    ?assertMatch(
        {ok, _, _, []},
        compile:forms(Forms, [from_core, binary, return_errors, return_warnings])
    ).

%% BT-5590: a conditional on a provably-Boolean condition (a bare-BIF
%% comparison, a structural comparison, a Boolean literal) lowered a third
%% clause that sent the message to a non-Boolean, which `sys_core_fold`
%% proves can never match. Each form of conditional is covered.
compile_file_boolean_conditional_has_no_beam_warnings() ->
    Source = <<
        "Object subclass: Bt5590Cond\n"
        "  class abs: x :: Integer => 1 < x ifTrue: [x] ifFalse: [0 - x]\n"
        "  class lit => 1 < 2 ifTrue: [1]\n"
        "  class eq: x => x == 1 ifFalse: [2] ifTrue: [3]\n"
    >>,
    ?assertEqual([], core_warnings(Source, #{})).

%% BT-5590: every `stdlib/src/*.bt` module compiles with no BEAM warning
%% (15 modules warned before). The warnings carry no location, so a failure
%% names the module.
stdlib_compiles_with_no_shadow_warnings() ->
    Files = lists:sort(filelib:wildcard(filename:join(stdlib_src_dir(), "*.bt"))),
    Results = [
        {filename:basename(F), core_warnings(Source, #{stdlib_mode => true})}
     || F <- Files,
        {ok, Source} <- [file:read_file(F)]
    ],
    Checked = [{Name, shadow_warnings(Ws)} || {Name, Ws} <- Results, is_list(Ws)],
    %% A file that does not compile on its own (it needs its package context)
    %% is skipped, so require that nearly all of them were really checked.
    ?assert(length(Checked) >= 100),
    ?assertEqual([], [Entry || {_, [_ | _]} = Entry <- Checked]).

%% Only "this clause cannot match" warnings: other warnings (an ignored
%% result, say) are not what this sweep guards.
shadow_warnings(FileWarnings) ->
    [W || {_File, Ws} <- FileWarnings, {_Loc, _Mod, {nomatch, _}} = W <- Ws].

core_warnings(Source, Options) ->
    case beamtalk_compiler:compile(Source, Options) of
        {ok, #{core_erlang := Core}} ->
            beam_warnings(Core);
        {ok, _Kind, #{core_erlang := Core}} ->
            %% e.g. a protocol definition
            beam_warnings(Core);
        {error, _} = Error ->
            Error
    end.

beam_warnings(Core) ->
    {ok, Tokens, _} = core_scan:string(binary_to_list(Core)),
    {ok, Forms} = core_parse:parse(Tokens),
    {ok, _, _, Warnings} =
        compile:forms(Forms, [from_core, binary, return_errors, return_warnings]),
    Warnings.

stdlib_src_dir() ->
    Here = filename:dirname(code:which(?MODULE)),
    find_up(Here, filename:join("stdlib", "src")).

find_up(Dir, Rel) ->
    Candidate = filename:join(Dir, Rel),
    case filelib:is_dir(Candidate) of
        true ->
            Candidate;
        false ->
            case filename:dirname(Dir) of
                Dir -> error(stdlib_src_not_found);
                Parent -> find_up(Parent, Rel)
            end
    end.
