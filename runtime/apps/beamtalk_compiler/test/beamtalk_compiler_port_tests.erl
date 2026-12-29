%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_compiler_port_tests).

-moduledoc "Tests for beamtalk_compiler_port (ADR 0022, Phase 0 wire check).".

-include_lib("eunit/include/eunit.hrl").
%% Helper to find the compiler binary
compiler_binary() ->
    %% Look in target/debug from project root. `beamtalk_test_corpus`
    %% walks up from the test CWD to the project root (the dir
    %% holding `Cargo.toml`) — shared with the other EUnit suites that also
    %% need project-root discovery.
    ProjectRoot = beamtalk_test_corpus:project_root(),
    %% On Windows, executables have a .exe extension.
    ExeName =
        case os:type() of
            {win32, _} -> "beamtalk-compiler-port.exe";
            _ -> "beamtalk-compiler-port"
        end,
    Path = filename:join([ProjectRoot, "target", "debug", ExeName]),
    case filelib:is_regular(Path) of
        true -> Path;
        false -> error({compiler_not_found, Path})
    end.

%% Helper to open and close a port around a test
with_port(Fun) ->
    Port = beamtalk_compiler_port:open(compiler_binary()),
    try
        Fun(Port)
    after
        (try
            beamtalk_compiler_port:close(Port)
        catch
            _:_ -> ok
        end)
    end.

%%% Tests

simple_expression_test() ->
    with_port(fun(Port) ->
        {ok, CoreErlang, [], _} =
            beamtalk_compiler_port:compile_expression(Port, <<"1 + 2">>, <<"test">>, []),
        %% The port emits `call 'erlang':'+'\n\t\t    (1, 2)`. Check both
        %% the qualified BIF and the literal operand pair so that operand-order
        %% regressions are still caught.
        ?assert(binary:match(CoreErlang, <<"'erlang':'+'">>) =/= nomatch),
        ?assert(binary:match(CoreErlang, <<"1, 2">>) =/= nomatch)
    end).

%% ADR 0167 §4: a node asks for the check of constructors that run in the caller through the
%% application environment, and gets none unless it does.
constructor_check_follows_application_environment_test() ->
    Checks = fun(Asked) ->
        beamtalk_test_boot:with_app_env(beamtalk_compiler, constructor_check, Asked, fun() ->
            with_port(fun(Port) ->
                {ok, class_definition, #{core_erlang := CoreErlang}} =
                    beamtalk_compiler_port:compile_expression(
                        Port,
                        <<
                            "Object subclass: Tag\n\n"
                            "  class new -> Tag => (Erlang erlang) make_ref\n"
                        >>,
                        <<"test">>,
                        []
                    ),
                binary:match(CoreErlang, <<"beamtalk_constructor_check">>) =/= nomatch
            end)
        end)
    end,
    ?assert(Checks(true)),
    ?assertNot(Checks(false)).

%% BT-4911: the port reports the variable a single `name := ...' statement
%% assigns (binary, `none' otherwise) and one entry per trace step.
expression_info_assigned_var_test() ->
    with_port(fun(Port) ->
        {ok, _, [], Assigned} =
            beamtalk_compiler_port:compile_expression(Port, <<"x := 1 + 2">>, <<"t">>, []),
        ?assertEqual(
            #{
                assigned_var => <<"x">>,
                step_assignments => [<<"x">>],
                step_classes => [<<"Integer">>]
            },
            Assigned
        ),
        {ok, _, [], Plain} =
            beamtalk_compiler_port:compile_expression(Port, <<"1 + 2">>, <<"t">>, []),
        ?assertMatch(#{assigned_var := none, step_assignments := [none]}, Plain),
        %% BT-5833: a multi-statement source rebinds no single result, but
        %% reports every statement's assignment.
        {ok, _, [], Multi} =
            beamtalk_compiler_port:compile_expression(
                Port, <<"a := 1. b := 2">>, <<"t">>, []
            ),
        ?assertMatch(#{assigned_var := none, step_assignments := [<<"a">>, <<"b">>]}, Multi)
    end).

expression_info_trace_steps_test() ->
    with_port(fun(Port) ->
        {ok, _, _Warnings, Info} =
            beamtalk_compiler_port:compile_expression_trace(
                Port, <<"a := $A. a. b := 2">>, <<"t">>, []
            ),
        %% BT-5834: each statement's static class, typed after the ones before it.
        ?assertEqual(
            #{
                assigned_var => none,
                step_assignments => [<<"a">>, none, <<"b">>],
                step_classes => [<<"Character">>, <<"Character">>, <<"Integer">>]
            },
            Info
        )
    end).

%% An older port binary that omits the new keys decodes as "no assignment".
expression_info_defaults_when_absent_test() ->
    ?assertMatch(
        {ok, _, [], #{assigned_var := none, step_assignments := [], step_classes := []}},
        beamtalk_compiler_port:handle_response(#{
            status => ok, core_erlang => <<"module 't' []">>, warnings => []
        })
    ).

%% BT-6902: a keyword method without its header has no complete definition.
complete_method_source_missing_header_test() ->
    with_port(fun(Port) ->
        {error, missing_header, Message} =
            beamtalk_compiler_port:complete_method_source(
                Port, <<"self foo">>, <<"at:put:">>, undefined
            ),
        ?assertNotEqual(nomatch, binary:match(Message, <<"at: arg1 put: arg2 => ...">>))
    end).

%% BT-7059: only the port's missing-header answer is `missing_header'.
complete_method_source_other_error_test() ->
    ?assertEqual(
        {error, port_error, <<"Missing or invalid 'source' field">>},
        beamtalk_compiler_port:handle_complete_method_response(#{
            status => error,
            diagnostics => [#{message => <<"Missing or invalid 'source' field">>}]
        })
    ).

complete_method_source_test() ->
    with_port(fun(Port) ->
        ?assertEqual(
            {ok, <<"inc => 1 + 1">>},
            beamtalk_compiler_port:complete_method_source(Port, <<"1 + 1">>, <<"inc">>, undefined)
        ),
        ?assertEqual(
            {ok, <<"inc => 1 + 1">>},
            beamtalk_compiler_port:complete_method_source(
                Port, <<"inc => 1 + 1">>, <<"inc">>, undefined
            )
        ),
        ?assertMatch(
            {error, bad_argument, _},
            beamtalk_compiler_port:complete_method_source(Port, not_binary, <<"inc">>, undefined)
        )
    end).

known_vars_test() ->
    with_port(fun(Port) ->
        {ok, CoreErlang, [], _} =
            beamtalk_compiler_port:compile_expression(Port, <<"x + 1">>, <<"test">>, [<<"x">>]),
        %% ADR 0081: REPL free identifiers now look up via `maps:find` with a
        %% `beamtalk_workspace:resolve_name/2` fallthrough (locals-first, then
        %% the lazy global resolver) instead of a bare `maps:get`. Assert the
        %% new lookup call and the `'x'` key so the test still guards lookup.
        ?assert(binary:match(CoreErlang, <<"'maps':'find'">>) =/= nomatch),
        ?assert(binary:match(CoreErlang, <<"'beamtalk_workspace':'resolve_name'">>) =/= nomatch),
        ?assert(binary:match(CoreErlang, <<"'x'">>) =/= nomatch)
    end).

invalid_expression_returns_error_test() ->
    with_port(fun(Port) ->
        {error, Diagnostics} =
            beamtalk_compiler_port:compile_expression(Port, <<"+++">>, <<"test">>, []),
        ?assert(length(Diagnostics) > 0)
    end).

multiple_compiles_on_same_port_test() ->
    with_port(fun(Port) ->
        {ok, _, [], _} = beamtalk_compiler_port:compile_expression(Port, <<"1 + 2">>, <<"m1">>, []),
        {ok, _, [], _} = beamtalk_compiler_port:compile_expression(Port, <<"3 * 4">>, <<"m2">>, []),
        {ok, _, [], _} = beamtalk_compiler_port:compile_expression(Port, <<"5 - 1">>, <<"m3">>, [])
    end).

port_reopens_after_close_test() ->
    Port1 = beamtalk_compiler_port:open(compiler_binary()),
    {ok, _, [], _} = beamtalk_compiler_port:compile_expression(Port1, <<"1">>, <<"t">>, []),
    beamtalk_compiler_port:close(Port1),
    %% Reopen — BEAM is fine
    Port2 = beamtalk_compiler_port:open(compiler_binary()),
    {ok, _, [], _} = beamtalk_compiler_port:compile_expression(Port2, <<"2">>, <<"t">>, []),
    beamtalk_compiler_port:close(Port2).

empty_expression_returns_error_test() ->
    with_port(fun(Port) ->
        {error, _} =
            beamtalk_compiler_port:compile_expression(Port, <<"">>, <<"test">>, [])
    end).

garbage_etf_handled_gracefully_test() ->
    %% Send raw garbage — port should return an error, not crash
    Port = beamtalk_compiler_port:open(compiler_binary()),
    port_command(Port, <<131, 0, 0, 0>>),
    receive
        {Port, {data, RespBin}} ->
            Resp = binary_to_term(RespBin),
            ?assertMatch(#{status := error}, Resp);
        {Port, {exit_status, _}} ->
            %% Port crashed but BEAM is alive — acceptable for Phase 0
            ok
    after 5000 ->
        ?assert(false)
    end,
    (try
        beamtalk_compiler_port:close(Port)
    catch
        _:_ -> ok
    end).

compile_on_closed_port_returns_error_test() ->
    Port = beamtalk_compiler_port:open(compiler_binary()),
    beamtalk_compiler_port:close(Port),
    %% Calling compile on a closed port should return error, not crash BEAM
    Result = beamtalk_compiler_port:compile_expression(Port, <<"1">>, <<"t">>, []),
    ?assertMatch({error, _}, Result).

%%% ---------------------------------------------------------------
%%% handle_response/1 — ETF response parsing
%%% ---------------------------------------------------------------

handle_response_expression_ok_test() ->
    Response = #{status => ok, core_erlang => <<"core">>, warnings => []},
    ?assertEqual(
        {ok, <<"core">>, [], #{assigned_var => none, step_assignments => [], step_classes => []}},
        beamtalk_compiler_port:handle_response(Response)
    ).

handle_response_expression_with_warnings_test() ->
    Response = #{
        status => ok,
        core_erlang => <<"core">>,
        warnings => [#{message => <<"unused var">>}, #{message => <<"m">>, hint => <<"h">>}]
    },
    ?assertEqual(
        {ok, <<"core">>, [#{message => <<"unused var">>}, #{message => <<"m">>, hint => <<"h">>}],
            #{assigned_var => none, step_assignments => [], step_classes => []}},
        beamtalk_compiler_port:handle_response(Response)
    ).

handle_response_class_definition_test() ->
    Response = #{
        status => ok,
        kind => class_definition,
        core_erlang => <<"core">>,
        module_name => <<"mod">>,
        classes => [<<"Foo">>],
        warnings => []
    },
    {ok, class_definition, Info} =
        beamtalk_compiler_port:handle_response(Response),
    ?assertEqual(<<"core">>, maps:get(core_erlang, Info)),
    ?assertEqual(<<"mod">>, maps:get(module_name, Info)),
    ?assertEqual([<<"Foo">>], maps:get(classes, Info)).

handle_response_method_definition_test() ->
    Response = #{
        status => ok,
        kind => method_definition,
        class_name => <<"Counter">>,
        selector => <<"increment">>,
        is_class_method => false,
        method_source => <<"src">>,
        warnings => []
    },
    {ok, method_definition, Info} =
        beamtalk_compiler_port:handle_response(Response),
    ?assertEqual(<<"Counter">>, maps:get(class_name, Info)),
    ?assertEqual(<<"increment">>, maps:get(selector, Info)),
    ?assertEqual(false, maps:get(is_class_method, Info)).

handle_response_error_binary_test() ->
    %% Legacy: plain binary diagnostics are normalized to maps.
    Response = #{status => error, diagnostics => [<<"err">>]},
    ?assertEqual(
        {error, [#{message => <<"err">>}]},
        beamtalk_compiler_port:handle_response(Response)
    ).

handle_response_error_structured_test() ->
    %% Structured diagnostic maps with line and hint.
    Diag = #{message => <<"Unused variable `x`">>, line => 2, hint => <<"prefix with _">>},
    Response = #{status => error, diagnostics => [Diag]},
    ?assertEqual(
        {error, [Diag]},
        beamtalk_compiler_port:handle_response(Response)
    ).

handle_response_error_unexpected_type_test() ->
    %% Unexpected diagnostic types are formatted as ~p
    Response = #{status => error, diagnostics => [some_atom]},
    {error, [Diag]} = beamtalk_compiler_port:handle_response(Response),
    ?assert(is_map(Diag)),
    ?assert(is_binary(maps:get(message, Diag))).

handle_response_unexpected_test() ->
    Response = #{bogus => true},
    ?assertMatch(
        {error, [#{message := <<"Unexpected compiler response">>}]},
        beamtalk_compiler_port:handle_response(Response)
    ).

%%% ---------------------------------------------------------------
%%% to_binary/1 — golden test for the compiler-local copy.
%%%
%%% This deliberately does NOT compare against `beamtalk_text:to_binary/1`
%%% (the canonical runtime-side helper) — `beamtalk_compiler` is a peer of
%%% `beamtalk_runtime`, not a dependent (ADR 0022), so it cannot reach that
%%% module, and a "matches the other implementation" test across that
%%% boundary would just be re-deriving the same two clauses by hand. This
%%% pins the local implementation's own behavior instead, per
%%% docs/development/architecture-principles.md §7.
%%% ---------------------------------------------------------------

to_binary_atom_test() ->
    ?assertEqual(<<"foo">>, beamtalk_compiler_port:to_binary(foo)).

to_binary_binary_test() ->
    ?assertEqual(<<"already binary">>, beamtalk_compiler_port:to_binary(<<"already binary">>)).

%%% ---------------------------------------------------------------
%%% start/1 — a compiler that can't start is noticed at once (BT-6928)
%%% ---------------------------------------------------------------

start_waits_for_the_compiler_to_answer_test() ->
    {ok, Port} = start(compiler_binary()),
    ?assert(is_port(Port)).

start_names_a_missing_binary_test() ->
    Path = filename:join(beamtalk_test_corpus:project_root(), "no-such-compiler"),
    {error, Text} = start(Path),
    ?assertEqual(
        unicode:characters_to_binary([
            "The compiler '", Path, "' can't be run: no such file or directory."
        ]),
        Text
    ).

start_names_a_program_that_is_no_compiler_test_() ->
    [
        {What, fun() ->
            beamtalk_test_boot:with_compiler_script(Script, fun(Path) ->
                ok = file:change_mode(Path, Mode),
                ?assertEqual(
                    {error,
                        unicode:characters_to_binary(["The compiler '", Path, "' ", What, "."])},
                    start(Path)
                )
            end)
        end}
     || {unix, _} <- [os:type()],
        {What, Script, Mode} <- [
            {"can't be run: permission denied", "exit 0", 8#644},
            {"ended at once with status 3", "head -c 1 >/dev/null; exit 3", 8#755},
            {"is not a Beamtalk compiler", "exec cat", 8#755}
        ]
    ].

%% In a process of its own: `start/1' wants exits trapped.
start(Path) ->
    beamtalk_test_proc:in_fresh_process(fun() ->
        process_flag(trap_exit, true),
        beamtalk_compiler_port:start(Path)
    end).

%%% ---------------------------------------------------------------
%%% find_compiler_binary/0 — binary discovery paths
%%% ---------------------------------------------------------------

find_compiler_binary_returns_path_test() ->
    Path = beamtalk_compiler_port:find_compiler_binary(),
    ?assert(is_list(Path) orelse is_binary(Path)),
    ?assert(filelib:is_regular(Path)).

find_compiler_binary_env_override_test() ->
    Original = os:getenv("BEAMTALK_COMPILER_PORT_BIN"),
    try
        %% Point to the real binary via env var
        RealPath = beamtalk_compiler_port:find_compiler_binary(),
        os:putenv("BEAMTALK_COMPILER_PORT_BIN", RealPath),
        Found = beamtalk_compiler_port:find_compiler_binary(),
        ?assertEqual(RealPath, Found)
    after
        case Original of
            false -> os:unsetenv("BEAMTALK_COMPILER_PORT_BIN");
            Value -> os:putenv("BEAMTALK_COMPILER_PORT_BIN", Value)
        end
    end.

find_compiler_binary_invalid_env_fallback_test() ->
    Original = os:getenv("BEAMTALK_COMPILER_PORT_BIN"),
    try
        os:putenv("BEAMTALK_COMPILER_PORT_BIN", "/nonexistent/binary"),
        %% Should fall back to dev path / PATH search
        Path = beamtalk_compiler_port:find_compiler_binary(),
        ?assert(filelib:is_regular(Path))
    after
        case Original of
            false -> os:unsetenv("BEAMTALK_COMPILER_PORT_BIN");
            Value -> os:putenv("BEAMTALK_COMPILER_PORT_BIN", Value)
        end
    end.

find_compiler_binary_empty_env_fallback_test() ->
    Original = os:getenv("BEAMTALK_COMPILER_PORT_BIN"),
    try
        os:putenv("BEAMTALK_COMPILER_PORT_BIN", ""),
        Path = beamtalk_compiler_port:find_compiler_binary(),
        ?assert(filelib:is_regular(Path))
    after
        case Original of
            false -> os:unsetenv("BEAMTALK_COMPILER_PORT_BIN");
            Value -> os:putenv("BEAMTALK_COMPILER_PORT_BIN", Value)
        end
    end.

%%% ---------------------------------------------------------------
%%% find_project_root/0 — project root discovery
%%% ---------------------------------------------------------------

find_project_root_finds_cargo_toml_test() ->
    Root = beamtalk_compiler_port:find_project_root(),
    ?assert(filelib:is_regular(filename:join(Root, "Cargo.toml"))).

%%% ---------------------------------------------------------------
%%% class_module_index — package-qualified class references
%%% ---------------------------------------------------------------

class_module_index_used_for_spawn_expression_test() ->
    %% When class_module_index maps Counter → bt@getting_started@counter,
    %% `Counter spawn` must generate code referencing the package-qualified module.
    with_port(fun(Port) ->
        Options = #{
            class_module_index => #{
                <<"Counter">> => <<"bt@getting_started@counter">>
            }
        },
        {ok, CoreErlang, [], _} =
            beamtalk_compiler_port:compile_expression(
                Port, <<"Counter spawn">>, <<"repl_test">>, [], Options
            ),
        ?assert(
            binary:match(CoreErlang, <<"<'bt@getting_started@counter'> when 'true' ->">>) =/=
                nomatch
        ),
        %% Must NOT contain the heuristic fallback module name
        ?assertEqual(
            nomatch,
            binary:match(CoreErlang, <<"'bt@counter'">>)
        )
    end).

class_module_index_used_for_spawn_with_args_expression_test() ->
    %% spawnWith: must also respect class_module_index.
    with_port(fun(Port) ->
        Options = #{
            class_module_index => #{
                <<"Counter">> => <<"bt@getting_started@counter">>
            }
        },
        {ok, CoreErlang, [], _} =
            beamtalk_compiler_port:compile_expression(
                Port, <<"Counter spawnWith: #{#value => 10}">>, <<"repl_test">>, [], Options
            ),
        ?assert(
            binary:match(CoreErlang, <<"<'bt@getting_started@counter'> when 'true' ->">>) =/=
                nomatch
        ),
        %% Must NOT contain the heuristic fallback module name
        ?assertEqual(
            nomatch,
            binary:match(CoreErlang, <<"'bt@counter'">>)
        )
    end).

%%% ---------------------------------------------------------------
%%% compile_expression_trace/4,5 — trace-mode compile (live port)
%%% ---------------------------------------------------------------

compile_expression_trace_test() ->
    with_port(fun(Port) ->
        {ok, CoreErlang, [], _} =
            beamtalk_compiler_port:compile_expression_trace(Port, <<"1 + 2">>, <<"tr">>, []),
        ?assert(is_binary(CoreErlang)),
        ?assert(binary:match(CoreErlang, <<"'erlang':'+'">>) =/= nomatch)
    end).

%% Non-empty index/hierarchy options exercise the Request1/Request2/Request
%% build branches (the `_ -> Request#{...}` arms).
compile_expression_trace_with_options_test() ->
    with_port(fun(Port) ->
        Options = #{
            class_superclass_index => #{<<"Counter">> => <<"Object">>},
            class_module_index => #{<<"Counter">> => <<"bt@app@counter">>},
            class_hierarchy => #{'Counter' => #{superclass => 'Object'}}
        },
        {ok, CoreErlang, _Warnings, _} =
            beamtalk_compiler_port:compile_expression_trace(
                Port, <<"1 + 2">>, <<"tr_opts">>, [], Options
            ),
        ?assert(is_binary(CoreErlang))
    end).

compile_expression_trace_invalid_returns_error_test() ->
    with_port(fun(Port) ->
        {error, Diagnostics} =
            beamtalk_compiler_port:compile_expression_trace(Port, <<"+++">>, <<"tr">>, []),
        ?assert(length(Diagnostics) > 0)
    end).

%%% ---------------------------------------------------------------
%%% find_all_sends_in_source/2 — live port
%%% ---------------------------------------------------------------

find_all_sends_in_source_test() ->
    with_port(fun(Port) ->
        {ok, Sends} =
            beamtalk_compiler_port:find_all_sends_in_source(Port, <<"x printNl">>),
        ?assert(is_list(Sends)),
        ?assert(lists:any(fun(S) -> maps:get(selector, S) =:= <<"printNl">> end, Sends))
    end).

find_all_sends_in_source_invalid_source_test() ->
    {error, [Diag]} =
        beamtalk_compiler_port:find_all_sends_in_source(fake_port, not_a_binary),
    ?assert(binary:match(maps:get(message, Diag), <<"source must be a binary">>) =/= nomatch).

%%% ---------------------------------------------------------------
%%% find_names_in_source/2 — live port
%%% ---------------------------------------------------------------

find_names_in_source_test() ->
    with_port(fun(Port) ->
        ?assertEqual(
            {ok, [
                #{from => 5, to => 8, kind => class, name => <<"Set">>},
                #{from => 9, to => 12, kind => selector, name => <<"new">>}
            ]},
            beamtalk_compiler_port:find_names_in_source(Port, <<"m => Set new">>)
        )
    end).

find_names_in_source_invalid_source_test() ->
    {error, [Diag]} =
        beamtalk_compiler_port:find_names_in_source(fake_port, not_a_binary),
    ?assert(binary:match(maps:get(message, Diag), <<"source must be a binary">>) =/= nomatch).

%%% ---------------------------------------------------------------
%%% statement_texts/2 — live port
%%% ---------------------------------------------------------------

statement_texts_test() ->
    with_port(fun(Port) ->
        ?assertEqual(
            {ok, [<<"a := 1">>, <<"a + 1">>]},
            beamtalk_compiler_port:statement_texts(Port, <<"a := 1\na + 1">>)
        ),
        ?assertEqual(
            {ok, [<<"a := 1\nb := (">>]},
            beamtalk_compiler_port:statement_texts(Port, <<"a := 1\nb := (">>)
        )
    end).

input_finished_invalid_source_test() ->
    ?assertEqual(
        {error, [#{message => <<"input_finished: source must be a binary">>}]},
        beamtalk_compiler_port:input_finished(fake_port, not_a_binary)
    ).

statement_texts_invalid_source_test() ->
    ?assertMatch(
        {error, [#{message := <<"statement_texts: source must be a binary">>}]},
        beamtalk_compiler_port:statement_texts(fake_port, not_a_binary)
    ).

%%% ---------------------------------------------------------------
%%% find_field_readers/writers_in_source/3 — live port
%%% ---------------------------------------------------------------

find_field_readers_in_source_test() ->
    with_port(fun(Port) ->
        {ok, Lines} =
            beamtalk_compiler_port:find_field_readers_in_source(Port, <<"^ self.value">>, value),
        ?assert(is_list(Lines)),
        ?assert(lists:member(1, Lines))
    end).

find_field_writers_in_source_test() ->
    with_port(fun(Port) ->
        {ok, Lines} =
            beamtalk_compiler_port:find_field_writers_in_source(
                Port, <<"self.value := 42">>, <<"value">>
            ),
        ?assert(is_list(Lines)),
        ?assert(lists:member(1, Lines))
    end).

%% Guard-fail clause of the shared field_access_query/5 driver.
find_field_readers_invalid_field_test() ->
    {error, [Diag]} =
        beamtalk_compiler_port:find_field_readers_in_source(fake_port, <<"^ self.value">>, 42),
    ?assert(binary:match(maps:get(message, Diag), <<"field name must be">>) =/= nomatch).

%%% ---------------------------------------------------------------
%%% find_ffi_sites_in_source/5 — live port
%%% ---------------------------------------------------------------

%% A non-negative integer constrains the match to that argument count (the
%% `arity => N' request branch). `reverse: x' is a 1-arg keyword send.
find_ffi_sites_in_source_with_arity_test() ->
    with_port(fun(Port) ->
        {ok, Lines} =
            beamtalk_compiler_port:find_ffi_sites_in_source(
                Port, <<"rev: x => (Erlang lists) reverse: x">>, lists, reverse, 1
            ),
        ?assertEqual([1], Lines)
    end).

%% `any' arity omits the field entirely (the BaseRequest branch) and must match
%% the FFI call site regardless of argument count.
find_ffi_sites_in_source_any_arity_test() ->
    with_port(fun(Port) ->
        {ok, Lines} =
            beamtalk_compiler_port:find_ffi_sites_in_source(
                Port, <<"rev: x => (Erlang lists) reverse: x">>, <<"lists">>, <<"reverse">>, any
            ),
        ?assertEqual([1], Lines)
    end).

find_ffi_sites_in_source_invalid_arity_test() ->
    {error, [Diag]} =
        beamtalk_compiler_port:find_ffi_sites_in_source(
            fake_port, <<"src">>, lists, reverse, -1
        ),
    ?assert(binary:match(maps:get(message, Diag), <<"arity">>) =/= nomatch).

%%% ---------------------------------------------------------------
%%% resolve_method_span/5 (ADR 0082 Phase 1) — live port
%%% ---------------------------------------------------------------

span_fixture() ->
    <<
        "Object subclass: SpanCounter\n"
        "\n"
        "  increment => self.value := self.value + 1\n"
        "\n"
        "  class new => self basicNew\n"
    >>.

resolve_method_span_instance_test() ->
    with_port(fun(Port) ->
        Source = span_fixture(),
        {ok, #{start := Start, 'end' := End}, PrevSource} =
            beamtalk_compiler_port:resolve_method_span(
                Port, Source, <<"SpanCounter">>, <<"increment">>, instance
            ),
        %% Splicing PrevSource back over its byte span is a no-op.
        ?assertEqual(PrevSource, binary:part(Source, Start, End - Start)),
        ?assert(binary:match(PrevSource, <<"increment =>">>) =/= nomatch)
    end).

resolve_method_span_class_test() ->
    with_port(fun(Port) ->
        {ok, _Span, PrevSource} =
            beamtalk_compiler_port:resolve_method_span(
                Port, span_fixture(), <<"SpanCounter">>, <<"new">>, class
            ),
        ?assert(binary:match(PrevSource, <<"class new =>">>) =/= nomatch)
    end).

resolve_method_span_not_found_test() ->
    with_port(fun(Port) ->
        Result =
            beamtalk_compiler_port:resolve_method_span(
                Port, span_fixture(), <<"SpanCounter">>, <<"nope">>, instance
            ),
        ?assertMatch({error, selector_not_found, _}, Result)
    end).

%% Guard-fail clause: invalid Side returns {error, bad_argument, _}.
resolve_method_span_invalid_side_test() ->
    Result =
        beamtalk_compiler_port:resolve_method_span(
            fake_port, <<"src">>, <<"C">>, <<"m">>, bogus_side
        ),
    ?assertMatch({error, bad_argument, _}, Result).

%%% ---------------------------------------------------------------
%%% resolve_completion_type/3 — live port
%%% ---------------------------------------------------------------

resolve_completion_type_test() ->
    with_port(fun(Port) ->
        Result = beamtalk_compiler_port:resolve_completion_type(Port, <<"42">>, #{}),
        %% Either statically resolved to a class atom, or unknown — both are
        %% well-formed outcomes of the completion-type query.
        ?assert(
            Result =:= {error, type_unknown} orelse
                (is_tuple(Result) andalso element(1, Result) =:= ok)
        )
    end).

%%% ---------------------------------------------------------------
%%% Closed-port degradation — each query's `catch error:badarg' arm
%%% (the "compiler port is not available" path) returns a structured
%%% error rather than crashing the caller.
%%% ---------------------------------------------------------------

%% Open a port and immediately close it, then run Fun(ClosedPort).
with_closed_port(Fun) ->
    Port = beamtalk_compiler_port:open(compiler_binary()),
    beamtalk_compiler_port:close(Port),
    Fun(Port).

compile_expression_trace_on_closed_port_test() ->
    with_closed_port(fun(Port) ->
        ?assertMatch(
            {error, [_ | _]},
            beamtalk_compiler_port:compile_expression_trace(Port, <<"1 + 2">>, <<"t">>, [])
        )
    end).

resolve_completion_type_on_closed_port_test() ->
    with_closed_port(fun(Port) ->
        ?assertEqual(
            {error, type_unknown},
            beamtalk_compiler_port:resolve_completion_type(Port, <<"42">>, #{})
        )
    end).

find_all_sends_on_closed_port_test() ->
    with_closed_port(fun(Port) ->
        ?assertMatch(
            {error, [_ | _]},
            beamtalk_compiler_port:find_all_sends_in_source(Port, <<"x printNl">>)
        )
    end).

find_field_readers_on_closed_port_test() ->
    with_closed_port(fun(Port) ->
        ?assertMatch(
            {error, [_ | _]},
            beamtalk_compiler_port:find_field_readers_in_source(Port, <<"^ self.value">>, value)
        )
    end).

find_ffi_sites_on_closed_port_test() ->
    with_closed_port(fun(Port) ->
        ?assertMatch(
            {error, [_ | _]},
            beamtalk_compiler_port:find_ffi_sites_in_source(Port, <<"src">>, lists, reverse, any)
        )
    end).

resolve_method_span_on_closed_port_test() ->
    with_closed_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, _},
            beamtalk_compiler_port:resolve_method_span(
                Port, span_fixture(), <<"SpanCounter">>, <<"increment">>, instance
            )
        )
    end).

%%% ---------------------------------------------------------------
%%% Invalid-source error responses — the `{error, diagnostics}' arm of
%%% the source-analysis response handlers.
%%% ---------------------------------------------------------------

%%% ---------------------------------------------------------------
%%% handle_response/1 — additional ok-kind and diagnostic shapes (pure)
%%% ---------------------------------------------------------------

%% A class_definition response carrying trailing_core_erlang must
%% forward it into the returned info map.
handle_response_class_definition_with_trailing_test() ->
    Response = #{
        status => ok,
        kind => class_definition,
        core_erlang => <<"core">>,
        module_name => <<"mod">>,
        classes => [<<"Foo">>],
        trailing_core_erlang => <<"trailing">>,
        warnings => []
    },
    {ok, class_definition, Info} = beamtalk_compiler_port:handle_response(Response),
    ?assertEqual(<<"trailing">>, maps:get(trailing_core_erlang, Info)).

%% protocol_definition response shape.
handle_response_protocol_definition_test() ->
    Response = #{
        status => ok,
        kind => protocol_definition,
        core_erlang => <<"core">>,
        module_name => <<"proto_mod">>,
        protocols => [<<"Drawable">>],
        warnings => []
    },
    {ok, protocol_definition, Info} = beamtalk_compiler_port:handle_response(Response),
    ?assertEqual(<<"proto_mod">>, maps:get(module_name, Info)),
    ?assertEqual([<<"Drawable">>], maps:get(protocols, Info)).

%% A diagnostic map whose `message` is not a binary is coerced to a
%% binary via ensure_binary/1 (the non-binary fallback arm).
handle_response_diagnostic_non_binary_message_test() ->
    Response = #{status => error, diagnostics => [#{message => 12345, line => 3}]},
    {error, [Diag]} = beamtalk_compiler_port:handle_response(Response),
    ?assert(is_binary(maps:get(message, Diag))),
    ?assertEqual(3, maps:get(line, Diag)).

%%% ---------------------------------------------------------------
%%% state_fixture/0 — a class with a state field and default value
%%% ---------------------------------------------------------------

state_fixture() ->
    <<
        "Object subclass: Counter\n"
        "  state: count :: Integer = 0\n"
        "\n"
        "  increment =>\n"
        "    self.count := self.count + 1\n"
        "\n"
        "  class new => self basicNew\n"
    >>.

%%% ---------------------------------------------------------------
%%% find_announce_sites_in_source/2 — live port, guard-fail, closed port
%%% ---------------------------------------------------------------

find_announce_sites_in_source_test() ->
    with_port(fun(Port) ->
        {ok, Sites} = beamtalk_compiler_port:find_announce_sites_in_source(
            Port, <<"self.announcer announce: SomeEvent">>
        ),
        ?assert(is_list(Sites))
    end).

find_announce_sites_in_source_invalid_source_test() ->
    {error, [Diag]} =
        beamtalk_compiler_port:find_announce_sites_in_source(fake_port, not_a_binary),
    ?assert(
        binary:match(maps:get(message, Diag), <<"source must be a binary">>) =/= nomatch
    ).

find_announce_sites_on_closed_port_test() ->
    with_closed_port(fun(Port) ->
        ?assertMatch(
            {error, [_ | _]},
            beamtalk_compiler_port:find_announce_sites_in_source(Port, <<"src">>)
        )
    end).

%%% ---------------------------------------------------------------
%%% resolve_class_span/3 — live port, guard-fail, closed port
%%% ---------------------------------------------------------------

resolve_class_span_test() ->
    with_port(fun(Port) ->
        Result = beamtalk_compiler_port:resolve_class_span(
            Port, state_fixture(), <<"Counter">>
        ),
        ?assertMatch({ok, #{start := _, 'end' := _}, _}, Result)
    end).

resolve_class_span_invalid_args_test() ->
    Result = beamtalk_compiler_port:resolve_class_span(fake_port, not_a_binary, <<"C">>),
    ?assertMatch({error, bad_argument, _}, Result).

resolve_class_span_on_closed_port_test() ->
    with_closed_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, _},
            beamtalk_compiler_port:resolve_class_span(Port, state_fixture(), <<"Counter">>)
        )
    end).

%%% ---------------------------------------------------------------
%%% find_selector_send_spans/5 — live port, guard-fail, closed port
%%% ---------------------------------------------------------------

find_selector_send_spans_test() ->
    with_port(fun(Port) ->
        {ok, Groups} = beamtalk_compiler_port:find_selector_send_spans(
            Port, <<"self.count := self.count + 1">>, <<"count">>, <<"total">>, false
        ),
        ?assert(is_list(Groups))
    end).

find_selector_send_spans_invalid_args_test() ->
    Result = beamtalk_compiler_port:find_selector_send_spans(
        fake_port, not_a_binary, sel, sel, false
    ),
    ?assertMatch({error, bad_argument, _}, Result).

find_selector_send_spans_on_closed_port_test() ->
    with_closed_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, _},
            beamtalk_compiler_port:find_selector_send_spans(
                Port, <<"self increment">>, <<"increment">>, <<"run">>, false
            )
        )
    end).

%%% ---------------------------------------------------------------
%%% find_definition_selector_spans/6 — live port, guard-fail, closed port
%%% ---------------------------------------------------------------

find_definition_selector_spans_test() ->
    with_port(fun(Port) ->
        Result = beamtalk_compiler_port:find_definition_selector_spans(
            Port, span_fixture(), <<"SpanCounter">>, <<"increment">>, <<"run">>, instance
        ),
        ?assertMatch({ok, [_ | _]}, Result)
    end).

find_definition_selector_spans_invalid_args_test() ->
    Result = beamtalk_compiler_port:find_definition_selector_spans(
        fake_port, not_a_binary, <<"C">>, <<"m">>, <<"n">>, instance
    ),
    ?assertMatch({error, bad_argument, _}, Result).

find_definition_selector_spans_on_closed_port_test() ->
    with_closed_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, _},
            beamtalk_compiler_port:find_definition_selector_spans(
                Port, span_fixture(), <<"SpanCounter">>, <<"increment">>, <<"run">>, instance
            )
        )
    end).

%%% ---------------------------------------------------------------
%%% categorize_methods/3 — live port, guard-fail, closed port
%%% ---------------------------------------------------------------

categorize_methods_test() ->
    with_port(fun(Port) ->
        {ok, Categories} = beamtalk_compiler_port:categorize_methods(
            Port, span_fixture(), <<"SpanCounter">>
        ),
        ?assert(is_list(Categories))
    end).

categorize_methods_invalid_args_test() ->
    Result = beamtalk_compiler_port:categorize_methods(fake_port, not_a_binary, <<"C">>),
    ?assertMatch({error, bad_argument, _}, Result).

categorize_methods_on_closed_port_test() ->
    with_closed_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, _},
            beamtalk_compiler_port:categorize_methods(Port, span_fixture(), <<"SpanCounter">>)
        )
    end).

%%% ---------------------------------------------------------------
%%% replace_class_definition/4 — live port, guard-fail, closed port
%%% ---------------------------------------------------------------

replace_class_definition_test() ->
    with_port(fun(Port) ->
        {ok, #{merged := Merged}} = beamtalk_compiler_port:replace_class_definition(
            Port, state_fixture(), <<"Counter">>, <<"Actor subclass: Counter">>
        ),
        ?assert(is_binary(Merged))
    end).

replace_class_definition_invalid_args_test() ->
    Result = beamtalk_compiler_port:replace_class_definition(
        fake_port, not_a_binary, <<"C">>, <<>>
    ),
    ?assertMatch({error, bad_argument, _}, Result).

replace_class_definition_on_closed_port_test() ->
    with_closed_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, _},
            beamtalk_compiler_port:replace_class_definition(
                Port, state_fixture(), <<"Counter">>, <<"Actor subclass: Counter">>
            )
        )
    end).

%%% ---------------------------------------------------------------
%%% build_class_module_index_in_source/4 — live port, guard-fail, closed port
%%% ---------------------------------------------------------------

build_class_module_index_in_source_test() ->
    with_port(fun(Port) ->
        Result = beamtalk_compiler_port:build_class_module_index_in_source(
            Port, span_fixture(), <<"lib/span_counter.bt">>, <<"myapp">>
        ),
        ?assertMatch({ok, _, _}, Result)
    end).

build_class_module_index_in_source_invalid_args_test() ->
    Result = beamtalk_compiler_port:build_class_module_index_in_source(
        fake_port, not_a_binary, <<"path">>, <<"pkg">>
    ),
    ?assertMatch({error, bad_argument, _}, Result).

build_class_module_index_in_source_on_closed_port_test() ->
    with_closed_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, _},
            beamtalk_compiler_port:build_class_module_index_in_source(
                Port, span_fixture(), <<"lib/span_counter.bt">>, <<"myapp">>
            )
        )
    end).

%%% ---------------------------------------------------------------
%%% reindent_method_source/3 — live port, guard-fail, closed port
%%% ---------------------------------------------------------------

reindent_method_source_test() ->
    with_port(fun(Port) ->
        {ok, Reindented} = beamtalk_compiler_port:reindent_method_source(
            Port, <<"increment =>\n  self.value := self.value + 1">>, <<"  ">>
        ),
        ?assert(is_binary(Reindented))
    end).

reindent_method_source_invalid_args_test() ->
    Result = beamtalk_compiler_port:reindent_method_source(fake_port, not_a_binary, <<"  ">>),
    ?assertMatch({error, bad_argument, _}, Result).

%% BT-6344: the file-aware arity lays the body out to the width of the file's
%% project; a file outside any project (or none) uses the default width.
reindent_method_source_with_source_file_test() ->
    with_port(fun(Port) ->
        Body = <<"increment =>\n  self.value := self.value + 1">>,
        {ok, Default} = beamtalk_compiler_port:reindent_method_source(Port, Body, <<"  ">>),
        {ok, Loose} = beamtalk_compiler_port:reindent_method_source(
            Port, Body, <<"  ">>, <<"/nonexistent/no_project/foo.bt">>
        ),
        ?assertEqual(Default, Loose),
        {ok, Undefined} = beamtalk_compiler_port:reindent_method_source(
            Port, Body, <<"  ">>, undefined
        ),
        ?assertEqual(Default, Undefined)
    end).

reindent_method_source_with_source_file_invalid_args_test() ->
    ?assertMatch(
        {error, bad_argument, _},
        beamtalk_compiler_port:reindent_method_source(fake_port, <<"a => 1">>, <<"  ">>, 42)
    ).

reindent_method_source_on_closed_port_test() ->
    with_closed_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, _},
            beamtalk_compiler_port:reindent_method_source(
                Port, <<"increment => ok">>, <<"  ">>
            )
        )
    end).

%%% ---------------------------------------------------------------
%%% port_transport_errors — exit_status and decode-error paths
%%%
%%% Two fake-port escripts exercise the two live error arms in every
%%% public function's receive loop without a 30-second timeout:
%%%
%%%   beamtalk_fake_compiler_port_exit.escript  — reads one framed
%%%     request then exits with status 1, triggering the
%%%     {Port, {exit_status, Status}} arm.
%%%
%%%   beamtalk_fake_compiler_port_garbage.escript — reads one framed
%%%     request then replies with <<255,255,255,255>>, which is not a
%%%     valid ETF term, triggering the `catch error:badarg' arm.
%%%
%%% Functions in the compile_expression family return
%%%   {error, [#{message := <<"...">>}]} for transport errors.
%%% Functions in the resolve_method_span family return
%%%   {error, port_error, <<"...">>} for the same errors.
%%% ---------------------------------------------------------------

escript_bin() ->
    ErlDir = filename:dirname(os:find_executable("erl")),
    filename:join(ErlDir, "escript").

fake_port_path(Name) ->
    filename:join([
        beamtalk_test_corpus:project_root(),
        "runtime",
        "apps",
        "beamtalk_compiler",
        "test",
        Name
    ]).

open_exit_port() ->
    open_port({spawn_executable, escript_bin()}, [
        {args, [fake_port_path("beamtalk_fake_compiler_port_exit.escript")]},
        {packet, 4},
        binary,
        exit_status,
        use_stdio
    ]).

open_garbage_port() ->
    open_port({spawn_executable, escript_bin()}, [
        {args, [fake_port_path("beamtalk_fake_compiler_port_garbage.escript")]},
        {packet, 4},
        binary,
        exit_status,
        use_stdio
    ]).

with_exit_port(Fun) ->
    Port = open_exit_port(),
    Fun(Port).

with_garbage_port(Fun) ->
    Port = open_garbage_port(),
    Fun(Port).

%%% — exit_status arm — compile_expression family

compile_expression_port_exit_test() ->
    with_exit_port(fun(Port) ->
        ?assertMatch(
            {error, [#{message := <<"Compiler port exited unexpectedly">>}]},
            beamtalk_compiler_port:compile_expression(Port, <<"1">>, <<"m">>, [])
        )
    end).

compile_expression_trace_port_exit_test() ->
    with_exit_port(fun(Port) ->
        ?assertMatch(
            {error, [#{message := <<"Compiler port exited unexpectedly">>}]},
            beamtalk_compiler_port:compile_expression_trace(Port, <<"1">>, <<"m">>, [])
        )
    end).

find_all_sends_in_source_port_exit_test() ->
    with_exit_port(fun(Port) ->
        ?assertMatch(
            {error, [#{message := <<"Compiler port exited unexpectedly">>}]},
            beamtalk_compiler_port:find_all_sends_in_source(Port, span_fixture())
        )
    end).

find_names_in_source_port_exit_test() ->
    with_exit_port(fun(Port) ->
        ?assertMatch(
            {error, [#{message := <<"Compiler port exited unexpectedly">>}]},
            beamtalk_compiler_port:find_names_in_source(Port, span_fixture())
        )
    end).

find_announce_sites_in_source_port_exit_test() ->
    with_exit_port(fun(Port) ->
        ?assertMatch(
            {error, [#{message := <<"Compiler port exited unexpectedly">>}]},
            beamtalk_compiler_port:find_announce_sites_in_source(Port, span_fixture())
        )
    end).

find_ffi_sites_in_source_port_exit_test() ->
    with_exit_port(fun(Port) ->
        ?assertMatch(
            {error, [#{message := <<"Compiler port exited unexpectedly">>}]},
            beamtalk_compiler_port:find_ffi_sites_in_source(
                Port, span_fixture(), lists, reverse, any
            )
        )
    end).

%%% — exit_status arm — resolve_method_span family

resolve_method_span_port_exit_test() ->
    with_exit_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, <<"Compiler port exited unexpectedly">>},
            beamtalk_compiler_port:resolve_method_span(
                Port, span_fixture(), <<"SpanCounter">>, <<"increment">>, instance
            )
        )
    end).

resolve_class_span_port_exit_test() ->
    with_exit_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, <<"Compiler port exited unexpectedly">>},
            beamtalk_compiler_port:resolve_class_span(Port, state_fixture(), <<"Counter">>)
        )
    end).

categorize_methods_port_exit_test() ->
    with_exit_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, <<"Compiler port exited unexpectedly">>},
            beamtalk_compiler_port:categorize_methods(Port, span_fixture(), <<"SpanCounter">>)
        )
    end).

replace_class_definition_port_exit_test() ->
    with_exit_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, <<"Compiler port exited unexpectedly">>},
            beamtalk_compiler_port:replace_class_definition(
                Port, state_fixture(), <<"Counter">>, <<"Actor subclass: Counter">>
            )
        )
    end).

reindent_method_source_port_exit_test() ->
    with_exit_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, <<"Compiler port exited unexpectedly">>},
            beamtalk_compiler_port:reindent_method_source(
                Port, <<"increment => ok">>, <<"  ">>
            )
        )
    end).

find_selector_send_spans_port_exit_test() ->
    with_exit_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, <<"Compiler port exited unexpectedly">>},
            beamtalk_compiler_port:find_selector_send_spans(
                Port, span_fixture(), <<"increment">>, <<"run">>, false
            )
        )
    end).

find_definition_selector_spans_port_exit_test() ->
    with_exit_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, <<"Compiler port exited unexpectedly">>},
            beamtalk_compiler_port:find_definition_selector_spans(
                Port, span_fixture(), <<"SpanCounter">>, <<"increment">>, <<"run">>, instance
            )
        )
    end).

build_class_module_index_in_source_port_exit_test() ->
    with_exit_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, <<"Compiler port exited unexpectedly">>},
            beamtalk_compiler_port:build_class_module_index_in_source(
                Port, span_fixture(), <<"lib/span_counter.bt">>, <<"myapp">>
            )
        )
    end).

%%% — decode-error arm — compile_expression family

compile_expression_port_garbage_test() ->
    with_garbage_port(fun(Port) ->
        ?assertMatch(
            {error, [#{message := <<"Compiler port response is malformed">>}]},
            beamtalk_compiler_port:compile_expression(Port, <<"1">>, <<"m">>, [])
        )
    end).

compile_expression_trace_port_garbage_test() ->
    with_garbage_port(fun(Port) ->
        ?assertMatch(
            {error, [#{message := <<"Compiler port response is malformed">>}]},
            beamtalk_compiler_port:compile_expression_trace(Port, <<"1">>, <<"m">>, [])
        )
    end).

find_all_sends_in_source_port_garbage_test() ->
    with_garbage_port(fun(Port) ->
        ?assertMatch(
            {error, [#{message := <<"Compiler port response is malformed">>}]},
            beamtalk_compiler_port:find_all_sends_in_source(Port, span_fixture())
        )
    end).

find_names_in_source_port_garbage_test() ->
    with_garbage_port(fun(Port) ->
        ?assertMatch(
            {error, [#{message := <<"Compiler port response is malformed">>}]},
            beamtalk_compiler_port:find_names_in_source(Port, span_fixture())
        )
    end).

statement_texts_port_garbage_test() ->
    with_garbage_port(fun(Port) ->
        ?assertMatch(
            {error, [#{message := <<"Compiler port response is malformed">>}]},
            beamtalk_compiler_port:statement_texts(Port, <<"1">>)
        )
    end).

input_finished_port_garbage_test() ->
    with_garbage_port(fun(Port) ->
        ?assertMatch(
            {error, [#{message := <<"Compiler port response is malformed">>}]},
            beamtalk_compiler_port:input_finished(Port, <<"1">>)
        )
    end).

find_announce_sites_in_source_port_garbage_test() ->
    with_garbage_port(fun(Port) ->
        ?assertMatch(
            {error, [#{message := <<"Compiler port response is malformed">>}]},
            beamtalk_compiler_port:find_announce_sites_in_source(Port, span_fixture())
        )
    end).

find_ffi_sites_in_source_port_garbage_test() ->
    with_garbage_port(fun(Port) ->
        ?assertMatch(
            {error, [#{message := <<"Compiler port response is malformed">>}]},
            beamtalk_compiler_port:find_ffi_sites_in_source(
                Port, span_fixture(), lists, reverse, any
            )
        )
    end).

%%% — decode-error arm — resolve_method_span family

resolve_method_span_port_garbage_test() ->
    with_garbage_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, <<"Compiler port response is malformed">>},
            beamtalk_compiler_port:resolve_method_span(
                Port, span_fixture(), <<"SpanCounter">>, <<"increment">>, instance
            )
        )
    end).

resolve_class_span_port_garbage_test() ->
    with_garbage_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, <<"Compiler port response is malformed">>},
            beamtalk_compiler_port:resolve_class_span(Port, state_fixture(), <<"Counter">>)
        )
    end).

categorize_methods_port_garbage_test() ->
    with_garbage_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, <<"Compiler port response is malformed">>},
            beamtalk_compiler_port:categorize_methods(Port, span_fixture(), <<"SpanCounter">>)
        )
    end).

replace_class_definition_port_garbage_test() ->
    with_garbage_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, <<"Compiler port response is malformed">>},
            beamtalk_compiler_port:replace_class_definition(
                Port, state_fixture(), <<"Counter">>, <<"Actor subclass: Counter">>
            )
        )
    end).

reindent_method_source_port_garbage_test() ->
    with_garbage_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, <<"Compiler port response is malformed">>},
            beamtalk_compiler_port:reindent_method_source(
                Port, <<"increment => ok">>, <<"  ">>
            )
        )
    end).

find_selector_send_spans_port_garbage_test() ->
    with_garbage_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, <<"Compiler port response is malformed">>},
            beamtalk_compiler_port:find_selector_send_spans(
                Port, span_fixture(), <<"increment">>, <<"run">>, false
            )
        )
    end).

find_definition_selector_spans_port_garbage_test() ->
    with_garbage_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, <<"Compiler port response is malformed">>},
            beamtalk_compiler_port:find_definition_selector_spans(
                Port, span_fixture(), <<"SpanCounter">>, <<"increment">>, <<"run">>, instance
            )
        )
    end).

build_class_module_index_in_source_port_garbage_test() ->
    with_garbage_port(fun(Port) ->
        ?assertMatch(
            {error, port_error, <<"Compiler port response is malformed">>},
            beamtalk_compiler_port:build_class_module_index_in_source(
                Port, span_fixture(), <<"lib/span_counter.bt">>, <<"myapp">>
            )
        )
    end).
