%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_case_stdlib_tests).

-moduledoc """
Stdlib-layer EUnit tests for beamtalk_test_case error paths.

These tests run under coverage-bunit (which instruments beamtalk_stdlib),
closing the coverage gap left by beamtalk_test_case_tests.erl living in
beamtalk_runtime/test/ (a different instrumentation scope).

Targets uncovered paths: skip/1 atom/other, fail/1 atom/other,
should_raise/2 type errors, execute_tests/5 with real methods,
format_results/2 all branches, and run_test_method/5 (its body's failure catch clauses).
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%% ============================================================================
%%% skip/1 — atom and non-binary/non-atom paths (lines 150, 152)
%%% ============================================================================

skip_with_atom_test() ->
    ?assertThrow(
        {bunit_skip, <<"unix_only">>},
        beamtalk_test_case:skip(unix_only)
    ).

skip_with_binary_test() ->
    ?assertThrow(
        {bunit_skip, <<"Windows only">>},
        beamtalk_test_case:skip(<<"Windows only">>)
    ).

skip_with_integer_test() ->
    ?assertThrow(
        {bunit_skip, _},
        beamtalk_test_case:skip(42)
    ).

skip_with_list_test() ->
    ?assertThrow(
        {bunit_skip, _},
        beamtalk_test_case:skip([1, 2, 3])
    ).

%%% ============================================================================
%%% fail/1 — atom and non-binary/non-atom paths (lines 133, 135)
%%% ============================================================================

fail_with_integer_test() ->
    ?assertBtError(assertion_failed, beamtalk_test_case:fail(42)).

fail_with_tuple_test() ->
    ?assertBtError(assertion_failed, beamtalk_test_case:fail({some, tuple})).

%% BT-5806: `self fail: "boom"` passes a tagged String. The message is its
%% text, not its printString, so it carries no quotes.
fail_with_string_test() ->
    ?assertError(
        #{
            '$beamtalk_class' := _,
            error := #beamtalk_error{
                kind = assertion_failed, message = {beamtalk_string, <<"boom">>}
            }
        },
        beamtalk_test_case:fail({beamtalk_string, <<"boom">>})
    ).

%%% ============================================================================
%%% should_raise/2 — type-error clauses (lines 99–115)
%%% ============================================================================

should_raise_both_wrong_raises_type_error_test() ->
    ?assertBtError(type_error, beamtalk_test_case:should_raise(42, <<"bad">>)).

%%% ============================================================================
%%% run_test_method/5 via tc_run_helper — failure catch clauses (lines 817–835)
%%%
%%% tc_run_helper exports new/0 + dispatch/3 so run_test_method/5 can exercise
%%% all catch branches without needing a running gen_server.
%%% ============================================================================

run_test_method_pass_test() ->
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testPass, #{}, nil
    ),
    ?assertEqual({pass, testPass}, Result).

run_test_method_error_test() ->
    %% Hits: error:TestReason:TestST -> {fail, MethodName, ...}  (line 830–832)
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testError, #{}, nil
    ),
    ?assertMatch({fail, testError, _, _}, Result).

run_test_method_throw_test() ->
    %% Hits: TestClass:TestReason:TestST  catch-all (line 833–835)
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testThrow, #{}, nil
    ),
    ?assertMatch({fail, testThrow, _, _}, Result).

run_test_method_exit_test() ->
    %% Hits: TestClass:TestReason:TestST  catch-all with exit class
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testExit, #{}, nil
    ),
    ?assertMatch({fail, testExit, _, _}, Result).

run_test_method_skip_test() ->
    %% Hits: throw:{bunit_skip, Reason} -> {skip, MethodName, Reason}
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testSkip, #{}, nil
    ),
    ?assertEqual({skip, testSkip, <<"skip reason">>}, Result).

run_test_method_assert_fail_test() ->
    %% Hits: error:#beamtalk_error{kind = assertion_failed, ...} (line 816–819)
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testAssertFail, #{}, nil
    ),
    ?assertMatch({fail, testAssertFail, _, _}, Result).

run_test_method_beamtalk_error_test() ->
    %% Hits: error:#beamtalk_error{message = ErrMsg} catch-all (line 820–823)
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testBeamtalkError, #{}, nil
    ),
    ?assertMatch({fail, testBeamtalkError, _, _}, Result).

run_test_method_undef_test() ->
    %% Hits: error:undef:TestST -> beamtalk_exception_handler:ensure_wrapped (line 824–829)
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testUndef, #{}, nil
    ),
    ?assertMatch({fail, testUndef, _, _}, Result).

%%% ============================================================================
%%% execute_tests/5 — runAll with methods (lines 163–187)
%%% ============================================================================

execute_tests_runall_pass_test() ->
    %% FlatMethods values are ignored — only keys drive lifecycle detection.
    %% tc_run_helper:dispatch/3 is called directly by run_test_method.
    FlatMethods = #{
        testPass => {'FakeTest', {}},
        setUp => {'FakeTest', {}},
        tearDown => {'FakeTest', {}}
    },
    Result = beamtalk_test_case:execute_tests(runAll, [], 'FakeTest', tc_run_helper, FlatMethods),
    ?assert(is_binary(Result)),
    %% Should mention "tests" and "passed"
    ?assertNotEqual(nomatch, binary:match(Result, <<"passed">>)).

execute_tests_runall_with_failure_test() ->
    %% mix: testPass passes, testError fails — exercises the fail branch of format_results
    FlatMethods = #{
        testPass => {'FakeTest', {}},
        testError => {'FakeTest', {}}
    },
    Result = beamtalk_test_case:execute_tests(runAll, [], 'FakeTest', tc_run_helper, FlatMethods),
    ?assert(is_binary(Result)),
    ?assertNotEqual(nomatch, binary:match(Result, <<"failed">>)).

%% BT-6945: the message stays as it is; it used to be encoded as UTF-8 twice.
execute_tests_failure_keeps_non_ascii_text_test() ->
    Result = beamtalk_test_case:execute_tests(
        runAll, [], 'FakeTest', tc_run_helper, #{testNonAsciiFail => {'FakeTest', {}}}
    ),
    ?assertNotEqual(nomatch, binary:match(Result, <<"é日本"/utf8>>)).

execute_tests_runall_with_skip_test() ->
    %% testSkip skips, testPass passes — exercises the skip branch of format_results
    FlatMethods = #{
        testSkip => {'FakeTest', {}},
        testPass => {'FakeTest', {}}
    },
    Result = beamtalk_test_case:execute_tests(runAll, [], 'FakeTest', tc_run_helper, FlatMethods),
    ?assert(is_binary(Result)),
    ?assertNotEqual(nomatch, binary:match(Result, <<"skipped">>)).

execute_tests_runall_skip_and_fail_test() ->
    %% testSkip + testError — exercises the mixed (skip + fail) branch of format_results
    FlatMethods = #{
        testSkip => {'FakeTest', {}},
        testError => {'FakeTest', {}}
    },
    Result = beamtalk_test_case:execute_tests(runAll, [], 'FakeTest', tc_run_helper, FlatMethods),
    ?assert(is_binary(Result)),
    ?assertNotEqual(nomatch, binary:match(Result, <<"skipped">>)),
    ?assertNotEqual(nomatch, binary:match(Result, <<"failed">>)).

%%% ============================================================================
%%% execute_tests/5 — 'run:' path (lines 190–210)
%%% ============================================================================

execute_tests_run_single_pass_test() ->
    FlatMethods = #{testPass => {'FakeTest', {}}},
    Result = beamtalk_test_case:execute_tests(
        'run:', [testPass], 'FakeTest', tc_run_helper, FlatMethods
    ),
    ?assert(is_binary(Result)),
    ?assertNotEqual(nomatch, binary:match(Result, <<"passed">>)).

execute_tests_run_single_fail_test() ->
    FlatMethods = #{testError => {'FakeTest', {}}},
    Result = beamtalk_test_case:execute_tests(
        'run:', [testError], 'FakeTest', tc_run_helper, FlatMethods
    ),
    ?assert(is_binary(Result)),
    ?assertNotEqual(nomatch, binary:match(Result, <<"failed">>)).

%%% ============================================================================
%%% execute_tests/5 — runAll with no test methods (line 166)
%%% ============================================================================

execute_tests_runall_no_methods_test() ->
    %% FlatMethods has no "test*" keys → discover_test_methods returns [] → line 166
    Result = beamtalk_test_case:execute_tests(
        runAll, [], 'FakeTest', tc_run_helper, #{setUp => {'FakeTest', {}}}
    ),
    ?assert(is_binary(Result)),
    ?assertNotEqual(nomatch, binary:match(Result, <<"No test methods">>)).

%%% ============================================================================
%%% decode_beam_error/1 clause coverage via run_test_method/5
%%%
%%% decode_beam_error is private but reachable through run_test_method when
%%% errors fall through to the generic `error:TestReason:TestST` catch clause
%%% (line 830 of beamtalk_test_case.erl). All dispatchers below raise error
%%% shapes that are NOT #beamtalk_error{} records and NOT `undef`, so they
%%% bypass the specialised catch clauses and hit format_test_error/3.
%%% ============================================================================

decode_error_error_map_with_key_test() ->
    %% {error, Map} with error key present → recurses into inner value
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testErrorMapWithKey, #{}, nil
    ),
    ?assertMatch({fail, testErrorMapWithKey, _, _}, Result).

decode_error_error_map_no_key_test() ->
    %% {error, Map} with no error key → print_string(Map)
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testErrorMapNoKey, #{}, nil
    ),
    ?assertMatch({fail, testErrorMapNoKey, _, _}, Result).

decode_error_exception_map_test() ->
    %% #{class := 'Exception', error := #beamtalk_error{message}} → extracts message
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testExceptionMap, #{}, nil
    ),
    ?assertMatch({fail, testExceptionMap, Msg, _} when is_binary(Msg), Result),
    {fail, _, Msg, _} = Result,
    ?assertNotEqual(nomatch, binary:match(Msg, <<"exc msg">>)).

decode_error_class_map_test() ->
    %% #{'$beamtalk_class' := _, error := #beamtalk_error{message}} → extracts message
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testClassMap, #{}, nil
    ),
    ?assertMatch({fail, testClassMap, Msg, _} when is_binary(Msg), Result),
    {fail, _, Msg, _} = Result,
    ?assertNotEqual(nomatch, binary:match(Msg, <<"cls msg">>)).

%% BT-7238: the hint is where the reason of an error often is.
failure_shows_the_hint_of_the_error_test_() ->
    [
        {atom_to_list(Method), fun() ->
            {fail, Method, Msg, Frames} = beamtalk_test_case:run_test_method(
                'FakeTest', tc_run_helper, Method, #{}, nil
            ),
            [Head, Hint | Trace] = binary:split(Msg, <<"\n">>, [global]),
            ?assertEqual({Expected, <<"Hint: git said no">>}, {Head, Hint}),
            ?assertEqual(length(Frames), length([At || <<"  at ", _/binary>> = At <- Trace]))
        end}
     || {Method, Expected} <- [
            {testHintRecord, <<"checkout failed">>},
            {testHintWrapped, <<"checkout failed">>},
            {testHintExit, <<"exit: checkout failed">>}
        ]
    ].

decode_error_badkey_test() ->
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testBadKey, #{}, nil
    ),
    ?assertMatch({fail, testBadKey, Msg, _} when is_binary(Msg), Result),
    {fail, _, Msg, _} = Result,
    ?assertNotEqual(nomatch, binary:match(Msg, <<"key not found: ">>)).

%% BT-5213: the raw String/Symbol ordering term reads as its type_error.
decode_error_ordering_type_error_test() ->
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testOrderingTypeError, #{}, nil
    ),
    ?assertMatch({fail, testOrderingTypeError, Msg, _} when is_binary(Msg), Result),
    {fail, _, Msg, _} = Result,
    ?assertNotEqual(
        nomatch, binary:match(Msg, <<"String>><: cannot order a String against Integer">>)
    ).

decode_error_badmap_test() ->
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testBadMap, #{}, nil
    ),
    ?assertMatch({fail, testBadMap, Msg, _} when is_binary(Msg), Result),
    {fail, _, Msg, _} = Result,
    ?assertNotEqual(
        nomatch, binary:match(Msg, <<"expected a Dictionary but got a non-map value">>)
    ).

decode_error_badmatch_test() ->
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testBadMatch, #{}, nil
    ),
    ?assertMatch({fail, testBadMatch, Msg, _} when is_binary(Msg), Result),
    {fail, _, Msg, _} = Result,
    ?assertNotEqual(nomatch, binary:match(Msg, <<"internal error (badmatch)">>)).

decode_error_case_clause_test() ->
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testCaseClause, #{}, nil
    ),
    ?assertMatch({fail, testCaseClause, Msg, _} when is_binary(Msg), Result),
    {fail, _, Msg, _} = Result,
    ?assertNotEqual(nomatch, binary:match(Msg, <<"internal error (case_clause)">>)).

decode_error_try_clause_test() ->
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testTryClause, #{}, nil
    ),
    ?assertMatch({fail, testTryClause, Msg, _} when is_binary(Msg), Result),
    {fail, _, Msg, _} = Result,
    ?assertNotEqual(nomatch, binary:match(Msg, <<"internal error (try_clause)">>)).

decode_error_function_clause_test() ->
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testFunctionClause, #{}, nil
    ),
    ?assertMatch({fail, testFunctionClause, Msg, _} when is_binary(Msg), Result),
    {fail, _, Msg, _} = Result,
    ?assertNotEqual(nomatch, binary:match(Msg, <<"internal error (function_clause)">>)).

decode_error_if_clause_test() ->
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testIfClause, #{}, nil
    ),
    ?assertMatch({fail, testIfClause, Msg, _} when is_binary(Msg), Result),
    {fail, _, Msg, _} = Result,
    ?assertNotEqual(nomatch, binary:match(Msg, <<"internal error (if_clause)">>)).

decode_error_badarity_test() ->
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testBadArity, #{}, nil
    ),
    ?assertMatch({fail, testBadArity, Msg, _} when is_binary(Msg), Result),
    {fail, _, Msg, _} = Result,
    ?assertNotEqual(nomatch, binary:match(Msg, <<"Wrong number of arguments: block expects">>)).

decode_error_badfun_test() ->
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testBadFun, #{}, nil
    ),
    ?assertMatch({fail, testBadFun, Msg, _} when is_binary(Msg), Result),
    {fail, _, Msg, _} = Result,
    ?assertNotEqual(nomatch, binary:match(Msg, <<"is not a function">>)).

%% BT-7286: a block of an evaluation whose code is gone says so, with what to do.
decode_error_expired_block_test() ->
    {fail, testExpiredBlock, Msg, _} = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testExpiredBlock, #{}, nil
    ),
    ok = beamtalk_test_module:unload(beamtalk_module_name:repl_eval_module(1 bsl 50)),
    ?assertNotEqual(nomatch, binary:match(Msg, <<"comes from an old evaluation">>)),
    ?assertNotEqual(nomatch, binary:match(Msg, <<"Evaluate the block again">>)),
    ?assertEqual(nomatch, binary:match(Msg, <<"is not a function">>)).

decode_error_badarg_test() ->
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testBadArg, #{}, nil
    ),
    ?assertMatch({fail, testBadArg, Msg, _} when is_binary(Msg), Result),
    {fail, _, Msg, _} = Result,
    ?assertNotEqual(nomatch, binary:match(Msg, <<"invalid argument">>)).

decode_error_badarith_test() ->
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testBadArith, #{}, nil
    ),
    ?assertMatch({fail, testBadArith, Msg, _} when is_binary(Msg), Result),
    {fail, _, Msg, _} = Result,
    ?assertNotEqual(nomatch, binary:match(Msg, <<"bad arithmetic">>)).

decode_error_noproc_test() ->
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testNoproc, #{}, nil
    ),
    ?assertMatch({fail, testNoproc, Msg, _} when is_binary(Msg), Result),
    {fail, _, Msg, _} = Result,
    ?assertNotEqual(nomatch, binary:match(Msg, <<"the target process no longer exists">>)).

decode_error_timeout_test() ->
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_run_helper, testTimeout, #{}, nil
    ),
    ?assertMatch({fail, testTimeout, Msg, _} when is_binary(Msg), Result),
    {fail, _, Msg, _} = Result,
    ?assertNotEqual(nomatch, binary:match(Msg, <<"the operation timed out">>)).

%%% ============================================================================
%%% execute_tests/5 and run_timed/4 against the bt@tc_stub / bt@empty_stub
%%% modules — the one path `TestCase runAll` / `run:` take (class dispatch
%%% answers `test_spawn`, then `spawn_test_execution/6` calls `execute_tests/5`).
%%%
%%% bt@tc_stub and bt@empty_stub are bare modules, not registered classes, so
%%% class_test_plan/1 finds no tests for them (BT-3786: tests come from the
%%% class hierarchy, never from module exports). A named method still runs.
%%% Discovery against registered classes, inherited tests included, is
%%% covered by bif_fallback_bif_path_test_/0 below and by
%%% beamtalk_test_runner_tests:inherited_tests_test_/0.
%%% ============================================================================

%% `TestCase runAll` / `run:` on a class, as class dispatch runs them.
exec(Selector, Args, ClassName) ->
    {_Tests, FlatMethods, Module} = beamtalk_test_case:class_test_plan(ClassName),
    beamtalk_test_case:execute_tests(Selector, Args, ClassName, Module, FlatMethods).

%% Run named methods of a (possibly unregistered) class and structure them,
%% as `beamtalk_test_runner` does.
run_structured(ClassName, Methods) ->
    {_Tests, FlatMethods, Module} = beamtalk_test_case:class_test_plan(ClassName),
    {Timed, Duration} = beamtalk_test_case:run_timed(ClassName, Module, FlatMethods, Methods),
    beamtalk_test_case:structure_timed_results(ClassName, Timed, Duration).

run_all_unregistered_class_has_no_tests_test() ->
    %% TcStub's module exports testStubPass/testStubFail, but exports are not
    %% a test source: the class is not registered, so there are no tests.
    ?assertEqual(<<"No test methods found in TcStub">>, exec(runAll, [], 'TcStub')).

run_all_no_test_methods_test() ->
    Result = exec(runAll, [], 'EmptyStub'),
    ?assert(is_binary(Result)),
    ?assertNotEqual(nomatch, binary:match(Result, <<"No test methods">>)).

run_unknown_method_names_it_test() ->
    %% `run:` on a selector the class does not define answers a message
    %% rather than running a missing method.
    ?assertEqual(
        <<"Method 'testNope' not found in TcStub">>,
        exec('run:', [testNope], 'TcStub')
    ).

run_timed_no_methods_structures_to_empty_test() ->
    Result = run_structured('EmptyStub', []),
    ?assertEqual('EmptyStub', maps:get(class, Result)),
    ?assertEqual(0, maps:get(total, Result)),
    ?assertEqual(0, maps:get(passed, Result)),
    ?assertEqual([], maps:get(tests, Result)).

run_timed_pass_test() ->
    Result = run_structured('TcStub', [testStubPass]),
    ?assertEqual('TcStub', maps:get(class, Result)),
    ?assertEqual(1, maps:get(total, Result)),
    ?assertEqual(1, maps:get(passed, Result)),
    ?assertEqual(0, maps:get(failed, Result)),
    ?assertMatch([#{name := testStubPass, status := pass, duration := _}], maps:get(tests, Result)).

run_timed_fail_test() ->
    Result = run_structured('TcStub', [testStubFail]),
    ?assertEqual(1, maps:get(total, Result)),
    ?assertEqual(0, maps:get(passed, Result)),
    ?assertEqual(1, maps:get(failed, Result)).

%%% ============================================================================
%%% Regression coverage: BIF-fallback path against a REAL Beamtalk-compiled
%%% TestCase subclass — 'bt@bif_fallback_test_case', compiled by
%%% compile_fixtures.escript from
%%% runtime/apps/beamtalk_runtime/test_fixtures/bif_fallback_test_case.bt —
%%% NOT a hand-written .erl stub like bt@tc_stub.erl above.
%%%
%%% A hand-written .erl module gets module_info/0,1 auto-injected by the
%%% ordinary erlc pipeline, so the bt@tc_stub tests above never exercised
%%% the original bug: a module compiled from Core Erlang (from_core) skips
%%% the v3_core pass that injects module_info/0,1, so before BT-4067 (when
%%% codegen started emitting them itself) a genuinely compiled bt@ module
%%% had no module_info/1, and Module:module_info(exports) raised an uncaught
%%% undef for one. Since BT-3786 the BIF-fallback path reads no module
%%% exports at all: tests and lifecycle methods come from
%%% beamtalk_test_case:class_test_plan/1, i.e. the class hierarchy.
%%%
%%% BifFallbackTestCase's testPasses/testFails inherit assert:equals: from
%%% the real test_case.bt hierarchy, so the class registry must actually be
%%% booted first — boot_real_stdlib/1 (shared with beamtalk_workspace's
%%% integration tests, see beamtalk_test_support:beamtalk_test_boot) starts
%%% beamtalk_runtime and runs beamtalk_stdlib:init/0 before the assertions
%%% run, the same way a hand-written stub (which needs none of that
%%% machinery) never had to.
%%%
%%% The canary passed to boot_real_stdlib/1 is 'TestCase' itself; once that
%%% returns, the full ancestor chain (TestCase -> Value -> Object ->
%%% ProtoObject) that assert:equals: needs is registered.  After the canary
%%% wait, setup explicitly loads bt@bif_fallback_test_case so its on_load
%%% (register_class/0) runs while the runtime is fully initialised — if
%%% loading were deferred to resolve_module/1's first code:ensure_loaded
%%% call inside run_all, CI startup timing can leave beamtalk_protocol_registry
%%% in a transient state that causes register_class to return {error,...},
%%% which makes on_load fail and every subsequent dispatch raise undef.
%%% ============================================================================

bif_fallback_setup() ->
    _ = beamtalk_test_boot:boot_real_stdlib('TestCase'),
    %% Force module load now, while the runtime is fully initialised and
    %% TestCase is registered (so register_class/0's superclass lookup
    %% succeeds). Without this, code:ensure_loaded runs lazily inside
    %% resolve_module/1 and races with CI runtime initialisation.
    {module, 'bt@bif_fallback_test_case'} = code:ensure_loaded('bt@bif_fallback_test_case'),
    ok.

bif_fallback_bif_path_test_() ->
    {setup, fun bif_fallback_setup/0, fun(_) -> ok end, [
        {"runAll discovers + runs both test methods without crashing", fun() ->
            %% class_test_plan/1 finds testPasses + testFails from the
            %% registered class. Pre-BT-3251, this raised an uncaught `undef`.
            Result = exec(runAll, [], 'BifFallbackTestCase'),
            ?assert(is_binary(Result)),
            %% Use ?assertEqual on mismatch so EUnit shows the full binary on failure.
            case binary:match(Result, <<"2 tests, 1 passed, 1 failed">>) of
                nomatch -> ?assertEqual(<<"2 tests, 1 passed, 1 failed">>, Result);
                _ -> ok
            end
        end},
        {"run: passes a genuinely passing test", fun() ->
            Result = exec('run:', [testPasses], 'BifFallbackTestCase'),
            ?assert(is_binary(Result)),
            case binary:match(Result, <<"1 tests, 1 passed">>) of
                nomatch -> ?assertEqual(<<"1 tests, 1 passed">>, Result);
                _ -> ok
            end
        end},
        {"run: fails a genuinely failing test", fun() ->
            Result = exec('run:', [testFails], 'BifFallbackTestCase'),
            ?assert(is_binary(Result)),
            ?assertNotEqual(nomatch, binary:match(Result, <<"1 tests, 0 passed, 1 failed">>))
        end},
        {"structured results report the same pass/fail split", fun() ->
            %% Exercises check_lifecycle_methods/2 and
            %% check_suite_lifecycle_methods/2 too (the fixture has
            %% setUp/tearDown and setUpOnce/tearDownOnce), not just
            %% test discovery.
            {Tests, _Flat, _Mod} = beamtalk_test_case:class_test_plan('BifFallbackTestCase'),
            Result = run_structured('BifFallbackTestCase', Tests),
            ?assert(is_map(Result)),
            ?assertEqual('BifFallbackTestCase', maps:get(class, Result)),
            ?assertEqual(2, maps:get(total, Result)),
            ?assertEqual(1, maps:get(passed, Result)),
            ?assertEqual(1, maps:get(failed, Result))
        end}
    ]}.

%%% ============================================================================
%%% extract_error_kind/1 clauses via should_raise/2
%%%
%%% extract_error_kind/1 is private but reachable via the public should_raise/2
%%% API: Block raises an exception; should_raise calls extract_error_kind on the
%%% exception value to get the kind to compare against ExpectedKind.
%%%
%%% Covers lines 652, 655, 657, 660, 669 of beamtalk_test_case.erl.
%%% ============================================================================

%% Line 657: #beamtalk_error{kind = Kind} direct record match
should_raise_matches_beamtalk_error_record_test() ->
    Block = fun() ->
        error(#beamtalk_error{kind = my_kind, class = 'TestCase', message = <<"m">>})
    end,
    ?assertEqual(nil, beamtalk_test_case:should_raise(Block, my_kind)).

%% Line 660: #{class := 'Exception', error := #beamtalk_error{}} map match
should_raise_matches_exception_map_test() ->
    Block = fun() ->
        error(#{
            class => 'Exception',
            '$beamtalk_class' => 'Exception',
            error => #beamtalk_error{kind = my_kind, class = 'TestCase', message = <<"m">>}
        })
    end,
    ?assertEqual(nil, beamtalk_test_case:should_raise(Block, my_kind)).

%% Line 655: {error, Map} when is_map(Map) → recursive → hits $beamtalk_class clause
should_raise_matches_error_map_wrapped_test() ->
    Block = fun() ->
        error(
            {error, #{
                '$beamtalk_class' => 'RuntimeError',
                error => #beamtalk_error{kind = my_kind, class = 'TestCase', message = <<"m">>}
            }}
        )
    end,
    ?assertEqual(nil, beamtalk_test_case:should_raise(Block, my_kind)).

%% Line 669: unknown error shape → catch-all returns atom 'error'
should_raise_unknown_error_shape_test() ->
    Block = fun() -> error({some_weird_tuple, not_recognized}) end,
    ?assertEqual(nil, beamtalk_test_case:should_raise(Block, error)).

%%% ============================================================================
%%% format_stacktrace/1 edge cases
%%%
%%% format_stacktrace/1 is exported under -ifdef(TEST).
%%% Covers lines 440, 537–538, 556, 573 of beamtalk_test_case.erl.
%%% ============================================================================

%% Lines 537–538: anonymous fun name stripping ('-fun_name/N-fun-M-' → 'fun_name')
format_stacktrace_anon_fun_name_test() ->
    Frame = {'bt@my_class', '-my_fun/0-fun-0-', 0, [{file, "my_class.erl"}, {line, 42}]},
    Result = beamtalk_test_case:format_stacktrace([Frame]),
    ?assertNotEqual(nomatch, binary:match(Result, <<"my_fun">>)).

%% Line 556: malformed frame (not a 4-tuple) filtered out → <<>>
format_stacktrace_malformed_frame_test() ->
    Result = beamtalk_test_case:format_stacktrace([bad_frame]),
    ?assertEqual(<<>>, Result).

%% Line 573: >3 bt@ frames → select_frames returns [first, second, last]
format_stacktrace_more_than_3_frames_test() ->
    Frames = [
        {'bt@a', f, 0, [{file, "a.erl"}, {line, 1}]},
        {'bt@b', f, 0, [{file, "b.erl"}, {line, 2}]},
        {'bt@c', f, 0, [{file, "c.erl"}, {line, 3}]},
        {'bt@d', f, 0, [{file, "d.erl"}, {line, 4}]}
    ],
    Result = beamtalk_test_case:format_stacktrace(Frames),
    ?assert(is_binary(Result)),
    ?assertNotEqual(<<>>, Result).

%%% ============================================================================
%%% setUp failure paths in run_test_method/5 outer catch block
%%%
%%% The outer try in run_test_method/5 wraps Module:new() and the setUp
%%% dispatch. Exceptions from setUp bypass the inner catch and land in the
%%% outer catch clauses at lines 850–871 of beamtalk_test_case.erl.
%%% ============================================================================

%% Line 853: setUp throws {bunit_skip, Reason} → {skip, MethodName, Reason}
setup_throws_bunit_skip_test() ->
    FlatMethods = #{setUp => {'FakeTest', {}}, testPass => {'FakeTest', {}}},
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_setup_skip_helper, testPass, FlatMethods, nil
    ),
    ?assertEqual({skip, testPass, <<"skipping in setUp">>}, Result).

%% Lines 868–871: setUp raises generic Erlang error → {fail, MethodName, "setUp failed: ..."}
setup_raises_generic_error_test() ->
    FlatMethods = #{setUp => {'FakeTest', {}}, testPass => {'FakeTest', {}}},
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_setup_fail_helper, testPass, FlatMethods, nil
    ),
    ?assertMatch({fail, testPass, Msg} when is_binary(Msg), Result),
    {fail, _, Msg} = Result,
    ?assertNotEqual(nomatch, binary:match(Msg, <<"setUp failed">>)).

%%% ============================================================================
%%% run_test_method/5 setUp outer catch — raw beamtalk_error and undef paths
%%% (lines 854-863 of beamtalk_test_case.erl)
%%%
%%% Lines 854-856: setUp raises a raw #beamtalk_error{} record (not wrapped).
%%% Lines 857-863: setUp triggers error:undef (undefined function call).
%%% ============================================================================

%% Lines 854-856: error:#beamtalk_error{} from setUp → {fail, MethodName, "setUp failed: ..."}
setup_raises_beamtalk_error_test() ->
    FlatMethods = #{setUp => {'FakeTest', {}}, testPass => {'FakeTest', {}}},
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_setup_beamtalk_error_helper, testPass, FlatMethods, nil
    ),
    ?assertMatch({fail, testPass, Msg} when is_binary(Msg), Result),
    {fail, _, Msg} = Result,
    ?assertNotEqual(nomatch, binary:match(Msg, <<"setUp failed">>)).

%% Lines 857-863: error:undef from setUp → ensure_wrapped → {fail, MethodName, "setUp failed: ..."}
setup_raises_undef_test() ->
    FlatMethods = #{setUp => {'FakeTest', {}}, testPass => {'FakeTest', {}}},
    Result = beamtalk_test_case:run_test_method(
        'FakeTest', tc_setup_undef_helper, testPass, FlatMethods, nil
    ),
    ?assertMatch({fail, testPass, Msg} when is_binary(Msg), Result),
    {fail, _, Msg} = Result,
    ?assertNotEqual(nomatch, binary:match(Msg, <<"setUp failed">>)).

%%% ============================================================================
%%% skipTest/1 — atom and non-binary/non-atom paths (lines 1143-1146)
%%%
%%% skipTest/1 is the FFI shim for the Beamtalk `skip:` message; the binary
%%% clause (line 1140) is the normal path. The atom (line 1143) and catch-all
%%% (line 1145) clauses coerce other types to binary before raising.
%%% ============================================================================

%% Line 1143-1144: skipTest(Reason) when is_atom(Reason) → atom_to_binary → raise bunit_skip
skip_test_ffi_with_atom_test() ->
    ?assertError(
        #{
            '$beamtalk_class' := _,
            error := #beamtalk_error{
                kind = bunit_skip, message = {beamtalk_string, <<"unix_only">>}
            }
        },
        beamtalk_test_case:skipTest(unix_only)
    ).

%% BT-5806: `self skip: "later"` passes a tagged String. The reason is its
%% text, not its printString, so it carries no quotes.
skip_test_ffi_with_string_test() ->
    ?assertError(
        #{
            '$beamtalk_class' := _,
            error := #beamtalk_error{
                kind = bunit_skip, message = {beamtalk_string, <<"later">>}
            }
        },
        beamtalk_test_case:skipTest({beamtalk_string, <<"later">>})
    ).

%% BT-5837: bytes that are not valid UTF-8, as a bare binary (a Binary) or as
%% a String built unchecked, give their printString (hex) as the reason, so
%% the `test` op can still JSON-encode it.
skip_test_ffi_with_non_utf8_binary_test() ->
    ?assertBtErrorWith(
        bunit_skip,
        'TestCase',
        _,
        fun assert_hex_reason/1,
        beamtalk_test_case:skipTest(<<255, 254>>)
    ).

skip_test_ffi_with_non_utf8_string_test() ->
    ?assertBtErrorWith(
        bunit_skip,
        'TestCase',
        _,
        fun assert_hex_reason/1,
        beamtalk_test_case:skipTest({beamtalk_string, <<255, 254>>})
    ).

fail_with_non_utf8_binary_test() ->
    ?assertBtErrorWith(
        assertion_failed,
        'TestCase',
        'fail:',
        fun assert_hex_reason/1,
        beamtalk_test_case:fail(<<255, 254>>)
    ).

skip_with_non_utf8_binary_test() ->
    ?assertThrow({bunit_skip, <<"<<FF FE>>">>}, beamtalk_test_case:skip(<<255, 254>>)).

%% A valid UTF-8 bare binary is still its own text.
skip_with_utf8_binary_test() ->
    ?assertThrow({bunit_skip, <<"later">>}, beamtalk_test_case:skip(<<"later">>)).

assert_hex_reason(#beamtalk_error{message = {beamtalk_string, Msg}}) ->
    ?assertEqual(<<"<<FF FE>>">>, Msg),
    ?assert(is_binary(iolist_to_binary(json:encode(#{<<"reason">> => Msg})))).

%% BT-5806: the Erlang-side `skip/1` takes a tagged String the same way.
skip_with_string_test() ->
    ?assertThrow(
        {bunit_skip, <<"later">>},
        beamtalk_test_case:skip({beamtalk_string, <<"later">>})
    ).

%% Line 1145-1146: skipTest(Reason) catch-all → print_string → raise bunit_skip
skip_test_ffi_with_integer_test() ->
    ?assertError(
        #{'$beamtalk_class' := _, error := #beamtalk_error{kind = bunit_skip, message = _}},
        beamtalk_test_case:skipTest(42)
    ).

%%% ============================================================================
%%% suiteFixture/1 — non-map clause (lines 1155-1156)
%%%
%%% suiteFixture/1 returns nil when Self is not a map. The map clause returns
%%% maps:get(suiteFixture, Self, nil); the non-map clause always returns nil.
%%% ============================================================================

%% Line 1155-1156: suiteFixture(_Self) when not a map → nil
suite_fixture_non_map_test() ->
    ?assertEqual(nil, beamtalk_test_case:suiteFixture(not_a_map)).

suite_fixture_atom_test() ->
    ?assertEqual(nil, beamtalk_test_case:suiteFixture(some_atom)).

suite_fixture_integer_test() ->
    ?assertEqual(nil, beamtalk_test_case:suiteFixture(42)).

%%% ============================================================================
%%% BT-6080: per-test timeout (resolver and message; the kill path is in BUnit)
%%% ============================================================================

resolve_timeout_default_test() ->
    Default = beamtalk_test_case:resolve_timeout(#{}, testA),
    ?assert(is_integer(Default) andalso Default > 0),
    ?assertEqual(Default, beamtalk_test_case:resolve_timeout(not_a_map, testA)).

resolve_timeout_raise_is_honoured_for_that_selector_only_test() ->
    Default = beamtalk_test_case:resolve_timeout(#{}, testA),
    Raised = Default * 2,
    ?assertEqual(Raised, beamtalk_test_case:resolve_timeout(#{testA => Raised}, testA)),
    ?assertEqual(Default, beamtalk_test_case:resolve_timeout(#{testA => Raised}, testB)).

resolve_timeout_ignores_non_positive_values_test() ->
    Default = beamtalk_test_case:resolve_timeout(#{}, testA),
    ?assertEqual(Default, beamtalk_test_case:resolve_timeout(#{testA => 0}, testA)),
    ?assertEqual(Default, beamtalk_test_case:resolve_timeout(#{testA => -5}, testA)),
    ?assertEqual(Default, beamtalk_test_case:resolve_timeout(#{testA => <<"1">>}, testA)).

resolve_timeout_clamps_to_the_largest_receive_after_value_test() ->
    ?assertEqual(
        16#FFFFFFFF, beamtalk_test_case:resolve_timeout(#{testA => 5000000000}, testA)
    ).

%% BT-6452: `propertyCases` and `propertyCaseLimits` use the lookup of `testTimeouts`.
resolve_class_setting_is_the_one_per_selector_lookup_test() ->
    Max = 16#FFFFFFFF,
    ?assertEqual(100, beamtalk_test_case:resolve_class_setting(#{}, testA, 100, Max)),
    ?assertEqual(100, beamtalk_test_case:resolve_class_setting(nil, testA, 100, Max)),
    ?assertEqual(300, beamtalk_test_case:resolve_class_setting(#{testA => 300}, testA, 100, Max)),
    ?assertEqual(100, beamtalk_test_case:resolve_class_setting(#{testA => 300}, testB, 100, Max)),
    ?assertEqual(100, beamtalk_test_case:resolve_class_setting(#{testA => 0}, testA, 100, Max)),
    ?assertEqual(7, beamtalk_test_case:resolve_class_setting(#{testA => 90}, testA, 100, 7)),
    ?assertEqual(
        beamtalk_test_case:resolve_timeout(#{testA => 5}, testA),
        beamtalk_test_case:resolve_class_setting(#{testA => 5}, testA, 30000, Max)
    ).

timeout_message_names_class_selector_and_limit_test() ->
    Msg = beamtalk_test_case:timeout_message('FooTest', testBar, 1234),
    ?assertNotEqual(nomatch, binary:match(Msg, <<"FooTest">>)),
    ?assertNotEqual(nomatch, binary:match(Msg, <<"testBar">>)),
    ?assertNotEqual(nomatch, binary:match(Msg, <<"1234 ms">>)).

%%% ============================================================================
%%% BT-6080: per-test times for the slowest-test summary
%%% ============================================================================

run_test_method_timed_returns_result_and_milliseconds_test() ->
    {Result, Ms} = beamtalk_test_case:run_test_method_timed(
        'FakeTest', tc_run_helper, testPass, #{}, nil
    ),
    ?assertEqual({pass, testPass}, Result),
    ?assert(is_integer(Ms) andalso Ms >= 0).

structure_timed_results_adds_a_duration_in_seconds_to_each_test_test() ->
    Structured = beamtalk_test_case:structure_timed_results(
        'FakeTest', [{{pass, testA}, 1500}, {{fail, testB, <<"boom">>}, 20}], 2.0
    ),
    ?assertMatch(
        #{
            total := 2,
            passed := 1,
            failed := 1,
            tests := [
                #{name := testA, status := pass, duration := 1.5},
                #{name := testB, status := fail, error := <<"boom">>, duration := 0.02}
            ]
        },
        Structured
    ).

%%% ============================================================================
%%% BT-7290: an error in tearDown or tearDownOnce is logged, and changes no result
%%% ============================================================================

a_failing_teardown_is_logged_test_() ->
    {setup, fun() -> beamtalk_test_boot:boot_real_stdlib('TestCase') end, fun(_) -> ok end, [
        {atom_to_list(Selector), fun() ->
            FlatMethods = #{testPass => {'FakeTest', {}}, Selector => {'FakeTest', {}}},
            beamtalk_test_log:with_capture(fun() ->
                Result = beamtalk_test_case:execute_tests(
                    runAll, [], 'FakeTest', tc_teardown_fail_helper, FlatMethods
                ),
                ?assertNotEqual(nomatch, binary:match(Result, <<"1 passed">>)),
                {ok, #{level := warning, msg := {Format, Args}, meta := Meta}} =
                    beamtalk_test_log:await(
                        fun(#{meta := M}) -> maps:get(error, M, none) =:= {failed_in, Selector} end,
                        1000
                    ),
                ?assertMatch(#{error_class := error, stacktrace := [_ | _]}, Meta),
                Text = io_lib:format(Format, Args),
                ?assertNotEqual(nomatch, string:find(Text, ">>" ++ atom_to_list(Selector)))
            end)
        end}
     || Selector <- [tearDown, tearDownOnce]
    ]}.

%% `beamtalk test` looks for tests in no `fixtures` folder of the project's `test` folder.
is_sample_file_test_() ->
    {ok, Cwd} = file:get_cwd(),
    Here = unicode:characters_to_binary(Cwd),
    [
        ?_assertEqual(Sample, beamtalk_test_case:is_sample_file(File))
     || {Sample, File} <- [
            {true, <<"test/fixtures/a.bt">>},
            {true, <<"test/deep/fixtures/more/a.bt">>},
            {true, <<"test/fixtures/test/a.bt">>},
            {true, <<Here/binary, "/test/fixtures/a.bt">>},
            {false, <<Here/binary, "/test/a.bt">>},
            {false, <<"test/a.bt">>},
            {false, <<"src/fixtures/a.bt">>},
            {false, <<"test/fixtures.bt">>}
        ]
    ].

%% A project can itself be a sample of another one.
is_sample_file_in_project_among_fixtures_test() ->
    {ok, Before} = file:get_cwd(),
    Tmp = beamtalk_test_fs:tmp_dir("bt7374"),
    Root = filename:join([Tmp, "test", "fixtures", "mine"]),
    ok = filelib:ensure_path(Root),
    ok = file:set_cwd(Root),
    try
        {ok, Cwd} = file:get_cwd(),
        Here = unicode:characters_to_binary(Cwd),
        ?assertNot(beamtalk_test_case:is_sample_file(<<Here/binary, "/src/a.bt">>)),
        ?assertNot(beamtalk_test_case:is_sample_file(<<Here/binary, "/test/a.bt">>)),
        ?assert(beamtalk_test_case:is_sample_file(<<Here/binary, "/test/fixtures/a.bt">>))
    after
        ok = file:set_cwd(Before),
        beamtalk_test_fs:rm_rf(Tmp)
    end.
