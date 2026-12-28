%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Object System Context

-module(beamtalk_test_runner_tests).

-moduledoc """
EUnit tests for beamtalk_test_runner module.

Covers path_suffix_match/2 which is the core logic for the `file`
parameter of the `test` MCP tool.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%% ============================================================================
%%% path_suffix_match/2 tests
%%% ============================================================================

path_suffix_exact_match_test() ->
    ?assert(
        beamtalk_test_runner:path_suffix_match(
            <<"/absolute/path/test/foo_test.bt">>,
            <<"/absolute/path/test/foo_test.bt">>
        )
    ).

path_suffix_relative_suffix_test() ->
    ?assert(
        beamtalk_test_runner:path_suffix_match(
            <<"/absolute/path/test/foo_test.bt">>,
            <<"test/foo_test.bt">>
        )
    ).

path_suffix_filename_only_test() ->
    ?assert(
        beamtalk_test_runner:path_suffix_match(
            <<"/absolute/path/test/foo_test.bt">>,
            <<"foo_test.bt">>
        )
    ).

path_suffix_no_match_test() ->
    ?assertNot(
        beamtalk_test_runner:path_suffix_match(
            <<"/absolute/path/test/foo_test.bt">>,
            <<"bar_test.bt">>
        )
    ).

path_suffix_partial_component_no_match_test() ->
    %% "oo_test.bt" must NOT match — it is not a path-boundary-aligned suffix.
    ?assertNot(
        beamtalk_test_runner:path_suffix_match(
            <<"/absolute/path/test/foo_test.bt">>,
            <<"oo_test.bt">>
        )
    ).

path_suffix_longer_than_stored_no_match_test() ->
    ?assertNot(
        beamtalk_test_runner:path_suffix_match(
            <<"test/foo.bt">>,
            <<"absolute/path/test/foo.bt">>
        )
    ).

path_suffix_empty_stored_test() ->
    ?assertNot(
        beamtalk_test_runner:path_suffix_match(
            <<"">>,
            <<"foo.bt">>
        )
    ).

path_suffix_both_empty_test() ->
    ?assert(
        beamtalk_test_runner:path_suffix_match(
            <<"">>,
            <<"">>
        )
    ).

path_suffix_windows_backslash_stored_test() ->
    %% Stored path uses Windows-style backslashes (from std::fs::canonicalize);
    %% suffix uses forward slashes as passed by the MCP caller.
    ?assert(
        beamtalk_test_runner:path_suffix_match(
            <<"C:\\Users\\project\\test\\foo_test.bt">>,
            <<"test/foo_test.bt">>
        )
    ).

path_suffix_windows_exact_match_test() ->
    %% Both stored and suffix use Windows-style backslashes.
    ?assert(
        beamtalk_test_runner:path_suffix_match(
            <<"C:\\Users\\project\\test\\foo_test.bt">>,
            <<"C:\\Users\\project\\test\\foo_test.bt">>
        )
    ).

path_suffix_windows_boundary_no_partial_match_test() ->
    %% "oo_test.bt" must NOT match even against a Windows path.
    ?assertNot(
        beamtalk_test_runner:path_suffix_match(
            <<"C:\\Users\\project\\test\\foo_test.bt">>,
            <<"oo_test.bt">>
        )
    ).

%%% ============================================================================
%%% result_print_string/1 tests
%%% ============================================================================

print_string_all_pass_test() ->
    Result = make_result(2, 2, 0, 0, 1.5, [
        #{name => testA, class => 'MyTest', status => pass},
        #{name => testB, class => 'MyTest', status => pass}
    ]),
    Str = beamtalk_test_runner:result_print_string(Result),
    %% No failure details, just the summary line
    ?assertEqual(<<"TestResult(2 tests, 2 passed (1.5s))">>, Str).

print_string_with_failures_test() ->
    Result = make_result(3, 1, 2, 0, 2.0, [
        #{name => testA, class => 'MyTest', status => pass},
        #{
            name => testB,
            class => 'MyTest',
            status => fail,
            error => <<"Expected 4, got 6 (my_test.bt:42)">>
        },
        #{
            name => testC,
            class => 'OtherTest',
            status => fail,
            error => <<"Assertion failed (other_test.bt:10)">>
        }
    ]),
    Str = beamtalk_test_runner:result_print_string(Result),
    %% Should contain failure details before the summary
    ?assertNotEqual(nomatch, binary:match(Str, <<"MyTest>>testB">>)),
    ?assertNotEqual(nomatch, binary:match(Str, <<"Expected 4, got 6">>)),
    ?assertNotEqual(nomatch, binary:match(Str, <<"OtherTest>>testC">>)),
    %% Summary at the end
    ?assertNotEqual(nomatch, binary:match(Str, <<"TestResult(3 tests, 1 passed, 2 failed">>)).

print_string_failure_without_class_test() ->
    %% Legacy entries without class key should still format correctly
    Result = make_result(1, 0, 1, 0, 0.5, [
        #{name => testX, status => fail, error => <<"boom">>}
    ]),
    Str = beamtalk_test_runner:result_print_string(Result),
    ?assertNotEqual(nomatch, binary:match(Str, <<"unknown>>testX">>)),
    ?assertNotEqual(nomatch, binary:match(Str, <<"boom">>)).

%%% ============================================================================
%%% run_class/1 and run_method/2 input validation tests
%%% ============================================================================

run_class_rejects_atom_test() ->
    ?assertBtError(type_error, 'TestRunner', 'run:', beamtalk_test_runner:run(not_a_tuple)).

run_class_rejects_integer_test() ->
    ?assertBtError(type_error, 'TestRunner', beamtalk_test_runner:run(42)).

run_class_rejects_list_test() ->
    ?assertBtError(type_error, 'TestRunner', beamtalk_test_runner:run([1, 2, 3])).

run_class_rejects_malformed_tuple_test() ->
    %% Tuple with non-atom element 2 — should raise type_error, not badarg
    ?assertBtError(
        type_error,
        'TestRunner',
        beamtalk_test_runner:run({beamtalk_object, 12345, mod, self()})
    ).

run_class_rejects_tuple_without_class_suffix_test() ->
    %% Tuple with atom element 2 but no " class" suffix
    ?assertBtError(
        type_error,
        'TestRunner',
        beamtalk_test_runner:run({beamtalk_object, 'NotAClass', mod, self()})
    ).

run_method_rejects_non_tuple_test() ->
    ?assertBtError(
        type_error,
        'TestRunner',
        'run:method:',
        beamtalk_test_runner:run(not_a_tuple, testFoo)
    ).

run_method_rejects_list_test() ->
    ?assertBtError(type_error, 'TestRunner', beamtalk_test_runner:run([1, 2, 3], testFoo)).

run_method_rejects_non_atom_test_name_test() ->
    %% Valid class tuple but non-atom TestName — should blame TestName, not ClassRef
    ?assertBtError(
        type_error,
        'TestRunner',
        'run:method:',
        beamtalk_test_runner:run(
            {?BT_CLASS_OBJECT_TAG, 'Test'}, <<"not_an_atom">>
        )
    ).

%%% ============================================================================
%%% TestResult accessor tests
%%% ============================================================================

result_passed_test() ->
    Result = make_result(3, 2, 1, 0, 1.0, []),
    ?assertEqual(2, beamtalk_test_runner:passed(Result)).

result_failed_test() ->
    Result = make_result(3, 2, 1, 0, 1.0, []),
    ?assertEqual(1, beamtalk_test_runner:failed(Result)).

result_skipped_test() ->
    Result = make_result(4, 2, 1, 1, 1.0, []),
    ?assertEqual(1, beamtalk_test_runner:skipped(Result)).

result_total_test() ->
    Result = make_result(4, 2, 1, 1, 1.0, []),
    ?assertEqual(4, beamtalk_test_runner:total(Result)).

result_duration_test() ->
    Result = make_result(1, 1, 0, 0, 3.14, []),
    ?assertEqual(3.14, beamtalk_test_runner:duration(Result)).

result_failures_empty_test() ->
    Result = make_result(2, 2, 0, 0, 1.0, [
        #{name => testA, class => 'T', status => pass},
        #{name => testB, class => 'T', status => pass}
    ]),
    ?assertEqual([], beamtalk_test_runner:failures(Result)).

result_failures_skipped_not_included_test() ->
    Result = make_result(2, 1, 0, 1, 1.0, [
        #{name => testA, class => 'T', status => pass},
        #{name => testB, class => 'T', status => skip, reason => <<"unix only">>}
    ]),
    ?assertEqual([], beamtalk_test_runner:failures(Result)).

result_failures_returns_failing_tests_test() ->
    Result = make_result(3, 1, 2, 0, 1.0, [
        #{name => testA, class => 'T', status => pass},
        #{name => testB, class => 'T', status => fail, error => <<"boom">>},
        #{name => testC, class => 'T', status => fail, error => <<"crash">>}
    ]),
    Failures = beamtalk_test_runner:failures(Result),
    ?assertEqual(2, length(Failures)),
    Names = [maps:get(name, F) || F <- Failures],
    ?assertEqual([testB, testC], Names).

result_has_passed_all_pass_test() ->
    Result = make_result(2, 2, 0, 0, 1.0, []),
    ?assert(beamtalk_test_runner:hasPassed(Result)).

result_has_passed_with_failures_test() ->
    Result = make_result(2, 1, 1, 0, 1.0, []),
    ?assertNot(beamtalk_test_runner:hasPassed(Result)).

result_has_passed_zero_tests_test() ->
    Result = make_result(0, 0, 0, 0, 0.0, []),
    ?assert(beamtalk_test_runner:hasPassed(Result)).

%%% ============================================================================
%%% result_summary/1 branch tests
%%% ============================================================================

result_summary_all_pass_test() ->
    Result = make_result(3, 3, 0, 0, 1.5, []),
    ?assertEqual(<<"3 tests, 3 passed (1.5s)">>, beamtalk_test_runner:result_summary(Result)).

result_summary_only_skipped_test() ->
    %% {0, S} branch — skipped but no failures
    Result = make_result(3, 2, 0, 1, 1.0, []),
    Summary = beamtalk_test_runner:result_summary(Result),
    ?assertNotEqual(nomatch, binary:match(Summary, <<"3 tests">>)),
    ?assertNotEqual(nomatch, binary:match(Summary, <<"2 passed">>)),
    ?assertNotEqual(nomatch, binary:match(Summary, <<"1 skipped">>)).

result_summary_only_failed_test() ->
    %% {F, 0} branch — failures but no skipped
    Result = make_result(3, 2, 1, 0, 1.0, []),
    Summary = beamtalk_test_runner:result_summary(Result),
    ?assertNotEqual(nomatch, binary:match(Summary, <<"3 tests">>)),
    ?assertNotEqual(nomatch, binary:match(Summary, <<"2 passed">>)),
    ?assertNotEqual(nomatch, binary:match(Summary, <<"1 failed">>)).

result_summary_failed_and_skipped_test() ->
    %% {F, S} branch — both failures and skipped
    Result = make_result(5, 2, 2, 1, 2.0, []),
    Summary = beamtalk_test_runner:result_summary(Result),
    ?assertNotEqual(nomatch, binary:match(Summary, <<"5 tests">>)),
    ?assertNotEqual(nomatch, binary:match(Summary, <<"2 passed">>)),
    ?assertNotEqual(nomatch, binary:match(Summary, <<"1 skipped">>)),
    ?assertNotEqual(nomatch, binary:match(Summary, <<"2 failed">>)).

%%% ============================================================================
%%% result_to_json/1 tests
%%% ============================================================================

result_to_json_all_pass_test() ->
    Result = make_result(2, 2, 0, 0, 1.0, [
        #{name => testA, class => 'MyTest', status => pass},
        #{name => testB, class => 'MyTest', status => pass}
    ]),
    Json = beamtalk_test_runner:result_to_json(Result),
    ?assert(is_binary(Json)),
    Decoded = json:decode(Json),
    ?assertEqual(2, maps:get(<<"total">>, Decoded)),
    ?assertEqual(2, maps:get(<<"passed">>, Decoded)),
    ?assertEqual(0, maps:get(<<"failed">>, Decoded)),
    Tests = maps:get(<<"tests">>, Decoded),
    ?assertEqual(2, length(Tests)).

result_to_json_with_failure_test() ->
    Result = make_result(1, 0, 1, 0, 0.5, [
        #{name => testBad, class => 'T', status => fail, error => <<"expected 1 got 2">>}
    ]),
    Json = beamtalk_test_runner:result_to_json(Result),
    Decoded = json:decode(Json),
    ?assertEqual(1, maps:get(<<"failed">>, Decoded)),
    [Test] = maps:get(<<"tests">>, Decoded),
    ?assertEqual(<<"testBad">>, maps:get(<<"name">>, Test)),
    ?assertEqual(<<"fail">>, maps:get(<<"status">>, Test)),
    ?assertEqual(<<"expected 1 got 2">>, maps:get(<<"error">>, Test)).

result_to_json_carries_each_tests_duration_when_known_test() ->
    %% BT-6080: the slowest-test summary reads `duration` (seconds) per test,
    %% on passing and failing tests alike; a test without one has no key.
    Result = make_result(3, 1, 1, 1, 1.0, [
        #{name => testA, class => 'T', status => pass, duration => 0.25},
        #{name => testB, class => 'T', status => fail, error => <<"x">>, duration => 1},
        #{name => testC, class => 'T', status => skip, reason => <<"r">>}
    ]),
    [A, B, C] = maps:get(<<"tests">>, json:decode(beamtalk_test_runner:result_to_json(Result))),
    ?assertEqual(0.25, maps:get(<<"duration">>, A)),
    ?assertEqual(1, maps:get(<<"duration">>, B)),
    ?assertNot(maps:is_key(<<"duration">>, C)).

result_to_json_includes_structured_frames_test() ->
    Frame = #{
        class => <<"A">>,
        selector => <<"m1">>,
        class_side => true,
        kind => beamtalk,
        block => true,
        file => nil,
        line => nil,
        repeat => 2,
        structured => #{
            <<"display">> => <<"[] in A class>>m1">>,
            <<"module">> => 'bt@user@A',
            <<"function">> => '-class_m1/0-fun-0-',
            <<"arity">> => 1,
            <<"file">> => null,
            <<"line">> => null,
            <<"hidden">> => false
        }
    },
    Result = make_result(1, 0, 1, 0, 0.5, [
        #{
            name => testBad,
            class => 'T',
            status => fail,
            error => <<"boom">>,
            frames => [Frame]
        }
    ]),
    Decoded = json:decode(beamtalk_test_runner:result_to_json(Result)),
    [Test] = maps:get(<<"tests">>, Decoded),
    [F] = maps:get(<<"frames">>, Test),
    ?assertEqual(
        #{
            <<"class">> => <<"A">>,
            <<"selector">> => <<"m1">>,
            <<"class_side">> => true,
            <<"kind">> => <<"beamtalk">>,
            <<"block">> => true,
            <<"file">> => null,
            <<"line">> => null,
            <<"repeat">> => 2,
            <<"display">> => <<"[] in A class>>m1">>,
            <<"module">> => <<"bt@user@A">>,
            <<"function">> => <<"-class_m1/0-fun-0-">>,
            <<"arity">> => 1,
            <<"hidden">> => false
        },
        F
    ).

result_to_json_no_frames_key_without_frames_test() ->
    Result = make_result(1, 0, 1, 0, 0.5, [
        #{name => testBad, class => 'T', status => fail, error => <<"boom">>}
    ]),
    Decoded = json:decode(beamtalk_test_runner:result_to_json(Result)),
    [Test] = maps:get(<<"tests">>, Decoded),
    ?assertNot(maps:is_key(<<"frames">>, Test)).

result_to_json_skip_has_no_error_key_test() ->
    Result = make_result(1, 0, 0, 1, 0.1, [
        #{name => testSkip, class => 'T', status => skip, reason => <<"unix only">>}
    ]),
    Json = beamtalk_test_runner:result_to_json(Result),
    Decoded = json:decode(Json),
    [Test] = maps:get(<<"tests">>, Decoded),
    ?assertEqual(<<"testSkip">>, maps:get(<<"name">>, Test)),
    ?assertEqual(<<"skip">>, maps:get(<<"status">>, Test)),
    %% skip entries have no error key
    ?assertNot(maps:is_key(<<"error">>, Test)).

result_to_json_non_utf8_error_binary_test() ->
    %% A raw non-UTF-8 error message would otherwise throw {invalid_byte, N}
    %% out of json:encode/1 and take the whole test VM down with it.
    Result = make_result(1, 0, 1, 0, 0.5, [
        #{name => testBad, class => 'T', status => fail, error => <<"boom ", 255, 254, 253>>}
    ]),
    Json = beamtalk_test_runner:result_to_json(Result),
    Decoded = json:decode(Json),
    [Test] = maps:get(<<"tests">>, Decoded),
    ?assertEqual(<<"<<62 6F 6F 6D 20 FF FE FD>>">>, maps:get(<<"error">>, Test)),
    %% Full per-test detail survives — no degraded fallback needed.
    ?assertNot(maps:is_key(<<"encodingError">>, Decoded)).

result_to_json_non_utf8_error_term_test() ->
    %% Non-binary error terms go through print_string/1 first.
    Result = make_result(1, 0, 1, 0, 0.5, [
        #{name => testBad, class => 'T', status => fail, error => {badarg, <<255, 254>>}}
    ]),
    Json = beamtalk_test_runner:result_to_json(Result),
    Decoded = json:decode(Json),
    [Test] = maps:get(<<"tests">>, Decoded),
    ?assertEqual(<<"{#badarg, <<FF FE>>}">>, maps:get(<<"error">>, Test)).

result_to_json_degrades_on_malformed_test_entry_test() ->
    %% serialize_test_result/1 itself raises on an entry missing `name`/`status`
    %% (function_clause). That happens while *building* the document, so it only
    %% degrades if the construction is inside the guard, not just the encode.
    Result = make_result(2, 1, 1, 0, 0.5, [#{unexpected => shape}]),
    Json = beamtalk_test_runner:result_to_json(Result),
    Decoded = json:decode(Json),
    ?assertEqual(2, maps:get(<<"total">>, Decoded)),
    ?assertEqual([], maps:get(<<"tests">>, Decoded)),
    ?assert(is_binary(maps:get(<<"encodingError">>, Decoded))).

result_to_json_degrades_instead_of_crashing_test() ->
    %% Belt and braces: any other value json:encode/1 rejects (here a pid where
    %% a duration belongs) must still produce a parseable counts-only document
    %% rather than throwing out of the escript's boot process.
    Result = make_result(3, 2, 1, 0, self(), [
        #{name => testBad, class => 'T', status => fail, error => <<"boom">>}
    ]),
    Json = beamtalk_test_runner:result_to_json(Result),
    Decoded = json:decode(Json),
    ?assertEqual(3, maps:get(<<"total">>, Decoded)),
    ?assertEqual(2, maps:get(<<"passed">>, Decoded)),
    ?assertEqual(1, maps:get(<<"failed">>, Decoded)),
    ?assertEqual(0, maps:get(<<"duration">>, Decoded)),
    ?assertEqual([], maps:get(<<"tests">>, Decoded)),
    ?assert(is_binary(maps:get(<<"encodingError">>, Decoded))).

%%% ============================================================================
%%% run_all/1 invalid-argument error path
%%% ============================================================================

run_all_negative_integer_test() ->
    ?assertBtError(invalid_argument, 'TestRunner', 'runAll:', beamtalk_test_runner:runAll(-1)).

run_all_atom_argument_test() ->
    ?assertBtError(
        invalid_argument, 'TestRunner', 'runAll:', beamtalk_test_runner:runAll(sequential)
    ).

%%% ============================================================================
%%% ensure_loaded_or_warn/1 tests
%%% ============================================================================

ensure_loaded_or_warn_existing_module_test() ->
    %% erlang module is always loaded — must return ok without warning
    ?assertEqual(ok, beamtalk_test_runner:ensure_loaded_or_warn(erlang)).

ensure_loaded_or_warn_nonexistent_module_test() ->
    %% Should return ok even when loading fails — errors are logged, not raised
    ?assertEqual(ok, beamtalk_test_runner:ensure_loaded_or_warn(nonexistent_module_bt2230)).

%%% ============================================================================
%%% TestResult instance FFI shim tests
%%%
%%% The lowercase shims (passed/1, failed/1, ...) are the selectors dispatched
%%% from compiled Beamtalk for `aResult passed` etc. They delegate to the
%%% result_* accessors. Cover them directly.
%%% ============================================================================

shim_duration_test() ->
    Result = make_result(1, 1, 0, 0, 2.5, []),
    ?assertEqual(2.5, beamtalk_test_runner:duration(Result)).

shim_failures_test() ->
    Result = make_result(2, 1, 1, 0, 1.0, [
        #{name => testA, class => 'T', status => pass},
        #{name => testB, class => 'T', status => fail, error => <<"boom">>}
    ]),
    Failures = beamtalk_test_runner:failures(Result),
    ?assertEqual(1, length(Failures)),
    ?assertEqual(testB, maps:get(name, hd(Failures))).

shim_summary_test() ->
    Result = make_result(3, 3, 0, 0, 1.5, []),
    ?assertEqual(
        {beamtalk_string, <<"3 tests, 3 passed (1.5s)">>}, beamtalk_test_runner:summary(Result)
    ).

shim_print_string_test() ->
    Result = make_result(2, 2, 0, 0, 1.0, [
        #{name => testA, class => 'T', status => pass},
        #{name => testB, class => 'T', status => pass}
    ]),
    ?assertEqual(
        {beamtalk_string, <<"TestResult(2 tests, 2 passed (1.0s))">>},
        beamtalk_test_runner:printString(Result)
    ).

%%% ============================================================================
%%% Non-binary error formatting
%%%
%%% format_single_failure / serialize_test_result both have a branch for an
%%% error term that is not a binary (it is printed via beamtalk_primitive),
%%% plus a fallback for a fail entry that carries no error key at all.
%%% ============================================================================

print_string_non_binary_error_test() ->
    %% error is an atom, not a binary — exercises print_string conversion.
    Result = make_result(1, 0, 1, 0, 0.5, [
        #{name => testX, class => 'T', status => fail, error => some_atom_error}
    ]),
    Str = beamtalk_test_runner:result_print_string(Result),
    ?assertNotEqual(nomatch, binary:match(Str, <<"T>>testX">>)),
    ?assertNotEqual(nomatch, binary:match(Str, <<"some_atom_error">>)).

print_string_fail_without_error_key_test() ->
    %% fail entry with no error key — exercises the fallback format clause.
    Result = make_result(1, 0, 1, 0, 0.5, [
        #{name => testY, class => 'T', status => fail}
    ]),
    Str = beamtalk_test_runner:result_print_string(Result),
    ?assertNotEqual(nomatch, binary:match(Str, <<"T>>testY">>)).

to_json_non_binary_error_test() ->
    Result = make_result(1, 0, 1, 0, 0.5, [
        #{name => testZ, class => 'T', status => fail, error => {tuple, error}}
    ]),
    Json = beamtalk_test_runner:result_to_json(Result),
    Decoded = json:decode(Json),
    [Test] = maps:get(<<"tests">>, Decoded),
    %% error key present, printed from the non-binary term.
    ?assert(is_binary(maps:get(<<"error">>, Test))).

to_json_test_without_class_key_test() ->
    %% A test entry with no class key — serialize_test_result omits "class".
    Result = make_result(1, 1, 0, 0, 0.1, [
        #{name => testW, status => pass}
    ]),
    Json = beamtalk_test_runner:result_to_json(Result),
    Decoded = json:decode(Json),
    [Test] = maps:get(<<"tests">>, Decoded),
    ?assertNot(maps:is_key(<<"class">>, Test)),
    ?assertEqual(<<"testW">>, maps:get(<<"name">>, Test)).

%%% ============================================================================
%%% Live execution tests
%%%
%%% These tests drive the real test-execution paths (run_class_by_name,
%%% discover_methods_via_registry, run_all, concurrent execution, run_file,
%%% run_class/run_method on a real class tuple) by loading the stdlib and
%%% registering a synthetic TestCase subclass whose backing module implements
%%% new/0 + dispatch/3 for setUp/tearDown/test methods. A passing test
%%% (testAlpha), a failing test (testBravo), and a skipped test (testCharlie)
%%% exercise the pass/fail/skip aggregation branches.
%%% ============================================================================

-define(SYNTH_CLASS, 'BtTestRunnerSynthTest').
-define(SYNTH_MODULE, bt_test_runner_synth_mod).

live_setup() ->
    %% Boot through the shared beamtalk_test_boot helper rather than an ad hoc
    %% pg/bootstrap/init sequence: an ad hoc sequence that skips
    %% application:ensure_all_started(beamtalk_runtime) can leave
    %% beamtalk_runtime_app:start/2 (and beamtalk_protocol_registry:init/0,
    %% which creates the ETS table Printable/JsonRepresentable's on_load
    %% register into) unrun whenever this fixture's setup happens to run
    %% before any fixture in the same EUnit VM that does call it.
    %% boot_real_stdlib/1 always calls
    %% application:ensure_all_started(beamtalk_runtime) first, so the
    %% protocol/class-registry ETS tables exist before any stdlib module's
    %% on_load can race them, regardless of EUnit run order.
    beamtalk_test_boot:boot_real_stdlib('TestCase'),
    load_synth_module(),
    register_synth_class(),
    %% Two extra concurrent classes so run_all(2) exceeds MaxJobs and exercises
    %% the feed-and-collect loop (spawn-next-on-result) in run_classes_concurrent.
    register_extra_class('BtTestRunnerSynthTest2'),
    register_extra_class('BtTestRunnerSynthTest3'),
    ok.

live_teardown(_) ->
    %% Inverse of live_setup/0: remove the synthetic classes and
    %% unload the synthetic module, so fixture state doesn't leak into later
    %% EUnit modules sharing this VM and make find_test_classes/0 + run_all/*
    %% order-dependent across the suite.
    beamtalk_test_class:stop(?SYNTH_CLASS),
    beamtalk_test_class:stop('BtTestRunnerSynthTest2'),
    beamtalk_test_class:stop('BtTestRunnerSynthTest3'),
    beamtalk_test_module:unload(?SYNTH_MODULE),
    ok.

%% Compile and load a tiny Erlang module that backs the synthetic TestCase.
load_synth_module() ->
    Src =
        "-module(bt_test_runner_synth_mod).\n"
        "-beamtalk_source([\"test/bt_test_runner_synth_test.bt\"]).\n"
        "-export([new/0, dispatch/3, module_info/0, module_info/1]).\n"
        "new() -> #{'$beamtalk_class' => 'BtTestRunnerSynthTest'}.\n"
        "dispatch(setUp, _, Self) -> Self;\n"
        "dispatch(tearDown, _, Self) -> Self;\n"
        "dispatch(testAlpha, _, Self) -> Self;\n"
        "dispatch(testBravo, _, _Self) -> beamtalk_test_case:fail(<<\"intentional failure\">>);\n"
        "dispatch(testCharlie, _, _Self) -> beamtalk_test_case:skip(<<\"intentional skip\">>);\n"
        %% BT-5189: a test that blocks until killed, announcing its worker. It answers a
        %% ping, so the case can show that the test is still running.
        "dispatch(testHang, _, Self) ->\n"
        "    bt_test_runner_hang_probe ! {hang_started, self()},\n"
        "    hang(Self).\n"
        "hang(Self) ->\n"
        "    receive\n"
        "        {ping, From, Ref} -> From ! {hanging, Ref}, hang(Self);\n"
        "        never -> Self\n"
        "    end.\n",
    {Mod, Bin} = beamtalk_test_module:compile(Src),
    ok = beamtalk_test_module:load_binary(Mod, Bin),
    ok.

register_synth_class() ->
    Info = #{
        name => ?SYNTH_CLASS,
        module => ?SYNTH_MODULE,
        superclass => 'TestCase',
        instance_methods => #{
            setUp => #{arity => 0},
            tearDown => #{arity => 0},
            testAlpha => #{arity => 0},
            testBravo => #{arity => 0},
            testCharlie => #{arity => 0}
        },
        instance_variables => []
    },
    case beamtalk_object_class:start(?SYNTH_CLASS, Info) of
        {ok, _Pid} -> ok;
        {error, {already_started, _Pid}} -> ok
    end.

%% Register an additional TestCase subclass backed by the same synthetic
%% module so multiple classes run concurrently in run_all(N>1).
register_extra_class(Name) ->
    Info = #{
        name => Name,
        module => ?SYNTH_MODULE,
        superclass => 'TestCase',
        instance_methods => #{
            setUp => #{arity => 0},
            tearDown => #{arity => 0},
            testAlpha => #{arity => 0},
            testBravo => #{arity => 0},
            testCharlie => #{arity => 0}
        },
        instance_variables => []
    },
    case beamtalk_object_class:start(Name, Info) of
        {ok, _Pid} -> ok;
        {error, {already_started, _Pid}} -> ok
    end.

%% A class-reference tuple for the synthetic class (element 2 = 'Name class').
synth_class_ref() ->
    {?BT_CLASS_OBJECT_TAG, 'BtTestRunnerSynthTest'}.

live_execution_test_() ->
    {setup, fun live_setup/0, fun live_teardown/1, fun(_) ->
        [
            {"find_test_classes includes the synthetic class", fun() ->
                Classes = beamtalk_test_case:find_test_classes(),
                ?assert(lists:member(?SYNTH_CLASS, Classes))
            end},
            {"run_class_by_name returns a TestResult with pass/fail/skip counts", fun() ->
                R = beamtalk_test_runner:run_class_by_name(?SYNTH_CLASS),
                ?assertEqual('TestResult', maps:get('$beamtalk_class', R)),
                ?assertEqual(3, maps:get(total, R)),
                ?assertEqual(1, maps:get(passed, R)),
                ?assertEqual(1, maps:get(failed, R)),
                ?assertEqual(1, maps:get(skipped, R))
            end},
            {"run_class on a class tuple delegates to run_class_by_name", fun() ->
                R = beamtalk_test_runner:run(synth_class_ref()),
                ?assertEqual(3, maps:get(total, R)),
                ?assertEqual(1, maps:get(failed, R))
            end},
            {"run_method runs a single passing test method", fun() ->
                R = beamtalk_test_runner:run(synth_class_ref(), testAlpha),
                ?assertEqual(1, maps:get(total, R)),
                ?assertEqual(1, maps:get(passed, R)),
                ?assertEqual(0, maps:get(failed, R))
            end},
            {"run_method runs a single failing test method", fun() ->
                R = beamtalk_test_runner:run(synth_class_ref(), testBravo),
                ?assertEqual(1, maps:get(total, R)),
                ?assertEqual(1, maps:get(failed, R))
            end},
            {"run_all (sequential) includes the synthetic class results", fun() ->
                R = beamtalk_test_runner:runAll(1),
                ?assertEqual('TestResult', maps:get('$beamtalk_class', R)),
                %% At least our 3 synthetic tests are present.
                ?assert(maps:get(total, R) >= 3),
                ?assert(maps:get(failed, R) >= 1),
                ?assert(maps:get(skipped, R) >= 1)
            end},
            {"run_classes runs only the named classes (BT-4832)", fun() ->
                %% One synthetic class = testAlpha pass, testBravo fail, testCharlie skip;
                %% the other registered classes must not be counted.
                R = beamtalk_test_runner:run_classes([?SYNTH_CLASS], 1),
                ?assertEqual(3, maps:get(total, R)),
                ?assertEqual(1, maps:get(passed, R)),
                ?assertEqual(1, maps:get(failed, R)),
                ?assertEqual(1, maps:get(skipped, R)),
                R2 = beamtalk_test_runner:run_classes([?SYNTH_CLASS, 'BtTestRunnerSynthTest2'], 2),
                ?assertEqual(6, maps:get(total, R2))
            end},
            {"run_classes ignores unknown classes and runs nothing for []", fun() ->
                R = beamtalk_test_runner:run_classes(['NoSuchTestClassBt4832'], 1),
                ?assertEqual(0, maps:get(total, R)),
                ?assertEqual(0, maps:get(total, beamtalk_test_runner:run_classes([], 0)))
            end},
            {"run_all (concurrent) aggregates with wall-clock duration", fun() ->
                R = beamtalk_test_runner:runAll(2),
                ?assertEqual('TestResult', maps:get('$beamtalk_class', R)),
                ?assert(maps:get(total, R) >= 3),
                ?assert(is_float(maps:get(duration, R)))
            end},
            {"a killed concurrent runner takes its in-flight class workers with it (BT-5189)",
                fun killed_runner_kills_workers/0},
            {"run_all (auto / 0 jobs) resolves to scheduler count", fun() ->
                R = beamtalk_test_runner:runAll(0),
                ?assertEqual('TestResult', maps:get('$beamtalk_class', R)),
                ?assert(maps:get(total, R) >= 3)
            end},
            {"runAll/0 shim runs the full suite", fun() ->
                R = beamtalk_test_runner:runAll(),
                ?assertEqual('TestResult', maps:get('$beamtalk_class', R)),
                ?assert(maps:get(total, R) >= 3)
            end},
            {"run/1 shim delegates to run_class", fun() ->
                R = beamtalk_test_runner:run(synth_class_ref()),
                ?assertEqual(3, maps:get(total, R))
            end},
            {"run/2 shim delegates to run_method", fun() ->
                R = beamtalk_test_runner:run(synth_class_ref(), testAlpha),
                ?assertEqual(1, maps:get(passed, R))
            end},
            {"run_class_by_name on an unknown class raises class_not_found", fun() ->
                ?assertBtError(
                    class_not_found,
                    'TestRunner',
                    beamtalk_test_runner:run_class_by_name('ZzzNoSuchClass')
                )
            end},
            {"run_file with a non-matching path yields an empty TestResult", fun() ->
                R = beamtalk_test_runner:run_file(<<"no/such/path_zzz_test.bt">>),
                ?assertEqual(0, maps:get(total, R)),
                ?assertEqual([], maps:get(tests, R))
            end},
            {"run_file matching the synthetic class source runs its tests", fun() ->
                %% All three synthetic classes share the same backing module
                %% (and thus the same beamtalk_source attribute), so matching
                %% by path suffix drives class_source_matches/2 + the run_file
                %% match branch for each: 3 classes x 3 tests = 9 total.
                R = beamtalk_test_runner:run_file(
                    <<"test/bt_test_runner_synth_test.bt">>
                ),
                ?assertEqual(9, maps:get(total, R)),
                ?assertEqual(3, maps:get(passed, R)),
                ?assertEqual(3, maps:get(failed, R)),
                ?assertEqual(3, maps:get(skipped, R))
            end}
        ]
    end}.

%%% ============================================================================
%%% Inherited test methods and abstract test cases (BT-3768)
%%%
%%% An abstract TestCase subclass holds the test* methods; a concrete subclass
%%% with no test* method of its own inherits and runs them. The abstract class
%%% itself is never run.
%%% ============================================================================

-define(INH_ABSTRACT, 'BtTestRunnerInhAbstractTest').
-define(INH_CONCRETE, 'BtTestRunnerInhConcreteTest').
-define(INH_MODULE, bt_test_runner_inh_mod).

inherited_setup() ->
    beamtalk_test_boot:boot_real_stdlib('TestCase'),
    Src =
        "-module(bt_test_runner_inh_mod).\n"
        "-export([new/0, dispatch/3]).\n"
        "new() -> #{'$beamtalk_class' => 'BtTestRunnerInhConcreteTest'}.\n"
        "dispatch(setUp, _, Self) -> Self#{ready => true};\n"
        "dispatch(testInherited, _, #{ready := true} = Self) -> Self;\n"
        "dispatch(helper, _, Self) -> Self.\n",
    {Mod, Bin} = beamtalk_test_module:compile(Src),
    ok = beamtalk_test_module:load_binary(Mod, Bin),
    start_inh_class(?INH_ABSTRACT, 'TestCase', true, #{
        setUp => #{arity => 0}, testInherited => #{arity => 0}
    }),
    start_inh_class(?INH_CONCRETE, ?INH_ABSTRACT, false, #{helper => #{arity => 0}}),
    ok.

inherited_teardown(_) ->
    beamtalk_test_class:stop(?INH_CONCRETE),
    beamtalk_test_class:stop(?INH_ABSTRACT),
    beamtalk_test_module:unload(?INH_MODULE),
    ok.

start_inh_class(Name, Superclass, IsAbstract, Methods) ->
    Info = #{
        name => Name,
        module => ?INH_MODULE,
        superclass => Superclass,
        is_abstract => IsAbstract,
        instance_methods => Methods,
        instance_variables => []
    },
    case beamtalk_object_class:start(Name, Info) of
        {ok, _Pid} -> ok;
        {error, {already_started, _Pid}} -> ok
    end.

inherited_tests_test_() ->
    {setup, fun inherited_setup/0, fun inherited_teardown/1, fun(_) ->
        [
            {"find_test_classes leaves out an abstract TestCase subclass", fun() ->
                Classes = beamtalk_test_case:find_test_classes(),
                ?assertNot(lists:member(?INH_ABSTRACT, Classes)),
                ?assert(lists:member(?INH_CONCRETE, Classes))
            end},
            {"test_class_selectors includes inherited selectors, not TestCase's", fun() ->
                ?assertEqual(
                    [helper, setUp, testInherited],
                    beamtalk_test_case:test_class_selectors(?INH_CONCRETE)
                )
            end},
            {"run_class_by_name runs an inherited test with the inherited setUp", fun() ->
                R = beamtalk_test_runner:run_class_by_name(?INH_CONCRETE),
                ?assertEqual(1, maps:get(total, R)),
                ?assertEqual(1, maps:get(passed, R))
            end},
            %% BT-3786: `TestCase runAll` / `run:` (execute_tests/5) see inherited
            %% tests and the inherited setUp (testInherited only passes once
            %% setUp ran).
            {"runAll runs an inherited test with the inherited setUp", fun() ->
                {_, Flat, Mod} = beamtalk_test_case:class_test_plan(?INH_CONCRETE),
                ?assertMatch(
                    <<"1 tests, 1 passed", _/binary>>,
                    beamtalk_test_case:execute_tests(runAll, [], ?INH_CONCRETE, Mod, Flat)
                )
            end},
            {"run: runs an inherited test with the inherited setUp", fun() ->
                {_, Flat, Mod} = beamtalk_test_case:class_test_plan(?INH_CONCRETE),
                ?assertMatch(
                    <<"1 tests, 1 passed", _/binary>>,
                    beamtalk_test_case:execute_tests(
                        'run:', [testInherited], ?INH_CONCRETE, Mod, Flat
                    )
                )
            end},
            {"structured results of an inherited test", fun() ->
                {Tests, Flat, Mod} = beamtalk_test_case:class_test_plan(?INH_CONCRETE),
                {Timed, Duration} = beamtalk_test_case:run_timed(?INH_CONCRETE, Mod, Flat, Tests),
                R = beamtalk_test_case:structure_timed_results(?INH_CONCRETE, Timed, Duration),
                ?assertEqual(1, maps:get(total, R)),
                ?assertEqual(1, maps:get(passed, R)),
                ?assertMatch([#{name := testInherited, status := pass}], maps:get(tests, R))
            end}
        ]
    end}.

%%% ============================================================================
%%% Helpers
%%% ============================================================================

make_result(Total, Passed, Failed, Skipped, Duration, Tests) ->
    #{
        '$beamtalk_class' => 'TestResult',
        total => Total,
        passed => Passed,
        failed => Failed,
        skipped => Skipped,
        duration => Duration,
        tests => Tests
    }.

%% BT-5189: the LiveView IDE's test-run Stop kills the process running
%% `run_classes`/`run_all` on the workspace node. Its class workers are
%% monitored, not linked, so without a watcher they kept running every
%% in-flight class to the end.
killed_runner_kills_workers() ->
    Hang = 'BtTestRunnerHangTest',
    Info = #{
        name => Hang,
        module => ?SYNTH_MODULE,
        superclass => 'TestCase',
        instance_methods => #{testHang => #{arity => 0}},
        instance_variables => []
    },
    _ = beamtalk_test_class:start(Hang, Info),
    true = register(bt_test_runner_hang_probe, self()),
    try
        Runner = spawn(fun() -> beamtalk_test_runner:run_classes([Hang, ?SYNTH_CLASS], 2) end),
        Worker =
            receive
                {hang_started, W} -> W
            after 5000 -> error(hang_test_never_started)
            end,
        WorkerRef = erlang:monitor(process, Worker),
        %% The test is still running, with the monitor set, when its runner is killed.
        Ping = make_ref(),
        Worker ! {ping, self(), Ping},
        receive
            {hanging, Ping} -> ok;
            {'DOWN', WorkerRef, process, Worker, Early} -> error({worker_ended_early, Early})
        after 5000 -> error(worker_did_not_answer)
        end,
        exit(Runner, kill),
        receive
            %% `noproc` too: on a busy machine the VM sometimes gives the monitor that reason for
            %% a process that is killed soon after the `monitor` call (seen with the same
            %% processes in plain Erlang, OTP 28). The worker answered above, so either reason
            %% says that it ended with its runner.
            {'DOWN', WorkerRef, process, Worker, Reason} ->
                ?assert(lists:member(Reason, [killed, noproc]))
        after 5000 -> error(worker_outlived_its_runner)
        end
    after
        unregister(bt_test_runner_hang_probe),
        beamtalk_test_class:stop(Hang)
    end.

%% BT-7290: a `serial` that raises is logged; the class runs as a concurrent one. The
%% class dispatch logs such a Beamtalk error at debug only, since its caller reports it.
a_failing_serial_is_logged_test() ->
    beamtalk_test_boot:boot_real_stdlib('TestCase'),
    Class = 'BtTestRunnerBadSerialTest',
    Module = bt_test_runner_bad_serial_mod,
    ok = beamtalk_test_module:load(
        Module,
        "-module(bt_test_runner_bad_serial_mod).\n"
        "-export([class_serial/1]).\n"
        "class_serial(_) -> beamtalk_error:raise(\n"
        "    beamtalk_error:new(runtime_error, 'BtTestRunnerBadSerialTest', serial, <<\"why\">>)).\n"
    ),
    try
        {ok, _} = beamtalk_object_class:start(Class, #{
            name => Class,
            module => Module,
            superclass => 'TestCase',
            instance_methods => #{},
            class_methods => #{serial => #{arity => 0}},
            instance_variables => []
        }),
        beamtalk_test_log:with_capture(fun() ->
            ?assertEqual({[Class], []}, beamtalk_test_runner:partition_classes([Class])),
            {ok, #{msg := {Format, Args}}} = beamtalk_test_log:await(
                fun(#{level := Level, meta := Meta}) ->
                    Level =:= warning andalso is_map_key(error_class, Meta)
                end,
                1000
            ),
            Text = io_lib:format(Format, Args),
            ?assertNotEqual(nomatch, string:find(Text, "BtTestRunnerBadSerialTest class>>serial")),
            ?assertNotEqual(nomatch, string:find(Text, "why"))
        end)
    after
        beamtalk_test_class:stop(Class),
        beamtalk_test_module:unload(Module)
    end.
