%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%% Minimal fake compiled-Beamtalk module used by beamtalk_test_case_stdlib_tests.
%% Provides the new/0 + dispatch/3 contract that run_test_method/5 expects.
-module(tc_run_helper).

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([new/0, dispatch/3]).

new() ->
    #{'$beamtalk_class' => 'FakeTest'}.

dispatch(testPass, [], _Instance) ->
    nil;
%% BT-6454: fails with the property options the test process was given.
dispatch(testReportsPropertyOptions, [], _Instance) ->
    #{seed := Seed, cases := Cases, replay := Replay} = beamtalk_test_case:property_options(),
    error(#beamtalk_error{
        kind = assertion_failed,
        class = 'TestCase',
        message = iolist_to_binary(io_lib:format("~p ~p ~p", [Seed, Cases, Replay]))
    });
dispatch(testError, [], _Instance) ->
    error(raw_error_reason);
dispatch(testThrow, [], _Instance) ->
    throw(thrown_reason);
dispatch(testExit, [], _Instance) ->
    exit(exit_reason);
dispatch(testSkip, [], _Instance) ->
    throw({bunit_skip, <<"skip reason">>});
dispatch(testNonAsciiFail, [], _Instance) ->
    beamtalk_test_case:fail({beamtalk_string, <<"é日本"/utf8>>});
dispatch(testAssertFail, [], _Instance) ->
    error(#beamtalk_error{
        kind = assertion_failed, class = 'TestCase', message = <<"assert failed">>
    });
dispatch(testBeamtalkError, [], _Instance) ->
    error(#beamtalk_error{kind = type_error, class = 'TestCase', message = <<"generic error">>});
%% BT-7238: errors with a hint, raised as a record, wrapped and in a crash.
dispatch(testHintRecord, [], _Instance) ->
    error(hinted_error());
dispatch(testHintWrapped, [], _Instance) ->
    beamtalk_error:raise(hinted_error());
dispatch(testHintExit, [], _Instance) ->
    exit(hinted_error());
dispatch(testUndef, [], _Instance) ->
    nonexistent_module_xyz_bt2391:'nope'();
%% BEAM error-shape dispatchers for decode_beam_error/1 coverage.
%% These all fall through to error:TestReason:TestST in run_test_method/5
%% (they are not #beamtalk_error{} records nor `undef`, so they bypass
%% the specialised catch clauses and reach format_test_error/3).
dispatch(testErrorMapWithKey, [], _Instance) ->
    error({error, #{error => raw_inner_reason}});
dispatch(testErrorMapNoKey, [], _Instance) ->
    error({error, #{unrelated => value}});
dispatch(testExceptionMap, [], _Instance) ->
    error(#{
        class => 'Exception',
        '$beamtalk_class' => 'Exception',
        error => #beamtalk_error{kind = type_error, class = 'TestCase', message = <<"exc msg">>}
    });
dispatch(testClassMap, [], _Instance) ->
    error(#{
        '$beamtalk_class' => 'RuntimeError',
        error => #beamtalk_error{kind = type_error, class = 'TestCase', message = <<"cls msg">>}
    });
dispatch(testBadKey, [], _Instance) ->
    error({badkey, my_key});
dispatch(testOrderingTypeError, [], _Instance) ->
    error({?BT_ORDERING_TYPE_ERROR_TAG, {beamtalk_string, <<"a">>}, '<', 5});
dispatch(testBadMap, [], _Instance) ->
    error({badmap, 42});
dispatch(testBadMatch, [], _Instance) ->
    error({badmatch, some_value});
dispatch(testCaseClause, [], _Instance) ->
    error({case_clause, some_value});
dispatch(testTryClause, [], _Instance) ->
    error({try_clause, some_value});
dispatch(testFunctionClause, [], _Instance) ->
    error(function_clause);
dispatch(testIfClause, [], _Instance) ->
    error(if_clause);
dispatch(testBadArity, [], _Instance) ->
    F = fun(X) -> X end,
    error({badarity, {F, [1, 2]}});
dispatch(testBadFun, [], _Instance) ->
    error({badfun, not_a_fun});
%% BT-7286: calls a block of an evaluation whose module has been replaced by others.
dispatch(testExpiredBlock, [], _Instance) ->
    Block = load_eval_module(1),
    _ = load_eval_module(2),
    _ = load_eval_module(3),
    Block();
dispatch(testBadArg, [], _Instance) ->
    error(badarg);
dispatch(testBadArith, [], _Instance) ->
    error(badarith);
dispatch(testNoproc, [], _Instance) ->
    error(noproc);
dispatch(testTimeout, [], _Instance) ->
    error(timeout);
%% BT-6453: property progress, as the engine sends it (a test that announces a
%% property to the runner, reports progress, and hangs or ends).
dispatch(testHangPlain, [], _Instance) ->
    hang();
dispatch(testPropertyHangAtCase, [], _Instance) ->
    _ = beamtalk_test_case:property_announce(prop_name(), 100, 1000),
    beamtalk_test_case:property_progress({case_no, prop_name(), 36, none}),
    beamtalk_test_case:property_progress({case_no, prop_name(), 37, none}),
    hang();
dispatch(testPropertyHangShrinking, [], _Instance) ->
    _ = beamtalk_test_case:property_announce(prop_name(), 100, 1000),
    beamtalk_test_case:property_progress(
        {failed, prop_name(), 37, <<"tok1">>, <<"#(5, 9)">>, <<"boom">>}
    ),
    hang();
dispatch(testPropertyHangAfterShrink, [], _Instance) ->
    _ = beamtalk_test_case:property_announce(prop_name(), 100, 1000),
    beamtalk_test_case:property_progress(
        {failed, prop_name(), 37, <<"tok1">>, <<"#(5, 9)">>, <<"boom">>}
    ),
    beamtalk_test_case:property_progress({shrunk, prop_name(), 4, <<"tok2">>, <<"#(1)">>}),
    hang();
dispatch(testPropertyHangBeforeCase, [], _Instance) ->
    _ = beamtalk_test_case:property_announce(prop_name(), 100, 1000),
    hang();
dispatch(testPropertyEnds, [], _Instance) ->
    _ = beamtalk_test_case:property_announce(prop_name(), 100, 1000),
    beamtalk_test_case:property_progress({case_no, prop_name(), 1, none}),
    nil;
dispatch(testPropertyReportsDeadline, [], _Instance) ->
    Deadline = beamtalk_test_case:property_announce(prop_name(), 3, 100),
    tc_property_probe ! {deadline, Deadline, erlang:monotonic_time(millisecond)},
    nil;
dispatch(testPropertyAnnouncesTwice, [], _Instance) ->
    D1 = beamtalk_test_case:property_announce(prop_name(), 1, 100),
    D2 = beamtalk_test_case:property_announce(prop_name(), 1, 100),
    tc_property_probe ! {deadlines, D1, D2},
    nil;
dispatch(testPropertyHangsWithBigBudget, [], _Instance) ->
    _ = beamtalk_test_case:property_announce(prop_name(), 1000, 1000),
    hang();
%% The real engine: the first case hangs.
dispatch(testRealPropertyHangsAtCase, [], Self) ->
    beamtalk_test_case:propertyCheck(
        Self, beamtalk_property:integer(), fun(_) -> hang() end, nil
    );
%% The real engine: the first case fails, and every re-run (shrinking) hangs.
dispatch(testRealPropertyHangsWhileShrinking, [], Self) ->
    Calls = atomics:new(1, []),
    Check = fun(_) ->
        case atomics:add_get(Calls, 1, 1) of
            1 -> false;
            _ -> hang()
        end
    end,
    beamtalk_test_case:propertyCheck(Self, beamtalk_property:integer(), Check, nil);
%% The real engine: a property's failure is caught, then the test fails another way.
dispatch(testCaughtPropertyThenPlainFailure, [], Self) ->
    try
        beamtalk_test_case:propertyCheck(
            Self, beamtalk_property:integer(), fun(_) -> false end, nil
        )
    catch
        error:_ -> ok
    end,
    error(#beamtalk_error{
        kind = assertion_failed, class = 'TestCase', message = <<"a later assert failed">>
    });
%% The real engine: one property that passes.
dispatch(testRealPropertyPasses, [], Self) ->
    beamtalk_test_case:propertyCheck(Self, beamtalk_property:integer(), fun(_) -> true end, nil);
dispatch(setUp, [], Instance) ->
    Instance;
dispatch(tearDown, [], _Instance) ->
    nil.

prop_name() -> {<<"FakeTest">>, <<"testProp">>, 1}.

%% A test that never ends (a `receive` that never matches).
hang() ->
    receive
        never -> ok
    end.

hinted_error() ->
    beamtalk_error:with_hint(
        beamtalk_error:with_message(
            beamtalk_error:new(resource_error, 'LocalRunner'), <<"checkout failed">>
        ),
        <<"git said no">>
    ).

%% The VM keeps two versions of a module: the third load drops the block of the first.
load_eval_module(Version) ->
    Name = beamtalk_module_name:repl_eval_module(1 bsl 50),
    ok = beamtalk_test_module:load(
        Name,
        io_lib:format(
            "-module(~ts).~n-export([block/0]).~nblock() -> fun() -> ~b end.~n",
            [Name, Version]
        )
    ),
    Name:block().
