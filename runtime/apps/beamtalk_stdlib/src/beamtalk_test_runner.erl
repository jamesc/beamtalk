%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_runner).

%%% **DDD Context:** Object System Context

-moduledoc """
TestRunner and TestResult primitive implementations.

TestRunner provides programmatic test execution returning structured
TestResult objects. TestResult wraps the structured maps from
beamtalk_test_case into first-class Beamtalk value objects.

TestResult is a tagged map:
```
#{'$beamtalk_class' => 'TestResult',
   passed => integer(), failed => integer(), skipped => integer(), total => integer(),
   duration => float(), tests => [#{name, status, error?}]}
```
""".
-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% Keys of `beamtalk_stack_frame:structured_frame/1` a test frame adds to its own
%% (`file` and `line` it already has, from the same frame parts).
-define(RAW_FRAME_KEYS, [<<"display">>, <<"module">>, <<"function">>, <<"arity">>, <<"hidden">>]).

-export([
    %% TestRunner class-side primitives
    run_all/0,
    run_all/1,
    run_classes/2,
    run_file/1,
    file_test_classes/1,
    run_classes/1,
    run_class/1,
    run_class_by_name/1,
    run_class_for_eunit/2,
    run_method/2,
    discover_tests/0,
    %% TestResult instance primitives
    result_passed/1,
    result_failed/1,
    result_skipped/1,
    result_total/1,
    result_duration/1,
    result_failures/1,
    result_has_passed/1,
    result_summary/1,
    result_print_string/1,
    result_to_json/1
]).

%% Profiling a whole run (BT-6061)
-export([profile_run/1, attach_profile/2]).

-type test_result() :: #{?BT_CLASS_TAG_KEY := 'TestResult', atom() => term()}.
-export_type([test_result/0]).

%% FFI shims for (Erlang beamtalk_test_runner) dispatch
-export([runAll/0, runAll/1, run/1, run/2]).
%% Exported for testing
-export([path_suffix_match/2]).
%% Module loading with on_load failure reporting
-export([ensure_loaded_or_warn/1]).
%% TestResult instance-side
-export([
    passed/1,
    failed/1,
    skipped/1,
    total/1,
    duration/1,
    failures/1,
    hasPassed/1,
    summary/1,
    printString/1
]).

%%====================================================================
%% TestRunner primitives
%%====================================================================

-doc """
Run all tests across all loaded TestCase subclasses (sequential).

Equivalent to `run_all(1)` — runs all classes sequentially.
""".
-spec run_all() -> test_result().
run_all() ->
    run_all(1).

-doc """
Run all tests across all loaded TestCase subclasses with concurrency.

MaxJobs controls how many test classes run concurrently:
- `0`: auto (uses `erlang:system_info(schedulers)`)
- `1`: sequential (backward-compatible)
- `N > 1`: up to N concurrent classes

Classes declaring `serial => true` are run sequentially after all
concurrent classes complete. Classes that do not override `serial`
(default `false`) run concurrently.
""".
-spec run_all(non_neg_integer()) -> test_result().
run_all(0) ->
    run_all(erlang:system_info(schedulers));
run_all(MaxJobs) when is_integer(MaxJobs), MaxJobs >= 1 ->
    run_all_impl(MaxJobs);
run_all(Invalid) ->
    Msg = beamtalk_error:chars_to_binary(
        io_lib:format(
            "runAll: expects a non-negative integer, got: ~tp",
            [Invalid]
        )
    ),
    Error0 = beamtalk_error:new(invalid_argument, 'TestRunner'),
    Error1 = beamtalk_error:with_selector(Error0, 'runAll:'),
    Error2 = beamtalk_error:with_message(Error1, Msg),
    beamtalk_error:raise(Error2).

-doc """
Run exactly the given TestCase classes (BT-4832), with the same concurrency
semantics as `run_all/1`.

`beamtalk test` uses this instead of `run_all/1` so that loaded-but-not-under-test
`TestCase` subclasses (the sample classes in `stdlib/test/fixtures`) are not run
and do not inflate the totals past the per-class lines it prints. Names that are
not currently registered (concrete) test classes are ignored.
""".
-spec run_classes([atom()], non_neg_integer()) -> test_result().
run_classes(Classes, 0) ->
    run_classes(Classes, erlang:system_info(schedulers));
run_classes(Classes, MaxJobs) when is_list(Classes), is_integer(MaxJobs), MaxJobs >= 1 ->
    Known = beamtalk_test_case:find_test_classes(),
    run_classes_impl([C || C <- Classes, lists:member(C, Known)], MaxJobs).

-doc "Implementation of run_all after argument validation.".
-spec run_all_impl(pos_integer()) -> test_result().
run_all_impl(MaxJobs) ->
    run_classes_impl(beamtalk_test_case:find_test_classes(), MaxJobs).

-spec run_classes_impl([atom()], pos_integer()) -> test_result().
run_classes_impl(Classes, MaxJobs) ->
    case Classes of
        [] ->
            make_test_result(0, 0, 0, 0, 0.0, []);
        _ when MaxJobs =:= 1 ->
            %% Sequential: original behavior
            ClassResults = [run_class_by_name(C) || C <- Classes],
            aggregate_results(ClassResults);
        _ ->
            StartTime = erlang:monotonic_time(millisecond),
            %% Partition into concurrent and serial classes
            {Concurrent, Serial} = partition_classes(Classes),
            %% Run concurrent classes with bounded parallelism
            ConcurrentResults = run_classes_concurrent(Concurrent, MaxJobs),
            %% Run serial classes one at a time
            SerialResults = [run_class_by_name(C) || C <- Serial],
            EndTime = erlang:monotonic_time(millisecond),
            WallDuration = (EndTime - StartTime) / 1000.0,
            Aggregated = aggregate_results(ConcurrentResults ++ SerialResults),
            %% Replace summed per-class durations with actual wall-clock time
            Aggregated#{duration => WallDuration}
    end.

-doc """
Discover all loaded TestCase subclasses and their test selectors.

Pure reflection over the class registry — runs **no** test code, mutates
nothing — so it is safe to call from a `:read` op (the cockpit's test-runner
pane lists tests before running them). Returns one map per test class,
`#{class => binary(), selectors => [binary()]}`, sorted by class name with the
selectors sorted within each class.

A class that disappears between enumeration and inspection (unloaded
concurrently) is skipped rather than raising — it cannot be a live test target
if it is gone — so discovery degrades cleanly for the caller.
""".
-spec discover_tests() -> [#{class := binary(), selectors := [binary()]}].
discover_tests() ->
    Classes = lists:sort(beamtalk_test_case:find_test_classes()),
    lists:filtermap(
        fun(ClassName) ->
            try
                {TestMethods, _FlatMethods, _Module} = discover_methods_via_registry(ClassName),
                {true, #{
                    class => atom_to_binary(ClassName, utf8),
                    selectors => [atom_to_binary(S, utf8) || S <- TestMethods]
                }}
            catch
                Class:Reason:Stack ->
                    %% The documented case is a class unloaded between
                    %% enumeration and inspection (discovery degrades cleanly by
                    %% skipping it). Log any other failure — with the stacktrace —
                    %% so an unexpected skip is diagnosable rather than silent.
                    ?LOG_WARNING(
                        #{
                            event => discover_tests_class_skipped,
                            class => ClassName,
                            error_class => Class,
                            reason => Reason,
                            stacktrace => Stack
                        },
                        #{domain => [beamtalk, stdlib]}
                    ),
                    false
            end
        end,
        Classes
    ).

-doc """
Run all TestCase subclasses whose source file matches FilePath.

FilePath is a binary, matched as a path suffix against the absolute path
stored in each compiled module's beamtalk_source attribute. This allows
passing relative paths like <<"test/foo_test.bt">> to match the full path.

Returns an aggregated TestResult. If no matching classes are found,
returns an empty TestResult.
""".
-spec run_file(binary()) -> test_result().
run_file(FilePath) when is_binary(FilePath) ->
    run_classes(file_test_classes(FilePath)).

-doc """
Run every test of the named TestCase classes and return one aggregated
TestResult (an empty one for no classes).
""".
-spec run_classes([atom()]) -> test_result().
run_classes([]) ->
    make_test_result(0, 0, 0, 0, 0.0, []);
run_classes(ClassNames) when is_list(ClassNames) ->
    aggregate_results([run_class_by_name(C) || C <- ClassNames]).

-doc """
The loaded TestCase subclasses whose source file is FilePath (matched by
path suffix): the classes `run_file/1` runs. Empty when the file defines
none, or none of its classes is loaded.
""".
-spec file_test_classes(binary()) -> [atom()].
file_test_classes(FilePath) when is_binary(FilePath) ->
    [
        ClassName
     || ClassName <- beamtalk_test_case:find_test_classes(),
        class_source_matches(ClassName, FilePath)
    ].

-doc """
Run all tests in a single class.

ClassRef is a class tuple — element 2 is 'ClassName class' atom.
""".
-spec run_class(beamtalk_object()) -> test_result().
run_class(ClassRef) when is_tuple(ClassRef), tuple_size(ClassRef) >= 2 ->
    ClassName = extract_class_name(ClassRef),
    run_class_by_name(ClassName);
run_class(Invalid) ->
    Msg = beamtalk_error:chars_to_binary(
        io_lib:format(
            "run: expects a class reference (tuple), got: ~tp",
            [Invalid]
        )
    ),
    beamtalk_error:raise_type_error_message('TestRunner', 'run:', Msg).

-doc """
Run a single test method in a class.

ClassRef is a class tuple, TestName is a symbol atom.
""".
-spec run_method(beamtalk_object(), Method :: atom()) -> map().
run_method(ClassRef, TestName) when
    is_tuple(ClassRef), tuple_size(ClassRef) >= 2, is_atom(TestName)
->
    ClassName = extract_class_name(ClassRef),
    run_method_by_name(ClassName, TestName);
run_method(ClassRef, TestName) when
    is_tuple(ClassRef), tuple_size(ClassRef) >= 2
->
    %% ClassRef is valid but TestName is not an atom
    Msg = beamtalk_error:chars_to_binary(
        io_lib:format(
            "run:method: expects a method name (atom), got: ~tp",
            [TestName]
        )
    ),
    beamtalk_error:raise_type_error_message('TestRunner', 'run:method:', Msg);
run_method(Invalid, _TestName) ->
    Msg = beamtalk_error:chars_to_binary(
        io_lib:format(
            "run:method: expects a class reference (tuple with >= 2 elements), got: ~tp",
            [Invalid]
        )
    ),
    beamtalk_error:raise_type_error_message('TestRunner', 'run:method:', Msg).

%%====================================================================
%% TestResult instance primitives
%%====================================================================

-doc "Number of passing tests.".
-spec result_passed(map()) -> non_neg_integer().
result_passed(#{?BT_CLASS_TAG_KEY := 'TestResult', passed := Passed}) ->
    Passed.

-doc "Number of failing tests.".
-spec result_failed(map()) -> non_neg_integer().
result_failed(#{?BT_CLASS_TAG_KEY := 'TestResult', failed := Failed}) ->
    Failed.

-doc "Number of skipped tests.".
-spec result_skipped(map()) -> non_neg_integer().
result_skipped(#{?BT_CLASS_TAG_KEY := 'TestResult', skipped := Skipped}) ->
    Skipped.

-doc "Total test count.".
-spec result_total(map()) -> non_neg_integer().
result_total(#{?BT_CLASS_TAG_KEY := 'TestResult', total := Total}) ->
    Total.

-doc "Elapsed time in seconds.".
-spec result_duration(map()) -> float().
result_duration(#{?BT_CLASS_TAG_KEY := 'TestResult', duration := Duration}) ->
    Duration.

-doc """
Collection of failure details.

Returns a list of maps with name and error keys.
""".
-spec result_failures(map()) -> [map()].
result_failures(#{?BT_CLASS_TAG_KEY := 'TestResult', tests := Tests}) ->
    %% BT-4173: failure messages answer Strings (the stored records stay
    %% binary for `format_failure_details` splicing).
    [
        #{name => Name, error => beamtalk_primitive:string_from_binary(Error)}
     || #{name := Name, status := fail, error := Error} <- Tests
    ].

-doc "True if all tests passed.".
-spec result_has_passed(map()) -> boolean().
result_has_passed(#{?BT_CLASS_TAG_KEY := 'TestResult', failed := 0}) ->
    true;
result_has_passed(#{?BT_CLASS_TAG_KEY := 'TestResult'}) ->
    false.

-doc "Formatted summary string.".
-spec result_summary(map()) -> binary().
result_summary(#{
    ?BT_CLASS_TAG_KEY := 'TestResult',
    total := Total,
    passed := Passed,
    failed := Failed,
    skipped := Skipped,
    duration := Duration
}) ->
    case {Failed, Skipped} of
        {0, 0} ->
            beamtalk_error:chars_to_binary(
                io_lib:format(
                    "~tp tests, ~tp passed (~.1fs)", [Total, Passed, Duration]
                )
            );
        {0, _} ->
            beamtalk_error:chars_to_binary(
                io_lib:format(
                    "~tp tests, ~tp passed, ~tp skipped (~.1fs)",
                    [Total, Passed, Skipped, Duration]
                )
            );
        {_, 0} ->
            beamtalk_error:chars_to_binary(
                io_lib:format(
                    "~tp tests, ~tp passed, ~tp failed (~.1fs)",
                    [Total, Passed, Failed, Duration]
                )
            );
        _ ->
            beamtalk_error:chars_to_binary(
                io_lib:format(
                    "~tp tests, ~tp passed, ~tp skipped, ~tp failed (~.1fs)",
                    [Total, Passed, Skipped, Failed, Duration]
                )
            )
    end.

-doc """
printString representation for REPL display.

When there are failures, prints each failure with class>>method, error
message, and source location before the summary line. This matches the
output format of `beamtalk test` (CLI).
""".
-spec result_print_string(map()) -> binary().
result_print_string(#{?BT_CLASS_TAG_KEY := 'TestResult', tests := Tests} = Result) ->
    Summary = result_summary(Result),
    SummaryLine = <<"TestResult(", Summary/binary, ")">>,
    FailureLines = format_failure_details(Tests),
    case FailureLines of
        <<>> -> SummaryLine;
        _ -> <<FailureLines/binary, SummaryLine/binary>>
    end.

-doc """
Format failure details for display.

Returns a binary with one line per failure in the format:
  ✗ ClassName>>testMethod
    Error message (source_file.bt:42)
Returns an empty binary if there are no failures.
""".
-spec format_failure_details([map()]) -> binary().
format_failure_details(Tests) ->
    Failures = [T || #{status := fail} = T <- Tests],
    case Failures of
        [] ->
            <<>>;
        _ ->
            Lines = [format_single_failure(F) || F <- Failures],
            iolist_to_binary(Lines)
    end.

-doc "Format a single test failure for display.".
-spec format_single_failure(map()) -> iolist().
format_single_failure(#{name := Name, error := Error} = Entry) ->
    ClassName = maps:get(class, Entry, unknown),
    NameStr = atom_to_list(Name),
    ClassStr = atom_to_list(ClassName),
    ErrorBin =
        case is_binary(Error) of
            true -> beamtalk_primitive:ensure_utf8(Error);
            false -> beamtalk_primitive:ensure_utf8(beamtalk_primitive:print_string(Error))
        end,
    [
        "  \xe2\x9c\x97 ",
        ClassStr,
        ">>",
        NameStr,
        "\n",
        "    ",
        ErrorBin,
        "\n"
    ];
format_single_failure(#{name := Name} = Entry) ->
    %% Fallback for fail entries without an error message
    ClassName = maps:get(class, Entry, unknown),
    NameStr = atom_to_list(Name),
    ClassStr = atom_to_list(ClassName),
    [
        "  \xe2\x9c\x97 ",
        ClassStr,
        ">>",
        NameStr,
        "\n"
    ].

-doc """
Serialize a TestResult to JSON for CLI consumption.

Returns a JSON binary that can be parsed by the CLI to reconstruct the result.
Includes all test details (pass/fail/skip per test, durations, errors).

Building *and* encoding the document is guarded. `json:encode/1`
throws on any value it can't represent (notably a binary that isn't valid
UTF-8), and this runs in the one-shot test escript's boot process — an
uncaught throw there takes down the whole VM and loses *every* test's result.
On any failure we fall back to a counts-only document so one test's edge case
can't destroy the run.
""".
-spec result_to_json(map()) -> binary().
result_to_json(
    #{
        ?BT_CLASS_TAG_KEY := 'TestResult',
        total := Total,
        passed := Passed,
        failed := Failed,
        skipped := Skipped,
        duration := Duration,
        tests := Tests
    } = Result
) ->
    try
        %% Serialization is inside the `try` too: a malformed entry makes
        %% serialize_test_result/1 itself raise, and that would escape the
        %% boot process exactly like the encode failure this guards against.
        JsonStruct = #{
            <<"total">> => Total,
            <<"passed">> => Passed,
            <<"failed">> => Failed,
            <<"skipped">> => Skipped,
            <<"duration">> => Duration,
            <<"tests">> => [serialize_test_result(T) || T <- Tests]
        },
        iolist_to_binary(json:encode(with_profile_json(JsonStruct, Result)))
    catch
        Class:Reason:Stacktrace ->
            ?LOG_ERROR(
                "BUnit result JSON encoding failed (~p:~p); "
                "falling back to counts-only output: ~p",
                [Class, Reason, Stacktrace],
                #{domain => [beamtalk, stdlib]}
            ),
            degraded_result_json(Result, Reason)
    end.

-doc """
Run a whole test run under a profile (BT-6061): `Run` answers a `test_result()`;
the result comes back with a `profile` key holding the report
(`beamtalk_tracing:run_profiled/2`, value left out) of what the run cost. Used
by `beamtalk test --profile` and the REPL `test`/`test-all` ops, so both report
the same table. The stats are on for the run and restored after it.
""".
-spec profile_run(fun(() -> test_result())) -> test_result().
profile_run(Run) ->
    Report = beamtalk_tracing:run_profiled(Run, beamtalk_tracing:default_profile_top()),
    attach_profile(maps:get(value, Report), Report).

-doc "Put a profile report (its `value` left out) on a result as its `profile`.".
-spec attach_profile(test_result(), map()) -> test_result().
attach_profile(Result, Report) ->
    Result#{profile => maps:remove(value, Report)}.

-doc "Add the `profile` document to a result's JSON when the run was profiled.".
-spec with_profile_json(map(), map()) -> map().
with_profile_json(Json, #{profile := Report}) ->
    Json#{<<"profile">> => beamtalk_tracing:profile_json(Report)};
with_profile_json(Json, _Result) ->
    Json.

-doc """
Counts-only JSON used when the full result document can't be encoded.

Every field is coerced to a number or a valid-UTF-8 binary first, so this
document cannot itself fail to encode — it is the last line of defence before
the escript would die with no results at all.
""".
-spec degraded_result_json(map(), term()) -> binary().
degraded_result_json(Result, Reason) ->
    Note = beamtalk_error:chars_to_binary(
        io_lib:format(
            "Per-test details omitted: the BUnit runner could not encode them as JSON (~tp)",
            [Reason]
        )
    ),
    Count = fun(Key) -> safe_number(maps:get(Key, Result, 0)) end,
    iolist_to_binary(
        json:encode(#{
            <<"total">> => Count(total),
            <<"passed">> => Count(passed),
            <<"failed">> => Count(failed),
            <<"skipped">> => Count(skipped),
            <<"duration">> => Count(duration),
            <<"tests">> => [],
            <<"encodingError">> => beamtalk_primitive:ensure_utf8(Note)
        })
    ).

-doc "Pass numbers through, replace anything else with 0.".
-spec safe_number(term()) -> number().
safe_number(N) when is_number(N) -> N;
safe_number(_) -> 0.

-doc "Serialize a single test result.".
-spec serialize_test_result(map()) -> map().
serialize_test_result(#{name := Name, status := Status} = Test) ->
    Base0 = #{
        <<"name">> => atom_to_binary(Name, utf8),
        <<"status">> => atom_to_binary(Status, utf8)
    },
    Base =
        case Test of
            #{class := ClassName} when is_atom(ClassName) ->
                Base0#{<<"class">> => atom_to_binary(ClassName, utf8)};
            _ ->
                Base0
        end,
    case Test of
        #{error := Error} ->
            Base1 = Base#{<<"error">> => error_text(Error)},
            case Test of
                #{frames := Frames} when is_list(Frames) ->
                    Base1#{<<"frames">> => [serialize_frame(F) || F <- Frames]};
                _ ->
                    Base1
            end;
        _ ->
            Base
    end.

-doc """
Serialize one structured stack frame (BT-4355): Beamtalk terms only —
`class`, `selector`, `class_side` (the text's `Class class>>selector`),
`kind` (`beamtalk`, or `unresolved` for a `bt@...` module the class table
cannot resolve, whose `class` is then the raw module), `block`, `file` (null
when unknown), `line` (null when unknown) and `repeat`. Since ADR 0139
(decision 4) a frame also carries both forms: `display`, the raw `module`,
`function` and `arity`, and the `hidden` flag, all from
`beamtalk_stack_frame:structured_frame/1`.
""".
-spec serialize_frame(map()) -> map().
serialize_frame(#{class := Class, selector := Selector, block := Block} = Frame) ->
    Base = #{
        <<"class">> => beamtalk_primitive:ensure_utf8(Class),
        <<"selector">> => beamtalk_primitive:ensure_utf8(Selector),
        <<"class_side">> => maps:get(class_side, Frame, false),
        <<"kind">> => atom_to_binary(maps:get(kind, Frame, beamtalk), utf8),
        <<"block">> => Block,
        <<"file">> => null_if_nil(maps:get(file, Frame, nil)),
        <<"line">> => null_if_nil(maps:get(line, Frame, nil)),
        <<"repeat">> => maps:get(repeat, Frame, 1)
    },
    Frame1 = maps:get(structured, Frame, #{}),
    maps:merge(Base, maps:with(?RAW_FRAME_KEYS, Frame1)).

-spec null_if_nil(term()) -> term().
null_if_nil(nil) -> null;
null_if_nil(File) when is_binary(File) -> beamtalk_primitive:ensure_utf8(File);
null_if_nil(Other) -> Other.

-doc "A failed test's error as UTF-8 text (a binary as-is, anything else printed).".
-spec error_text(term()) -> binary().
error_text(Error) when is_binary(Error) ->
    beamtalk_primitive:ensure_utf8(Error);
error_text(Error) ->
    beamtalk_primitive:ensure_utf8(beamtalk_primitive:print_string(Error)).

%%====================================================================
%% Internal: test execution (uses class registry, not module_info)
%%====================================================================

-doc """
Run one TestCase class from an EUnit wrapper and report it in the structured
`FAIL`/`RESULTS:` format of `beamtalk_stdlib_test:report_results/2`.

`beamtalk test-docs` generates one such wrapper (named `EunitModule`) per
TestCase class in a markdown `<!-- btfixture: -->` file (BT-3927), so the
fixture's test methods run in the same EUnit batch as the chapter's `// =>`
assertions. Raises (failing the EUnit test) when any test method fails.
""".
-spec run_class_for_eunit(atom(), atom()) -> ok | no_return().
run_class_for_eunit(EunitModule, ClassName) ->
    #{tests := Tests} = run_class_by_name(ClassName),
    beamtalk_stdlib_test:report_results(EunitModule, [eunit_result(T) || T <- Tests]).

-doc "Map one BUnit test entry to a `beamtalk_stdlib_test:report_results/2` result.".
-spec eunit_result(map()) -> tuple().
eunit_result(#{name := Name, class := ClassName, status := Status} = Test) ->
    Location = iolist_to_binary([
        atom_to_binary(ClassName, utf8), <<">>">>, atom_to_binary(Name, utf8)
    ]),
    case Status of
        pass -> {pass, Location};
        skip -> {skip, Location};
        fail -> {test_failure, Location, error_text(maps:get(error, Test, <<"failed">>))}
    end.

-doc """
Run all tests in a named class.

Discovers test methods via the class gen_server (not module_info,
which is unavailable on Core Erlang compiled modules from .bt files).
Public so op handlers can call it directly by class name atom.
""".
-spec run_class_by_name(atom()) -> test_result().
run_class_by_name(ClassName) ->
    {TestMethods, FlatMethods, Module} = discover_methods_via_registry(ClassName),
    case TestMethods of
        [] ->
            make_test_result(0, 0, 0, 0, 0.0, []);
        _ ->
            StartTime = erlang:monotonic_time(millisecond),
            Results = beamtalk_test_case:run_suite_lifecycle(
                ClassName,
                Module,
                FlatMethods,
                TestMethods,
                fun(SuiteFixture) ->
                    [
                        beamtalk_test_case:run_test_method(
                            ClassName, Module, Method, FlatMethods, SuiteFixture
                        )
                     || Method <- TestMethods
                    ]
                end
            ),
            EndTime = erlang:monotonic_time(millisecond),
            Duration = (EndTime - StartTime) / 1000.0,
            Structured = beamtalk_test_case:structure_results(ClassName, Results, Duration),
            structured_to_test_result(Structured)
    end.

-doc "Run a single test method in a class by name.".
-spec run_method_by_name(atom(), atom()) -> map().
run_method_by_name(ClassName, TestName) ->
    {_TestMethods, FlatMethods, Module} = discover_methods_via_registry(ClassName),
    StartTime = erlang:monotonic_time(millisecond),
    Results = beamtalk_test_case:run_suite_lifecycle(
        ClassName,
        Module,
        FlatMethods,
        [TestName],
        fun(SuiteFixture) ->
            [
                beamtalk_test_case:run_test_method(
                    ClassName, Module, TestName, FlatMethods, SuiteFixture
                )
            ]
        end
    ),
    EndTime = erlang:monotonic_time(millisecond),
    Duration = (EndTime - StartTime) / 1000.0,
    Structured = beamtalk_test_case:structure_results(ClassName, Results, Duration),
    structured_to_test_result(Structured).

-doc """
Discover methods and module via class registry gen_server.

Returns `beamtalk_test_case:class_test_plan/1`'s
{TestMethods, FlatMethods, Module}, where:
- TestMethods is the sorted list of test* selectors, inherited ones included
  (see `beamtalk_test_case:test_class_selectors/1`)
- FlatMethods is a map of all methods (for setUp/tearDown detection)
- Module is the authoritative BEAM module atom from the class gen_server

Using Module from gen_server state (rather than resolve_module/1) ensures
we use the exact module atom the class was compiled with, avoiding the
"setUp failed: error:undef" misdiagnosis when module naming differs.
Raises a structured error if the class is not registered.
""".
-spec discover_methods_via_registry(atom()) -> {[atom()], map(), atom()}.
discover_methods_via_registry(ClassName) ->
    case beamtalk_class_registry:whereis_class(ClassName) of
        undefined ->
            Msg = beamtalk_error:chars_to_binary(
                io_lib:format("Class '~ts' not found in class registry", [ClassName])
            ),
            Error0 = beamtalk_error:new(class_not_found, 'TestRunner'),
            Error1 = beamtalk_error:with_selector(Error0, 'run:'),
            Error2 = beamtalk_error:with_message(Error1, Msg),
            beamtalk_error:raise(Error2);
        _ClassPid ->
            %% Own and inherited (below TestCase) selectors: BT-3768.
            beamtalk_test_case:class_test_plan(ClassName)
    end.

%%====================================================================
%% Internal helpers
%%====================================================================

-doc """
Check whether a class's source file matches the given path.

Looks up the class in the registry, reads its module's beamtalk_source
attribute, and checks if the stored path ends with FilePath.
Returns false if the class is not registered or has no source attribute.

Caveat: this is reachable from inside an ADR 0109 foreign-process block
(directly, or via the unrestricted `Erlang <module>` FFI gateway), so it
resolves the module via `beamtalk_object_class:module_name_safe/1` rather
than an unsafe `gen_server:call`-based precheck. That means the
`noproc`/`timeout` catches below cannot detect a class process killed via an
untrappable `kill` signal before `terminate/2` ran — see
`module_name_safe/1`'s doc for the full explanation.
""".
-spec class_source_matches(atom(), binary()) -> boolean().
class_source_matches(ClassName, FilePath) ->
    case beamtalk_class_registry:whereis_class(ClassName) of
        undefined ->
            false;
        ClassPid ->
            try
                ModuleName = beamtalk_object_class:module_name_safe(ClassPid),
                case beamtalk_reflection:source_file_from_module(ModuleName) of
                    nil -> false;
                    StoredPath -> path_suffix_match(StoredPath, FilePath)
                end
            catch
                exit:{noproc, _} -> false;
                exit:{timeout, _} -> false
            end
    end.

-doc """
Check whether Stored (absolute) ends with Suffix (relative or absolute).

Both inputs are normalised before comparison: separators to forward slashes,
so that Windows-style stored paths (backslash separators from canonicalize)
and Unix-style suffix arguments both work correctly, and a leading drive
letter to lower case, because `load-project` records `c:/...` (win32
`filename:absname/1` lower-cases it) while a native caller such as the MCP
`test` tool sends `C:\...` (BT-5664). Exact match, or the stored path ends
with "/Suffix" (path-boundary safe).
""".
-spec path_suffix_match(binary(), binary()) -> boolean().
path_suffix_match(Stored, Suffix) when is_binary(Stored), is_binary(Suffix) ->
    StoredStr = normalize_path(binary_to_list(Stored)),
    SuffixStr = normalize_path(binary_to_list(Suffix)),
    SL = length(StoredStr),
    SuffL = length(SuffixStr),
    StoredStr =:= SuffixStr orelse
        (SL > SuffL andalso
            lists:suffix(SuffixStr, StoredStr) andalso
            lists:nth(SL - SuffL, StoredStr) =:= $/).

-doc """
Normalise separators (see `normalize_separators/1`) and, on Windows only,
lower-case a leading drive letter (`C:/` -> `c:/`, the spelling win32
`filename` functions produce). Elsewhere `C:` is an ordinary directory name,
distinct from `c:`.
""".
-spec normalize_path(string()) -> string().
normalize_path(S) ->
    fold_drive_letter(os:type(), normalize_separators(S)).

-spec fold_drive_letter({atom(), atom()}, string()) -> string().
fold_drive_letter({win32, _}, [D, $:, $/ | Rest]) when D >= $A, D =< $Z ->
    [D + ($a - $A), $:, $/ | Rest];
fold_drive_letter(_OsType, S) ->
    S.

-doc """
Normalise path separators to forward slash.

Converts backslashes to forward slashes so that Windows paths stored in
the beamtalk_source module attribute compare correctly against Unix-style
relative paths passed by callers.
""".
-spec normalize_separators(string()) -> string().
normalize_separators(S) ->
    [
        case C of
            $\\ -> $/;
            _ -> C
        end
     || C <- S
    ].

-doc "Convert a structured result map to a TestResult tagged map.".
-spec structured_to_test_result(map()) -> map().
structured_to_test_result(#{
    total := T,
    passed := P,
    failed := F,
    skipped := S,
    duration := D,
    tests := Tests
}) ->
    make_test_result(T, P, F, S, D, Tests).

-doc """
Extract class name from a class reference: a class object
`{'$beamtalk_class', ClassName, Pid}` names its class in element 2.
""".
-spec extract_class_name(beamtalk_class_object:class_object()) -> atom().
extract_class_name({?BT_CLASS_OBJECT_TAG, ClassName, _Pid}) when is_atom(ClassName) ->
    ClassName;
extract_class_name(ClassRef) ->
    raise_invalid_class_ref(ClassRef).

-doc "Raise a structured error for an invalid class reference tuple.".
-spec raise_invalid_class_ref(term()) -> no_return().
raise_invalid_class_ref(ClassRef) ->
    Msg = beamtalk_error:chars_to_binary(
        io_lib:format(
            "expected a class reference (a class object), got: ~tp",
            [ClassRef]
        )
    ),
    beamtalk_error:raise_type_error_message('TestRunner', 'run:', Msg).

-doc "Create a TestResult tagged map.".
-spec make_test_result(
    non_neg_integer(),
    non_neg_integer(),
    non_neg_integer(),
    non_neg_integer(),
    float(),
    list()
) -> test_result().
make_test_result(Total, Passed, Failed, Skipped, Duration, Tests) ->
    #{
        ?BT_CLASS_TAG_KEY => 'TestResult',
        total => Total,
        passed => Passed,
        failed => Failed,
        skipped => Skipped,
        duration => Duration,
        tests => Tests
    }.

-doc "Aggregate results from multiple classes into a single TestResult.".
-spec aggregate_results([test_result()]) -> test_result().
aggregate_results(ClassResults) ->
    {TotalSum, PassedSum, FailedSum, SkippedSum, DurationSum, RevTests} =
        lists:foldl(
            fun(
                #{
                    total := T,
                    passed := P,
                    failed := F,
                    skipped := S,
                    duration := D,
                    tests := Tests
                },
                {TAcc, PAcc, FAcc, SAcc, DAcc, TestsAcc}
            ) ->
                {TAcc + T, PAcc + P, FAcc + F, SAcc + S, DAcc + D, lists:reverse(Tests, TestsAcc)}
            end,
            {0, 0, 0, 0, 0.0, []},
            ClassResults
        ),
    make_test_result(
        TotalSum,
        PassedSum,
        FailedSum,
        SkippedSum,
        DurationSum,
        lists:reverse(RevTests)
    ).

%%====================================================================
%% Internal: concurrent test execution
%%====================================================================

-doc """
Partition classes into concurrent (default) and serial sets.

Queries each class's `serial` class method. Classes returning `true`
go into the serial list; all others are concurrent.
""".
-spec partition_classes([atom()]) -> {[atom()], [atom()]}.
partition_classes(Classes) ->
    lists:partition(
        fun(ClassName) -> not is_serial(ClassName) end,
        Classes
    ).

-doc """
Check whether a class declares `serial => true`.

Sends the `serial` class method message to the class process.
Returns `false` if the class is not registered or doesn't respond.
""".
-spec is_serial(atom()) -> boolean().
is_serial(ClassName) ->
    case beamtalk_class_registry:whereis_class(ClassName) of
        undefined ->
            false;
        ClassPid ->
            try
                beamtalk_object_class:class_send(ClassPid, serial, []) =:= true
            catch
                _:_ -> false
            end
    end.

-doc """
Run test classes concurrently with bounded parallelism.

Spawns up to MaxJobs processes at a time, each running one test class.
Collects results via message passing as each process completes.
""".
-spec run_classes_concurrent([atom()], pos_integer()) -> [test_result()].
run_classes_concurrent([], _MaxJobs) ->
    [];
run_classes_concurrent(Classes, MaxJobs) ->
    Ref = make_ref(),
    Total = length(Classes),
    {Initial, Rest} = safe_split(MaxJobs, Classes),
    %% Start initial batch with monitors
    PidMap = lists:foldl(
        fun(ClassName, Acc) ->
            {Pid, MonRef} = spawn_class_worker(ClassName, self(), Ref),
            Acc#{MonRef => ClassName, Pid => MonRef}
        end,
        #{},
        Initial
    ),
    %% Run the feed-and-collect loop
    run_concurrent_loop(Rest, Ref, self(), Total, [], PidMap).

-doc """
Feed remaining classes as workers complete, collecting all results.

Each time a result arrives, we spawn the next class (if any remain)
and accumulate the result. Handles 'DOWN' messages for workers that
die without sending a result (OOM, kill signal, etc.) to prevent
indefinite hangs.
""".
-spec run_concurrent_loop([atom()], reference(), pid(), non_neg_integer(), [map()], map()) ->
    [map()].
run_concurrent_loop(_Remaining, _Ref, _Self, 0, Acc, _PidMap) ->
    lists:reverse(Acc);
run_concurrent_loop(Remaining, Ref, Self, Expected, Acc, PidMap) ->
    receive
        {Ref, Result} ->
            %% Spawn next class if any remain
            case Remaining of
                [Next | Rest] ->
                    {Pid, MonRef} = spawn_class_worker(Next, Self, Ref),
                    NewPidMap = PidMap#{MonRef => Next, Pid => MonRef},
                    run_concurrent_loop(Rest, Ref, Self, Expected - 1, [Result | Acc], NewPidMap);
                [] ->
                    run_concurrent_loop([], Ref, Self, Expected - 1, [Result | Acc], PidMap)
            end;
        {'DOWN', _MonRef, process, _Pid, normal} ->
            %% Worker exited normally after sending its result — ignore
            run_concurrent_loop(Remaining, Ref, Self, Expected, Acc, PidMap);
        {'DOWN', MonRef, process, _Pid, Reason} ->
            %% Worker died without sending a result — synthesize a failure
            ClassName = maps:get(MonRef, PidMap, unknown_class),
            ErrMsg = <<"Test worker crashed: ", (beamtalk_primitive:print_string(Reason))/binary>>,
            Result = make_test_result(
                1,
                0,
                1,
                0,
                0.0,
                [#{name => ClassName, status => fail, error => ErrMsg}]
            ),
            case Remaining of
                [Next | Rest] ->
                    {NewPid, NewMonRef} = spawn_class_worker(Next, Self, Ref),
                    NewPidMap = PidMap#{NewMonRef => Next, NewPid => NewMonRef},
                    run_concurrent_loop(Rest, Ref, Self, Expected - 1, [Result | Acc], NewPidMap);
                [] ->
                    run_concurrent_loop([], Ref, Self, Expected - 1, [Result | Acc], PidMap)
            end
    end.

-doc """
Spawn a monitored worker process to run a test class.

Uses spawn_monitor so the runner detects worker crashes (OOM, kill,
etc.) that bypass the try/catch. Returns {Pid, MonitorRef}.
The worker still catches trapped exceptions to produce friendly errors.

A worker never outlives its runner (BT-5189): a watcher kills it when the
runner dies first. A cancelled run — the LiveView IDE's test-run Stop kills
the runner — would otherwise leave every in-flight class running to the end,
mutating the image behind a pane that says the run stopped.
""".
-spec spawn_class_worker(atom(), pid(), reference()) -> {pid(), reference()}.
spawn_class_worker(ClassName, Parent, Ref) ->
    {Pid, MonRef} = spawn_class_worker_process(ClassName, Parent, Ref),
    _ = spawn(fun() -> kill_with_runner(Parent, Pid) end),
    {Pid, MonRef}.

-doc """
Kill `Worker` if `Runner` dies before it; return once either is gone. A
process already gone when monitored yields an immediate `noproc` `DOWN`, so
neither ordering race leaves the worker running or this watcher waiting.
""".
-spec kill_with_runner(pid(), pid()) -> ok.
kill_with_runner(Runner, Worker) ->
    RunnerRef = erlang:monitor(process, Runner),
    WorkerRef = erlang:monitor(process, Worker),
    receive
        {'DOWN', WorkerRef, process, Worker, _} ->
            erlang:demonitor(RunnerRef, [flush]),
            ok;
        {'DOWN', RunnerRef, process, Runner, _} ->
            exit(Worker, kill),
            erlang:demonitor(WorkerRef, [flush]),
            ok
    end.

-spec spawn_class_worker_process(atom(), pid(), reference()) -> {pid(), reference()}.
spawn_class_worker_process(ClassName, Parent, Ref) ->
    spawn_monitor(fun() ->
        Result =
            try
                run_class_by_name(ClassName)
            catch
                Class:Reason:ST ->
                    ErrMsg = beamtalk_error:chars_to_binary(
                        io_lib:format("Test class crashed: ~tp:~tp~n~tp", [Class, Reason, ST])
                    ),
                    make_test_result(
                        1,
                        0,
                        1,
                        0,
                        0.0,
                        [#{name => ClassName, status => fail, error => ErrMsg}]
                    )
            end,
        Parent ! {Ref, Result}
    end).

-doc "Split a list at position N, clamping to list length.".
-spec safe_split(non_neg_integer(), [T]) -> {[T], [T]} when T :: term().
safe_split(N, List) ->
    case length(List) of
        Len when Len =< N -> {List, []};
        _ -> lists:split(N, List)
    end.

%%====================================================================
%% FFI shims — (Erlang beamtalk_test_runner) dispatch
%%====================================================================

%% runAll → runAll/0  (TestRunner runAll)
-spec runAll() -> test_result().
runAll() -> run_all().

%% runAll: → runAll/1  (TestRunner runAll: maxJobs)
-spec runAll(non_neg_integer()) -> test_result().
runAll(MaxJobs) -> run_all(MaxJobs).

%% run: → run/1  (TestRunner run: testClass)
-spec run(beamtalk_object()) -> test_result().
run(TestClass) -> run_class(TestClass).

%% run:method: → run/2  (TestRunner run: testClass method: testName)
-spec run(beamtalk_object(), Method :: atom()) -> test_result().
run(TestClass, TestName) -> run_method(TestClass, TestName).

%% TestResult instance shims — passed: → passed/1, etc.
-spec passed(test_result()) -> non_neg_integer().
passed(Self) -> result_passed(Self).
-spec failed(test_result()) -> non_neg_integer().
failed(Self) -> result_failed(Self).
-spec skipped(test_result()) -> non_neg_integer().
skipped(Self) -> result_skipped(Self).
-spec total(test_result()) -> non_neg_integer().
total(Self) -> result_total(Self).
-spec duration(test_result()) -> float().
duration(Self) -> result_duration(Self).
-spec failures(test_result()) -> [map()].
failures(Self) -> result_failures(Self).
-spec hasPassed(test_result()) -> boolean().
hasPassed(Self) -> result_has_passed(Self).
-spec summary(test_result()) -> beamtalk_string:t().
%% BT-4173: user-facing text answers Strings; the raw builders stay binary
%% for internal splicing.
summary(Self) -> beamtalk_primitive:string_from_binary(result_summary(Self)).
-spec printString(test_result()) -> beamtalk_string:t().
printString(Self) -> beamtalk_primitive:string_from_binary(result_print_string(Self)).

%%====================================================================
%% Module loading with on_load failure reporting
%%====================================================================

-doc """
Load a module via code:ensure_loaded/1, logging a warning via OTP logger
if loading fails (e.g., on_load hook crashes). This replaces bare
code:ensure_loaded/1 calls in the test harness eval command so that
class on_load failures are reported instead of silently ignored.
""".
-spec ensure_loaded_or_warn(module()) -> ok.
ensure_loaded_or_warn(Module) ->
    case code:ensure_loaded(Module) of
        {module, _} ->
            ok;
        {error, Reason} ->
            ?LOG_WARNING(
                #{event => test_module_load_failed, module => Module, reason => Reason},
                #{domain => [beamtalk, stdlib]}
            ),
            ok
    end.
