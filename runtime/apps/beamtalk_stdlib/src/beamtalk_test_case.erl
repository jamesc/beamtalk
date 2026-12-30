%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_case).

%%% **DDD Context:** Object System Context

-moduledoc """
TestCase primitive implementations for BUnit test framework.

This module provides the runtime support for TestCase assertion methods.
All assertions create structured #beamtalk_error{} records with kind
`assertion_failed` when they fail.

Part of ADR 0014: BUnit — Beamtalk Test Framework (Phase 2).
""".
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_runtime/include/beamtalk_max_timeout.hrl").
-include_lib("kernel/include/logger.hrl").

%% Per-test timeout, ms (BT-6080). Far above the slowest BUnit test; see
%% docs/development/testing-strategy.md § Test timeouts.
-define(DEFAULT_TEST_TIMEOUT_MS, 30000).
%% Property defaults (ADR 0163 decision 2): cases per property, and the
%% per-case deadline in ms.
-define(DEFAULT_PROPERTY_CASES, 100).
-define(DEFAULT_PROPERTY_CASE_LIMIT_MS, 1000).
%% The process dictionary of a test process: the selector under test, and the
%% number of `forAll:` calls the test has made (the `k` of a property's name).
-define(PD_TEST_SELECTOR, beamtalk_test_selector).
-define(PD_PROPERTY_ORDINAL, beamtalk_property_ordinal).
%% The property context the runner gives a test process (ADR 0163 decision 3):
%% `{RunnerPid, Ref}`, the same pair the runner uses for the result.
-define(PD_PROPERTY_CTX, beamtalk_property_ctx).
%% The property options of the run this process belongs to (ADR 0163 decision
%% 3, BT-6454): `#{seed, cases, replay}`. The runner copies its own into each
%% test process it starts; with none, the application env of `beamtalk_stdlib`
%% (`property_seed`, `property_cases`) gives the seed and case count.
-define(PD_PROPERTY_OPTIONS, beamtalk_property_options).
%% Who hears of each test that ends in this process (BT-7497).
-define(PD_LISTENER, beamtalk_test_listener).
%% The options of a plain `run:`: base seed 0, no case override, no replay (ADR 0163 decision 3).
-define(DEFAULT_PROPERTY_OPTIONS, #{seed => 0, cases => undefined, replay => undefined}).
%% What a property that failed on its own (not at the runner's deadline) leaves
%% for the runner: the `property` object of the test's `fail` entry (BT-6454).
-define(PD_PROPERTY_FAILURE, beamtalk_property_failure).
%% Set when a replay ran the property its token names, so a test that passes
%% without reaching it is not reported as a pass.
-define(PD_REPLAY_REACHED, beamtalk_property_replay_reached).
%% When the last `shrunk` progress message went out (monotonic ms): at most one
%% per `?SHRUNK_MESSAGE_INTERVAL_MS`.
-define(PD_SHRUNK_SENT_AT, beamtalk_property_shrunk_sent_at).
-define(SHRUNK_MESSAGE_INTERVAL_MS, 100).
%% How long a test waits for the runner's answer to a property `start`.
-define(DEADLINE_REPLY_MS, 5000).
%% The most a property test's deadline may be extended to, ms from the test's
%% start (decision 3: `--property-timeout-cap`, default the 30 s test timeout).
-define(DEFAULT_PROPERTY_TIMEOUT_CAP_MS, 30000).

-type test_outcome() ::
    {pass, atom()}
    | {fail, atom(), binary()}
    | {fail, atom(), binary(), [map()]}
    | {fail, atom(), binary(), [map()], map()}
    | {skip, atom(), binary()}.
-export_type([test_outcome/0]).

%% What a listener hears (`with_listener/2`): of each test that ends, and of each class with all of
%% its tests, also those that did not run because `setUpOnce` failed. A test is as in a TestResult.
-type news() :: {test, map()} | {class, atom(), [map()]}.
-type listener() :: fun((news()) -> term()).
-export_type([news/0, listener/0]).
%% A test outcome with the milliseconds it took.
-type timed_result() :: {test_outcome(), non_neg_integer()}.
%% One test of a structured result (`structure_results/3`).
-type structured_test() :: #{
    name := atom(),
    class := atom(),
    status := pass | fail | skip,
    error => binary(),
    frames => [map()],
    property => map(),
    reason => binary(),
    duration => float()
}.
%% A class's results as a map, for JSON encoding and `TestResult`.
-type structured_result() :: #{
    class := atom(),
    total := non_neg_integer(),
    passed := non_neg_integer(),
    failed := non_neg_integer(),
    skipped := non_neg_integer(),
    duration := float(),
    tests := [structured_test()]
}.

-export([
    should_raise/2,
    fail/1,
    skip/1,
    execute_tests/5,
    run_timed/4,
    summary_line/5,
    find_test_classes/0,
    find_tests_to_run/0,
    is_test_selector/1,
    is_sample_file/1,
    test_class_selectors/1,
    class_test_plan/1,
    spawn_test_execution/6,
    %% Exported for beamtalk_test_runner
    run_test_method/4,
    run_test_method/5,
    run_test_method_limited/6,
    kill_with_runner/2,
    run_test_method_timed/5,
    structure_timed_results/3,
    structure_results/3,
    resolve_module/1,
    %% Exported for testing
    is_valid_setUp_result/2,
    resolve_timeout/2,
    resolve_class_setting/4,
    timeout_message/3,
    property_announce/3,
    property_progress/1,
    property_options/0,
    with_property_options/2,
    with_listener/2,
    listener/0,
    tell/1,
    bad_token_text/1
]).

%% FFI shims for (Erlang beamtalk_test_case) dispatch
-export([
    should/2,
    skipTest/1,
    allowUnknownCast/1,
    suiteFixture/1,
    propertyCheck/4,
    propertyCheck2/4,
    propertyAssume/1
]).

-ifdef(TEST).
%% Exported for testing stack trace formatting
-export([
    replay_token_target/3,
    format_stacktrace/1,
    stack_frames/1,
    failure_stacktrace/3,
    source_snippet/2,
    test_failure/4,
    test_failure_untraced/4
]).
-endif.

-doc """
Assert that a block raises an error of the specified kind.

Executes the block and verifies that it raises an error with the
given kind atom. If the block completes normally or raises a different
kind of error, the assertion fails.

Example:
  Block = fun() -> error(my_error) end,
  should_raise(Block, my_error)  % => passes

Note: Block is a zero-argument Erlang fun in Core Erlang codegen.
""".
-spec should_raise(fun(() -> term()), atom()) -> 'nil'.
should_raise(Block, ExpectedKind) when is_function(Block, 0), is_atom(ExpectedKind) ->
    try Block() of
        _ ->
            % Block completed without error
            NoRaiseErr0 = beamtalk_error:new(assertion_failed, 'TestCase'),
            NoRaiseErr1 = beamtalk_error:with_selector(NoRaiseErr0, 'should:raise:'),
            NoRaiseMsg = beamtalk_error:chars_to_binary(
                io_lib:format("Expected block to raise ~ts but it completed normally", [
                    ExpectedKind
                ])
            ),
            NoRaiseErr2 = beamtalk_error:with_message(NoRaiseErr1, NoRaiseMsg),
            NoRaiseErr3 = beamtalk_error:with_details(NoRaiseErr2, #{
                expected_kind => ExpectedKind, actual => completed
            }),
            beamtalk_error:raise(NoRaiseErr3)
    catch
        Class:Exception:Stack ->
            %% BT-3930: classify with the same normalisation `on:do:` uses
            %% (beamtalk_exception_handler:ensure_wrapped/3), so a raw Erlang
            %% error such as {badkey, K} reports the same kind (key_error) here
            %% as `e kind` does inside `on:do:`.
            ActualKind = wrapped_error_kind(Class, Exception, Stack),
            %% extract_error_kind/1 is kept only as a legacy alias so existing
            %% `should: [...] raise: #badarith` (raw atom) assertions still pass.
            case
                ExpectedKind =:= ActualKind orelse ExpectedKind =:= extract_error_kind(Exception)
            of
                true ->
                    nil;
                false ->
                    MismatchErr0 = beamtalk_error:new(assertion_failed, 'TestCase'),
                    MismatchErr1 = beamtalk_error:with_selector(MismatchErr0, 'should:raise:'),
                    MismatchMsg = beamtalk_error:chars_to_binary(
                        io_lib:format("Expected error kind ~ts but got ~ts", [
                            ExpectedKind, ActualKind
                        ])
                    ),
                    MismatchErr2 = beamtalk_error:with_message(MismatchErr1, MismatchMsg),
                    MismatchErr3 = beamtalk_error:with_details(MismatchErr2, #{
                        expected_kind => ExpectedKind, actual_kind => ActualKind
                    }),
                    beamtalk_error:raise(MismatchErr3)
            end
    end;
should_raise(Block, ExpectedKind) ->
    Message =
        case {is_function(Block, 0), is_atom(ExpectedKind)} of
            {false, _} ->
                <<"Expected a zero-argument block, got: ",
                    (beamtalk_primitive:print_string(Block))/binary>>;
            {_, false} ->
                iolist_to_binary(
                    [
                        <<"Expected an error kind atom, got: ">>,
                        beamtalk_primitive:print_string(ExpectedKind)
                    ]
                )
        end,
    beamtalk_error:raise_type_error_message('TestCase', 'should:raise:', Message).

-doc """
Unconditionally fail with a message.

Always raises an assertion_failed error with the given message.
Used when a test detects an invariant violation.

Example:
  fail(<<"This should not happen">>)
""".
-spec fail(term()) -> no_return().
fail(Message) ->
    Error0 = beamtalk_error:new(assertion_failed, 'TestCase'),
    Error1 = beamtalk_error:with_selector(Error0, 'fail:'),
    Error2 = beamtalk_error:with_message(Error1, reason_text(Message)),
    beamtalk_error:raise(Error2).

%% The text of a `fail:`/`skip:` argument (BT-5806). A String is the tagged
%% `{beamtalk_string, Bin}` and its text is `Bin`, not its printString (which
%% adds quotes); a Symbol is its name; a bare binary (a Binary) is its bytes;
%% any other value is its printString. Bytes that are not valid UTF-8 (a
%% Binary, or a String built unchecked) give their printString (hex) instead,
%% so the reason is always valid text the `test` op can encode (BT-5837).
-spec reason_text(term()) -> binary().
reason_text({beamtalk_string, Bin}) when is_binary(Bin) -> bytes_text(Bin);
reason_text(Reason) when is_binary(Reason) -> bytes_text(Reason);
reason_text(Reason) when is_atom(Reason) -> beamtalk_text:to_binary(Reason);
reason_text(Reason) -> beamtalk_primitive:print_string(Reason).

-spec bytes_text(binary()) -> binary().
bytes_text(Bin) ->
    case beamtalk_primitive:is_utf8(Bin) of
        true -> Bin;
        false -> beamtalk_primitive:print_string(Bin)
    end.

-doc """
Signal that the current test should be skipped.

Throws {bunit_skip, Reason}, caught by run_test_method_body/4 as a {skip, ...}
result. A skipped test is neither a pass nor a failure.

Example:
  skip(<<"Unix only">>)
""".
-spec skip(term()) -> no_return().
skip(Reason) ->
    throw({bunit_skip, reason_text(Reason)}).

-doc """
Execute tests from class-side dispatch.

Called from `spawn_test_execution/6`, with the Selector (runAll | 'run:' |
'run:replay:'), Args, ClassName, Module and FlatMethods.
This is the only `TestCase runAll` / `run:` implementation: class dispatch
intercepts both selectors (`test_spawn`) and never enters their `.bt` bodies.
""".
-spec execute_tests(atom(), list(), atom(), atom(), map()) -> binary().
execute_tests(runAll, _Args, ClassName, Module, FlatMethods) ->
    case discover_test_methods(FlatMethods) of
        [] ->
            beamtalk_error:chars_to_binary(
                io_lib:format("No test methods found in ~ts", [ClassName])
            );
        TestMethods ->
            format_run(run_timed(ClassName, Module, FlatMethods, TestMethods))
    end;
execute_tests('run:', [TestMethodName], ClassName, Module, FlatMethods) ->
    case maps:is_key(TestMethodName, FlatMethods) of
        false ->
            beamtalk_error:chars_to_binary(
                io_lib:format("Method '~ts' not found in ~ts", [TestMethodName, ClassName])
            );
        true ->
            %% ADR 0163 decision 3: a plain `run:` uses the defaults (base seed 0, each
            %% property's own count), whatever the enclosing run was given. A soak
            %% (`--property-cases N`) must not change what a test of the engine asserts.
            with_property_options(?DEFAULT_PROPERTY_OPTIONS, fun() ->
                format_run(run_timed(ClassName, Module, FlatMethods, [TestMethodName]))
            end)
    end;
execute_tests('run:replay:', [TestMethodName, Token0], ClassName, Module, FlatMethods) ->
    Token = beamtalk_text:to_binary(Token0),
    case maps:is_key(TestMethodName, FlatMethods) of
        false ->
            beamtalk_error:chars_to_binary(
                io_lib:format("Method '~ts' not found in ~ts", [TestMethodName, ClassName])
            );
        true ->
            case replay_token_target(Token, ClassName, TestMethodName) of
                ok ->
                    with_property_options(
                        maps:merge(?DEFAULT_PROPERTY_OPTIONS, #{replay => Token}), fun() ->
                            format_run(run_timed(ClassName, Module, FlatMethods, [TestMethodName]))
                        end
                    );
                {error, Message} ->
                    Message
            end
    end.

%% A token names the test it was made in; `run:replay:` runs that test only.
-spec replay_token_target(binary(), atom(), atom()) -> ok | {error, binary()}.
replay_token_target(Token, ClassName, TestMethodName) ->
    Want = {atom_to_binary(ClassName, utf8), atom_to_binary(TestMethodName, utf8)},
    case beamtalk_property:decode_token(Token) of
        {ok, {Class, Selector, _K}, _Choices} when {Class, Selector} =:= Want ->
            ok;
        {ok, {Class, Selector, _K}, _Choices} ->
            {error,
                beamtalk_error:chars_to_binary(
                    io_lib:format("The replay token is for ~ts>>~ts, not ~ts>>~ts", [
                        Class, Selector, element(1, Want), element(2, Want)
                    ])
                )};
        {error, Reason} ->
            {error, bad_token_text(Reason)}
    end.

-doc "The message for a replay token `beamtalk_property:decode_token/1` rejected.".
-spec bad_token_text(term()) -> binary().
bad_token_text(Reason) ->
    beamtalk_error:format_text("Invalid property replay token: ~tp", [Reason]).

-spec format_run({[timed_result()], float()}) -> binary().
format_run({Timed, Duration}) ->
    format_results(untimed(Timed), Duration).

-doc """
The one lifecycle block: run `TestMethods` of a class with the suite lifecycle
(setUpOnce/tearDownOnce) and the per-test lifecycle (setUp, test, tearDown,
collect), and time the whole run. Returns the timed outcomes and the elapsed
seconds. Used by `execute_tests/5` and `beamtalk_test_runner`.
""".
-spec run_timed(atom(), atom(), map(), [atom()]) -> {[timed_result()], float()}.
run_timed(ClassName, Module, FlatMethods, TestMethods) ->
    StartTime = erlang:monotonic_time(millisecond),
    Timed = run_suite_lifecycle(
        ClassName,
        Module,
        FlatMethods,
        TestMethods,
        fun(SuiteFixture) ->
            [
                begin
                    Timed1 = run_test_method_timed(
                        ClassName, Module, Method, FlatMethods, SuiteFixture
                    ),
                    #{tests := [Test]} = structure_timed_results(ClassName, [Timed1], 0.0),
                    ok = tell({test, Test}),
                    Timed1
                end
             || Method <- TestMethods
            ]
        end
    ),
    EndTime = erlang:monotonic_time(millisecond),
    {Timed, (EndTime - StartTime) / 1000.0}.

-doc """
The single answer to "which tests does this class have" outside the class
process (BT-3786): `{TestMethods, FlatMethods, Module}`.

- `FlatMethods` maps every selector from `test_class_selectors/1` (own and
  inherited below `TestCase`) to `true`, for setUp/tearDown and
  setUpOnce/tearDownOnce detection.
- `TestMethods` is the sorted `test*` subset of those selectors.
- `Module` is the class's module, from its row; for a class that
  is not registered it falls back to `resolve_module/1`'s naming convention.

Used by `beamtalk_test_runner`.
""".
-spec class_test_plan(atom()) -> {[atom()], map(), atom()}.
class_test_plan(ClassName) ->
    FlatMethods = maps:from_keys(test_class_selectors(ClassName), true),
    Module =
        case beamtalk_class_metadata:is_published(ClassName) of
            true -> beamtalk_object_class_read:named_module(ClassName);
            false -> resolve_module(ClassName)
        end,
    {discover_test_methods(FlatMethods), FlatMethods, Module}.

-doc """
Find all loaded, concrete TestCase subclasses.

Uses the class hierarchy ETS table to find all classes that inherit
from TestCase. Returns class names as atoms. An `abstract` subclass is
left out (BT-3768): it holds `test*` methods for its concrete subclasses
to inherit and is never run itself.
""".
-spec find_test_classes() -> [atom()].
find_test_classes() ->
    [
        ClassName
     || ClassName <- beamtalk_class_registry:all_subclasses('TestCase'),
        beamtalk_class_metadata:lookup_is_abstract(ClassName) =/= {ok, true}
    ].

-doc """
The loaded test classes that a run of all tests runs, the ones that `beamtalk test` runs (BT-7374):
those of `find_test_classes/0`, without the samples in `fixtures/` and without a class that has no
test of its own and inherits none.
""".
-spec find_tests_to_run() -> [atom()].
find_tests_to_run() ->
    [
        ClassName
     || ClassName <- find_test_classes(),
        not is_sample(ClassName),
        lists:any(
            fun(Selector) -> is_test_selector(atom_to_binary(Selector, utf8)) end,
            test_class_selectors(ClassName)
        )
    ].

-spec is_sample(atom()) -> boolean().
is_sample(ClassName) ->
    case
        beamtalk_reflection:source_file_from_module(
            beamtalk_object_class_read:named_module(ClassName)
        )
    of
        nil -> false;
        File -> is_sample_file(File)
    end.

-doc """
Whether a file is in a `fixtures` folder below the `test` folder of its project, where
`beamtalk test` looks for no tests.
""".
-spec is_sample_file(binary()) -> boolean().
is_sample_file(File) ->
    Folders = lists:droplast(folders(File)),
    lists:member(
        <<"fixtures">>,
        lists:dropwhile(fun(Folder) -> Folder =/= <<"test">> end, in_project(Folders))
    ).

%% Without the folders of the project, which is where the workspace and a test run are at home. They
%% can have these names too.
-spec in_project([binary()]) -> [binary()].
in_project(Folders) ->
    maybe
        {ok, Cwd} ?= file:get_cwd(),
        Root = folders(unicode:characters_to_binary(Cwd)),
        true ?= lists:prefix(Root, Folders),
        lists:nthtail(length(Root), Folders)
    else
        _ -> Folders
    end.

-spec folders(binary()) -> [binary()].
folders(Path) ->
    binary:split(Path, [<<"/">>, <<"\\">>], [global]).

-doc "Whether a method with this selector is a test.".
-spec is_test_selector(binary()) -> boolean().
is_test_selector(<<"test", _/binary>>) -> true;
is_test_selector(_Selector) -> false.

-doc """
Instance selectors of a test class: its own and those it inherits from every
superclass below `TestCase` (BT-3768), so `test*`, `setUp` and `tearDown`
methods defined on an abstract test case are run for each concrete subclass.
`TestCase`'s own methods are not included. Walks the chain with
`beamtalk_behaviour_intrinsics:walk_hierarchy/3`, reading each level's
methods from the published class row, without a message.
""".
-spec test_class_selectors(atom()) -> [atom()].
test_class_selectors(ClassName) ->
    Selectors = beamtalk_behaviour_intrinsics:walk_hierarchy(
        ClassName,
        fun
            ('TestCase', Acc) ->
                {halt, Acc};
            (Name, Acc) ->
                {cont,
                    ordsets:union(
                        Acc,
                        ordsets:from_list(
                            beamtalk_object_class_read:instance_methods_safe(Name)
                        )
                    )}
        end,
        ordsets:new()
    ),
    ordsets:to_list(Selectors).

%%% Internal helpers

-doc """
Decode a BEAM error term into a human-readable binary message.

A Beamtalk error reads as an uncaught one does (`beamtalk_error:format/1`): its
message and, on a line of its own, its hint, which is often where the reason is
(BT-7238). Every raw Erlang error
`beamtalk_exception_handler:wrap_raw/1` can classify reads the same way. Only the shapes
`wrap_raw/1` has no message for stay here: `badfun` (unless it is a block of an old
evaluation, BT-7286), `undef`, and any other term, which print as themselves.
""".
-spec decode_beam_error(term()) -> binary().
decode_beam_error({error, Map}) when is_map(Map) ->
    % elp:fixme W0032 maps:find with complex branch logic
    case maps:find(error, Map) of
        {ok, Inner} -> decode_beam_error(Inner);
        _ -> beamtalk_primitive:print_string(Map)
    end;
decode_beam_error(#beamtalk_error{} = Error) ->
    beamtalk_error:format_safe(Error);
decode_beam_error(#{class := 'Exception', error := #beamtalk_error{} = Error}) ->
    beamtalk_error:format_safe(Error);
decode_beam_error(#{?BT_CLASS_TAG_KEY := _, error := #beamtalk_error{} = Error}) ->
    beamtalk_error:format_safe(Error);
decode_beam_error({badfun, Term} = Reason) ->
    case is_function(Term) andalso beamtalk_exception_handler:expired_block(Term) of
        {ok, _, _} ->
            decode_beam_error(beamtalk_exception_handler:wrap_raw(Reason));
        _ ->
            <<(beamtalk_primitive:print_string(Term))/binary, " is not a function">>
    end;
decode_beam_error(undef) ->
    <<"undefined function">>;
decode_beam_error(Reason) ->
    case beamtalk_exception_handler:wrap_raw(Reason) of
        #{error := #beamtalk_error{kind = runtime_error}} ->
            beamtalk_primitive:print_string(Reason);
        Wrapped ->
            decode_beam_error(Wrapped)
    end.

-type trace_entry() :: {
    Rendered :: binary(),
    Parts :: map(),
    Count :: pos_integer(),
    Src :: binary() | nil,
    IsStdlib :: boolean()
}.

-doc """
Format a BEAM stacktrace for display in test failure messages.

Hides the frames `beamtalk_stack_frame:classify_frames/1` hides (OTP plumbing,
generated callbacks, runtime internals); shows up to 3 of the rest
(all of them, hidden ones included and each with its raw MFA, with
`beamtalk test --raw-mfa`).
The innermost non-stdlib frame whose source file and line are readable (else
the innermost readable stdlib frame) is followed by a source snippet
(BT-4358, BT-4388); snippet lines are context, not extra frames.
Error location (innermost frame) is shown first, with callers going outward.
Returns an empty binary when no relevant frames exist.
""".
-spec format_stacktrace(list()) -> binary().
format_stacktrace([]) ->
    <<>>;
format_stacktrace(Frames) ->
    %% BEAM stacktraces are most-recent-first (innermost/error frame at head).
    %% Keep that order so the error location appears first in output.
    %% When more than 3 frames exist, show the 2 innermost plus the outermost
    %% (test method) so the caller with file/line info is preserved.
    render_at(trace_entries(Frames)).

-doc """
Render entries as `\n  at ` lines (empty binary for no entries), with the
source snippet after the entry it belongs to. The single renderer for the
`at` text: every `at` line corresponds to exactly one entry, in order, and the
structured `frames` are derived from the same list (`entry_frame/1`).
""".
-spec render_at([trace_entry()]) -> binary().
render_at([]) ->
    <<>>;
render_at(Entries) ->
    Snippet = first_snippet(Entries),
    Lines = [
        [entry_line(E), snippet_after(Idx, Snippet)]
     || {Idx, E} <- lists:zip(lists:seq(1, length(Entries)), Entries)
    ],
    iolist_to_binary(["\n  at " | lists:join("\n  at ", Lines)]).

%% Snippet lines follow the `at` line of the entry they belong to. They never
%% start with `  at `, so the i-th `at` line still pairs with `frames[i]`.
-spec snippet_after(pos_integer(), {pos_integer(), binary()} | none) -> iodata().
snippet_after(Idx, {Idx, Snippet}) -> Snippet;
snippet_after(_Idx, _) -> [].

-doc """
The source snippet for the innermost entry whose source file and line are
readable, as `{Index, Snippet}` (1-based entry index), or `none` (BT-4358).

A user (non-`bt@stdlib@`) entry is preferred over a stdlib one, so a failure
raised inside a stdlib method shows the user's calling line rather than
stdlib internals; a stdlib entry is used only when no user entry is
readable (BT-4388). An Erlang entry (BT-4818) is used only when no Beamtalk
entry is readable.
""".
-spec first_snippet([trace_entry()]) -> {pos_integer(), binary()} | none.
first_snippet(Entries) ->
    Indexed = lists:zip(lists:seq(1, length(Entries)), Entries),
    {Beamtalk, Erlang} = lists:partition(
        fun({_, {_, #{kind := Kind}, _, _, _}}) -> Kind =/= erlang end, Indexed
    ),
    {Stdlib, User} = lists:partition(fun({_, {_, _, _, _, IsStdlib}}) -> IsStdlib end, Beamtalk),
    %% Erlang frames (a raising OTP or hex-dependency frame) come last: their
    %% source is not what the user can act on while a `.bt` line is readable.
    first_readable_of([User, Stdlib, Erlang]).

-spec first_readable_of([[{pos_integer(), trace_entry()}]]) -> {pos_integer(), binary()} | none.
first_readable_of([]) ->
    none;
first_readable_of([Group | Rest]) ->
    case first_readable(Group) of
        none -> first_readable_of(Rest);
        Found -> Found
    end.

-spec first_readable([{pos_integer(), trace_entry()}]) -> {pos_integer(), binary()} | none.
first_readable([]) ->
    none;
first_readable([{Idx, {_Text, #{line := Line}, _N, Src, _IsStdlib}} | Rest]) ->
    case is_integer(Line) andalso is_binary(Src) andalso source_snippet(Src, Line) of
        Snippet when is_binary(Snippet) -> {Idx, Snippet};
        _ -> first_readable(Rest)
    end.

%% Caps on what a snippet reads and shows, so a huge or minified source file
%% can neither stall a test run nor flood its output.
-define(SNIPPET_MAX_READ_BYTES, 262144).
-define(SNIPPET_MAX_LINE_CHARS, 160).
-define(SNIPPET_CONTEXT, 1).

-doc """
Render the source around `Line` of the file `Path`: the failing line marked
`>` with one line of context either side, as `"\n    12 | text"` lines.

Returns `none` (never crashes) when the file is unreadable, `Line` is beyond
the first 256 KiB or the end of the file, or the text is not valid UTF-8.
Overlong lines are truncated with `...`.
""".
-spec source_snippet(binary(), pos_integer()) -> binary() | none.
source_snippet(Path, Line) when is_binary(Path), is_integer(Line), Line > 0 ->
    case read_head(Path) of
        {ok, Data, Truncated} ->
            Rows = complete_rows(Data, Truncated),
            From = max(1, Line - ?SNIPPET_CONTEXT),
            To = Line + ?SNIPPET_CONTEXT,
            case Line =< length(Rows) of
                true -> render_snippet(Rows, From, To, Line);
                false -> none
            end;
        error ->
            none
    end;
source_snippet(_, _) ->
    none.

%% Split into complete lines. The last element is dropped when it is not a
%% whole line: a cut-off partial line when the read was truncated, or the
%% empty tail after a final newline (BT-4388).
-spec complete_rows(binary(), boolean()) -> [binary()].
complete_rows(Data, Truncated) ->
    Rows = binary:split(Data, <<"\n">>, [global]),
    case Truncated orelse binary:last(Data) =:= $\n of
        true -> lists:droplast(Rows);
        false -> Rows
    end.

-spec read_head(binary()) -> {ok, binary(), boolean()} | error.
read_head(Path) ->
    try file:open(Path, [read, binary, raw]) of
        {ok, Fd} ->
            try file:read(Fd, ?SNIPPET_MAX_READ_BYTES) of
                {ok, Data} when byte_size(Data) < ?SNIPPET_MAX_READ_BYTES ->
                    {ok, Data, false};
                {ok, Data} ->
                    %% Cap reached: truncated unless the file ends exactly here.
                    {ok, Data, file:read(Fd, 1) =/= eof};
                _ ->
                    error
            after
                file:close(Fd)
            end;
        _ ->
            error
    catch
        _:_ -> error
    end.

-spec render_snippet([binary()], pos_integer(), pos_integer(), pos_integer()) -> binary() | none.
render_snippet(Rows, From, To, Line) ->
    Window = lists:sublist(Rows, From, To - From + 1),
    Numbered = lists:zip(lists:seq(From, From + length(Window) - 1), Window),
    Width = length(integer_to_list(From + length(Window) - 1)),
    Rendered = [snippet_row(N, Text, Width, N =:= Line) || {N, Text} <- Numbered],
    case lists:member(invalid, Rendered) of
        true -> none;
        false -> iolist_to_binary(Rendered)
    end.

-spec snippet_row(pos_integer(), binary(), pos_integer(), boolean()) -> iodata() | invalid.
snippet_row(N, Raw, Width, IsFailing) ->
    Text0 = string:trim(Raw, trailing, "\r"),
    case unicode:characters_to_binary(Text0) of
        Text when is_binary(Text) ->
            Marker =
                case IsFailing of
                    true -> ">";
                    false -> " "
                end,
            Num = string:pad(integer_to_list(N), Width, leading),
            ["\n    ", Marker, " ", Num, " | ", truncate_line(Text)];
        _ ->
            invalid
    end.

-spec truncate_line(binary()) -> binary().
truncate_line(Text) ->
    case string:length(Text) > ?SNIPPET_MAX_LINE_CHARS of
        true ->
            <<
                (unicode:characters_to_binary(string:slice(Text, 0, ?SNIPPET_MAX_LINE_CHARS)))/binary,
                "..."
            >>;
        false ->
            Text
    end.

-ifdef(TEST).
-doc """
The structured form of the frames `format_stacktrace/1` renders (BT-4355).

One map per rendered line, innermost first: `class`, `selector`, `block`
(compiler-lifted block marker), `file` (display path or `nil`), `line` (`nil`
when unknown) and `repeat` (adjacent identical frames collapsed into this one,
the `[xN]` marker; the entry keeps the first collapsed frame's raw MFA, so
repeats whose lifted-fun names differ name only one of them), plus `structured`,
the `beamtalk_stack_frame:structured_frame/1` map carrying the display string, raw module/function/arity and `hidden` flag
(ADR 0139, decision 4). The synthetic test-method entry has no real stack
frame: its raw MFA is the test method's own. Built from the same selection and
`beamtalk_stack_frame:frame_parts/1` as the text, so the two cannot disagree.
""".
-spec stack_frames(list()) -> [map()].
stack_frames(Frames) ->
    [entry_frame(E) || E <- trace_entries(Frames)].
-endif.

-doc """
Whether raw output is wanted (`beamtalk test --raw-mfa`, ADR 0139 decision 4):
every frame, hidden ones included, each with its raw MFA beside the display name.
`beamtalk test` runs on a node of its own with one consumer (the CLI), so the
option travels through the `beamtalk_stdlib` application environment to reach
the test worker processes. It is the only transport: a workspace node, which
serves many clients, never sets it.
""".
-spec raw_mfa() -> boolean().
raw_mfa() ->
    application:get_env(beamtalk_stdlib, raw_mfa, false) =:= true.

-doc """
Filtered, selected and repeat-collapsed frames as `{Line, Parts, Count}`,
where Line is the rendered text of the frame.
""".
-spec trace_entries(list()) -> [trace_entry()].
trace_entries(Frames) ->
    Cwd = beamtalk_stack_frame:render_cwd(),
    collapse_repeats([wrapped_entry(W, Cwd) || W <- select_frames(shown_frames(Frames))]).

-doc """
The wrapped frames this surface lists: those `beamtalk_stack_frame:classify_frames/1`
shows by default, or every frame with `--raw-mfa`. One `wrap/1` for the whole
stack shares the class-table fold and the loaded-module scan across frames.
""".
-spec shown_frames(list()) -> [map()].
shown_frames(Frames) ->
    shown_of(beamtalk_stack_frame:wrap(Frames)).

-spec shown_of([map()]) -> [map()].
shown_of(Wrapped) ->
    case raw_mfa() of
        true -> Wrapped;
        false -> beamtalk_stack_frame:visible_frames(Wrapped)
    end.

-spec frame_entry(term(), beamtalk_stack_frame:render_cwd()) -> trace_entry().
frame_entry(Frame, Cwd) ->
    wrapped_entry(beamtalk_stack_frame:wrap_frame(Frame), Cwd).

%% `Cwd` is `beamtalk_stack_frame:render_cwd/0`, read once per render by the
%% caller and not once per frame.
-spec wrapped_entry(map(), beamtalk_stack_frame:render_cwd()) -> trace_entry().
wrapped_entry(Wrapped, Cwd) ->
    {
        case raw_mfa() of
            true -> beamtalk_stack_frame:format_frame_raw(Wrapped, Cwd);
            false -> beamtalk_stack_frame:format_frame(Wrapped, Cwd)
        end,
        (beamtalk_stack_frame:frame_parts(Wrapped, Cwd))#{
            structured => beamtalk_stack_frame:structured_frame(Wrapped, Cwd)
        },
        1,
        beamtalk_stack_frame:frame_source_path(Wrapped),
        beamtalk_module_name:is_stdlib_module(maps:get(module, Wrapped, undefined))
    }.

-doc """
The one entry list a test failure is rendered from (BT-4402): the filtered,
selected, repeat-collapsed entries of the stack, followed by a synthetic
test-method entry when the test method's own frame is not among the selected
frames (a helper from the same module does not count). Returned as
`{Real, Synthetic}` (`Synthetic` is `[]` or one entry) so the untraced shape
can render only the synthetic one; `Real ++ Synthetic` is what the `at` text
and the structured `frames` both come from. The synthetic entry is built like
any other frame, from an empty location, so it gets the same
`beamtalk_source` file fallback and path rules.
""".
-spec build_trace(atom(), atom(), list()) -> {[trace_entry()], [trace_entry()]}.
build_trace(Module, MethodName, Stacktrace) ->
    {Real, Synthetic, _NotShown} = build_trace_counted(Module, MethodName, Stacktrace),
    {Real, Synthetic}.

-doc """
`build_trace/3` plus the number of stack frames the default output left out
(hidden by visibility or dropped by the 3-frame cap, which the test's own frame
does not count toward), counted from the same
single wrap and selection so the note cannot disagree with the lines.
""".
-spec build_trace_counted(atom(), atom(), list()) ->
    {[trace_entry()], [trace_entry()], non_neg_integer()}.
build_trace_counted(Module, MethodName, Stacktrace) ->
    Wrapped = beamtalk_stack_frame:wrap(Stacktrace),
    Cwd = beamtalk_stack_frame:render_cwd(),
    IsTestSelector = fun(W) ->
        beamtalk_stack_frame:method_selector(maps:get(function, W, undefined)) =:= MethodName
    end,
    IsTestFrame = fun(W) ->
        maps:get(module, W, undefined) =:= Module andalso IsTestSelector(W)
    end,
    %% The test's own frame, the outermost one, does not count toward the cap:
    %% it would push out a frame of the code under test (BT-7326). Its module is
    %% a superclass's when the test is inherited.
    {Callees, TestFrame} = split_outermost(IsTestSelector, shown_of(Wrapped)),
    Relevant = select_frames(Callees) ++ TestFrame,
    NotShown = length(Wrapped) - length(Relevant),
    HasTestFrame = lists:any(IsTestFrame, Relevant),
    Synthetic =
        case HasTestFrame of
            true -> [];
            false -> [frame_entry({Module, MethodName, 0, []}, Cwd)]
        end,
    {collapse_repeats([wrapped_entry(W, Cwd) || W <- Relevant]), Synthetic, NotShown}.

%% The outermost frame apart from the others when `Pred` holds for it.
-spec split_outermost(fun((map()) -> boolean()), [map()]) -> {[map()], [map()]}.
split_outermost(_Pred, []) ->
    {[], []};
split_outermost(Pred, Frames) ->
    case Pred(lists:last(Frames)) of
        true -> lists:split(length(Frames) - 1, Frames);
        false -> {Frames, []}
    end.

-spec entry_line(trace_entry()) -> binary().
entry_line({Line, _Parts, 1, _Src, _Std}) ->
    Line;
entry_line({Line, _Parts, N, _Src, _Std}) ->
    beamtalk_error:chars_to_binary(io_lib:format("~ts [x~B]", [Line, N])).

-spec entry_frame(trace_entry()) -> map().
entry_frame({_Line, Parts, N, _Src, _Std}) -> Parts#{repeat => N}.

-doc """
Collapse adjacent identical rendered frame lines into one.

Distinct frames that still render identically (a recursive send such as
`Integer>>timesRepeat:` whose BEAM frames carry no line) would otherwise print
the same `Class>>selector (file)` line twice. The repeat count is kept, in
Beamtalk terms, as a trailing `[xN]` marker.
""".
-spec collapse_repeats([trace_entry()]) -> [trace_entry()].
collapse_repeats([]) ->
    [];
collapse_repeats([{Line, Parts, N, Src, Std} | Rest]) ->
    {Same, Others} = lists:splitwith(fun({L, _, _, _, _}) -> L =:= Line end, Rest),
    [{Line, Parts, N + length(Same), Src, Std} | collapse_repeats(Others)].

-doc """
Select up to 3 representative frames from a filtered stacktrace.

When 3 or fewer frames exist, return all of them. When more than 3,
keep the 2 innermost (error site) plus the outermost (the call the test made)
so the caller's file/line info is preserved rather than being truncated
and replaced by a synthetic frame from build_trace/3.
With `--raw-mfa` (`raw_mfa/0`) every frame is kept.
""".
-spec select_frames(list()) -> list().
select_frames(Frames) ->
    select_frames(Frames, raw_mfa()).

-spec select_frames(list(), boolean()) -> list().
select_frames(Frames, true) ->
    Frames;
select_frames(Frames, false) when length(Frames) =< 3 ->
    Frames;
select_frames([First, Second | _] = Frames, false) ->
    [First, Second, lists:last(Frames)].

-doc "Format a test failure message combining error description and stacktrace.".
-spec format_test_error(atom(), term(), list()) -> binary().
format_test_error(Class, Reason, Stacktrace) ->
    ST = format_stacktrace(Stacktrace),
    <<(error_head(Class, Reason))/binary, ST/binary>>.

-doc "The message of a caught exception, without any stacktrace.".
-spec error_head(atom(), term()) -> binary().
error_head(error, Reason) ->
    decode_beam_error(Reason);
error_head(throw, Nlr) when ?IS_NLR(Nlr) ->
    beamtalk_error:format_safe(Nlr);
error_head(throw, Reason) ->
    iolist_to_binary([<<"throw: ">>, decode_beam_error(Reason)]);
error_head(exit, Reason) ->
    iolist_to_binary([<<"exit: ">>, decode_beam_error(Reason)]);
%% Erlang only supports error/throw/exit as exception classes, so this
%% clause is never reached in practice — retained for exhaustiveness.
error_head(Class, Reason) ->
    ClassBin = atom_to_binary(Class, utf8),
    ReasonBin = decode_beam_error(Reason),
    <<ClassBin/binary, ": ", ReasonBin/binary>>.

-doc """
The stack a failed test reports (BT-4850): the exception's raise-site stack when it
carries one (an actor raised it), followed by the test module's own
frames from the catch stack, so the report shows both where the error was raised
and which line of the test made the call. Without a carried stack it is the catch
stack as before.
""".
-spec failure_stacktrace(atom(), term(), list()) -> list().
failure_stacktrace(Module, Reason, CatchStacktrace) ->
    case beamtalk_exception_handler:raise_site_stacktrace(Reason, CatchStacktrace) of
        CatchStacktrace ->
            CatchStacktrace;
        Carried ->
            %% A stack taken in the test process itself (an FFI error wrapped by the
            %% proxy, an `ensure:` reraise) already holds the test method's frames.
            %% A block defined in the test method but run by an actor also puts a
            %% test-module frame in the carried stack, so compare the frames themselves.
            TestFrames = [Frame || {M, _, _, _} = Frame <- CatchStacktrace, M =:= Module],
            %% The lines can differ (the raise and the re-raise are different calls),
            %% so match the function, not the location.
            HasTestFrame =
                case TestFrames of
                    [{_, TF, TA, _} | _] ->
                        lists:any(
                            fun
                                ({M, F, A, _}) -> {M, F, A} =:= {Module, TF, TA};
                                (_) -> false
                            end,
                            Carried
                        );
                    [] ->
                        false
                end,
            case HasTestFrame of
                true -> Carried;
                false -> Carried ++ TestFrames
            end
    end.

-doc """
Build a failed-test result from the message `Head` (no stacktrace) and the
stack: the message with its `at` lines, plus the structured frames, both
rendered from the single entry list of `build_trace/3` (BT-4402), so
`frames[i]` is the i-th `at` line by construction.
""".
-spec test_failure(atom(), binary(), atom(), list()) ->
    {fail, atom(), binary(), [map()]}.
test_failure(MethodName, Head, Module, Stacktrace) ->
    {Real, Synthetic, NotShown} = build_trace_counted(Module, MethodName, Stacktrace),
    Entries = Real ++ Synthetic,
    Note = hidden_note(NotShown),
    {fail, MethodName, <<Head/binary, (render_at(Entries))/binary, Note/binary>>, [
        entry_frame(E)
     || E <- Entries
    ]}.

-doc """
The trailing line that names the `--raw-mfa` switch when the default output
left frames out: `\n  (N frames hidden; --raw-mfa shows all)`. Empty when nothing
is left out, when `--raw-mfa` is on, and on any node that did not set `raw_mfa`
(the workspace). It does not start with `  at `, so the
i-th `at` line still pairs with `frames[i]`.
""".
-spec hidden_note(non_neg_integer()) -> binary().
hidden_note(NotShown) when NotShown > 0 ->
    %% Only where `--raw-mfa` exists: `beamtalk test` sets `raw_mfa` explicitly
    %% (true or false). A workspace node never sets it, so `Workspace test`,
    %% the MCP `test` tool and the IDE get no flag they cannot pass.
    case application:get_env(beamtalk_stdlib, raw_mfa) of
        {ok, false} ->
            <<"\n  ", (beamtalk_stack_frame:hidden_note(NotShown))/binary>>;
        _ ->
            <<>>
    end;
hidden_note(_) ->
    <<>>.

-doc """
Like `test_failure/4` for failures whose message carries no rendered
stacktrace (the `undef` / does-not-understand text): the only `at` line is the
synthetic test-method one, so the structured frames hold at most that frame.
Keeps `frames[i]` aligned with the i-th `at` line.
""".
-spec test_failure_untraced(atom(), binary(), atom(), list()) ->
    {fail, atom(), binary(), [map()]}.
test_failure_untraced(MethodName, FailMsg, Module, Stacktrace) ->
    {_Real, Synthetic} = build_trace(Module, MethodName, Stacktrace),
    {fail, MethodName, <<FailMsg/binary, (render_at(Synthetic))/binary>>, [
        entry_frame(E)
     || E <- Synthetic
    ]}.

-doc """
Kind of an exception after the `on:do:` normalisation (ADR 0015).

Actor gen_server exits are unwrapped first, then the term is wrapped by
`beamtalk_exception_handler:ensure_wrapped/3`, the canonical classifier.
""".
-spec wrapped_error_kind(atom(), term(), list()) -> atom().
wrapped_error_kind(Class, {error, Wrapped}, Stack) when is_map(Wrapped) ->
    wrapped_error_kind(Class, Wrapped, Stack);
wrapped_error_kind(Class, Exception, Stack) ->
    case beamtalk_exception_handler:ensure_wrapped(Class, Exception, Stack) of
        #{error := #beamtalk_error{kind = Kind}} -> Kind;
        _ -> error
    end.

-doc """
Legacy error-kind extraction (pre BT-3930), kept as an alias for raw atoms.

Handles #beamtalk_error{} records, wrapped Exception objects (ADR 0015),
and raw Erlang atom errors (e.g., badarith, badarg).
""".
-spec extract_error_kind(term()) -> atom().
extract_error_kind({error, Wrapped}) when is_map(Wrapped) ->
    %% Actor gen_server exits wrap errors as {error, #{error => ...}}.
    extract_error_kind(Wrapped);
extract_error_kind(#beamtalk_error{kind = Kind}) ->
    Kind;
extract_error_kind(#{class := 'Exception', error := #beamtalk_error{kind = Kind}}) ->
    % ADR 0015: Exception objects wrap #beamtalk_error{} records
    Kind;
extract_error_kind(#{?BT_CLASS_TAG_KEY := _, error := #beamtalk_error{kind = Kind}}) ->
    % RuntimeError wraps #beamtalk_error{} records
    Kind;
extract_error_kind(Kind) when is_atom(Kind) ->
    % Raw Erlang error atoms (badarith, badarg, function_clause, etc.)
    Kind;
extract_error_kind(_) ->
    % Unknown error format - return generic 'error' kind
    error.

-doc """
Discover test methods from flattened methods map (no gen_server call).
FlatMethods is #{Selector => {DefiningClass, MethodInfo}}; only the keys are
inspected, so any map keyed by selector (e.g. #{Selector => true}) works too.
""".
-spec discover_test_methods(map()) -> [atom()].
discover_test_methods(FlatMethods) ->
    lists:sort([
        Selector
     || Selector <- maps:keys(FlatMethods), is_test_selector(atom_to_binary(Selector, utf8))
    ]).

-doc """
Resolve the BEAM module atom for a class name (no gen_server call).
Uses the beamtalk compiler naming convention: bt@snake_case_name.
Falls back to bt@stdlib@snake_case_name for stdlib classes.

The CamelCase→snake_case conversion delegates to
`beamtalk_module_name:camel_to_snake/1`, the single Erlang-side authority
for the `ClassName ⇄ bt@[pkg@]snake_case` convention (ADR 0016).
""".
-spec resolve_module(atom()) -> atom().
resolve_module(ClassName) ->
    case beamtalk_class_metadata:lookup_module(ClassName) of
        %% The module its name gives may be another class's (a renamed one).
        {ok, Module} when Module =/= ClassName -> Module;
        _ -> resolve_module_by_name(ClassName)
    end.

resolve_module_by_name(ClassName) ->
    SnakeName = beamtalk_module_name:camel_to_snake(atom_to_list(ClassName)),
    % elp:fixme W0023 intentional atom creation
    UserModule = list_to_atom("bt@" ++ SnakeName),
    case code:is_loaded(UserModule) of
        {file, _} ->
            UserModule;
        false ->
            % elp:fixme W0023 intentional atom creation
            StdlibModule = list_to_atom("bt@stdlib@" ++ SnakeName),
            case code:is_loaded(StdlibModule) of
                {file, _} ->
                    StdlibModule;
                false ->
                    %% Try loading (module may be on code path but not yet loaded)
                    case code:ensure_loaded(UserModule) of
                        {module, _} ->
                            UserModule;
                        _ ->
                            case code:ensure_loaded(StdlibModule) of
                                {module, _} -> StdlibModule;
                                % fall back, will error at call site
                                _ -> UserModule
                            end
                    end
            end
    end.

-doc """
Run a single test method with setUp/tearDown lifecycle.

FlatMethods maps the class's own and inherited selectors (see
`class_test_plan/1`); it is used to check for setUp/tearDown.
Creates fresh instance, runs lifecycle, returns pass/fail.
tearDown always runs, even if the test fails, except when the test is
stopped by its timeout (the process is killed).
""".
-spec run_test_method(atom(), atom(), atom(), map()) -> test_outcome().
run_test_method(ClassName, Module, MethodName, FlatMethods) ->
    run_test_method(ClassName, Module, MethodName, FlatMethods, nil).

-doc """
Like run_test_method/5, with the time the test took in milliseconds (BT-6080).

The time is what the slowest-test summary reports. It includes setUp and
tearDown, and for a test past its timeout it is the time to the kill.
""".
-spec run_test_method_timed(atom(), atom(), atom(), map(), term()) -> timed_result().
run_test_method_timed(ClassName, Module, MethodName, FlatMethods, SuiteFixture) ->
    T0 = erlang:monotonic_time(millisecond),
    Result = run_test_method(ClassName, Module, MethodName, FlatMethods, SuiteFixture),
    {Result, erlang:monotonic_time(millisecond) - T0}.

-doc "Drop the times from a run's results.".
-spec untimed([timed_result()]) -> [test_outcome()].
untimed(Timed) -> [R || {R, _Ms} <- Timed].

-doc """
Run a single test method with setUp/tearDown lifecycle and suite fixture.

Like run_test_method/4 but injects `suiteFixture => SuiteFixture` into the
instance map after setUp, so test methods can access `self.suiteFixture`.
""".
-spec run_test_method(atom(), atom(), atom(), map(), term()) ->
    {pass, atom()}
    | {fail, atom(), binary()}
    | {fail, atom(), binary(), [map()]}
    | {fail, atom(), binary(), [map()], map()}
    | {skip, atom(), binary()}.
run_test_method(ClassName, Module, MethodName, FlatMethods, SuiteFixture) ->
    run_test_method_limited(
        ClassName,
        Module,
        MethodName,
        FlatMethods,
        SuiteFixture,
        #{
            timeout_ms => test_timeout_ms(ClassName, MethodName),
            property_cap_ms => property_timeout_cap_ms()
        }
    ).

-doc """
Like run_test_method/5 with the limits given: `timeout_ms`, the test's own
timeout, and `property_cap_ms`, the most a property test's deadline may be
extended to (ms from its start). run_test_method/5 resolves both from the
class and the run; this is the seam the runner's tests use.
""".
-spec run_test_method_limited(atom(), atom(), atom(), map(), term(), map()) ->
    test_outcome().
run_test_method_limited(
    ClassName,
    Module,
    MethodName,
    FlatMethods,
    SuiteFixture,
    #{timeout_ms := LimitMs, property_cap_ms := CapMs}
) ->
    Parent = self(),
    ResultRef = make_ref(),
    PropertyOptions = property_options(),
    Relay = beamtalk_test_report:start_test(ClassName, MethodName),
    Start = erlang:monotonic_time(millisecond),
    %% ADR 0169: a run that may not save makes no edit that may.
    RunBody = beamtalk_refactor_support:keep_save_mark(fun() ->
        run_test_method_body(Module, MethodName, FlatMethods, SuiteFixture)
    end),
    %% The test process starts its own watcher before any user code, so there
    %% is no gap in which a killed caller leaves the test running (BT-5189).
    {Pid, MonRef} = spawn_monitor(fun() ->
        Self = self(),
        _ = spawn(fun() -> kill_with_runner(Parent, Self) end),
        ok = beamtalk_test_report:enter_test(Relay),
        put(?PD_TEST_SELECTOR, MethodName),
        %% The property context (ADR 0163 decision 3): where a property sends
        %% its progress, and the reference that names this run.
        put(?PD_PROPERTY_CTX, {Parent, ResultRef}),
        put(?PD_PROPERTY_OPTIONS, PropertyOptions),
        Parent ! {ResultRef, RunBody()}
    end),
    Wait = #{
        ref => ResultRef,
        pid => Pid,
        mon => MonRef,
        start => Start,
        deadline => Start + LimitMs,
        cap_at => Start + CapMs,
        property => undefined,
        last => undefined
    },
    Outcome = beamtalk_test_report:judge(Relay, await_test(ClassName, MethodName, Wait)),
    ok = beamtalk_test_report:end_test(Relay, Outcome),
    Outcome.

%% The one place a test's deadline is enforced and extended, and the one place
%% its timeout `fail` entry is built (ADR 0163 decision 3). A test that
%% announces a property gets its deadline extended; every other test keeps the
%% limit it started with.
await_test(ClassName, MethodName, #{ref := Ref, pid := Pid, mon := MonRef} = Wait) ->
    #{start := Start, deadline := Deadline} = Wait,
    Remaining = max(0, Deadline - erlang:monotonic_time(millisecond)),
    receive
        {Ref, Result} ->
            erlang:demonitor(MonRef, [flush]),
            drop_property_messages(Ref),
            Result;
        {'DOWN', MonRef, process, Pid, Reason} ->
            drop_property_messages(Ref),
            {fail, MethodName, <<"test process exited: ", (error_head(exit, Reason))/binary>>};
        {property, Ref, {start, _Name, Cases, CaseLimitMs} = Event} ->
            Extended = extended_deadline(Wait, Cases, CaseLimitMs),
            Pid ! {property_deadline, Ref, Extended},
            await_test(ClassName, MethodName, note_property(Event, Wait#{deadline := Extended}));
        {property, Ref, Event} ->
            await_test(ClassName, MethodName, note_property(Event, Wait))
    after Remaining ->
        %% Kill, then wait for the DOWN so the test process is gone before the
        %% next test starts (processes linked to it get the exit signal
        %% asynchronously). A result sent as the limit expired is kept: a real
        %% pass or failure beats a timeout message, and the mailbox stays clean.
        exit(Pid, kill),
        receive
            {'DOWN', MonRef, process, Pid, _} -> ok
        end,
        receive
            {Ref, Late} ->
                drop_property_messages(Ref),
                Late
        after 0 ->
            %% Messages the test sent before it died are in the mailbox, after
            %% the ones the loop already kept: the last of them is the latest.
            Final = drain_property_messages(Ref, Wait),
            Text = timeout_failure_text(ClassName, MethodName, Deadline - Start, Final),
            case property_info(Final) of
                Info when map_size(Info) =:= 0 -> {fail, MethodName, Text};
                Info -> {fail, MethodName, Text, [], Info}
            end
        end
    end.

%% The deadline a property `start` extends the test to: the later of the
%% current one and `now + Cases x CaseLimit + shrink budget`, never past the
%% run's property cap.
-spec extended_deadline(map(), pos_integer(), pos_integer()) -> integer().
extended_deadline(#{deadline := Deadline, cap_at := CapAt}, Cases, CaseLimitMs) ->
    Budget = Cases * CaseLimitMs + beamtalk_property:default_max_shrink_ms(),
    Wanted = min(erlang:monotonic_time(millisecond) + Budget, CapAt),
    max(Deadline, Wanted).

%% The run's property cap, ms from a test's start: `property_timeout_cap_ms`
%% of the `beamtalk_stdlib` application (the `--property-timeout-cap` flag sets
%% it, phase 2), else the 30 s test timeout.
-spec property_timeout_cap_ms() -> pos_integer().
property_timeout_cap_ms() ->
    case
        application:get_env(
            beamtalk_stdlib, property_timeout_cap_ms, ?DEFAULT_PROPERTY_TIMEOUT_CAP_MS
        )
    of
        N when is_integer(N), N > 0 -> N;
        _ -> ?DEFAULT_PROPERTY_TIMEOUT_CAP_MS
    end.

%% What the runner keeps of a test's property (decision 3): the property's name
%% and case count, the case that failed once one has, and the last event.
note_property({start, Name, Cases, _CaseLimitMs}, Wait) ->
    Wait#{property := #{name => Name, cases => Cases, failed_case => none}, last := undefined};
note_property({failed, _, CaseNo, _, _, _} = Event, #{property := Property} = Wait) ->
    Wait#{property := Property#{failed_case := CaseNo}, last := Event};
note_property(Event, Wait) ->
    Wait#{last := Event}.

%% Fold the property messages still in the mailbox into the wait state, in the
%% order they were sent.
drain_property_messages(Ref, Wait) ->
    receive
        {property, Ref, Event} -> drain_property_messages(Ref, note_property(Event, Wait))
    after 0 ->
        Wait
    end.

%% A test that ended on its own leaves its property messages behind.
drop_property_messages(Ref) ->
    receive
        {property, Ref, _} -> drop_property_messages(Ref)
    after 0 ->
        ok
    end.

%% The timeout `fail` entry's text: the plain timeout message, led by where the
%% property had got to when one was running.
-spec timeout_failure_text(atom(), atom(), integer(), map()) -> binary().
timeout_failure_text(ClassName, MethodName, LimitMs, #{property := undefined}) ->
    timeout_message(ClassName, MethodName, LimitMs);
timeout_failure_text(
    ClassName, MethodName, LimitMs, #{property := #{name := Name, cases := Cases}, last := Last}
) ->
    Plain = timeout_message(ClassName, MethodName, LimitMs),
    Where =
        case Last of
            undefined ->
                io_lib:format("timed out before its first case (of ~b)", [Cases]);
            {case_no, _, CaseNo, _Token} ->
                io_lib:format("timed out at case ~b of ~b", [CaseNo, Cases]);
            {failed, _, CaseNo, Token, Value, Error} ->
                [
                    io_lib:format(
                        "timed out while shrinking; failed at case ~b of ~b with ~ts: ~ts",
                        [CaseNo, Cases, Value, Error]
                    ),
                    replay_line(Token)
                ];
            {shrunk, _, Steps, Token, Value} ->
                [
                    io_lib:format("timed out while shrinking; best so far after ~b steps: ~ts", [
                        Steps, Value
                    ]),
                    replay_line(Token)
                ]
        end,
    iolist_to_binary(["property ", property_name_text(Name), " ", Where, "\n", Plain]).

property_name_text({Class, Selector, K}) ->
    io_lib:format("~ts>>~ts#~b", [Class, Selector, K]).

%% The line of a failure's text that says how to replay it.
replay_line(Token) ->
    ["\n  replay: beamtalk test --property-replay \"", Token, "\""].

%% The `property` object of a test entry (`--format json`, the `test` op):
%% where a property got to, by its name, its case (`null` when unknown), its
%% shrink steps (`shrunk` when above 0), its token (`null` when there is none)
%% and the run's base seed. The one place the object is built.
-spec property_object(tuple(), non_neg_integer(), term(), non_neg_integer(), term()) -> map().
property_object(Name, Seed, CaseNo, Steps, Token) ->
    #{
        name => iolist_to_binary(property_name_text(Name)),
        baseSeed => Seed,
        'case' => CaseNo,
        shrunk => Steps > 0,
        shrinkSteps => Steps,
        token => Token
    }.

%% The structured form of the last event, for a timed-out test's entry.
-spec property_info(map()) -> map().
property_info(#{property := undefined}) ->
    #{};
property_info(#{property := #{name := Name} = Property, last := Last}) ->
    #{seed := Seed} = property_options(),
    {CaseNo, Steps, Token} =
        case Last of
            undefined -> {null, 0, null};
            {case_no, _, N, _} -> {N, 0, null};
            {failed, _, N, Tok, _, _} -> {N, 0, Tok};
            {shrunk, _, S, Tok, _} -> {failed_case_json(maps:get(failed_case, Property)), S, Tok}
        end,
    #{property => property_object(Name, Seed, CaseNo, Steps, Token)}.

failed_case_json(none) -> null;
failed_case_json(CaseNo) -> CaseNo.

-doc """
Tell the runner a property is starting: `Cases` cases, each limited to
`CaseLimitMs`. The runner extends this test's deadline and answers with the new
one (`erlang:monotonic_time(millisecond)`), which the engine hands to
shrinking. `undefined` when the test runs without a runner (a bare instance).
""".
-spec property_announce(term(), pos_integer(), pos_integer()) -> integer() | undefined.
property_announce(Name, Cases, CaseLimitMs) ->
    case get(?PD_PROPERTY_CTX) of
        {Runner, Ref} ->
            Runner ! {property, Ref, {start, Name, Cases, CaseLimitMs}},
            receive
                {property_deadline, Ref, Deadline} -> Deadline
            after ?DEADLINE_REPLY_MS -> undefined
            end;
        undefined ->
            undefined
    end.

-doc """
Send the runner one progress message of the running property. `Event` is
`{case_no, Name, CaseNo, Token}`, `{failed, Name, CaseNo, Token, Value, Error}`
or `{shrunk, Name, Steps, Token, Value}`; a `shrunk` goes out at most once per
100 ms. A test without a runner sends nothing.
""".
-spec property_progress(tuple()) -> ok.
property_progress(Event) ->
    case get(?PD_PROPERTY_CTX) of
        {Runner, Ref} -> send_progress(Runner, Ref, Event);
        undefined -> ok
    end.

send_progress(Runner, Ref, {shrunk, _, _, _, _} = Event) ->
    Now = erlang:monotonic_time(millisecond),
    case get(?PD_SHRUNK_SENT_AT) of
        Sent when is_integer(Sent), Now - Sent < ?SHRUNK_MESSAGE_INTERVAL_MS ->
            ok;
        _ ->
            put(?PD_SHRUNK_SENT_AT, Now),
            Runner ! {property, Ref, Event},
            ok
    end;
send_progress(Runner, Ref, Event) ->
    Runner ! {property, Ref, Event},
    ok.

-doc """
Kill `Worker` if `Runner` dies before it; return once either is gone. A
process already gone when monitored yields an immediate `noproc` `DOWN`, so
neither ordering race leaves the worker running or this watcher waiting.

The one watcher for the runner's class workers and for each test process
(BT-5189, BT-6080): a runner or class worker killed mid-test must not leave
the test running.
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

-doc """
The per-test timeout, in milliseconds (BT-6080, ADR 0159 decision 4).

`?DEFAULT_TEST_TIMEOUT_MS` unless the class's `testTimeouts` class method
maps this selector to a positive integer.
""".
-spec test_timeout_ms(atom(), atom()) -> pos_integer().
test_timeout_ms(ClassName, MethodName) ->
    class_setting(ClassName, testTimeouts, MethodName, ?DEFAULT_TEST_TIMEOUT_MS).

-doc """
One per-selector class-side setting (`testTimeouts`, `propertyCases`,
`propertyCaseLimits`): the positive integer the class's `Setting` class method
maps `MethodName` to, else `Default`. A class method that raises gives the
default, with a warning.
""".
-spec class_setting(atom(), atom(), atom(), pos_integer()) -> pos_integer().
class_setting(ClassName, Setting, MethodName, Default) ->
    case beamtalk_class_registry:class_exists(ClassName) of
        false ->
            Default;
        true ->
            try beamtalk_object_class:class_send(ClassName, Setting, []) of
                Raised -> resolve_class_setting(Raised, MethodName, Default, ?MAX_TIMEOUT_MS)
            catch
                Class:Reason ->
                    ?LOG_WARNING(
                        "~p ~p raised ~p:~p; using the default",
                        [ClassName, Setting, Class, Reason],
                        #{domain => [beamtalk, stdlib]}
                    ),
                    Default
            end
    end.

-doc """
Resolve one selector against a class's per-selector setting value: the raised
value when it is a positive integer (clamped to `Max`), the default for anything
else.
""".
-spec resolve_class_setting(term(), atom(), pos_integer(), pos_integer()) -> pos_integer().
resolve_class_setting(#{} = Raised, MethodName, Default, Max) ->
    case maps:get(MethodName, Raised, undefined) of
        N when is_integer(N), N > 0 -> min(N, Max);
        _ -> Default
    end;
resolve_class_setting(_, _MethodName, Default, _Max) ->
    Default.

-doc """
Resolve one selector against a class's `testTimeouts` value: the raised limit
when it is a positive integer, the default for anything else.
""".
-spec resolve_timeout(term(), atom()) -> pos_integer().
resolve_timeout(Raised, MethodName) ->
    resolve_class_setting(Raised, MethodName, ?DEFAULT_TEST_TIMEOUT_MS, ?MAX_TIMEOUT_MS).

-doc "The failure message for a test past its timeout: class, selector, limit.".
-spec timeout_message(atom(), atom(), pos_integer()) -> binary().
timeout_message(ClassName, MethodName, LimitMs) ->
    Err0 = beamtalk_error:new(test_timeout, ClassName, MethodName),
    Msg = beamtalk_error:chars_to_binary(
        io_lib:format(
            "~ts>>~ts exceeded the ~b ms test timeout and was stopped "
            "(override `class testTimeouts` to raise it for one test)",
            [ClassName, MethodName, LimitMs]
        )
    ),
    #beamtalk_error{message = Message} = beamtalk_error:with_message(Err0, Msg),
    beamtalk_text:to_binary(Message).

-spec run_test_method_body(atom(), atom(), map(), term()) -> test_outcome().
run_test_method_body(Module, MethodName, FlatMethods, SuiteFixture) ->
    try
        Instance = beamtalk_class_instantiation:default_instance(Module),
        {HasSetUp, HasTearDown} = check_lifecycle_methods(Module, FlatMethods),
        %% Value objects are immutable maps — setUp returns a new instance
        %% with fields set. We must use that return value, not the original Instance.
        %% But only when setUp returns a valid instance map of the same
        %% class. If setUp ends with an untaken conditional (e.g. false ifTrue: [...]),
        %% it returns false/nil rather than self — using that as the receiver would
        %% corrupt all test method dispatches with a DNU error.
        SetUpInstance0 =
            case HasSetUp of
                true ->
                    SetUpResult = Module:dispatch(setUp, [], Instance),
                    case is_valid_setUp_result(Instance, SetUpResult) of
                        true -> SetUpResult;
                        false -> Instance
                    end;
                false ->
                    Instance
            end,
        %% Inject suite fixture so test methods can access self.suiteFixture
        SetUpInstance = inject_suite_fixture(SetUpInstance0, SuiteFixture),
        TestResult =
            try
                Module:dispatch(MethodName, [], SetUpInstance),
                {pass, MethodName}
            catch
                throw:{bunit_skip, Reason} ->
                    {skip, MethodName, reason_text(Reason)};
                %% skip: called via FFI — proxy wraps the throw, we detect bunit_skip error kind
                %% BT-5806: the error message is a tagged String; the
                %% TestEntry `reason` is its plain text.
                error:#{error := #beamtalk_error{kind = bunit_skip, message = SkipReason}} ->
                    {skip, MethodName, reason_text(SkipReason)};
                %% Bare #beamtalk_error{} clauses: normally errors are wrapped
                %% by beamtalk_error:raise/1 and caught by the TestReason clause
                %% below. These remain as a safety net for any path that raises
                %% an unwrapped record directly.
                error:#beamtalk_error{} = TestError:TestST1 ->
                    test_failure(MethodName, decode_beam_error(TestError), Module, TestST1);
                error:undef:TestST ->
                    #{error := UndefError} =
                        beamtalk_exception_handler:ensure_wrapped(
                            error, undef, TestST
                        ),
                    %% The DNU text has no rendered trace, so its structured
                    %% frames must not carry one either (frames[i] <-> "at" line i).
                    test_failure_untraced(
                        MethodName, decode_beam_error(UndefError), Module, TestST
                    );
                TestClass:TestReason:TestST ->
                    %% BT-4850: an error raised in an actor keeps
                    %% that process's stack; show it, as `beamtalk run` does.
                    test_failure(
                        MethodName,
                        error_head(TestClass, TestReason),
                        Module,
                        failure_stacktrace(Module, TestReason, TestST)
                    )
            after
                case HasTearDown of
                    true ->
                        try
                            Module:dispatch(tearDown, [], SetUpInstance)
                        catch
                            %% Don't mask the original test failure
                            TearDownClass:TearDownReason:TearDownST ->
                                warn_teardown(
                                    Module,
                                    <<"tearDown">>,
                                    [<<" after ">>, atom_to_binary(MethodName, utf8)],
                                    {TearDownClass, TearDownReason, TearDownST}
                                )
                        end;
                    false ->
                        ok
                end
            end,
        attach_property_failure(TestResult)
    catch
        %% skip: called from setUp — propagate as skip, not failure
        throw:{bunit_skip, SetupSkipReason} ->
            {skip, MethodName, reason_text(SetupSkipReason)};
        %% skip: called from setUp via FFI — proxy wraps the throw, we detect bunit_skip error kind
        error:#{error := #beamtalk_error{kind = bunit_skip, message = SetupFfiSkipReason}} ->
            {skip, MethodName, reason_text(SetupFfiSkipReason)};
        %% setUp or new() itself failed
        error:#beamtalk_error{} = SetupError ->
            Prefix = <<"setUp failed: ">>,
            {fail, MethodName, <<Prefix/binary, (decode_beam_error(SetupError))/binary>>};
        error:undef:SetupST ->
            #{error := SetupUndefError} =
                beamtalk_exception_handler:ensure_wrapped(
                    error, undef, SetupST
                ),
            Prefix = <<"setUp failed: ">>,
            {fail, MethodName, <<Prefix/binary, (decode_beam_error(SetupUndefError))/binary>>};
        SetupClass:SetupReason:SetupST ->
            Inner = format_test_error(SetupClass, SetupReason, SetupST),
            SetupMsg = <<"setUp failed: ", Inner/binary>>,
            {fail, MethodName, SetupMsg}
    end.

%% A property that failed left its `property` object for the test's `fail`
%% entry: the entry carries it when the test failed with that property's text,
%% not when the test caught it and then failed another way. Any other outcome
%% drops it. A replay whose property the test never reached fails: it did not
%% run the case it names.
-spec attach_property_failure(test_outcome()) -> test_outcome().
attach_property_failure({fail, Name, Message, Frames}) ->
    erase(?PD_REPLAY_REACHED),
    case erase(?PD_PROPERTY_FAILURE) of
        {Text, Info} ->
            case binary:match(Message, Text) of
                nomatch -> {fail, Name, Message, Frames};
                _ -> {fail, Name, Message, Frames, Info}
            end;
        undefined ->
            {fail, Name, Message, Frames}
    end;
attach_property_failure({pass, Name} = Outcome) ->
    erase(?PD_PROPERTY_FAILURE),
    case {erase(?PD_REPLAY_REACHED), maps:get(replay, property_options())} of
        {undefined, Token} when Token =/= undefined -> replay_not_reached(Name, Token);
        _ -> Outcome
    end;
attach_property_failure(Outcome) ->
    erase(?PD_PROPERTY_FAILURE),
    erase(?PD_REPLAY_REACHED),
    Outcome.

replay_not_reached(Name, Token) ->
    Property =
        case beamtalk_property:decode_token(Token) of
            {ok, PropertyName, _} -> property_name_text(PropertyName);
            {error, _} -> Token
        end,
    Text = iolist_to_binary([
        "property not replayed: the test passed without reaching ",
        Property,
        ", so the case its token names never ran",
        replay_line(Token)
    ]),
    {fail, Name, Text, []}.

-doc "Check the FlatMethods map for setUp/tearDown methods.".
-spec check_lifecycle_methods(atom(), map()) -> {boolean(), boolean()}.
check_lifecycle_methods(_Module, FlatMethods) when is_map(FlatMethods) ->
    {maps:is_key(setUp, FlatMethods), maps:is_key(tearDown, FlatMethods)}.

-doc """
Return true when setUp's result is a valid instance of the same class.

Prevents setUp's accidental non-instance return (e.g. `false` from
an untaken `ifTrue:` branch) from replacing `self` in test method dispatch.
A valid result is a map carrying the same `'$beamtalk_class'` tag as the
original instance — i.e. the normal value-object case where setUp
assignments return an updated copy of self.
""".
-spec is_valid_setUp_result(term(), term()) -> boolean().
is_valid_setUp_result(Instance, Result) when is_map(Instance), is_map(Result) ->
    %% Use maps:find/2 so that two maps both lacking '$beamtalk_class' are NOT
    %% considered equal — the key must actually be present in both.
    case {maps:find(?BT_CLASS_TAG_KEY, Instance), maps:find(?BT_CLASS_TAG_KEY, Result)} of
        {{ok, Class}, {ok, Class}} -> true;
        _ -> false
    end;
is_valid_setUp_result(_Instance, _Result) ->
    false.

-doc """
Inject suite fixture into instance map.

Adds `suiteFixture => Value` to the instance so test methods and tearDown
can access it via `self.suiteFixture`. Always injects (even nil) so access
never crashes with badkey.
""".
-spec inject_suite_fixture(map(), term()) -> map().
inject_suite_fixture(Instance, SuiteFixture) when is_map(Instance) ->
    Instance#{suiteFixture => SuiteFixture};
inject_suite_fixture(Instance, _SuiteFixture) ->
    Instance.

-doc """
Run a batch of tests wrapped with setUpOnce/tearDownOnce lifecycle.

1. Creates temp instance, dispatches setUpOnce, captures return as Fixture
2. Calls TestFun(Fixture) which returns [{pass|fail|skip, ...}]
3. In `after`: creates temp instance, injects fixture, dispatches tearDownOnce

If setUpOnce fails, all test methods are failed with "setUpOnce failed: ..." message.
""".
-spec run_suite_lifecycle(
    atom(),
    atom(),
    map(),
    [atom()],
    fun((term()) -> [timed_result()])
) -> [timed_result()].
run_suite_lifecycle(_ClassName, Module, FlatMethods, TestMethods, TestFun) ->
    {HasSetUpOnce, HasTearDownOnce} = check_suite_lifecycle_methods(Module, FlatMethods),
    case HasSetUpOnce orelse HasTearDownOnce of
        false ->
            %% No suite lifecycle — skip overhead
            TestFun(nil);
        true ->
            try
                Fixture =
                    case HasSetUpOnce of
                        true ->
                            TempInstance = beamtalk_class_instantiation:default_instance(Module),
                            Module:dispatch(setUpOnce, [], TempInstance);
                        false ->
                            nil
                    end,
                try
                    TestFun(Fixture)
                after
                    run_teardown_once(Module, Fixture, HasTearDownOnce)
                end
            catch
                Class:Reason:ST ->
                    %% setUpOnce failed — fail ALL tests in this class
                    ErrorMsg =
                        <<"setUpOnce failed: ", (format_test_error(Class, Reason, ST))/binary>>,
                    [{{fail, M, ErrorMsg}, 0} || M <- TestMethods]
            end
    end.

-doc "Check the FlatMethods map for setUpOnce/tearDownOnce methods.".
-spec check_suite_lifecycle_methods(atom(), map()) -> {boolean(), boolean()}.
check_suite_lifecycle_methods(_Module, FlatMethods) when is_map(FlatMethods) ->
    {maps:is_key(setUpOnce, FlatMethods), maps:is_key(tearDownOnce, FlatMethods)}.

-doc "Run tearDownOnce. An error in it is logged, and does not change the test results.".
-spec run_teardown_once(atom(), term(), boolean()) -> ok.
run_teardown_once(Module, Fixture, true) ->
    try
        Instance = beamtalk_class_instantiation:default_instance(Module),
        WithFixture = inject_suite_fixture(Instance, Fixture),
        _ = Module:dispatch(tearDownOnce, [], WithFixture),
        ok
    catch
        Class:Reason:Stack ->
            warn_teardown(Module, <<"tearDownOnce">>, <<>>, {Class, Reason, Stack})
    end;
run_teardown_once(_Module, _Fixture, false) ->
    ok.

%% BT-7290: an error in a teardown does not fail the test, so the log is the only
%% place that shows it.
-spec warn_teardown(atom(), binary(), iodata(), {error | exit | throw, term(), list()}) -> ok.
warn_teardown(Module, Selector, When, {Class, Reason, Stack}) ->
    TestClass =
        case beamtalk_module_activation:extract_class_names(Module) of
            [Name | _] -> Name;
            [] -> Module
        end,
    What = [atom_to_binary(TestClass, utf8), <<">>">>, Selector, When],
    beamtalk_callback_log:warn(What, Class, Reason, Stack, #{domain => [beamtalk, stdlib]}).

-doc """
The one summary line: `N tests, P passed[, S skipped][, F failed] (D.Ds)`.
Shared by the REPL string (`format_results/2`) and `TestResult summary`
(`beamtalk_test_runner:result_summary/1`).
""".
-spec summary_line(
    non_neg_integer(), non_neg_integer(), non_neg_integer(), non_neg_integer(), number()
) -> binary().
summary_line(Total, Passed, Skipped, Failed, Duration) ->
    Parts =
        [io_lib:format("~tp tests", [Total]), io_lib:format("~tp passed", [Passed])] ++
            [io_lib:format("~tp skipped", [Skipped]) || Skipped > 0] ++
            [io_lib:format("~tp failed", [Failed]) || Failed > 0],
    beamtalk_error:chars_to_binary(
        io_lib:format("~ts (~.1fs)", [lists:join(", ", Parts), Duration])
    ).

-doc "Format test results for REPL display.".
-spec format_results([test_outcome()], float()) -> binary().
format_results(Results, Duration) ->
    Total = length(Results),
    Passed = length([ok || {pass, _} <- Results]),
    Skipped = length([ok || {skip, _, _} <- Results]),
    Failed = Total - Passed - Skipped,
    Summary = summary_line(Total, Passed, Skipped, Failed, Duration),
    case failures(Results) of
        [] ->
            Summary;
        Failed0 ->
            Lines = [io_lib:format("  FAIL: ~ts\n    ~ts\n", [M, Msg]) || {M, Msg} <- Failed0],
            unicode:characters_to_binary([Summary, "\n\n" | Lines])
    end.

-doc "Failed results as `{Name, Message}`, whether or not they carry frames.".
-spec failures(list()) -> [{atom(), binary()}].
failures(Results) ->
    lists:filtermap(
        fun
            ({fail, M, Msg}) -> {true, {M, Msg}};
            ({fail, M, Msg, _Frames}) -> {true, {M, Msg}};
            ({fail, M, Msg, _Frames, _Extra}) -> {true, {M, Msg}};
            (_) -> false
        end,
        Results
    ).

-doc """
Like structure_results/3 for timed results: each test entry also carries
`duration`, in seconds (BT-6080), which the slowest-test summary reads.
""".
-spec structure_timed_results(atom(), [timed_result()], float()) -> structured_result().
structure_timed_results(ClassName, Timed, Duration) ->
    #{tests := Tests} = Structured = structure_results(ClassName, untimed(Timed), Duration),
    Durations = [Ms / 1000.0 || {_Result, Ms} <- Timed],
    Structured#{
        tests := [
            Test#{duration => Seconds}
         || {Test, Seconds} <- lists:zip(Tests, Durations)
        ]
    }.

-doc "Convert raw test results to structured map.".
-spec structure_results(atom(), [test_outcome()], float()) -> structured_result().
structure_results(ClassName, Results, Duration) ->
    Total = length(Results),
    Passed = length([ok || {pass, _} <- Results]),
    Skipped = length([ok || {skip, _, _} <- Results]),
    Failed = Total - Passed - Skipped,
    Tests = lists:map(
        fun
            ({pass, Name}) ->
                #{name => Name, class => ClassName, status => pass};
            ({skip, Name, Reason}) ->
                #{name => Name, class => ClassName, status => skip, reason => Reason};
            ({fail, Name, Msg}) ->
                #{name => Name, class => ClassName, status => fail, error => Msg};
            ({fail, Name, Msg, Frames}) ->
                #{name => Name, class => ClassName, status => fail, error => Msg, frames => Frames};
            ({fail, Name, Msg, Frames, Extra}) ->
                maps:merge(
                    Extra,
                    #{
                        name => Name,
                        class => ClassName,
                        status => fail,
                        error => Msg,
                        frames => Frames
                    }
                )
        end,
        Results
    ),
    #{
        class => ClassName,
        total => Total,
        passed => Passed,
        failed => Failed,
        skipped => Skipped,
        duration => Duration,
        tests => Tests
    }.

-doc """
Run the tests in a process of their own, so that what a test leaves in its
process does not reach the one that asked for the run.
""".
-spec spawn_test_execution(atom(), list(), atom(), atom(), map(), {pid(), term()}) -> pid().
spawn_test_execution(Selector, Args, ClassName, TestModule, FlatMethods, From) ->
    Run = beamtalk_refactor_support:keep_save_mark(fun() ->
        try
            %% FlatMethods holds only the class's own instance methods; add the
            %% inherited ones (BT-3768).
            AllMethods = maps:merge(
                maps:from_keys(test_class_selectors(ClassName), true), FlatMethods
            ),
            Result = execute_tests(Selector, Args, ClassName, TestModule, AllMethods),
            gen_server:reply(From, {ok, ffi_string(Result)})
        catch
            C:E:ST ->
                Error =
                    case E of
                        #beamtalk_error{} ->
                            E;
                        _ ->
                            Err0 = beamtalk_error:new(test_execution_failed, ClassName),
                            Err1 = beamtalk_error:with_selector(Err0, Selector),
                            %% BT-4236: keep the raw crash term for `Exception>>reason`.
                            beamtalk_error:with_details(Err1, #{reason => E})
                    end,
                ?LOG_ERROR(
                    "Test execution ~p:~p failed: ~p:~p",
                    [ClassName, Selector, C, E],
                    #{
                        class => ClassName,
                        selector => Selector,
                        error_class => C,
                        error => E,
                        stacktrace => ST,
                        domain => [beamtalk, stdlib]
                    }
                ),
                gen_server:reply(From, {error, Error})
        end
    end),
    spawn(Run).

%%====================================================================
%% Properties (ADR 0163 decision 2): forAll:check: and friends
%%====================================================================

-doc """
Run a property on behalf of `Self` (a test instance): `Arbitrary` is the
`Arbitrary`, `Check` the one-argument check on the generated value, `Arity`
the number of arguments the user's block takes (to show a failing value),
`Ensure` the per-case teardown block or `nil`, `Selector` the message the test sent, for error text.

The property is named `Class>>selector#k`: `k` counts the `forAll:` calls the
test has made, so two properties in one test get different streams and tokens.
A failure raises `assertion_failed` with the text of decision 2.
""".
-spec run_property(term(), term(), fun(), pos_integer(), term(), atom()) -> nil.
run_property(Self, Arbitrary, Check, Arity, Ensure, Selector) ->
    ClassName = beamtalk_primitive:class_of(Self),
    case beamtalk_property:is_arbitrary(Arbitrary) of
        true ->
            ok;
        false ->
            beamtalk_error:raise_arg_type(
                'TestCase', Selector, 1, anArbitrary, 'Arbitrary', Arbitrary
            )
    end,
    Ensure =:= nil orelse is_function(Ensure, 1) orelse arity_error(Selector, 1, Ensure),
    TestSelector = test_selector(Selector),
    K = next_property_ordinal(),
    LimitMs = class_setting(
        ClassName, propertyCaseLimits, TestSelector, ?DEFAULT_PROPERTY_CASE_LIMIT_MS
    ),
    PropertyOptions = property_options(),
    Name = {atom_to_binary(ClassName, utf8), atom_to_binary(TestSelector, utf8), K},
    %% A new property starts its shrunk-message throttle afresh, and the
    %% `property` object of an earlier (caught) failure is not this one's.
    erase(?PD_SHRUNK_SENT_AT),
    erase(?PD_PROPERTY_FAILURE),
    case maps:get(replay, PropertyOptions) of
        undefined ->
            %% `--property-cases` overrides every property's own count.
            Cases =
                case maps:get(cases, PropertyOptions) of
                    undefined ->
                        class_setting(
                            ClassName, propertyCases, TestSelector, ?DEFAULT_PROPERTY_CASES
                        );
                    Override ->
                        Override
                end,
            Seed = maps:get(seed, PropertyOptions),
            run_property_cases(Arbitrary, Check, Arity, Ensure, Name, Seed, Cases, LimitMs);
        Token ->
            replay_property(Token, Name, Arbitrary, Check, Arity, Ensure, LimitMs)
    end.

run_property_cases(Arbitrary, Check, Arity, Ensure, Name, BaseSeed, Cases, LimitMs) ->
    Opts = #{
        name => Name,
        base_seed => BaseSeed,
        cases => Cases,
        case_limit_ms => LimitMs,
        ensure =>
            case Ensure of
                nil -> undefined;
                _ -> Ensure
            end,
        %% The runner extends this test's deadline and says what it now is, so
        %% shrinking stops before it (BT-6453). No runner: no deadline.
        deadline => property_announce(Name, Cases, LimitMs),
        on_event => progress_reporter(Name, Arity, LimitMs)
    },
    property_result(
        beamtalk_property:check(Arbitrary, Check, Opts), Name, Cases, BaseSeed, LimitMs, Arity
    ).

-doc """
The property options of the run this process belongs to: `seed` (the base
seed, default 0), `cases` (a count that overrides every property's own, or
`undefined`) and `replay` (a replay token, or `undefined`). A runner or test
process answers the options it was given (`with_property_options/2`); with
none, the application env of `beamtalk_stdlib` gives the seed and case count,
which is how `beamtalk test` passes `--property-seed` and `--property-cases`
(ADR 0163 decision 3). A replay is only ever given (`run:replay:`,
`beamtalk_test_runner:run_replay/1`, which `--property-replay` calls).
""".
-spec property_options() -> #{seed := non_neg_integer(), cases := term(), replay := term()}.
property_options() ->
    case get(?PD_PROPERTY_OPTIONS) of
        Options when is_map(Options) ->
            Options;
        _ ->
            #{
                seed => application:get_env(beamtalk_stdlib, property_seed, 0),
                cases => application:get_env(beamtalk_stdlib, property_cases, undefined),
                replay => undefined
            }
    end.

-doc """
Run `Fun` with `Overrides` (any of `seed`, `cases`, `replay`) laid over the
property options of this process, and restore them afterwards. The tests it
starts inherit them. This is how the `test` op and `run:replay:` pass options
per call, without touching the application env that other runs share.
""".
-spec with_property_options(map(), fun(() -> Result)) -> Result.
with_property_options(Overrides, Fun) ->
    Previous = get(?PD_PROPERTY_OPTIONS),
    put(?PD_PROPERTY_OPTIONS, maps:merge(property_options(), Overrides)),
    try
        Fun()
    after
        case Previous of
            undefined -> erase(?PD_PROPERTY_OPTIONS);
            _ -> put(?PD_PROPERTY_OPTIONS, Previous)
        end
    end.

-doc """
Run `Fun` with `Listener` hearing of the tests that this process runs, and the processes that
`beamtalk_test_runner` starts for it. A test that runs other tests is told once, as itself.
""".
-spec with_listener(listener() | undefined, fun(() -> Result)) -> Result.
with_listener(undefined, Fun) ->
    Fun();
with_listener(Listener, Fun) ->
    put(?PD_LISTENER, Listener),
    try
        Fun()
    after
        erase(?PD_LISTENER)
    end.

-spec listener() -> listener() | undefined.
listener() -> get(?PD_LISTENER).

-spec tell(news()) -> ok.
tell(News) ->
    case listener() of
        undefined ->
            ok;
        Listener ->
            _ = Listener(News),
            ok
    end.

%% Replay mode (`--property-replay`, `run:replay:`): the one property the token
%% names runs once, on the token's recorded choices; every other `forAll:` of
%% the test is skipped. A case that no longer fails passes.
replay_property(Token, Name, Arbitrary, Check, Arity, Ensure, LimitMs) ->
    case beamtalk_property:decode_token(Token) of
        {ok, Name, Choices} ->
            put(?PD_REPLAY_REACHED, true),
            replay_case(Token, Name, Choices, Arbitrary, Check, Arity, Ensure, LimitMs);
        {ok, _OtherProperty, _} ->
            nil;
        {error, Reason} ->
            fail(bad_token_text(Reason))
    end.

replay_case(Token, Name, Choices, Arbitrary, Check, Arity, Ensure, LimitMs) ->
    Source = beamtalk_property:replay_source(Choices),
    Evaluation = beamtalk_property:evaluate_isolated(Arbitrary, Check, Source, LimitMs),
    ok = beamtalk_property:after_case(
        Evaluation,
        case Ensure of
            nil -> undefined;
            _ -> Ensure
        end
    ),
    case Evaluation of
        #{outcome := {fail, Failure}} ->
            %% The same `property` object a failing run reports: the case is the
            %% token's, which carries no case number.
            property_failure(
                property_object(Name, maps:get(seed, property_options()), null, 0, Token),
                [
                    "property replayed: the case fails again\n    ",
                    shrunk_value_text(Evaluation, Arity),
                    "\n  failure: ",
                    failure_text(Failure, LimitMs),
                    replay_line(Token)
                ]
            );
        _ ->
            nil
    end.

%% The engine's events as the runner's progress messages (decision 3). A case
%% that is still unfinished has no replay token: its choices are not known
%% until it ends, so `case_no` carries `none`; a failure and every accepted
%% shrink carry the token that replays them.
progress_reporter(Name, Arity, LimitMs) ->
    Token = fun(#{choices := Choices}) -> beamtalk_property:encode_token(Name, Choices) end,
    Value = fun(E) -> iolist_to_binary(shrunk_value_text(E, Arity)) end,
    fun
        ({case_start, I}) ->
            property_progress({case_no, Name, I, none});
        ({failed, I, #{outcome := {fail, Failure}} = E}) ->
            Error = iolist_to_binary(failure_text(Failure, LimitMs)),
            property_progress({failed, Name, I, Token(E), Value(E), Error});
        ({shrunk, Steps, E}) ->
            property_progress({shrunk, Name, Steps, Token(E), Value(E)})
    end.

property_result(#{result := passed}, _Name, _Cases, _Seed, _LimitMs, _Arity) ->
    nil;
property_result(#{result := gave_up, discards := Discards, attempts := N}, _, _, _, _, _) ->
    {Reason, Count} = most_discarded(Discards),
    fail(
        beamtalk_error:chars_to_binary(
            io_lib:format(
                "property gave up: ~ts discarded ~b of ~b cases (more than 10 per accepted case)",
                [discard_cause(Reason), Count, N]
            )
        )
    );
property_result(
    #{result := ensure_failed, ensure := Ensure}, _Name, _Cases, _Seed, _LimitMs, Arity
) ->
    #{class := Class, reason := Reason, value := Value0} = Ensure,
    Value = value_text(Value0, Arity),
    fail(
        beamtalk_error:chars_to_binary(
            io_lib:format(
                "property ensure: block failed, and shrinking stopped (it ran on ~ts): ~ts",
                [Value, nested_error_head(Class, Reason)]
            )
        )
    );
property_result(#{result := failed} = Result, Name, Cases, Seed, LimitMs, Arity) ->
    #{failing_case := Case, shrunk := Shrunk, shrink := Shrink, token := Token} = Result,
    Steps = maps:get(steps, Shrink),
    Header =
        case maps:get(stopped, Shrink) of
            limit ->
                io_lib:format(
                    "property falsified at case ~b of ~b (base seed ~b); shrinking stopped at its limit"
                    " after ~b steps; the smallest value found so far:",
                    [Case, Cases, Seed, Steps]
                );
            _ ->
                io_lib:format(
                    "property falsified at case ~b of ~b (base seed ~b); shrunk in ~b steps to:",
                    [Case, Cases, Seed, Steps]
                )
        end,
    #{outcome := {fail, Failure}} = Shrunk,
    {ObjectToken, Replay} =
        case Failure of
            #{phase := generate} ->
                {null,
                    "\n  replay: (the Arbitrary hung before it made a value: there is no replay token)"};
            _ ->
                {Token, replay_line(Token)}
        end,
    property_failure(
        property_object(Name, Seed, Case, Steps, ObjectToken),
        [
            Header,
            "\n    ",
            shrunk_value_text(Shrunk, Arity),
            "\n  failure: ",
            failure_text(Failure, LimitMs),
            Replay
        ]
    ).

%% Fail the test with a property's failure `Text`, leaving its `property`
%% object for the test's `fail` entry. The object is the entry's only while the
%% test fails with this text: a test that catches the failure and then fails
%% another way reports no `property` (`attach_property_failure/1`).
-spec property_failure(map(), iodata()) -> no_return().
property_failure(Object, Text0) ->
    Text = iolist_to_binary(Text0),
    put(?PD_PROPERTY_FAILURE, {Text, #{property => Object}}),
    fail(Text).

%% The discard that happened most, and how often.
most_discarded(Discards) ->
    hd(lists:reverse(lists:keysort(2, maps:to_list(Discards)))).

discard_cause(filter) -> <<"`filter:`">>;
discard_cause(assume) -> <<"`assume:`">>;
discard_cause(overrun) -> <<"generation (a case that made too many choices)">>;
discard_cause(invalid_choice) -> <<"generation (an invalid choice)">>.

%% The value a failing case was made with. `forAll:and:check:` draws a Tuple of
%% its two values; both are shown as the block's two arguments.
shrunk_value_text(#{has_value := false}, _Arity) ->
    <<"(no value: the Arbitrary did not make one)">>;
shrunk_value_text(#{value := Value}, Arity) ->
    value_text(Value, Arity).

value_text(Value, 2) when is_tuple(Value) ->
    lists:join(<<", ">>, [beamtalk_primitive:print_string(V) || V <- tuple_to_list(Value)]);
value_text(Value, _Arity) ->
    beamtalk_primitive:print_string(Value).

failure_text(#{kind := false}, _LimitMs) ->
    <<"the block answered false">>;
failure_text(#{kind := timeout, phase := generate}, LimitMs) ->
    iolist_to_binary(
        io_lib:format("the Arbitrary exceeded the ~b ms case limit and was stopped", [LimitMs])
    );
failure_text(#{kind := timeout}, LimitMs) ->
    iolist_to_binary(
        io_lib:format("the case exceeded the ~b ms case limit and was stopped", [LimitMs])
    );
failure_text(#{kind := raised, class := Class, reason := Reason}, _LimitMs) ->
    nested_error_head(Class, Reason).

%% `error_head/2` inside a property's report, whose other lines are indented: so
%% is what follows the first line, such as the hint.
nested_error_head(Class, Reason) ->
    binary:replace(error_head(Class, Reason), <<"\n">>, <<"\n    ">>, [global]).

%% The block's arity is the user's contract; a wrong one is not a failing case.
-spec arity_error(atom(), pos_integer(), term()) -> no_return().
arity_error(Selector, Arity, Block) ->
    Error0 = beamtalk_error:new(arity_mismatch, 'TestCase', Selector),
    Error1 = beamtalk_error:with_message(
        Error0,
        beamtalk_error:chars_to_binary(
            io_lib:format("~ts expects a block of ~b argument(s), got ~ts", [
                Selector, Arity, beamtalk_primitive:print_string(Block)
            ])
        )
    ),
    beamtalk_error:raise(Error1).

%% The selector of the test that is running: set by `run_test_method/5` in the
%% test process. A `forAll:` anywhere else (a worker, a bare instance) has no
%% test to name its property after.
test_selector(Selector) ->
    case get(?PD_TEST_SELECTOR) of
        undefined ->
            Error0 = beamtalk_error:new(invalid_state, 'TestCase', Selector),
            beamtalk_error:raise(
                beamtalk_error:with_message(
                    Error0,
                    beamtalk_error:chars_to_binary(
                        io_lib:format(
                            "~ts can only be sent from a running test method "
                            "(and not from inside a property's block)",
                            [Selector]
                        )
                    )
                )
            );
        TestSelector ->
            TestSelector
    end.

next_property_ordinal() ->
    K =
        case get(?PD_PROPERTY_ORDINAL) of
            undefined -> 1;
            N -> N + 1
        end,
    put(?PD_PROPERTY_ORDINAL, K),
    K.

%%====================================================================
%% FFI shims — (Erlang beamtalk_test_case) dispatch
%%====================================================================

%% should:raise: → should/2
should(Block, ErrorKind) -> should_raise(Block, ErrorKind).

%% The Beamtalk methods declare `-> String` (BT-4308), and a String is the
%% tagged `{beamtalk_string, Bin}` at run time, not a raw binary.
ffi_string(Bin) when is_binary(Bin) -> {beamtalk_string, Bin}.

%% skipTest: → skipTest/1
%%
%% Uses error (not throw) so it survives beamtalk_erlang_proxy dispatch,
%% which catches all throws and wraps them as erlang_throw errors.
%% run_test_method/4 detects bunit_skip errors and counts them as skips.
-spec skipTest(term()) -> no_return().
skipTest(Reason) ->
    Error0 = beamtalk_error:new(bunit_skip, 'TestCase'),
    beamtalk_error:raise(beamtalk_error:with_message(Error0, reason_text(Reason))).

%% allowUnknownCast: → allowUnknownCast/1
-spec allowUnknownCast(term()) -> nil.
allowUnknownCast(Selector) when is_atom(Selector) ->
    ok = beamtalk_test_report:allow_unknown_cast(Selector),
    nil;
allowUnknownCast(Selector) ->
    beamtalk_error:raise_type_error(
        'TestCase', 'allowUnknownCast:', <<"The selector must be a Symbol">>, #{got => Selector}
    ).

%% suiteFixture: → suiteFixture/1
%%
%% Returns the suite fixture from the instance map, or nil if not present.
%% The BUnit runner injects `suiteFixture => Value` into the instance map
%% before test methods run, so this returns the setUpOnce return value.
suiteFixture(Self) when is_map(Self) ->
    maps:get(suiteFixture, Self, nil);
suiteFixture(_Self) ->
    nil.

%% forAll:check: / forAll:check:ensure: -> propertyCheck/4. The Beamtalk side
%% sends `nil` when there is no `ensure:` block.
-spec propertyCheck(term(), term(), term(), term()) -> nil.
propertyCheck(Self, Arbitrary, Check, Ensure) ->
    Selector =
        case Ensure of
            nil -> 'forAll:check:';
            _ -> 'forAll:check:ensure:'
        end,
    is_function(Check, 1) orelse arity_error(Selector, 1, Check),
    run_property(Self, Arbitrary, Check, 1, Ensure, Selector).

%% forAll:and:check: -> propertyCheck2/4: one Arbitrary of both values.
-spec propertyCheck2(term(), term(), term(), term()) -> nil.
propertyCheck2(Self, G1, G2, Check) ->
    Selector = 'forAll:and:check:',
    beamtalk_property:is_arbitrary(G1) orelse
        beamtalk_error:raise_arg_type('TestCase', Selector, 1, anArbitrary, 'Arbitrary', G1),
    beamtalk_property:is_arbitrary(G2) orelse
        beamtalk_error:raise_arg_type('TestCase', Selector, 2, anotherArbitrary, 'Arbitrary', G2),
    is_function(Check, 2) orelse arity_error(Selector, 2, Check),
    Pair = beamtalk_property:tuple([G1, G2]),
    run_property(
        Self, Pair, fun({A, B}) -> Check(A, B) end, 2, nil, Selector
    ).

%% assume: -> propertyAssume/1
-spec propertyAssume(term()) -> nil.
propertyAssume(Condition) ->
    beamtalk_property:assume(Condition),
    nil.
