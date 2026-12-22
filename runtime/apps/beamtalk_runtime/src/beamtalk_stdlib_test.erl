%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_stdlib_test).

%%% **DDD Context:** Object System Context

-moduledoc """
Stdlib expression test runner for compiled `// =>` assertion tests.

Provides the runtime support for stdlib expression tests (ADR 0014 Phase 1).
The Rust test compiler generates thin EUnit wrappers that call into this
module rather than inlining all formatting, matching, and assertion logic.

Assertion spec types:
  {value, EvalModule, Expected, VarName, Location}
  {value_wildcard, EvalModule, Expected, VarName, Location}
  {value_any, EvalModule, VarName, Location}
  {error, EvalModule, ExpectedKind, VarName, Location}

Where:
  EvalModule  :: atom()   - compiled expression module with eval/1
  Expected    :: binary() - expected formatted result string
  ExpectedKind:: atom()   - expected error kind for error assertions
  VarName     :: atom() | none - variable name for binding assignment
  Location    :: binary() - source location "file:line `expr`"
""".

-include_lib("beamtalk_runtime/include/beamtalk_sentinel_tags.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% BT-5906: hang guard (ms) for a value object's printString on the test-oracle
%% formatting path; far above any realistic runtime, never a display budget.
-define(ORACLE_PRINT_HANG_GUARD_MS, 60000).

-export([
    run_and_assert/2,
    report_results/2,
    format_result/1,
    matches_pattern/2
]).

%% ──────────────────────────────────────────────────────────────────────────
%% run_and_assert/2 — main entry point for EUnit wrappers
%% ──────────────────────────────────────────────────────────────────────────

-doc """
Run a list of assertion specs sequentially, threading bindings.

Each assertion is wrapped in try/catch so failures don't cascade.
Variable bindings carry forward on success; on crash, the previous
bindings are preserved for subsequent assertions.

Prints structured output for the Rust result parser:
  RESULTS:module:passed:failed
  FAIL location
    expected: value
    got:      value
""".
-spec run_and_assert(atom(), list()) -> ok | no_return().
run_and_assert(TestModule, Assertions) ->
    {_FinalBindings, Results} = lists:foldl(
        fun(Spec, {Bindings, Acc}) ->
            {NewBindings, Result} = run_one(Spec, Bindings),
            {NewBindings, [Result | Acc]}
        end,
        {#{}, []},
        Assertions
    ),
    report_results(TestModule, lists:reverse(Results)).

-doc """
Print per-result failure blocks and the summary line, then signal EUnit
pass/fail.

This is the one producer of the structured output the Rust result parser
reads (`parse_eunit_output` in `crates/beamtalk-cli/src/commands/test_stdlib.rs`):
`FAIL location` blocks with indented detail lines, then
`RESULTS:module:passed:failed`. Shared by `run_and_assert/2` and by the
BUnit fixture wrappers of `beamtalk test-docs`
(`beamtalk_test_runner:run_class_for_eunit/2`).

Result shapes:
  {pass, Location}
  {skip, Location}                              - neither passed nor failed
  {fail, Location, Expected, Actual}
  {crash, Location, Class, Reason, Stack}
  {test_failure, Location, Message}             - a failed BUnit test method
""".
-spec report_results(atom(), [tuple()]) -> ok | no_return().
report_results(TestModule, Results) ->
    Passed = length([ok || {pass, _} <- Results]),
    Skipped = length([ok || {skip, _} <- Results]),
    Failed = length(Results) - Passed - Skipped,
    %% EUnit shows a failed test's output as `output:<<"...`, which would glue
    %% the first FAIL line onto that prefix and hide it from the parser.
    case Failed of
        0 -> ok;
        _ -> io:format("~n")
    end,
    %% Print individual failures first (before summary)
    lists:foreach(
        fun
            ({fail, Location, Expected, Actual}) ->
                io:format(
                    "FAIL ~s~n  expected: ~s~n  got:      ~s~n",
                    [Location, Expected, Actual]
                );
            ({crash, Location, Class, Reason, _Stack}) ->
                io:format("FAIL ~s~n  crashed:  ~p:~p~n", [Location, Class, Reason]);
            ({test_failure, Location, Message}) ->
                %% Indent every line so the parser keeps a multi-line
                %% message inside this FAIL block.
                Indented = string:replace(Message, "\n", "\n  ", all),
                io:format("FAIL ~ts~n  ~ts~n", [Location, Indented]);
            ({pass, _}) ->
                ok;
            ({skip, _}) ->
                ok
        end,
        Results
    ),
    %% Print structured results line
    io:format("RESULTS:~s:~p:~p~n", [TestModule, Passed, Failed]),
    %% Signal EUnit pass/fail
    case Failed of
        0 -> ok;
        _ -> error({test_failures, Failed})
    end.

%% ──────────────────────────────────────────────────────────────────────────
%% Individual assertion runners
%% ──────────────────────────────────────────────────────────────────────────

-doc "Run a single assertion spec, returning {NewBindings, Result}.".
-spec run_one(tuple(), map()) -> {map(), tuple()}.

%% Value assertion: compare format_result(Value) =:= Expected
run_one({value, EvalMod, Expected, VarName, Location}, Bindings) ->
    try EvalMod:eval(Bindings) of
        {Value, RawBindings} ->
            NewBindings = maybe_bind(VarName, Value, RawBindings),
            Actual = format_result(Value),
            case Actual =:= Expected of
                true -> {NewBindings, {pass, Location}};
                false -> {NewBindings, {fail, Location, Expected, Actual}}
            end
    catch
        Class:Reason:Stack ->
            {Bindings, {crash, Location, Class, Reason, Stack}}
    end;
%% Wildcard value assertion: use matches_pattern/2
run_one({value_wildcard, EvalMod, Expected, VarName, Location}, Bindings) ->
    try EvalMod:eval(Bindings) of
        {Value, RawBindings} ->
            NewBindings = maybe_bind(VarName, Value, RawBindings),
            Actual = format_result(Value),
            case matches_pattern(Expected, Actual) of
                true -> {NewBindings, {pass, Location}};
                false -> {NewBindings, {fail, Location, Expected, Actual}}
            end
    catch
        Class:Reason:Stack ->
            {Bindings, {crash, Location, Class, Reason, Stack}}
    end;
%% Any value assertion (bare wildcard _): execute but don't check result
run_one({value_any, EvalMod, VarName, Location}, Bindings) ->
    try EvalMod:eval(Bindings) of
        {Value, RawBindings} ->
            NewBindings = maybe_bind(VarName, Value, RawBindings),
            {NewBindings, {pass, Location}}
    catch
        Class:Reason:Stack ->
            {Bindings, {crash, Location, Class, Reason, Stack}}
    end;
%% Error assertion: expect expression to raise #beamtalk_error{kind = Kind}
run_one({error, EvalMod, ExpectedKind, _VarName, Location}, Bindings) ->
    try EvalMod:eval(Bindings) of
        {_Value, _RawBindings} ->
            %% Expression succeeded but we expected an error
            ExpectedBin = atom_to_binary(ExpectedKind, utf8),
            {Bindings, {fail, Location, <<"ERROR: ", ExpectedBin/binary>>, <<"no error raised">>}}
    catch
        %% Wrapped Exception objects (ADR 0015)
        error:#{
            ?BT_CLASS_TAG_KEY := _,
            error := {beamtalk_error, Kind, _, _, _, _, _}
        } ->
            check_error_kind(Kind, ExpectedKind, Location, Bindings);
        %% Direct #beamtalk_error{} records
        error:{beamtalk_error, Kind, _, _, _, _, _} ->
            check_error_kind(Kind, ExpectedKind, Location, Bindings);
        %% Future-rejected errors
        throw:{future_rejected, {beamtalk_error, Kind, _, _, _, _, _}} ->
            check_error_kind(Kind, ExpectedKind, Location, Bindings);
        %% Plain atom errors (e.g., badarith, badarg)
        error:ExpectedKind ->
            {Bindings, {pass, Location}};
        %% Other errors
        error:OtherReason ->
            OtherBin = beamtalk_error:chars_to_binary(io_lib:format("~tp", [OtherReason])),
            ExpectedBin = atom_to_binary(ExpectedKind, utf8),
            {Bindings,
                {fail, Location, <<"ERROR: ", ExpectedBin/binary>>, <<"ERROR: ", OtherBin/binary>>}};
        Class:Reason:Stack ->
            {Bindings, {crash, Location, Class, Reason, Stack}}
    end.

-doc "Check if caught error kind matches expected.".
-spec check_error_kind(atom(), atom(), binary(), map()) -> {map(), tuple()}.
check_error_kind(Kind, ExpectedKind, Location, Bindings) ->
    case Kind =:= ExpectedKind of
        true ->
            {Bindings, {pass, Location}};
        false ->
            KindBin = atom_to_binary(Kind, utf8),
            ExpectedBin = atom_to_binary(ExpectedKind, utf8),
            {Bindings,
                {fail, Location, <<"ERROR: ", ExpectedBin/binary>>, <<"ERROR: ", KindBin/binary>>}}
    end.

-doc "Optionally bind a variable name to the result value.".
-spec maybe_bind(atom() | none, term(), map()) -> map().
maybe_bind(none, _Value, Bindings) ->
    maps:remove(?BT_REPL_RETURN_TAKEN_KEY, Bindings);
maybe_bind(VarName, Value, Bindings) ->
    (maps:remove(?BT_REPL_RETURN_TAKEN_KEY, Bindings))#{VarName => Value}.

%% ──────────────────────────────────────────────────────────────────────────
%% format_result/1 — Beamtalk value → display string
%% ──────────────────────────────────────────────────────────────────────────

-doc """
Format a Beamtalk runtime value to its display binary string.

Mirrors the REPL's term_to_json formatting so that expected values
written as strings (like E2E tests) match correctly.

The float, pid, `#beamtalk_object{}`, and `{beamtalk_supervisor,
...}` cases delegate to `beamtalk_primitive`'s canonical renderers
(`print_string/1`, `pid_label/1`) rather than each carrying its own copy —
`pid_label/1` distinguishes a dead pid from a live one, and
`#beamtalk_object{}` is matched via the record rather than raw `element/2`
calls.
""".
-spec format_result(term()) -> binary().
format_result(V) when is_integer(V) ->
    integer_to_binary(V);
format_result(V) when is_float(V) ->
    beamtalk_primitive:print_string(V);
format_result(true) ->
    <<"true">>;
format_result(false) ->
    <<"false">>;
format_result(nil) ->
    <<"nil">>;
format_result(V) when is_atom(V) ->
    %% BT-6247: a Symbol result displays exactly as at the REPL (`#foo`,
    %% `#'foo bar'`); `true`/`false`/`nil` are matched above.
    beamtalk_repl_json:term_to_json(V);
format_result(V) when is_binary(V) ->
    V;
format_result({beamtalk_string, Bin}) when is_binary(Bin) ->
    %% BT-4173: a String result displays as its text.
    Bin;
format_result(V) when is_function(V) ->
    beamtalk_primitive:block_label(V);
format_result(V) when is_pid(V) ->
    beamtalk_primitive:pid_label(V);
format_result(V) when
    is_tuple(V),
    tuple_size(V) >= 2,
    (element(1, V) =:= beamtalk_object orelse ?IS_CLASS_OBJECT(V) orelse ?IS_METACLASS_OBJECT(V))
->
    %% ADR 0036 / ADR 0094 / ADR 0158 D2: class objects, metaclass objects and
    %% live actor instances — beamtalk_primitive:print_string/1 handles all three.
    beamtalk_primitive:print_string(V);
format_result(V) when is_map(V) ->
    %% Use print_string for Beamtalk display format, with the oracle's hang
    %% guard (see the list clause) as the only bound on a nested printString.
    beamtalk_actor_print:with_value_guard(
        ?ORACLE_PRINT_HANG_GUARD_MS, fun() -> beamtalk_primitive:print_string(V) end
    );
format_result(V) when is_list(V) ->
    case V of
        [] ->
            <<"[]">>;
        _ ->
            try
                %% BT-5906: the REPL bounds a value object's printString to a short
                %% result budget; a test oracle must not change with load, so it
                %% only has a hang guard.
                iolist_to_binary(
                    json:encode(
                        beamtalk_actor_print:with_value_guard(
                            ?ORACLE_PRINT_HANG_GUARD_MS,
                            fun() -> [beamtalk_repl_json:element_to_json(E) || E <- V] end
                        )
                    )
                )
            catch
                _:_ -> beamtalk_error:chars_to_binary(io_lib:format("~tp", [V]))
            end
    end;
format_result({beamtalk_supervisor, _, _, _} = Sup) ->
    %% ADR 0094: supervisors render kind-headed and positional,
    %% Supervisor(Class, pid) / DynamicSupervisor(Class, pid) by ancestry.
    beamtalk_primitive:print_string(Sup);
format_result({beamtalk_future, _} = Future) ->
    %% Auto-await tagged futures before formatting.
    Value = beamtalk_future:await(Future),
    format_result(Value);
format_result(V) ->
    beamtalk_error:chars_to_binary(io_lib:format("~tp", [V])).

%% ──────────────────────────────────────────────────────────────────────────
%% matches_pattern/2 — glob-style wildcard matching
%% ──────────────────────────────────────────────────────────────────────────

-doc """
Glob-style pattern matching where `_` matches any substring,
but only when `_` is NOT flanked by alphanumeric characters on both sides.
This preserves literal underscores in identifiers like `does_not_understand`.
""".
-spec matches_pattern(binary(), binary()) -> boolean().
matches_pattern(Pattern, Actual) ->
    Segments = wildcard_segments(Pattern),
    matches_segments(Segments, Actual, 0, true).

wildcard_segments(Pattern) ->
    Chars = binary_to_list(Pattern),
    [list_to_binary(S) || S <- wildcard_split(Chars, [], [], none)].

wildcard_split([], CurRev, SegsRev, _Prev) ->
    lists:reverse([lists:reverse(CurRev) | SegsRev]);
wildcard_split([$_ | Rest], CurRev, SegsRev, Prev) ->
    Next =
        case Rest of
            [N | _] -> N;
            [] -> none
        end,
    case is_alnum(Prev) andalso is_alnum(Next) of
        true -> wildcard_split(Rest, [$_ | CurRev], SegsRev, $_);
        false -> wildcard_split(Rest, [], [lists:reverse(CurRev) | SegsRev], $_)
    end;
wildcard_split([C | Rest], CurRev, SegsRev, _Prev) ->
    wildcard_split(Rest, [C | CurRev], SegsRev, C).

is_alnum(C) when is_integer(C), C >= $0, C =< $9 -> true;
is_alnum(C) when is_integer(C), C >= $A, C =< $Z -> true;
is_alnum(C) when is_integer(C), C >= $a, C =< $z -> true;
is_alnum(_) -> false.

matches_segments([], _Actual, _Pos, IsFirst) ->
    not IsFirst;
matches_segments([<<>> | Rest], Actual, Pos, _IsFirst) ->
    matches_segments(Rest, Actual, Pos, false);
matches_segments([Seg | Rest], Actual, Pos, true) ->
    %% First segment must match at start
    case binary:match(Actual, Seg, [{scope, {Pos, byte_size(Actual) - Pos}}]) of
        {0, Len} -> matches_segments(Rest, Actual, Len, false);
        _ -> false
    end;
matches_segments([Seg], Actual, Pos, false) ->
    %% Last non-empty segment must match at end
    SLen = byte_size(Seg),
    ALen = byte_size(Actual),
    Start = ALen - SLen,
    Start >= Pos andalso binary:part(Actual, Start, SLen) =:= Seg;
matches_segments([Seg | Rest], Actual, Pos, false) ->
    case binary:match(Actual, Seg, [{scope, {Pos, byte_size(Actual) - Pos}}]) of
        {Found, Len} -> matches_segments(Rest, Actual, Found + Len, false);
        nomatch -> false
    end.
