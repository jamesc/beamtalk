%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_stdlib_test_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
Unit tests for beamtalk_stdlib_test module.

Covers format_result/1, matches_pattern/2, and run_and_assert/2 — the
core functions of the stdlib expression test runner that had no direct
EUnit coverage.  All three are exercised only indirectly by
`just test-stdlib`, which runs outside the rebar3 eunit coverage run.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%% ============================================================================
%%% format_result/1 — Integer
%%% ============================================================================

format_result_integer_positive_test() ->
    ?assertEqual(<<"42">>, beamtalk_stdlib_test:format_result(42)).

format_result_integer_zero_test() ->
    ?assertEqual(<<"0">>, beamtalk_stdlib_test:format_result(0)).

format_result_integer_negative_test() ->
    ?assertEqual(<<"-5">>, beamtalk_stdlib_test:format_result(-5)).

format_result_large_integer_test() ->
    ?assertEqual(<<"1000000">>, beamtalk_stdlib_test:format_result(1000000)).

%%% ============================================================================
%%% format_result/1 — Float
%%% ============================================================================

format_result_float_test() ->
    ?assertEqual(<<"3.14">>, beamtalk_stdlib_test:format_result(3.14)).

format_result_float_whole_test() ->
    ?assertEqual(<<"1.0">>, beamtalk_stdlib_test:format_result(1.0)).

%% format_result/1 delegates float rendering to
%% beamtalk_primitive:print_string/1 — the same function the REPL wire
%% encoder now delegates to via beamtalk_runtime_api — so all three paths
%% render identically. Covers the values called out in the acceptance
%% criteria: a whole number, scientific notation, and negative zero.
format_result_float_matches_print_string_test_() ->
    Values = [1.0, 1.5e10, -0.0, 3.14159, -2.5],
    [
        {lists:flatten(io_lib:format("~p", [V])), fun() ->
            ?assertEqual(beamtalk_primitive:print_string(V), beamtalk_stdlib_test:format_result(V))
        end}
     || V <- Values
    ].

format_result_float_scientific_notation_test() ->
    ?assertEqual(<<"1.5e10">>, beamtalk_stdlib_test:format_result(1.5e10)).

format_result_float_negative_zero_test() ->
    ?assertEqual(<<"-0.0">>, beamtalk_stdlib_test:format_result(-0.0)).

%%% ============================================================================
%%% format_result/1 — Boolean and Nil
%%% ============================================================================

format_result_true_test() ->
    ?assertEqual(<<"true">>, beamtalk_stdlib_test:format_result(true)).

format_result_false_test() ->
    ?assertEqual(<<"false">>, beamtalk_stdlib_test:format_result(false)).

format_result_nil_test() ->
    ?assertEqual(<<"nil">>, beamtalk_stdlib_test:format_result(nil)).

%%% ============================================================================
%%% format_result/1 — Atom (non-special)
%%% ============================================================================

format_result_atom_lowercase_test() ->
    %% BT-6247: a Symbol result prints as `#hello`, as at the REPL.
    ?assertEqual(<<"#hello">>, beamtalk_stdlib_test:format_result(hello)).

format_result_atom_mixed_case_test() ->
    ?assertEqual(<<"#MyClass">>, beamtalk_stdlib_test:format_result('MyClass')).

%% BT-6247: format_result/1 is the REPL's formatter, so a Symbol result is
%% identical on both paths, including a quoted one.
format_result_atom_matches_repl_display_test() ->
    lists:foreach(
        fun(Atom) ->
            ?assertEqual(
                beamtalk_repl_json:term_to_json(Atom),
                beamtalk_stdlib_test:format_result(Atom)
            )
        end,
        [hello, 'foo bar', 'rename-class', '+', 'at:put:']
    ).

format_result_quoted_symbol_test() ->
    ?assertEqual(<<"#'foo bar'">>, beamtalk_stdlib_test:format_result('foo bar')),
    ?assertEqual(<<"#'foo bar'">>, beamtalk_repl_json:term_to_json('foo bar')).

%%% ============================================================================
%%% format_result/1 — Binary
%%% ============================================================================

format_result_binary_nonempty_test() ->
    ?assertEqual(<<"hello world">>, beamtalk_stdlib_test:format_result(<<"hello world">>)).

format_result_binary_empty_test() ->
    ?assertEqual(<<>>, beamtalk_stdlib_test:format_result(<<>>)).

%%% ============================================================================
%%% format_result/1 — Function (Block)
%%% ============================================================================

format_result_block_arity0_test() ->
    ?assertEqual(<<"Block/0">>, beamtalk_stdlib_test:format_result(fun() -> ok end)).

format_result_block_arity1_test() ->
    ?assertEqual(<<"Block/1">>, beamtalk_stdlib_test:format_result(fun(_X) -> ok end)).

format_result_block_arity2_test() ->
    ?assertEqual(<<"Block/2">>, beamtalk_stdlib_test:format_result(fun(_, _) -> ok end)).

%%% ============================================================================
%%% format_result/1 — PID
%%% ============================================================================

format_result_pid_starts_with_actor_tag_test() ->
    Result = beamtalk_stdlib_test:format_result(self()),
    ?assertMatch(<<"#Actor<", _/binary>>, Result).

format_result_pid_ends_with_angle_bracket_test() ->
    Result = beamtalk_stdlib_test:format_result(self()),
    ?assertEqual($>, binary:last(Result)).

format_result_pid_inner_matches_pid_to_list_test() ->
    Pid = self(),
    Result = beamtalk_stdlib_test:format_result(Pid),
    PidStr = pid_to_list(Pid),
    Inner = list_to_binary(lists:sublist(PidStr, 2, length(PidStr) - 2)),
    ?assertEqual(<<"#Actor<", Inner/binary, ">">>, Result).

%% format_result/1 delegates to beamtalk_primitive:pid_label/1 (the
%% same liveness-probed renderer the REPL wire encoder uses), so a dead pid
%% must render `#Dead<...>`, never `#Actor<...>`.
format_result_dead_pid_renders_as_dead_test() ->
    Pid = spawn(fun() -> ok end),
    Ref = monitor(process, Pid),
    ?awaitMessage({'DOWN', Ref, process, Pid, _Reason}),
    Result = beamtalk_stdlib_test:format_result(Pid),
    ?assertMatch(<<"#Dead<", _/binary>>, Result),
    ?assertNotMatch(<<"#Actor<", _/binary>>, Result).

%%% ============================================================================
%%% format_result/1 — List
%%% ============================================================================

format_result_empty_list_test() ->
    ?assertEqual(<<"[]">>, beamtalk_stdlib_test:format_result([])).

%%% ============================================================================
%%% matches_pattern/2 — Exact match
%%% ============================================================================

matches_pattern_exact_success_test() ->
    ?assert(beamtalk_stdlib_test:matches_pattern(<<"42">>, <<"42">>)).

matches_pattern_exact_failure_test() ->
    ?assertNot(beamtalk_stdlib_test:matches_pattern(<<"42">>, <<"43">>)).

matches_pattern_empty_both_test() ->
    ?assert(beamtalk_stdlib_test:matches_pattern(<<>>, <<>>)).

%%% ============================================================================
%%% matches_pattern/2 — Wildcard
%%% ============================================================================

matches_pattern_bare_wildcard_matches_any_test() ->
    ?assert(beamtalk_stdlib_test:matches_pattern(<<"_">>, <<"anything">>)).

matches_pattern_bare_wildcard_matches_empty_test() ->
    ?assert(beamtalk_stdlib_test:matches_pattern(<<"_">>, <<>>)).

matches_pattern_wildcard_in_angle_brackets_test() ->
    ?assert(beamtalk_stdlib_test:matches_pattern(<<"#Actor<_>">>, <<"#Actor<0.123.0>">>)).

matches_pattern_wildcard_angle_bracket_fails_test() ->
    ?assertNot(beamtalk_stdlib_test:matches_pattern(<<"#Actor<_>">>, <<"something else">>)).

matches_pattern_wildcard_in_middle_test() ->
    ?assert(beamtalk_stdlib_test:matches_pattern(<<"a _ b">>, <<"a xyz b">>)).

matches_pattern_wildcard_in_middle_no_match_test() ->
    ?assertNot(beamtalk_stdlib_test:matches_pattern(<<"a _ b">>, <<"a xyz c">>)).

matches_pattern_multiple_wildcards_test() ->
    ?assert(beamtalk_stdlib_test:matches_pattern(<<"_ and _">>, <<"first and second">>)).

matches_pattern_actor_with_class_name_test() ->
    ?assert(
        beamtalk_stdlib_test:matches_pattern(
            <<"#Actor<Counter,_>">>, <<"#Actor<Counter,0.123.0>">>
        )
    ).

%%% ============================================================================
%%% matches_pattern/2 — Literal underscore in identifiers
%%% ============================================================================

matches_pattern_identifier_underscore_exact_match_test() ->
    %% Underscore flanked on both sides by alphanums is NOT a wildcard.
    ?assert(
        beamtalk_stdlib_test:matches_pattern(<<"does_not_understand">>, <<"does_not_understand">>)
    ).

matches_pattern_identifier_underscore_no_wildcard_test() ->
    %% Same pattern must NOT match a different identifier via the underscore.
    ?assertNot(
        beamtalk_stdlib_test:matches_pattern(<<"does_not_understand">>, <<"does_xyz_understand">>)
    ).

matches_pattern_trailing_underscore_is_wildcard_test() ->
    %% Underscore NOT flanked on the right by an alnum is a wildcard.
    ?assert(beamtalk_stdlib_test:matches_pattern(<<"hello_">>, <<"hello_world">>)).

%%% ============================================================================
%%% run_and_assert/2 — Helpers (dynamic eval module builders)
%%% ============================================================================

unique_mod(Prefix) ->
    list_to_atom(Prefix ++ beamtalk_test_unique:id()).

load_value_eval(Mod, Value) ->
    Forms = [
        {attribute, 1, module, Mod},
        {attribute, 1, export, [{eval, 1}]},
        {function, 1, eval, 1, [
            {clause, 1, [{var, 1, 'Bindings'}], [], [
                {tuple, 1, [erl_parse:abstract(Value), {var, 1, 'Bindings'}]}
            ]}
        ]}
    ],
    beamtalk_test_module:load(Mod, Forms).

load_crashing_eval(Mod) ->
    Forms = [
        {attribute, 1, module, Mod},
        {attribute, 1, export, [{eval, 1}]},
        {function, 1, eval, 1, [
            {clause, 1, [{var, 1, 'Bindings'}], [], [
                {call, 1, {atom, 1, error}, [{atom, 1, test_crash}]}
            ]}
        ]}
    ],
    beamtalk_test_module:load(Mod, Forms).

load_atom_error_eval(Mod, Kind) ->
    Forms = [
        {attribute, 1, module, Mod},
        {attribute, 1, export, [{eval, 1}]},
        {function, 1, eval, 1, [
            {clause, 1, [{var, 1, 'Bindings'}], [], [
                {call, 1, {atom, 1, error}, [erl_parse:abstract(Kind)]}
            ]}
        ]}
    ],
    beamtalk_test_module:load(Mod, Forms).

load_bt_error_eval(Mod, Kind) ->
    %% Raise a #beamtalk_error{} record — matched by run_one's direct-record clause.
    %% Use record syntax so the compiler catches field-order changes in beamtalk.hrl.
    ErrRecord = #beamtalk_error{
        kind = Kind,
        class = 'TestClass',
        selector = undefined,
        message = <<"test">>,
        hint = undefined,
        details = #{}
    },
    ErrTuple = erl_parse:abstract(ErrRecord),
    Forms = [
        {attribute, 1, module, Mod},
        {attribute, 1, export, [{eval, 1}]},
        {function, 1, eval, 1, [
            {clause, 1, [{var, 1, 'Bindings'}], [], [{call, 1, {atom, 1, error}, [ErrTuple]}]}
        ]}
    ],
    beamtalk_test_module:load(Mod, Forms).

load_wrapped_bt_error_eval(Mod, Kind) ->
    %% Raise an ADR-0015 wrapped exception: error(#{'$beamtalk_class' := _, error := Record}).
    %% Use record syntax so the compiler catches field-order changes in beamtalk.hrl.
    ErrRecord = #beamtalk_error{
        kind = Kind,
        class = 'TestClass',
        selector = undefined,
        message = <<"test">>,
        hint = undefined,
        details = #{}
    },
    ErrTuple = erl_parse:abstract(ErrRecord),
    WrappedMap = erl_parse:abstract(#{'$beamtalk_class' => 'RuntimeError', error => placeholder}),
    %% Patch the 'error' field in the abstract form to point to ErrTuple.
    {map, L, Fields} = WrappedMap,
    PatchedFields = lists:map(
        fun
            ({map_field_assoc, FL, {atom, _, error}, _}) ->
                {map_field_assoc, FL, {atom, FL, error}, ErrTuple};
            (F) ->
                F
        end,
        Fields
    ),
    PatchedMap = {map, L, PatchedFields},
    Forms = [
        {attribute, 1, module, Mod},
        {attribute, 1, export, [{eval, 1}]},
        {function, 1, eval, 1, [
            {clause, 1, [{var, 1, 'Bindings'}], [], [{call, 1, {atom, 1, error}, [PatchedMap]}]}
        ]}
    ],
    beamtalk_test_module:load(Mod, Forms).

load_future_rejected_eval(Mod, Kind) ->
    %% Throw a future_rejected tuple — matched by run_one's future-rejected clause.
    %% Use record syntax so the compiler catches field-order changes in beamtalk.hrl.
    ErrRecord = #beamtalk_error{
        kind = Kind,
        class = 'TestClass',
        selector = undefined,
        message = <<"test">>,
        hint = undefined,
        details = #{}
    },
    ErrTuple = erl_parse:abstract(ErrRecord),
    ThrowArg = {tuple, 1, [{atom, 1, future_rejected}, ErrTuple]},
    Forms = [
        {attribute, 1, module, Mod},
        {attribute, 1, export, [{eval, 1}]},
        {function, 1, eval, 1, [
            {clause, 1, [{var, 1, 'Bindings'}], [], [{call, 1, {atom, 1, throw}, [ThrowArg]}]}
        ]}
    ],
    beamtalk_test_module:load(Mod, Forms).

%%% ============================================================================
%%% run_and_assert/2 — Output-suppression and module-lifetime helpers
%%% ============================================================================

%% Redirect IO from Fun() to a sink process so run_and_assert FAIL/RESULTS
%% lines don't appear in EUnit output when testing failure paths.
suppress_output(Fun) ->
    Sink = spawn(fun sink/0),
    OldGL = group_leader(),
    group_leader(Sink, self()),
    try
        Fun()
    after
        group_leader(OldGL, self()),
        Sink ! stop
    end.

sink() ->
    receive
        stop ->
            ok;
        {io_request, From, ReplyAs, _Request} ->
            From ! {io_reply, ReplyAs, ok},
            sink();
        _ ->
            sink()
    end.

%% Run Fun() then delete and purge the dynamically loaded Mod so it does not
%% accumulate in the code server across EUnit runs.
with_module(Mod, Fun) ->
    try
        Fun()
    after
        beamtalk_test_module:unload(Mod)
    end.

%%% ============================================================================
%%% run_and_assert/2 — Passing assertions
%%% ============================================================================

run_and_assert_value_pass_test() ->
    Mod = unique_mod("btst_vp_"),
    load_value_eval(Mod, 42),
    with_module(Mod, fun() ->
        ?assertEqual(
            ok,
            suppress_output(fun() ->
                beamtalk_stdlib_test:run_and_assert(btst_label, [
                    {value, Mod, <<"42">>, none, <<"test:1 `42`">>}
                ])
            end)
        )
    end).

run_and_assert_value_wildcard_pass_test() ->
    Mod = unique_mod("btst_wcp_"),
    load_value_eval(Mod, <<"hello world">>),
    with_module(Mod, fun() ->
        ?assertEqual(
            ok,
            suppress_output(fun() ->
                beamtalk_stdlib_test:run_and_assert(btst_label, [
                    {value_wildcard, Mod, <<"hello _">>, none, <<"test:1 `expr`">>}
                ])
            end)
        )
    end).

run_and_assert_value_any_pass_test() ->
    Mod = unique_mod("btst_ap_"),
    load_value_eval(Mod, anything_at_all),
    with_module(Mod, fun() ->
        ?assertEqual(
            ok,
            suppress_output(fun() ->
                beamtalk_stdlib_test:run_and_assert(btst_label, [
                    {value_any, Mod, none, <<"test:1 `_`">>}
                ])
            end)
        )
    end).

run_and_assert_error_atom_pass_test() ->
    Mod = unique_mod("btst_eap_"),
    load_atom_error_eval(Mod, badarith),
    with_module(Mod, fun() ->
        ?assertEqual(
            ok,
            suppress_output(fun() ->
                beamtalk_stdlib_test:run_and_assert(btst_label, [
                    {error, Mod, badarith, none, <<"test:1 `1/0`">>}
                ])
            end)
        )
    end).

run_and_assert_error_bt_record_pass_test() ->
    Mod = unique_mod("btst_btp_"),
    load_bt_error_eval(Mod, does_not_understand),
    with_module(Mod, fun() ->
        ?assertEqual(
            ok,
            suppress_output(fun() ->
                beamtalk_stdlib_test:run_and_assert(btst_label, [
                    {error, Mod, does_not_understand, none, <<"test:1 `x foo`">>}
                ])
            end)
        )
    end).

run_and_assert_error_wrapped_exception_pass_test() ->
    Mod = unique_mod("btst_wep_"),
    load_wrapped_bt_error_eval(Mod, type_error),
    with_module(Mod, fun() ->
        ?assertEqual(
            ok,
            suppress_output(fun() ->
                beamtalk_stdlib_test:run_and_assert(btst_label, [
                    {error, Mod, type_error, none, <<"test:1 `expr`">>}
                ])
            end)
        )
    end).

run_and_assert_error_future_rejected_pass_test() ->
    Mod = unique_mod("btst_frp_"),
    load_future_rejected_eval(Mod, assertion_failed),
    with_module(Mod, fun() ->
        ?assertEqual(
            ok,
            suppress_output(fun() ->
                beamtalk_stdlib_test:run_and_assert(btst_label, [
                    {error, Mod, assertion_failed, none, <<"test:1 `future`">>}
                ])
            end)
        )
    end).

%%% ============================================================================
%%% run_and_assert/2 — Failing assertions
%%% ============================================================================

run_and_assert_value_mismatch_fails_test() ->
    Mod = unique_mod("btst_vm_"),
    load_value_eval(Mod, 42),
    with_module(Mod, fun() ->
        ?assertError(
            {test_failures, 1},
            suppress_output(fun() ->
                beamtalk_stdlib_test:run_and_assert(btst_label, [
                    {value, Mod, <<"99">>, none, <<"test:1 `42`">>}
                ])
            end)
        )
    end).

run_and_assert_wildcard_mismatch_fails_test() ->
    Mod = unique_mod("btst_wcm_"),
    load_value_eval(Mod, <<"hello world">>),
    with_module(Mod, fun() ->
        ?assertError(
            {test_failures, 1},
            suppress_output(fun() ->
                beamtalk_stdlib_test:run_and_assert(btst_label, [
                    {value_wildcard, Mod, <<"goodbye _">>, none, <<"test:1 `expr`">>}
                ])
            end)
        )
    end).

run_and_assert_crash_counts_as_failure_test() ->
    Mod = unique_mod("btst_cr_"),
    load_crashing_eval(Mod),
    with_module(Mod, fun() ->
        ?assertError(
            {test_failures, 1},
            suppress_output(fun() ->
                beamtalk_stdlib_test:run_and_assert(btst_label, [
                    {value, Mod, <<"42">>, none, <<"test:1 `expr`">>}
                ])
            end)
        )
    end).

run_and_assert_error_not_raised_fails_test() ->
    Mod = unique_mod("btst_enr_"),
    load_value_eval(Mod, 42),
    with_module(Mod, fun() ->
        ?assertError(
            {test_failures, 1},
            suppress_output(fun() ->
                beamtalk_stdlib_test:run_and_assert(btst_label, [
                    {error, Mod, badarith, none, <<"test:1 `expr`">>}
                ])
            end)
        )
    end).

run_and_assert_error_wrong_kind_fails_test() ->
    Mod = unique_mod("btst_ewk_"),
    load_bt_error_eval(Mod, type_error),
    with_module(Mod, fun() ->
        ?assertError(
            {test_failures, 1},
            suppress_output(fun() ->
                beamtalk_stdlib_test:run_and_assert(btst_label, [
                    {error, Mod, does_not_understand, none, <<"test:1 `expr`">>}
                ])
            end)
        )
    end).

%%% ============================================================================
%%% run_and_assert/2 — Binding propagation and counting
%%% ============================================================================

run_and_assert_bindings_propagate_test() ->
    Mod = unique_mod("btst_bp_"),
    load_value_eval(Mod, 42),
    with_module(Mod, fun() ->
        ?assertEqual(
            ok,
            suppress_output(fun() ->
                beamtalk_stdlib_test:run_and_assert(btst_label, [
                    {value, Mod, <<"42">>, myvar, <<"test:1 `expr`">>},
                    {value, Mod, <<"42">>, none, <<"test:2 `expr`">>}
                ])
            end)
        )
    end).

run_and_assert_multiple_failures_counted_test() ->
    Mod = unique_mod("btst_mf_"),
    load_value_eval(Mod, 42),
    with_module(Mod, fun() ->
        ?assertError(
            {test_failures, 2},
            suppress_output(fun() ->
                beamtalk_stdlib_test:run_and_assert(btst_label, [
                    {value, Mod, <<"99">>, none, <<"test:1 `expr`">>},
                    {value, Mod, <<"88">>, none, <<"test:2 `expr`">>},
                    {value, Mod, <<"42">>, none, <<"test:3 `expr`">>}
                ])
            end)
        )
    end).

%%% ============================================================================
%%% format_result/1 — Non-empty list (lines 239-240)
%%% ============================================================================

%% A non-empty integer list renders the same whether beamtalk_repl_json is
%% available (JSON encode path) or not (io_lib:format fallback) — both
%% produce "[1,2,3]" — so the assertion is unconditional.
format_result_nonempty_list_test() ->
    ?assertEqual(<<"[1,2,3]">>, beamtalk_stdlib_test:format_result([1, 2, 3])).

%%% ============================================================================
%%% format_result/1 — Supervisor (line 248)
%%% ============================================================================

%% Without a live class registry, process_label/1 falls back to "Supervisor("
%% in its try-catch.  The pid portion varies, so only prefix and suffix are checked.
format_result_supervisor_test() ->
    Pid = self(),
    Result = beamtalk_stdlib_test:format_result({beamtalk_supervisor, 'Foo', foo_mod, Pid}),
    ?assertMatch(<<"Supervisor(Foo, ", _/binary>>, Result),
    ?assertEqual($), binary:last(Result)).

%%% ============================================================================
%%% format_result/1 — Generic catch-all (line 254)
%%% ============================================================================

%% {ok, hello} matches none of the specific clauses and falls through to the
%% catch-all io_lib:format("~p") clause.
format_result_generic_tuple_test() ->
    ?assertEqual(<<"{ok,hello}">>, beamtalk_stdlib_test:format_result({ok, hello})).

%%% ============================================================================
%%% matches_pattern/2 — Digit-flanked underscore (line 289 in is_alnum/1)
%%% ============================================================================

%% When _ is flanked on both sides by digit characters, is_alnum/1 returns
%% true for both neighbours (digit clause, line 289) and the underscore is kept
%% as a literal segment character rather than a wildcard.
matches_pattern_digit_flanked_underscore_literal_test() ->
    ?assert(beamtalk_stdlib_test:matches_pattern(<<"1_2">>, <<"1_2">>)).

matches_pattern_digit_flanked_underscore_no_wildcard_test() ->
    ?assertNot(beamtalk_stdlib_test:matches_pattern(<<"1_2">>, <<"1x2">>)).

%%% ============================================================================
%%% matches_pattern/2 — Uppercase-flanked underscore (line 290 in is_alnum/1)
%%% ============================================================================

%% When _ is flanked on both sides by uppercase letters, is_alnum/1 returns
%% true for both neighbours (uppercase clause, line 290) and the underscore is
%% kept as a literal character rather than a wildcard.
matches_pattern_uppercase_flanked_underscore_literal_test() ->
    ?assert(beamtalk_stdlib_test:matches_pattern(<<"A_B">>, <<"A_B">>)).

matches_pattern_uppercase_flanked_underscore_no_wildcard_test() ->
    ?assertNot(beamtalk_stdlib_test:matches_pattern(<<"A_B">>, <<"AxB">>)).

%%% ============================================================================
%%% matches_pattern/2 — Interior segment nomatch (line 313)
%%% ============================================================================

%% Pattern "a _ c _ e" splits into three segments: <<"a ">>, <<" c ">>, <<" e">>.
%% In actual "a b x e", the first segment "a " matches at position 0, but the
%% interior segment " c " is absent from the remaining "b x e" — binary:match
%% returns nomatch, which falls to the nomatch -> false branch (line 313).
matches_pattern_interior_segment_nomatch_test() ->
    ?assertNot(beamtalk_stdlib_test:matches_pattern(<<"a _ c _ e">>, <<"a b x e">>)).

%%% ============================================================================
%%% report_results/2 — BUnit result shapes (BT-3927)
%%% ============================================================================

%% Run Fun() with its IO captured; returns {FunOutcome, CapturedBinary}.
%% FunOutcome is {ok, Value} or {error, Reason} for an `error` exception.
capture_output(Fun) ->
    Sink = spawn(fun() -> capture_sink([]) end),
    OldGL = group_leader(),
    group_leader(Sink, self()),
    Outcome =
        try
            {ok, Fun()}
        catch
            error:Reason -> {error, Reason}
        after
            group_leader(OldGL, self())
        end,
    Sink ! {get, self()},
    ?awaitMessage({captured, Output}),
    {Outcome, Output}.

capture_sink(Acc) ->
    receive
        {get, From} ->
            From ! {captured, unicode:characters_to_binary(lists:reverse(Acc))};
        {io_request, From, ReplyAs, {put_chars, _Enc, Chars}} ->
            From ! {io_reply, ReplyAs, ok},
            capture_sink([Chars | Acc]);
        {io_request, From, ReplyAs, {put_chars, _Enc, M, F, A}} ->
            From ! {io_reply, ReplyAs, ok},
            capture_sink([apply(M, F, A) | Acc]);
        {io_request, From, ReplyAs, _Request} ->
            From ! {io_reply, ReplyAs, ok},
            capture_sink(Acc)
    end.

%% A skipped BUnit test is neither passed nor failed, so it does not fail EUnit.
report_results_skip_is_neither_passed_nor_failed_test() ->
    {Outcome, Output} = capture_output(fun() ->
        beamtalk_stdlib_test:report_results(btst_label, [
            {pass, <<"Foo>>testA">>}, {skip, <<"Foo>>testB">>}
        ])
    end),
    ?assertEqual({ok, ok}, Outcome),
    ?assertNotEqual(nomatch, binary:match(Output, <<"RESULTS:btst_label:1:0\n">>)),
    ?assertEqual(nomatch, binary:match(Output, <<"FAIL">>)).

%% A failed BUnit test method prints a FAIL block whose every message line is
%% indented (so the Rust parser keeps it in the block) and fails EUnit.
report_results_test_failure_prints_indented_block_test() ->
    {Outcome, Output} = capture_output(fun() ->
        beamtalk_stdlib_test:report_results(btst_label, [
            {pass, <<"Foo>>testA">>},
            {test_failure, <<"Foo>>testB">>, <<"Expected 1, got 2\nat Foo>>testB">>}
        ])
    end),
    ?assertEqual({error, {test_failures, 1}}, Outcome),
    ?assertNotEqual(
        nomatch,
        binary:match(Output, <<"FAIL Foo>>testB\n  Expected 1, got 2\n  at Foo>>testB\n">>)
    ),
    ?assertNotEqual(nomatch, binary:match(Output, <<"RESULTS:btst_label:1:1\n">>)).
