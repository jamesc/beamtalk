%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_method_source_scan_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
EUnit tests for beamtalk_method_source_scan: the type guards and the
compiler-unavailable degradation of each scanner, and the logging of compiler
diagnostics (`log_compiler_diagnostics/2`).

Moved unchanged from `beamtalk_interface_tests` and
`beamtalk_interface_analysis_tests` when the scanners moved out of
`beamtalk_interface` (BT-6300).
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%% ============================================================================
%%% Helpers
%%% ============================================================================

%% Wait for one captured log event of the given level.
%% Returns {ok, LogEvent} | not_found.
collect_log(Level, Timeout) ->
    case beamtalk_test_log:await(fun(#{level := L}) -> L =:= Level end, Timeout) of
        {ok, E} -> {ok, E};
        timeout -> not_found
    end.

with_compiler_stopped(Fun) ->
    WasStarted = lists:keymember(beamtalk_compiler, 1, application:which_applications()),
    stop_compiler_if_started(WasStarted),
    try
        Fun()
    after
        start_compiler_if_was_started(WasStarted)
    end.

stop_compiler_if_started(true) ->
    case application:stop(beamtalk_compiler) of
        ok -> ok;
        {error, {not_started, beamtalk_compiler}} -> ok
    end;
stop_compiler_if_started(false) ->
    ok.

start_compiler_if_was_started(true) ->
    beamtalk_test_boot:compiler();
start_compiler_if_was_started(false) ->
    ok.

%%% ============================================================================
%%% log_compiler_diagnostics/2 — warning for parse failure
%%% ============================================================================

log_compiler_diagnostics_warning_test() ->
    %% Diagnostics that do NOT indicate port unavailability should trigger
    %% a LOG_WARNING.
    Handle = beamtalk_test_log:start_capture(all),
    try
        Diagnostics = [#{message => <<"Parse error: unexpected token">>}],
        beamtalk_method_source_scan:log_compiler_diagnostics(
            Diagnostics, 'findSendersIn:selector:'
        ),
        Result = collect_log(warning, 500),
        ?assertMatch({ok, _}, Result),
        {ok, Event} = Result,
        %% Verify the log metadata carries domain, selector, and diagnostics payload
        #{meta := Meta} = Event,
        ?assertEqual([beamtalk, stdlib], maps:get(domain, Meta)),
        ?assertEqual('findSendersIn:selector:', maps:get(selector, Meta)),
        ?assertEqual(Diagnostics, maps:get(diagnostics, Meta))
    after
        beamtalk_test_log:stop_capture(Handle)
    end.

%%% ============================================================================
%%% log_compiler_diagnostics/2 — error for port unavailability
%%% ============================================================================

log_compiler_diagnostics_error_on_port_unavailable_test() ->
    %% Diagnostics that indicate the compiler server is not available should
    %% trigger a LOG_ERROR (not just a warning).
    Handle = beamtalk_test_log:start_capture(all),
    try
        Diagnostics = [#{message => <<"Compiler server is not available">>}],
        beamtalk_method_source_scan:log_compiler_diagnostics(
            Diagnostics, 'findReferencesToIn:class:'
        ),
        Result = collect_log(error, 500),
        ?assertMatch({ok, _}, Result),
        {ok, Event} = Result,
        #{meta := Meta} = Event,
        ?assertEqual([beamtalk, stdlib], maps:get(domain, Meta)),
        ?assertEqual('findReferencesToIn:class:', maps:get(selector, Meta)),
        ?assertEqual(Diagnostics, maps:get(diagnostics, Meta))
    after
        beamtalk_test_log:stop_capture(Handle)
    end.

%%% ============================================================================
%%% log_compiler_diagnostics/2 — error for port timeout
%%% ============================================================================

log_compiler_diagnostics_error_on_timeout_test() ->
    %% "timed out" diagnostics also escalate to LOG_ERROR.
    Handle = beamtalk_test_log:start_capture(all),
    try
        Diagnostics = [#{message => <<"Compiler server timed out">>}],
        beamtalk_method_source_scan:log_compiler_diagnostics(
            Diagnostics, 'findSendersIn:selector:'
        ),
        Result = collect_log(error, 500),
        ?assertMatch({ok, _}, Result),
        {ok, Event} = Result,
        #{meta := Meta} = Event,
        ?assertEqual([beamtalk, stdlib], maps:get(domain, Meta)),
        ?assertEqual('findSendersIn:selector:', maps:get(selector, Meta)),
        ?assertEqual(Diagnostics, maps:get(diagnostics, Meta))
    after
        beamtalk_test_log:stop_capture(Handle)
    end.

%%% ============================================================================
%%% findSendersIn/2 — still returns a list (happy path)
%%% ============================================================================

find_senders_in_returns_list_test() ->
    %% Even when the compiler returns an error (here we rely on whatever the
    %% compiler does with invalid source that cannot be parsed), findSendersIn/2
    %% must return []. The per-method fault-tolerance contract is unchanged.
    %%
    %% With a running compiler server, calling with empty binary produces {ok, []}
    %% (compiler returns empty senders for empty source), not an error. We test
    %% the error path via log_compiler_diagnostics/2 directly (above).
    %% This test confirms the happy-path return is still a list.
    Result = beamtalk_method_source_scan:findSendersIn(<<"x + 1">>, <<"ifTrue:">>),
    %% `x + 1` has no `ifTrue:` send, so [] is exact with the compiler up or down.
    ?assertEqual([], Result).

%%% ============================================================================
%%% findReferencesToIn/2 — still returns a list (happy path)
%%% ============================================================================

find_references_to_in_returns_list_test() ->
    %% As above: the happy path returns a list. The error-path is tested via
    %% log_compiler_diagnostics/2 directly.
    Result = beamtalk_method_source_scan:findReferencesToIn(<<"x + 1">>, 'Integer'),
    %% No `Integer` reference in the source: [] with the compiler up or down.
    ?assertEqual([], Result).

%%% ============================================================================
%%% Navigation FFI type-error and degrade-to-[] paths
%%%
%%% These exercise the navigation FFI exports without a running class registry:
%%% the input-validation error clauses and (where the compiler port is not
%%% running under EUnit) the {error, Diagnostics} -> [] degrade branch.
%%% ============================================================================

find_senders_in_rejects_bad_args_test() ->
    ?assertBtError(
        type_error,
        'MethodSourceScan',
        beamtalk_method_source_scan:findSendersIn(not_a_binary, ifTrue)
    ).

all_sends_in_returns_list_test() ->
    Result = beamtalk_method_source_scan:allSendsIn(<<"x foo: 1">>),
    %% BT-4908: left as a type check on purpose. The exact value depends on whether
    %% the compiler port is up ([] when down, one `foo:` send when up).
    ?assert(is_list(Result)).

all_sends_in_rejects_bad_args_test() ->
    ?assertBtError(
        type_error, _, 'allSendsIn:', beamtalk_method_source_scan:allSendsIn(not_a_binary)
    ).

find_references_to_in_rejects_bad_args_test() ->
    ?assertBtError(
        type_error,
        'MethodSourceScan',
        beamtalk_method_source_scan:findReferencesToIn(123, 'Integer')
    ).

find_field_readers_in_returns_list_test() ->
    Result = beamtalk_method_source_scan:findFieldReadersIn(<<"x + 1">>, count),
    ?assertEqual([], Result).

find_field_writers_in_returns_list_test() ->
    Result = beamtalk_method_source_scan:findFieldWritersIn(<<"x + 1">>, count),
    ?assertEqual([], Result).

find_field_access_rejects_bad_args_test() ->
    ?assertBtError(type_error, beamtalk_method_source_scan:findFieldReadersIn(not_a_binary, count)).

%%====================================================================
%% findSendersIn/2 — compiler-unavailable degradation
%%
%% When beamtalk_compiler_server is not running (as in unit-test context),
%% beamtalk_compiler_server catches the noproc exit and returns
%% {error, [#{message => <<"Compiler server is not available">>}]}.
%% beamtalk_method_source_scan:findSendersIn/2 must then log and return [].
%%====================================================================

find_senders_in_binary_source_atom_selector_degrades_to_empty_test() ->
    with_compiler_stopped(fun() ->
        Result = beamtalk_method_source_scan:findSendersIn(<<"x printNl">>, send),
        ?assertEqual([], Result)
    end).

find_senders_in_binary_source_binary_selector_degrades_to_empty_test() ->
    with_compiler_stopped(fun() ->
        Result = beamtalk_method_source_scan:findSendersIn(<<"x printNl">>, <<"send">>),
        ?assertEqual([], Result)
    end).

find_senders_in_non_binary_source_raises_type_error_test() ->
    ?assertBtError(
        type_error, 'MethodSourceScan', beamtalk_method_source_scan:findSendersIn(42, <<"sel">>)
    ).

find_senders_in_integer_selector_raises_type_error_test() ->
    ?assertBtError(type_error, beamtalk_method_source_scan:findSendersIn(<<"source">>, 42)).

%%====================================================================
%% allSendsIn/1 — compiler-unavailable degradation
%%====================================================================

all_sends_in_binary_source_degrades_to_empty_test() ->
    with_compiler_stopped(fun() ->
        Result = beamtalk_method_source_scan:allSendsIn(<<"x printNl">>),
        ?assertEqual([], Result)
    end).

all_sends_in_non_binary_raises_type_error_test() ->
    ?assertBtError(type_error, 'MethodSourceScan', beamtalk_method_source_scan:allSendsIn(42)).

%%====================================================================
%% findReferencesToIn/2 — compiler-unavailable degradation
%%====================================================================

find_references_to_in_atom_class_degrades_to_empty_test() ->
    with_compiler_stopped(fun() ->
        Result = beamtalk_method_source_scan:findReferencesToIn(<<"x := MyClass new">>, 'MyClass'),
        ?assertEqual([], Result)
    end).

find_references_to_in_binary_class_degrades_to_empty_test() ->
    with_compiler_stopped(fun() ->
        Result = beamtalk_method_source_scan:findReferencesToIn(
            <<"x := MyClass new">>, <<"MyClass">>
        ),
        ?assertEqual([], Result)
    end).

find_references_to_in_non_binary_source_raises_type_error_test() ->
    ?assertBtError(type_error, beamtalk_method_source_scan:findReferencesToIn(42, <<"MyClass">>)).

%%====================================================================
%% findFieldReadersIn/2 — compiler-unavailable degradation
%%====================================================================

find_field_readers_in_atom_field_degrades_to_empty_test() ->
    with_compiler_stopped(fun() ->
        Result = beamtalk_method_source_scan:findFieldReadersIn(<<"^ self.value">>, value),
        ?assertEqual([], Result)
    end).

find_field_readers_in_binary_field_degrades_to_empty_test() ->
    with_compiler_stopped(fun() ->
        Result = beamtalk_method_source_scan:findFieldReadersIn(<<"^ self.value">>, <<"value">>),
        ?assertEqual([], Result)
    end).

find_field_readers_in_non_binary_source_raises_type_error_test() ->
    ?assertBtError(type_error, beamtalk_method_source_scan:findFieldReadersIn(42, <<"field">>)).

%%====================================================================
%% findFieldWritersIn/2 — compiler-unavailable degradation
%%====================================================================

find_field_writers_in_atom_field_degrades_to_empty_test() ->
    with_compiler_stopped(fun() ->
        Result = beamtalk_method_source_scan:findFieldWritersIn(<<"self.value := 42">>, value),
        ?assertEqual([], Result)
    end).

find_field_writers_in_binary_field_degrades_to_empty_test() ->
    with_compiler_stopped(fun() ->
        Result = beamtalk_method_source_scan:findFieldWritersIn(
            <<"self.value := 42">>, <<"value">>
        ),
        ?assertEqual([], Result)
    end).

find_field_writers_in_non_binary_source_raises_type_error_test() ->
    ?assertBtError(type_error, beamtalk_method_source_scan:findFieldWritersIn(42, <<"field">>)).

%%====================================================================
%% log_compiler_diagnostics/2 — TEST export
%%
%% Verifies the function returns ok without crashing on all diagnostic shapes.
%% The actual log level (ERROR vs WARNING) is not asserted — we verify
%% classification by confirming the call completes without exception.
%%====================================================================

log_compiler_diagnostics_port_unavailable_returns_ok_test() ->
    Diag = #{message => <<"Compiler server is not available">>},
    Result = beamtalk_method_source_scan:log_compiler_diagnostics([Diag], 'test:'),
    ?assertEqual(ok, Result).

log_compiler_diagnostics_timed_out_returns_ok_test() ->
    Diag = #{message => <<"Compiler server timed out">>},
    Result = beamtalk_method_source_scan:log_compiler_diagnostics([Diag], 'test:'),
    ?assertEqual(ok, Result).

log_compiler_diagnostics_parse_warning_returns_ok_test() ->
    Diag = #{message => <<"parse error on line 3">>},
    Result = beamtalk_method_source_scan:log_compiler_diagnostics([Diag], 'test:'),
    ?assertEqual(ok, Result).

log_compiler_diagnostics_empty_list_returns_ok_test() ->
    Result = beamtalk_method_source_scan:log_compiler_diagnostics([], 'test:'),
    ?assertEqual(ok, Result).

log_compiler_diagnostics_multiple_diagnostics_returns_ok_test() ->
    Diags = [
        #{message => <<"parse error">>},
        #{message => <<"undefined variable x">>}
    ],
    Result = beamtalk_method_source_scan:log_compiler_diagnostics(Diags, 'test:'),
    ?assertEqual(ok, Result).

log_compiler_diagnostics_non_binary_message_returns_ok_test() ->
    Diag = #{message => some_atom},
    Result = beamtalk_method_source_scan:log_compiler_diagnostics([Diag], 'test:'),
    ?assertEqual(ok, Result).
