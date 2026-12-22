%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_eval_tests).

-moduledoc """
Unit tests for beamtalk_repl_eval module

Tests expression evaluation, file loading, and compilation.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%====================================================================
%% Helpers
%%====================================================================

%%====================================================================
%% Tests
%%====================================================================

%%% Assignment extraction tests

%%% Diagnostics formatting tests

format_formatted_diagnostics_single_test() ->
    FormattedDiagnostics = [<<"Unexpected token">>],
    ?assertEqual(
        <<"Unexpected token">>,
        beamtalk_repl_compiler:format_formatted_diagnostics(FormattedDiagnostics)
    ).

format_formatted_diagnostics_multiple_test() ->
    FormattedDiagnostics = [<<"Error 1">>, <<"Error 2">>, <<"Error 3">>],
    Result = beamtalk_repl_compiler:format_formatted_diagnostics(FormattedDiagnostics),
    ?assert(binary:match(Result, <<"Error 1">>) =/= nomatch),
    ?assert(binary:match(Result, <<"Error 2">>) =/= nomatch),
    ?assert(binary:match(Result, <<"Error 3">>) =/= nomatch).

%%% State-based do_eval tests

do_eval_increments_counter_test() ->
    ok = beamtalk_test_boot:no_compiler(),
    %% Test that do_eval increments the eval counter
    State = beamtalk_repl_state:new(),
    InitialCounter = beamtalk_repl_state:get_eval_counter(State),

    %% Without compiler server running, compilation will fail
    %% But it should still increment the counter
    {error, _, _, _, NewState} = beamtalk_repl_eval:do_eval("1 + 1", State),
    NewCounter = beamtalk_repl_state:get_eval_counter(NewState),

    ?assertEqual(InitialCounter + 1, NewCounter).

do_eval_no_compiler_error_test() ->
    ok = beamtalk_test_boot:no_compiler(),
    %% Without a running compiler server (port backend), should get compile_error
    State = beamtalk_repl_state:new(),
    Result = beamtalk_repl_eval:do_eval("1 + 1", State),
    ?assertMatch({error, #beamtalk_error{kind = compile_error}, _, _, _}, Result),

    %% Error message should mention compiler
    {error, #beamtalk_error{message = Msg}, _, _, _} = Result,
    ?assert(re:run(element(2, Msg), <<"compiler">>, [caseless, {capture, none}]) =:= match).

%%% File loading tests

handle_load_file_not_found_test() ->
    State = beamtalk_repl_state:new(),
    Result = beamtalk_repl_loader:handle_load(
        "/nonexistent/file.bt", State, beamtalk_repl_compiler:build_class_indexes()
    ),
    ?assertMatch({error, {file_not_found, _}, _}, Result).

%%% Additional do_eval tests

do_eval_compile_error_no_server_test() ->
    ok = beamtalk_test_boot:no_compiler(),
    %% Compilation fails without compiler server - load_binary is never reached
    State = beamtalk_repl_state:new(),
    {error, #beamtalk_error{}, _, _, NewState} = beamtalk_repl_eval:do_eval("1 + 1", State),
    %% Counter should still increment even on error
    ?assertEqual(1, beamtalk_repl_state:get_eval_counter(NewState)).

wrap_load_err_returns_structured_error_test() ->
    %% wrap_load_err/3 normalises a raw load reason to a structured #beamtalk_error{}.
    %% load_error maps to kind=io_error via ensure_structured_error.
    State = beamtalk_repl_state:new(),
    Result = beamtalk_repl_eval:wrap_load_err(bad_module, [], State),
    ?assertMatch({error, #beamtalk_error{kind = io_error}, <<>>, [], _}, Result).

wrap_load_err_message_contains_reason_test() ->
    %% The error message should describe the load failure reason.
    State = beamtalk_repl_state:new(),
    {error, #beamtalk_error{message = Msg}, <<>>, [], _} =
        beamtalk_repl_eval:wrap_load_err(bad_module, [], State),
    ?assert(binary:match(element(2, Msg), <<"bad_module">>) =/= nomatch).

wrap_load_err_preserves_warnings_test() ->
    %% wrap_load_err/3 passes Warnings through to the result tuple.
    State = beamtalk_repl_state:new(),
    Warnings = [<<"unused variable x">>, <<"deprecated function">>],
    {error, #beamtalk_error{}, <<>>, ReturnedWarnings, _} =
        beamtalk_repl_eval:wrap_load_err(bad_module, Warnings, State),
    ?assertEqual(Warnings, ReturnedWarnings).

do_eval_preserves_bindings_on_error_test() ->
    ok = beamtalk_test_boot:no_compiler(),
    %% Verify that existing bindings are preserved when eval fails
    State = beamtalk_repl_state:new(),
    InitialBindings = #{x => 42, y => 100},
    StateWithBindings = beamtalk_repl_state:set_bindings(InitialBindings, State),

    %% Eval will fail (no compiler server), but bindings should be preserved
    {error, _, _, _, NewState} = beamtalk_repl_eval:do_eval("z := 999", StateWithBindings),
    FinalBindings = beamtalk_repl_state:get_bindings(NewState),

    %% Original bindings should still be there
    ?assertEqual(42, maps:get(x, FinalBindings)),
    ?assertEqual(100, maps:get(y, FinalBindings)),
    %% New binding should NOT be there (eval failed)
    ?assertEqual(false, maps:is_key(z, FinalBindings)).

%%% Connected-session Program exit: result plumbing

inject_output_script_exit_test() ->
    %% inject_output/3 threads captured output + warnings into the script_exit
    %% shape so the shell can report the exit status (ADR 0099 §3 / Phase 5).
    State = beamtalk_repl_state:new(),
    Result = beamtalk_repl_eval:inject_output({script_exit, 7, State}, <<"out">>, [<<"w">>]),
    ?assertEqual({script_exit, 7, <<"out">>, [<<"w">>], State}, Result).

%%% rebuild_bindings_from_steps tests
%%%
%%% `StepAssignments' is the compiler's per-step answer (BT-4911): the variable
%%% each trace step assigns, or `none'. The workspace no longer reads the step
%%% source text.

rebuild_bindings_from_steps_simple_assignment_test() ->
    %% A single assignment step stores the awaited value under the variable name.
    Result = beamtalk_repl_eval:rebuild_bindings_from_steps([{<<"x := 42">>, 42}], [x], #{}),
    ?assertEqual(42, maps:get(x, Result)).

rebuild_bindings_from_steps_overwrites_raw_future_test() ->
    %% When CleanBindings holds a raw future handle, the awaited value must replace it.
    FakeFuture = {beamtalk_future, self()},
    Steps = [{<<"x := asyncOp">>, resolved_value}],
    Result = beamtalk_repl_eval:rebuild_bindings_from_steps(Steps, [x], #{x => FakeFuture}),
    ?assertEqual(resolved_value, maps:get(x, Result)).

rebuild_bindings_from_steps_non_assignment_leaves_bindings_unchanged_test() ->
    %% Steps that are not assignments must not modify existing bindings.
    Result = beamtalk_repl_eval:rebuild_bindings_from_steps(
        [{<<"x + 1">>, 43}], [none], #{x => 42}
    ),
    ?assertEqual(42, maps:get(x, Result)),
    ?assertEqual(1, maps:size(Result)).

rebuild_bindings_from_steps_chained_assignments_test() ->
    %% Each assignment in a multi-step trace is applied in order.
    Steps = [{<<"x := 10">>, 10}, {<<"y := 20">>, 20}],
    Result = beamtalk_repl_eval:rebuild_bindings_from_steps(Steps, [x, y], #{}),
    ?assertEqual(10, maps:get(x, Result)),
    ?assertEqual(20, maps:get(y, Result)).

rebuild_bindings_from_steps_mixed_steps_test() ->
    %% A mix of assignment and expression steps: only assignments update bindings.
    Steps = [{<<"x := 5">>, 5}, {<<"x + 1">>, 6}, {<<"y := 7">>, 7}],
    Result = beamtalk_repl_eval:rebuild_bindings_from_steps(Steps, [x, none, y], #{}),
    ?assertEqual(5, maps:get(x, Result)),
    ?assertEqual(7, maps:get(y, Result)),
    ?assertEqual(2, maps:size(Result)).

rebuild_bindings_from_steps_empty_steps_test() ->
    %% Empty step list must return bindings unchanged.
    Bindings = #{x => 99},
    ?assertEqual(Bindings, beamtalk_repl_eval:rebuild_bindings_from_steps([], [], Bindings)).

%%% Additional handle_load tests

handle_load_read_error_directory_test() ->
    %% Already covered by handle_load_directory_test, but let's be explicit
    State = beamtalk_repl_state:new(),
    Result = beamtalk_repl_loader:handle_load(
        ".", State, beamtalk_repl_compiler:build_class_indexes()
    ),
    %% Loading current directory should fail with read_error
    ?assertMatch({error, {read_error, _}, _}, Result).

%%% IO Capture tests

io_capture_basic_put_chars_test() ->
    %% Test direct put_chars capture
    {CapturePid, OldGL} = beamtalk_io_capture:start(),
    io:put_chars("hello"),
    Output = beamtalk_io_capture:stop({CapturePid, OldGL}),
    ?assertEqual(<<"hello">>, Output).

io_capture_io_format_test() ->
    %% Test io:format which uses {put_chars, Enc, Mod, Func, Args}
    {CapturePid, OldGL} = beamtalk_io_capture:start(),
    io:format("value: ~p~n", [42]),
    Output = beamtalk_io_capture:stop({CapturePid, OldGL}),
    ?assertEqual(<<"value: 42\n">>, Output).

io_capture_empty_test() ->
    %% No output produces empty binary
    {CapturePid, OldGL} = beamtalk_io_capture:start(),
    Output = beamtalk_io_capture:stop({CapturePid, OldGL}),
    ?assertEqual(<<>>, Output).

io_capture_multiple_writes_test() ->
    %% Multiple writes are concatenated
    {CapturePid, OldGL} = beamtalk_io_capture:start(),
    io:format("a"),
    io:format("b"),
    io:format("c"),
    Output = beamtalk_io_capture:stop({CapturePid, OldGL}),
    ?assertEqual(<<"abc">>, Output).

io_capture_restores_group_leader_test() ->
    %% Verify group_leader is restored after capture
    OrigGL = group_leader(),
    {CapturePid, OldGL} = beamtalk_io_capture:start(),
    ?assertNotEqual(OrigGL, group_leader()),
    _Output = beamtalk_io_capture:stop({CapturePid, OldGL}),
    ?assertEqual(OrigGL, group_leader()).

io_capture_dead_process_test() ->
    %% If capture process died, stop_io_capture returns <<>>
    OldGL = group_leader(),
    CapturePid = spawn(fun() -> ok end),
    %% Let it die
    ok = beamtalk_test_wait:dead(CapturePid),
    Output = beamtalk_io_capture:stop({CapturePid, OldGL}),
    ?assertEqual(<<>>, Output).

%% === Group leader reset for spawned processes ===

io_capture_resets_spawned_process_group_leader_test() ->
    %% Verify that processes spawned during IO capture get their
    %% group_leader reset to the original GL when capture stops.
    OrigGL = group_leader(),
    {CapturePid, _OldGL} = beamtalk_io_capture:start(),
    %% Spawn a process that inherits the capture GL and stays alive
    SpawnedPid = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    %% Verify it inherited the capture process as GL
    {group_leader, SpawnedGL} = erlang:process_info(SpawnedPid, group_leader),
    ?assertEqual(CapturePid, SpawnedGL),
    %% Stop capture — should reset spawned process's GL
    _Output = beamtalk_io_capture:stop({CapturePid, OrigGL}),
    %% Verify spawned process now has the original stable GL
    {group_leader, RestoredGL} = erlang:process_info(SpawnedPid, group_leader),
    ?assertEqual(OrigGL, RestoredGL),
    SpawnedPid ! stop.

io_capture_reset_does_not_affect_unrelated_processes_test() ->
    %% Verify that processes NOT spawned during capture keep their GL.
    _OrigGL = group_leader(),
    %% Spawn a process BEFORE capture starts
    PreExisting = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    {group_leader, PreGL} = erlang:process_info(PreExisting, group_leader),
    %% Start and stop capture
    CaptureRef = beamtalk_io_capture:start(),
    _Output = beamtalk_io_capture:stop(CaptureRef),
    %% Pre-existing process should keep its original GL
    {group_leader, PostGL} = erlang:process_info(PreExisting, group_leader),
    ?assertEqual(PreGL, PostGL),
    %% Clean up
    PreExisting ! stop.

%% === is_stdlib_path tests ===

is_stdlib_path_embedded_lib_test() ->
    %% Path with /stdlib/src/ deeper in the tree
    ?assert(
        beamtalk_repl_loader_support:is_stdlib_path(
            "/home/user/projects/beamtalk/stdlib/src/string.bt"
        )
    ).

%%% strip_internal_bindings tests

strip_internal_bindings_empty_map_test() ->
    ?assertEqual(#{}, beamtalk_repl_eval:strip_internal_bindings(#{})).

strip_internal_bindings_no_internal_keys_test() ->
    Bindings = #{a => 1, b => 2, c => 3},
    ?assertEqual(Bindings, beamtalk_repl_eval:strip_internal_bindings(Bindings)).

%%% cleanup_module tests (BT-4945)

%% BT-4945: eval-module cleanup asks the code server, never the actor list.
%% Old behaviour (recorded for the PR note): the actor list records the class
%% module, never `beamtalk_repl_eval_N` (classes load through
%% beamtalk_repl_loader into their own modules), so the check was always true;
%% and `code:purge/1` returned false for a module with no old code, so
%% `code:delete/1` never ran: eval modules were never deleted. They still are
%% not, because OTP's check_process_code does not see fun holders, so a delete
%% would break blocks held in bindings or actors with `badfun`.

%% Load a throwaway module `Name` exporting `make/0` (returns a fun defined in
%% the module) and `f/0`.
load_probe_module(Name) ->
    Src = lists:flatten(
        io_lib:format(
            "-module(~s).~n-export([make/1, f/0, wait/0]).~nf() -> ok.~nwait() -> receive stop -> ok end.~nmake(X) -> fun() -> {f(), X} end.~n",
            [Name]
        )
    ),
    beamtalk_test_module:load(Name, Src).

probe_name() ->
    beamtalk_test_unique:atom("bt4945_probe").

cleanup_module_no_process_runs_it_test() ->
    Mod = probe_name(),
    ok = load_probe_module(Mod),
    ?assertEqual(purged, beamtalk_repl_eval:cleanup_module(Mod)),
    %% nothing old left, current code untouched
    ?assertEqual(false, erlang:check_old_code(Mod)),
    ?assertEqual(ok, Mod:f()).

cleanup_module_old_code_unreferenced_is_purged_test() ->
    Mod = probe_name(),
    ok = load_probe_module(Mod),
    ok = load_probe_module(Mod),
    ?assert(erlang:check_old_code(Mod)),
    ?assertEqual(purged, beamtalk_repl_eval:cleanup_module(Mod)),
    ?assertEqual(false, erlang:check_old_code(Mod)).

cleanup_module_unloaded_module_test() ->
    ?assertEqual(purged, beamtalk_repl_eval:cleanup_module(bt4945_never_loaded)).

cleanup_module_running_process_retained_not_killed_test() ->
    %% A process running old code is not killed: soft_purge answers false.
    Mod = probe_name(),
    ok = load_probe_module(Mod),
    Holder = spawn(Mod, wait, []),
    ok = load_probe_module(Mod),
    ?assertEqual(retained, beamtalk_repl_eval:cleanup_module(Mod)),
    ?assert(erlang:is_process_alive(Holder)),
    Ref = erlang:monitor(process, Holder),
    Holder ! stop,
    ?awaitMessage({'DOWN', Ref, process, Holder, normal}, 1000).

cleanup_module_fun_holder_keeps_working_test() ->
    %% A process holding only a fun of the module is not killed and its fun
    %% keeps working after cleanup (the module is not deleted).
    Mod = probe_name(),
    ok = load_probe_module(Mod),
    Fun = Mod:make(held_value),
    Holder = spawn(fun() ->
        receive
            {call, From} -> From ! {result, Fun()}
        end
    end),
    _ = beamtalk_repl_eval:cleanup_module(Mod),
    ?assert(erlang:is_process_alive(Holder)),
    Holder ! {call, self()},
    ?awaitMessage({result, {ok, _}}, 1000),
    ?assertMatch({ok, _}, Fun()).

cleanup_module_eval_module_never_hosts_actor_class_test() ->
    %% An actor class is loaded by beamtalk_repl_loader into its own module,
    %% never into `beamtalk_repl_eval_N`; so the old actor-list check
    %% (recorded module =:= eval module) could never be true.
    Mod = beamtalk_module_name:repl_eval_module(4945),
    ?assertNotEqual(
        nomatch, string:find(atom_to_list(Mod), "repl_eval_")
    ),
    ?assertEqual(purged, beamtalk_repl_eval:cleanup_module(Mod)).

%%% maybe_await_future tests

maybe_await_future_non_pid_integer_test() ->
    ?assertEqual(42, beamtalk_repl_eval:maybe_await_future(42)).

maybe_await_future_non_pid_binary_test() ->
    ?assertEqual(<<"hello">>, beamtalk_repl_eval:maybe_await_future(<<"hello">>)).

maybe_await_future_non_pid_atom_test() ->
    ?assertEqual(nil, beamtalk_repl_eval:maybe_await_future(nil)).

maybe_await_future_non_pid_list_test() ->
    ?assertEqual([1, 2, 3], beamtalk_repl_eval:maybe_await_future([1, 2, 3])).

maybe_await_future_non_pid_map_test() ->
    ?assertEqual(#{a => 1}, beamtalk_repl_eval:maybe_await_future(#{a => 1})).

maybe_await_future_non_pid_tuple_test() ->
    ?assertEqual({ok, value}, beamtalk_repl_eval:maybe_await_future({ok, value})).

maybe_await_future_beamtalk_object_test() ->
    %% beamtalk_object tuple should be returned as-is
    Obj = {beamtalk_object, 'Counter', self(), #{}},
    ?assertEqual(Obj, beamtalk_repl_eval:maybe_await_future(Obj)).

maybe_await_future_resolved_future_test() ->
    %% Simulate a future that resolves (tagged tuple)
    FuturePid = spawn(fun() ->
        receive
            {await, Caller, _Timeout} ->
                Caller ! {future_resolved, self(), 42}
        end
    end),
    Result = beamtalk_repl_eval:maybe_await_future({beamtalk_future, FuturePid}),
    ?assertEqual(42, Result).

maybe_await_future_rejected_future_test() ->
    %% Simulate a future that rejects (tagged tuple)
    FuturePid = spawn(fun() ->
        receive
            {await, Caller, _Timeout} ->
                Caller ! {future_rejected, self(), some_error}
        end
    end),
    Result = beamtalk_repl_eval:maybe_await_future({beamtalk_future, FuturePid}),
    ?assertEqual({future_rejected, some_error}, Result).

maybe_await_future_non_future_pid_test() ->
    %% A PID that doesn't respond to the future protocol
    %% should be returned as-is after timeout
    NonFuturePid = spawn(fun() ->
        %% sleep: bounds the helper's life if the test dies before stopping it
        receive
            _ -> ok
        after 5000 -> ok
        end
    end),
    Result = beamtalk_repl_eval:maybe_await_future(NonFuturePid),
    ?assertEqual(NonFuturePid, Result).

%%% handle_io_request tests

handle_io_request_put_chars_utf8_test() ->
    {Reply, Buffer} = beamtalk_io_capture:handle_io_request(
        {put_chars, unicode, <<"hello">>}, <<>>
    ),
    ?assertEqual(ok, Reply),
    ?assertEqual(<<"hello">>, Buffer).

handle_io_request_put_chars_latin1_test() ->
    {Reply, Buffer} = beamtalk_io_capture:handle_io_request(
        {put_chars, latin1, <<"world">>}, <<>>
    ),
    ?assertEqual(ok, Reply),
    ?assertEqual(<<"world">>, Buffer).

handle_io_request_put_chars_legacy_test() ->
    %% Legacy form without encoding
    {Reply, Buffer} = beamtalk_io_capture:handle_io_request(
        {put_chars, <<"legacy">>}, <<>>
    ),
    ?assertEqual(ok, Reply),
    ?assertEqual(<<"legacy">>, Buffer).

handle_io_request_put_chars_mfa_test() ->
    %% {put_chars, Enc, Mod, Func, Args} form used by io:format
    {Reply, Buffer} = beamtalk_io_capture:handle_io_request(
        {put_chars, unicode, io_lib, format, ["val: ~p", [42]]}, <<>>
    ),
    ?assertEqual(ok, Reply),
    ?assertEqual(<<"val: 42">>, Buffer).

handle_io_request_unsupported_test() ->
    %% Unsupported IO request type
    {Reply, Buffer} = beamtalk_io_capture:handle_io_request(
        {get_chars, unicode, <<"prompt">>, 1}, <<"existing">>
    ),
    ?assertEqual({error, enotsup}, Reply),
    ?assertEqual(<<"existing">>, Buffer).

handle_io_request_accumulates_buffer_test() ->
    %% Buffer should accumulate across calls
    {ok, Buffer1} = beamtalk_io_capture:handle_io_request(
        {put_chars, unicode, <<"one">>}, <<>>
    ),
    {ok, Buffer2} = beamtalk_io_capture:handle_io_request(
        {put_chars, unicode, <<"two">>}, Buffer1
    ),
    ?assertEqual(<<"onetwo">>, Buffer2).

%%% inject_output tests

inject_output_ok_test() ->
    State = some_state,
    Result = beamtalk_repl_eval:inject_output({ok, 42, State}, <<"output">>, [<<"warn">>]),
    ?assertEqual({ok, 42, <<"output">>, [<<"warn">>], State}, Result).

inject_output_error_test() ->
    State = some_state,
    Result = beamtalk_repl_eval:inject_output({error, reason, State}, <<"err_out">>, []),
    ?assertEqual({error, reason, <<"err_out">>, [], State}, Result).

inject_output_empty_output_test() ->
    State = some_state,
    Result = beamtalk_repl_eval:inject_output({ok, nil, State}, <<>>, []),
    ?assertEqual({ok, nil, <<>>, [], State}, Result).

inject_output_multiple_warnings_test() ->
    State = some_state,
    Warnings = [<<"warn1">>, <<"warn2">>, <<"warn3">>],
    Result = beamtalk_repl_eval:inject_output({ok, 99, State}, <<>>, Warnings),
    ?assertEqual({ok, 99, <<>>, Warnings, State}, Result).

%%% format_formatted_diagnostics edge cases

format_formatted_diagnostics_single_binary_with_newlines_test() ->
    FormattedDiagnostics = [<<"Line 1\nLine 2\nLine 3">>],
    Result = beamtalk_repl_compiler:format_formatted_diagnostics(FormattedDiagnostics),
    ?assertEqual(<<"Line 1\nLine 2\nLine 3">>, Result).

%%% do_eval error edge cases

do_eval_empty_expression_test() ->
    %% Empty expression should still attempt compilation (and fail without compiler)
    State = beamtalk_repl_state:new(),
    Result = beamtalk_repl_eval:do_eval("", State),
    ?assertMatch({error, #beamtalk_error{kind = compile_error}, _, _, _}, Result).

do_eval_counter_increments_on_each_call_test() ->
    %% Verify counter increments independently on each call
    State0 = beamtalk_repl_state:new(),
    ?assertEqual(0, beamtalk_repl_state:get_eval_counter(State0)),
    {error, _, _, _, State1} = beamtalk_repl_eval:do_eval("1", State0),
    ?assertEqual(1, beamtalk_repl_state:get_eval_counter(State1)),
    {error, _, _, _, State2} = beamtalk_repl_eval:do_eval("2", State1),
    ?assertEqual(2, beamtalk_repl_state:get_eval_counter(State2)).

%%% handle_load edge cases

handle_load_empty_file_test() ->
    %% Empty file should attempt compile (and fail without compiler)
    UniqueId = beamtalk_test_unique:id(),
    TempFile = filename:join(
        beamtalk_test_fs:base_dir(),
        io_lib:format("test_empty_~s.bt", [UniqueId])
    ),
    ok = file:write_file(TempFile, <<>>),
    State = beamtalk_repl_state:new(),
    Result = beamtalk_repl_loader:handle_load(
        TempFile, State, beamtalk_repl_compiler:build_class_indexes()
    ),
    file:delete(TempFile),
    %% Should fail with compile error
    case Result of
        {error, {compile_error, _}, _} -> ok;
        Other1 -> error({unexpected_result, Other1})
    end.

%%% ===========================================================================
%%% Coverage tests for internal functions and edge cases
%%% ===========================================================================

%%% is_internal_key/1 tests

%%% register_class_module/1 tests

%%% trigger_hot_reload/2 tests

trigger_hot_reload_unknown_class_test() ->
    Classes = [#{name => <<"xyzzy_nonexistent_class_99999">>}],
    ?assertEqual(ok, beamtalk_repl_loader_activate:trigger_hot_reload(some_module, Classes)).

trigger_hot_reload_list_name_test() ->
    Classes = [#{name => "xyzzy_nonexistent_class_88888"}],
    ?assertEqual(ok, beamtalk_repl_loader_activate:trigger_hot_reload(some_module, Classes)).

trigger_hot_reload_atom_name_test() ->
    Classes = [#{name => xyzzy_nonexistent_class_77777}],
    ?assertEqual(ok, beamtalk_repl_loader_activate:trigger_hot_reload(some_module, Classes)).

%%% activate_module/2 tests

%%% io_passthrough_loop tests

io_passthrough_forward_test() ->
    OldGL = group_leader(),
    PassPid = spawn(fun() -> beamtalk_io_capture:io_passthrough_loop(OldGL) end),
    PassPid ! {io_request, self(), make_ref(), {put_chars, unicode, <<"test">>}},
    ok = beamtalk_test_wait:sync(PassPid),
    ?assert(is_process_alive(PassPid)),
    exit(PassPid, normal).

%%% IO capture with dead capture process

io_capture_dead_capture_process_test() ->
    CapturePid = spawn(fun() -> ok end),
    beamtalk_test_wait:dead(CapturePid),
    OldGL = group_leader(),
    Output = beamtalk_io_capture:stop({CapturePid, OldGL}),
    ?assertEqual(<<>>, Output).

%%% handle_io_request edge cases

handle_io_request_put_chars_invalid_encoding_test() ->
    {Reply, Buffer} = beamtalk_io_capture:handle_io_request(
        {put_chars, utf32, <<255, 254, 0, 0>>}, <<"existing">>
    ),
    ?assertEqual(ok, Reply),
    ?assert(is_binary(Buffer)).

handle_io_request_put_chars_mfa_error_test() ->
    {Reply, Buffer} = beamtalk_io_capture:handle_io_request(
        {put_chars, utf8, erlang, error, [badarg]}, <<"existing">>
    ),
    ?assertEqual(ok, Reply),
    ?assertEqual(<<"existing">>, Buffer).

%%% handle_load with real file but no compiler

handle_load_valid_file_no_compiler_test() ->
    ok = beamtalk_test_boot:no_compiler(),
    UniqueId = beamtalk_test_unique:id(),
    TempFile = filename:join(
        beamtalk_test_fs:base_dir(),
        io_lib:format("test_valid_~s.bt", [UniqueId])
    ),
    ok = file:write_file(TempFile, <<"Object subclass: MyTest [\n]\n">>),
    State = beamtalk_repl_state:new(),
    Result = beamtalk_repl_loader:handle_load(
        TempFile, State, beamtalk_repl_compiler:build_class_indexes()
    ),
    file:delete(TempFile),
    case Result of
        {error, {compile_error, _}, _} -> ok;
        {error, {core_compile_error, _}, _} -> ok;
        Other2 -> error({unexpected_result, Other2})
    end.

%%% do_eval without a compiler

do_eval_no_compiler_test() ->
    ok = beamtalk_test_boot:no_compiler(),
    State = beamtalk_repl_state:new(),
    {error, #beamtalk_error{}, _, _, NewState} = beamtalk_repl_eval:do_eval("1 + 2", State),
    ?assertEqual(1, beamtalk_repl_state:get_eval_counter(NewState)).

%%% format_formatted_diagnostics edge cases

format_formatted_diagnostics_two_items_test() ->
    Result = beamtalk_repl_compiler:format_formatted_diagnostics([<<"A">>, <<"B">>]),
    ?assertEqual(<<"A\n\nB">>, Result).

%% ===================================================================
%% compile_expression_via_port catch clauses
%% ===================================================================

compile_expr_noproc_test() ->
    ok = beamtalk_test_boot:no_compiler(),
    %% Covers exit:{noproc, _} clause (line 341-342)
    Result = beamtalk_repl_compiler:compile_expression_via_port("1+2", test_mod, #{}),
    ?assertMatch({error, <<"Compiler not available", _/binary>>}, Result).

compile_expr_noproc_with_env_test() ->
    ok = beamtalk_test_boot:no_compiler(),
    %% compile_expression_via_port calls beamtalk_compiler which isn't started,
    %% so it hits exit:{noproc, _} rather than the timeout path.
    %% This test verifies the function handles a missing compiler gracefully.
    Result = beamtalk_repl_compiler:compile_expression_via_port("hello", test_mod2, #{x => 1}),
    ?assertMatch({error, <<"Compiler not available", _/binary>>}, Result).

%% ===================================================================
%% compile_file_via_port catch clauses
%% ===================================================================

compile_file_noproc_test() ->
    ok = beamtalk_test_boot:no_compiler(),
    %% Covers exit:{noproc, _} clause (line 380-381)
    Result = beamtalk_repl_compiler:compile_file_via_port("x := 1", "/test.bt", false, undefined),
    ?assertMatch({error, {compile_error, <<"Compiler not available", _/binary>>}}, Result).

compile_file_noproc_stdlib_test() ->
    ok = beamtalk_test_boot:no_compiler(),
    %% Covers stdlib_mode path too
    Result = beamtalk_repl_compiler:compile_file_via_port(
        "Object subclass: Foo", "/stdlib/src/Foo.bt", true, undefined
    ),
    ?assertMatch({error, {compile_error, <<"Compiler not available", _/binary>>}}, Result).

%% ===================================================================
%% to_snake_case
%% ===================================================================

%% ===================================================================
%% handle_class_definition
%% ===================================================================

handle_class_definition_load_error_test() ->
    %% Test the {error, Reason} branch of code:load_binary (line 226-227)
    ClassInfo = #{
        binary => <<"not_a_valid_beam">>,
        module_name => '__bt_test_bad_class',
        classes => [#{name => <<"BadClass">>}]
    },
    State = beamtalk_repl_state:new(),
    Result = beamtalk_repl_eval:handle_class_definition(
        ClassInfo, [], "test", #{}, State, undefined
    ),
    ?assertMatch({error, #beamtalk_error{}, <<>>, [], _}, Result).

handle_class_definition_empty_classes_test() ->
    %% Test fallback branch when Classes is empty (lines 219-223)
    %% Create a minimal valid BEAM module to load
    %% We can't easily create valid BEAM, so test with invalid binary
    ClassInfo = #{
        binary => <<"bad">>,
        module_name => '__bt_test_empty_cls',
        classes => []
    },
    State = beamtalk_repl_state:new(),
    %% Load will fail, hitting the error branch
    Result = beamtalk_repl_eval:handle_class_definition(
        ClassInfo, [<<"warn">>], "test", #{}, State, undefined
    ),
    ?assertMatch({error, #beamtalk_error{}, <<>>, [<<"warn">>], _}, Result).

%% ===================================================================
%% handle_method_definition
%% ===================================================================

handle_method_definition_no_source_test() ->
    %% Test the 'undefined' branch when class has no stored source (line 237-240)
    MethodInfo = #{class_name => <<"NonexistentClass">>, selector => <<"foo">>},
    State = beamtalk_repl_state:new(),
    Result = beamtalk_repl_eval:handle_method_definition(MethodInfo, [], "foo [] := 42", State),
    ?assertMatch({error, {compile_error, _}, <<>>, [], _}, Result).

handle_method_definition_no_source_with_warnings_test() ->
    %% Same but with warnings to verify they pass through
    MethodInfo = #{class_name => <<"Missing">>, selector => <<"bar">>},
    State = beamtalk_repl_state:new(),
    Result = beamtalk_repl_eval:handle_method_definition(MethodInfo, [<<"w1">>], "bar", State),
    ?assertMatch({error, {compile_error, _}, <<>>, [<<"w1">>], _}, Result).

handle_method_definition_with_source_compile_fail_test() ->
    %% Test the path where class source exists but recompilation fails.
    %% The install path wraps compiler exits — must return {error, ...},
    %% never propagate as an exit that would kill the REPL process.
    %% Class source is stored in workspace_meta.
    case whereis(beamtalk_workspace_meta) of
        undefined ->
            ok;
        OldPid ->
            gen_server:stop(OldPid),
            beamtalk_test_wait:dead(OldPid)
    end,
    {ok, WsPid} = beamtalk_workspace_meta:start_link(#{
        workspace_id => <<"eval_test_ws">>,
        project_path => undefined,
        created_at => erlang:system_time(second)
    }),
    ok = beamtalk_workspace_meta:set_class_source(<<"TestClass">>, "Object subclass: TestClass"),
    State = beamtalk_repl_state:new(),
    MethodInfo = #{class_name => <<"TestClass">>, selector => <<"doStuff">>},
    Result = beamtalk_repl_eval:handle_method_definition(
        MethodInfo, [], "doStuff [] := 42", State
    ),
    gen_server:stop(WsPid),
    ?assertMatch({error, {compile_error, _}, <<>>, [], _}, Result).

%% ===================================================================
%% maybe_await_future timeout and flush paths
%% ===================================================================

maybe_await_future_non_future_pid_v2_test() ->
    %% Test that a non-future PID (e.g., a plain process) returns the PID as-is
    %% Covers lines 518-530 (after timeout, flush, return Value)
    Pid = spawn(fun() ->
        %% sleep: bounds the helper's life if the test dies before stopping it
        receive
            stop -> ok
        after 5000 -> ok
        end
    end),
    Result = beamtalk_repl_eval:maybe_await_future(Pid),
    ?assertEqual(Pid, Result),
    Pid ! stop.

maybe_await_future_dead_pid_test() ->
    %% Test with a PID that's already dead - covers the after clause
    Pid = spawn(fun() -> ok end),
    beamtalk_test_wait:dead(Pid),
    Result = beamtalk_repl_eval:maybe_await_future(Pid),
    ?assertEqual(Pid, Result).

maybe_await_future_resolved_test() ->
    %% Test with a fake future that responds to the await protocol (tagged tuple)
    %% Covers lines 498-500 (future_resolved path)
    Pid = spawn(fun() ->
        receive
            {await, From, _Timeout} ->
                From ! {future_resolved, self(), 42}
        end,
        %% Keep alive briefly
        %% sleep: bounds the helper's life if the test dies before stopping it
        receive
            stop -> ok
        after 1000 -> ok
        end
    end),
    Result = beamtalk_repl_eval:maybe_await_future({beamtalk_future, Pid}),
    ?assertEqual(42, Result),
    Pid ! stop.

maybe_await_future_rejected_test() ->
    %% Test with a fake future that sends future_rejected (tagged tuple)
    %% Covers lines 501-505 (future_rejected path)
    Pid = spawn(fun() ->
        receive
            {await, From, _Timeout} ->
                From ! {future_rejected, self(), some_error}
        end,
        %% sleep: bounds the helper's life if the test dies before stopping it
        receive
            stop -> ok
        after 1000 -> ok
        end
    end),
    Result = beamtalk_repl_eval:maybe_await_future({beamtalk_future, Pid}),
    ?assertEqual({future_rejected, some_error}, Result),
    Pid ! stop.

maybe_await_future_beamtalk_object_v2_test() ->
    %% Test with a beamtalk_object tuple (line 532-535)
    Obj = {beamtalk_object, self(), counter, #{}},
    ?assertEqual(Obj, beamtalk_repl_eval:maybe_await_future(Obj)).

%% ===================================================================
%% IO handling edge cases
%% ===================================================================

handle_io_request_put_chars_legacy_v2_test() ->
    %% Test the {put_chars, Chars} form without encoding (lines 668-675)
    {Reply, Buffer} = beamtalk_io_capture:handle_io_request({put_chars, "hello"}, <<>>),
    ?assertEqual(ok, Reply),
    ?assertEqual(<<"hello">>, Buffer).

handle_io_request_put_chars_legacy_binary_test() ->
    %% Test with binary input
    {Reply, Buffer} = beamtalk_io_capture:handle_io_request({put_chars, <<"world">>}, <<"hi ">>),
    ?assertEqual(ok, Reply),
    ?assertEqual(<<"hi world">>, Buffer).

handle_io_request_put_chars_mfa_v2_test() ->
    %% Test {put_chars, Encoding, Mod, Func, Args} form (lines 676-679)
    {Reply, Buffer} = beamtalk_io_capture:handle_io_request(
        {put_chars, unicode, io_lib, format, ["~p", [42]]}, <<>>
    ),
    ?assertEqual(ok, Reply),
    ?assertEqual(<<"42">>, Buffer).

handle_io_request_put_chars_mfa_error_v2_test() ->
    %% Test with an MFA that crashes - covers catch clause (lines 680-681)
    {Reply, Buffer} = beamtalk_io_capture:handle_io_request(
        {put_chars, unicode, erlang, error, [badarg]}, <<"existing">>
    ),
    ?assertEqual(ok, Reply),
    ?assertEqual(<<"existing">>, Buffer).

handle_io_request_unknown_test() ->
    %% Test unknown IO request type - covers catch-all (line 685)
    {Reply, Buffer} = beamtalk_io_capture:handle_io_request(
        {get_until, prompt, mod, func, []}, <<>>
    ),
    ?assertEqual({error, enotsup}, Reply),
    ?assertEqual(<<>>, Buffer).

handle_io_request_put_chars_bad_encoding_test() ->
    %% Test put_chars with data that fails unicode conversion
    %% Covers the catch clause in handle_io_request (line 666)
    {Reply, Buffer} = beamtalk_io_capture:handle_io_request(
        {put_chars, utf32, <<255, 254, 0, 0>>}, <<"prev">>
    ),
    ?assertEqual(ok, Reply),
    %% Buffer should remain unchanged on encoding error
    ?assertEqual(<<"prev">>, Buffer).

%% ===================================================================
%% reset_captured_group_leaders
%% ===================================================================

reset_captured_group_leaders_no_matches_test() ->
    %% Test with a capture PID that no process has as group_leader
    FakePid = spawn(fun() ->
        %% sleep: bounds the helper's life if the test dies before stopping it
        receive
            stop -> ok
        after 5000 -> ok
        end
    end),
    OldGL = group_leader(),
    ?assertEqual(ok, beamtalk_io_capture:reset_captured_group_leaders(FakePid, OldGL)),
    FakePid ! stop.

%% ===================================================================
%% IO capture full lifecycle
%% ===================================================================

io_capture_with_output_test() ->
    %% Test full IO capture lifecycle covering start/stop paths
    {CapturePid, OldGL} = beamtalk_io_capture:start(),
    ?assert(is_pid(CapturePid)),
    %% Write some output via io:format which goes through group_leader
    io:format("hello ~s", ["world"]),
    Output = beamtalk_io_capture:stop({CapturePid, OldGL}),
    ?assertEqual(<<"hello world">>, Output).

io_capture_dead_capture_pid_test() ->
    %% Test stop_io_capture when capture process already died (line 600-601)
    DeadPid = spawn(fun() -> ok end),
    beamtalk_test_wait:dead(DeadPid),
    OldGL = group_leader(),
    Output = beamtalk_io_capture:stop({DeadPid, OldGL}),
    ?assertEqual(<<>>, Output).

%% ===================================================================
%% trigger_hot_reload with instances
%% ===================================================================

trigger_hot_reload_with_list_name_test() ->
    %% Test the is_list(N) branch in trigger_hot_reload (line 455-457)
    %% Use a class name that doesn't exist as an atom to hit the badarg catch
    Classes = [#{name => "nonexistent_class_xyz_12345"}],
    ?assertEqual(ok, beamtalk_repl_loader_activate:trigger_hot_reload(some_mod, Classes)).

trigger_hot_reload_undefined_name_v2_test() ->
    %% Test the undefined name branch (line 459)
    Classes = [#{name => undefined}],
    ?assertEqual(ok, beamtalk_repl_loader_activate:trigger_hot_reload(some_mod, Classes)).

trigger_hot_reload_no_name_key_v2_test() ->
    %% Test when name key is missing (maps:get returns undefined)
    Classes = [#{}],
    ?assertEqual(ok, beamtalk_repl_loader_activate:trigger_hot_reload(some_mod, Classes)).

trigger_hot_reload_atom_name_v2_test() ->
    %% Test the is_atom(N) branch (line 454)
    %% Use an atom that exists but has no instances
    Classes = [#{name => test_atom_class}],
    ?assertEqual(ok, beamtalk_repl_loader_activate:trigger_hot_reload(some_mod, Classes)).

%% ===================================================================
%% is_stdlib_path edge cases
%% ===================================================================

is_stdlib_path_abs_v2_test() ->
    ?assertEqual(
        true,
        beamtalk_repl_loader_support:is_stdlib_path("/home/user/project/stdlib/src/integer.bt")
    ).

is_stdlib_path_not_stdlib_test() ->
    ?assertEqual(false, beamtalk_repl_loader_support:is_stdlib_path("/home/user/src/main.bt")).

is_stdlib_path_rel_lib_v2_test() ->
    ?assertEqual(true, beamtalk_repl_loader_support:is_stdlib_path("stdlib/src/string.bt")).

%% ===================================================================
%% Stdin request detection tests
%% ===================================================================

is_stdin_request_get_line_with_encoding_test() ->
    ?assertMatch(
        {true, <<"Name: ">>},
        beamtalk_io_capture:is_stdin_request({get_line, unicode, <<"Name: ">>})
    ).

is_stdin_request_get_line_without_encoding_test() ->
    ?assertMatch(
        {true, <<"Enter: ">>},
        beamtalk_io_capture:is_stdin_request({get_line, <<"Enter: ">>})
    ).

is_stdin_request_get_line_list_prompt_test() ->
    ?assertMatch(
        {true, <<"Name: ">>},
        beamtalk_io_capture:is_stdin_request({get_line, unicode, "Name: "})
    ).

is_stdin_request_get_chars_test() ->
    ?assertMatch(
        {true, <<"Prompt">>},
        beamtalk_io_capture:is_stdin_request({get_chars, unicode, <<"Prompt">>, 5})
    ).

is_stdin_request_get_until_test() ->
    ?assertMatch(
        {true, <<"? ">>},
        beamtalk_io_capture:is_stdin_request(
            {get_until, unicode, <<"? ">>, io_lib, collect_line, []}
        )
    ).

is_stdin_request_put_chars_test() ->
    ?assertEqual(false, beamtalk_io_capture:is_stdin_request({put_chars, unicode, <<"hello">>})).

is_stdin_request_other_test() ->
    ?assertEqual(false, beamtalk_io_capture:is_stdin_request({some_other_request})).

%% ===================================================================
%% Stdin request handling tests
%% ===================================================================

handle_stdin_request_no_subscriber_test() ->
    %% Without subscriber, stdin returns enotsup
    ?assertEqual({error, enotsup}, beamtalk_io_capture:handle_stdin_request(undefined, <<"? ">>)).

handle_stdin_request_with_subscriber_test() ->
    %% Test stdin handling with a subscriber that provides input
    Self = self(),
    Subscriber = spawn(fun() ->
        receive
            {need_input, CapturePid, Ref, <<"Name: ">>} ->
                CapturePid ! {stdin_input, Ref, <<"Alice\n">>},
                Self ! subscriber_done
        end
    end),
    Result = beamtalk_io_capture:handle_stdin_request(Subscriber, <<"Name: ">>),
    ?assertEqual(<<"Alice\n">>, Result),
    ?awaitMessage(subscriber_done, 1000).

handle_stdin_request_eof_test() ->
    %% Test stdin EOF handling
    Self = self(),
    Subscriber = spawn(fun() ->
        receive
            {need_input, CapturePid, Ref, _Prompt} ->
                CapturePid ! {stdin_input, Ref, eof},
                Self ! subscriber_done
        end
    end),
    Result = beamtalk_io_capture:handle_stdin_request(Subscriber, <<"? ">>),
    ?assertEqual(eof, Result),
    ?awaitMessage(subscriber_done, 1000).

%% ===================================================================
%% Prompt conversion tests
%% ===================================================================

prompt_to_binary_binary_test() ->
    ?assertEqual(<<"hello">>, beamtalk_io_capture:prompt_to_binary(<<"hello">>)).

prompt_to_binary_list_test() ->
    ?assertEqual(<<"hello">>, beamtalk_io_capture:prompt_to_binary("hello")).

prompt_to_binary_atom_test() ->
    ?assertEqual(<<"ok">>, beamtalk_io_capture:prompt_to_binary(ok)).

prompt_to_binary_other_test() ->
    ?assertEqual(<<"? ">>, beamtalk_io_capture:prompt_to_binary(42)).

%% ===================================================================
%% IO capture loop stdin integration tests
%% ===================================================================

io_capture_stdin_with_subscriber_test() ->
    %% Test that io_capture_loop handles get_line by notifying subscriber
    Self = self(),
    %% Use self() as the subscriber — we'll handle the need_input message
    {CapturePid, OldGL} = beamtalk_io_capture:start(Self),
    %% Send a get_line request to the IO capture process
    ReplyRef = make_ref(),
    CapturePid ! {io_request, self(), ReplyRef, {get_line, unicode, <<"Enter: ">>}},
    %% Receive the need_input request from the IO capture process
    ?awaitMessage({need_input, IoCapPid, Ref, <<"Enter: ">>}),
    %% Provide stdin input with matching ref
    IoCapPid ! {stdin_input, Ref, <<"test input\n">>},
    %% Receive the io_reply
    ?awaitMessage({io_reply, ReplyRef, Reply}),
    ?assertEqual(<<"test input\n">>, Reply),
    _Output = beamtalk_io_capture:stop({CapturePid, OldGL}).

io_capture_stdin_stale_ref_ignored_test() ->
    %% A stdin_input with a wrong ref is ignored; the correct ref is accepted
    Self = self(),
    {CapturePid, OldGL} = beamtalk_io_capture:start(Self),
    ReplyRef = make_ref(),
    CapturePid ! {io_request, self(), ReplyRef, {get_line, unicode, <<"Enter: ">>}},
    ?awaitMessage({need_input, IoCapPid, Ref, <<"Enter: ">>}),
    %% Send a stale/wrong ref first — should be ignored
    StaleRef = make_ref(),
    IoCapPid ! {stdin_input, StaleRef, <<"stale data\n">>},
    %% Then send the correct ref
    IoCapPid ! {stdin_input, Ref, <<"correct data\n">>},
    ?awaitMessage({io_reply, ReplyRef, Reply}),
    ?assertEqual(<<"correct data\n">>, Reply),
    _Output = beamtalk_io_capture:stop({CapturePid, OldGL}).

io_capture_stdin_no_subscriber_test() ->
    %% Without subscriber, get_line returns {error, enotsup}
    {CapturePid, OldGL} = beamtalk_io_capture:start(),
    ReplyRef = make_ref(),
    CapturePid ! {io_request, self(), ReplyRef, {get_line, unicode, <<"? ">>}},
    ?awaitMessage({io_reply, ReplyRef, Reply}),
    ?assertEqual({error, enotsup}, Reply),
    _Output = beamtalk_io_capture:stop({CapturePid, OldGL}).

%% ===================================================================
%% reload_class_file
%% ===================================================================

reload_class_file_not_found_test() ->
    %% Non-existent file returns file_not_found
    Result = beamtalk_repl_loader_reload:reload_class_file("/nonexistent/file.bt", 'SomeClass'),
    ?assertEqual({error, {file_not_found, "/nonexistent/file.bt"}}, Result).

reload_class_file_no_compiler_test() ->
    ok = beamtalk_test_boot:no_compiler(),
    %% reload_class_file with a real file but no compiler available.
    %% This exercises the code path that now includes compute_package_module_name.
    UniqueId = beamtalk_test_unique:id(),
    TempFile = filename:join(
        beamtalk_test_fs:base_dir(),
        io_lib:format("test_reload_~s.bt", [UniqueId])
    ),
    ok = file:write_file(TempFile, <<"Actor subclass: TestActor [\n]\n">>),
    Result = beamtalk_repl_loader_reload:reload_class_file(TempFile, 'TestActor'),
    file:delete(TempFile),
    %% Compiler not started — should fail gracefully
    case Result of
        {error, _} -> ok;
        Other -> error({unexpected_result, Other})
    end.

%% ===================================================================
%% verify_class_present
%% ===================================================================

verify_class_present_undefined_skips_check_test() ->
    %% undefined means no verification needed (e.g., handle_load path)
    ?assertEqual(
        ok,
        beamtalk_repl_loader_reload:verify_class_present(
            undefined, [#{name => "Foo"}], "/some/path.bt"
        )
    ).

verify_class_present_empty_classes_test() ->
    Result = beamtalk_repl_loader_reload:verify_class_present(
        'Counter', [], "/some/path.bt"
    ),
    ?assertEqual(
        {error, {class_not_found, 'Counter', "/some/path.bt", []}},
        Result
    ).

%%% do_eval_trace tests

do_eval_trace_increments_counter_test() ->
    %% do_eval_trace should increment the eval counter even on compile error
    State = beamtalk_repl_state:new(),
    InitialCounter = beamtalk_repl_state:get_eval_counter(State),
    {error, _, _, _, NewState} = beamtalk_repl_eval:do_eval_trace("1 + 2", State),
    ?assertEqual(InitialCounter + 1, beamtalk_repl_state:get_eval_counter(NewState)).

do_eval_trace_compile_error_without_server_test() ->
    ok = beamtalk_test_boot:no_compiler(),
    %% Without compiler server, compile_expression_trace returns a structured compile_error
    State = beamtalk_repl_state:new(),
    Result = beamtalk_repl_eval:do_eval_trace("1 + 2", State),
    ?assertMatch({error, #beamtalk_error{kind = compile_error}, _, _, _}, Result).

do_eval_trace_compile_error_includes_empty_output_test() ->
    %% Output should be <<>> when compilation fails before IO capture starts
    State = beamtalk_repl_state:new(),
    {error, _, Output, _, _} = beamtalk_repl_eval:do_eval_trace("1 + 2", State),
    ?assertEqual(<<>>, Output).

do_eval_trace_compile_error_includes_empty_warnings_test() ->
    %% Warnings should be [] when compilation fails
    State = beamtalk_repl_state:new(),
    {error, _, _, Warnings, _} = beamtalk_repl_eval:do_eval_trace("1 + 2", State),
    ?assertEqual([], Warnings).

do_eval_trace_preserves_existing_bindings_on_error_test() ->
    %% Existing bindings must be preserved when trace eval fails
    State = beamtalk_repl_state:new(),
    Bindings = #{x => 10, y => 20},
    StateWithBindings = beamtalk_repl_state:set_bindings(Bindings, State),
    {error, _, _, _, NewState} = beamtalk_repl_eval:do_eval_trace(
        "z := 99", StateWithBindings
    ),
    FinalBindings = beamtalk_repl_state:get_bindings(NewState),
    ?assertEqual(10, maps:get(x, FinalBindings)),
    ?assertEqual(20, maps:get(y, FinalBindings)),
    ?assertEqual(false, maps:is_key(z, FinalBindings)).

%%====================================================================
%% Protocol definition error handling tests
%%====================================================================

-doc "Test that code:load_binary failure returns a structured #beamtalk_error{}.".
handle_protocol_definition_load_failure_returns_structured_error_test() ->
    State = beamtalk_repl_state:new(),
    ProtocolInfo = #{
        binary => <<"not valid beam binary">>,
        module_name => '__bt_test_bad_protocol',
        protocols => [<<"BadProto">>]
    },
    Result = beamtalk_repl_eval:handle_protocol_definition(ProtocolInfo, [], "", State),
    ?assertMatch({error, #beamtalk_error{}, <<>>, [], _}, Result),
    {error, Err, _, _, _} = Result,
    ?assertEqual(io_error, Err#beamtalk_error.kind).

-doc "Test that register_class/0 failure surfaces as a structured #beamtalk_error{}.".
handle_protocol_definition_register_class_failure_returns_structured_error_test() ->
    State = beamtalk_repl_state:new(),
    %% Dynamically compile a module whose register_class/0 throws an error
    ModuleName = '__bt_test_failing_register_protocol',
    Forms = [
        {attribute, 1, module, ModuleName},
        {attribute, 2, export, [{register_class, 0}]},
        {function, 3, register_class, 0, [
            {clause, 3, [], [], [
                {call, 3, {remote, 3, {atom, 3, erlang}, {atom, 3, error}}, [
                    {atom, 3, registration_boom}
                ]}
            ]}
        ]}
    ],
    {ModuleName, Binary} = beamtalk_test_module:compile(Forms),
    ProtocolInfo = #{
        binary => Binary,
        module_name => ModuleName,
        protocols => [<<"FailProto">>]
    },
    Result = beamtalk_repl_eval:handle_protocol_definition(ProtocolInfo, [], "", State),
    ?assertMatch({error, #beamtalk_error{}, <<>>, [], _}, Result),
    {error, Err, _, _, _} = Result,
    ?assertEqual(registration_error, Err#beamtalk_error.kind),
    %% Verify the error message mentions the module and reason
    ?assertNotEqual(
        nomatch, binary:match(element(2, Err#beamtalk_error.message), <<"registration failed">>)
    ),
    ?assertNotEqual(
        nomatch, binary:match(element(2, Err#beamtalk_error.message), <<"registration_boom">>)
    ),
    %% Cleanup
    beamtalk_test_module:unload(ModuleName).

-doc """
`register_class/0` RETURNING `{error, Reason}` (rather than
throwing) is a distinct branch from the exception path above — same
structured-error contract, no exception ever raised.
""".
handle_protocol_definition_register_class_returns_error_tuple_test() ->
    State = beamtalk_repl_state:new(),
    ModuleName = '__bt_test_error_return_register_protocol',
    Forms = [
        {attribute, 1, module, ModuleName},
        {attribute, 2, export, [{register_class, 0}]},
        {function, 3, register_class, 0, [
            {clause, 3, [], [], [
                {tuple, 3, [{atom, 3, error}, {atom, 3, registration_declined}]}
            ]}
        ]}
    ],
    {ModuleName, Binary} = beamtalk_test_module:compile(Forms),
    ProtocolInfo = #{
        binary => Binary,
        module_name => ModuleName,
        protocols => [<<"DeclineProto">>]
    },
    Result = beamtalk_repl_eval:handle_protocol_definition(ProtocolInfo, [], "", State),
    ?assertMatch({error, #beamtalk_error{}, <<>>, [], _}, Result),
    {error, Err, _, _, _} = Result,
    ?assertEqual(registration_error, Err#beamtalk_error.kind),
    ?assertNotEqual(
        nomatch, binary:match(element(2, Err#beamtalk_error.message), <<"registration_declined">>)
    ),
    beamtalk_test_module:unload(ModuleName).

-doc "Test that successful protocol definition calls register_class/0.".
handle_protocol_definition_success_test() ->
    State = beamtalk_repl_state:new(),
    %% Dynamically compile a module whose register_class/0 sets a process flag
    %% to prove it was actually called (not just skipped).
    ModuleName = '__bt_test_good_protocol',
    %% register_class/0 sets a process dict flag to prove it ran
    Forms = [
        {attribute, 1, module, ModuleName},
        {attribute, 2, export, [{register_class, 0}]},
        {function, 3, register_class, 0, [
            {clause, 3, [], [], [
                {call, 3, {remote, 3, {atom, 3, erlang}, {atom, 3, put}}, [
                    {atom, 3, '__bt_test_register_called'}, {atom, 3, true}
                ]}
            ]}
        ]}
    ],
    {ModuleName, Binary} = beamtalk_test_module:compile(Forms),
    %% Clear the flag before the test
    erlang:erase('__bt_test_register_called'),
    ProtocolInfo = #{
        binary => Binary,
        module_name => ModuleName,
        protocols => [<<"GoodProto">>]
    },
    Result = beamtalk_repl_eval:handle_protocol_definition(ProtocolInfo, [], "", State),
    ?assertMatch({ok, <<"Protocol GoodProto defined">>, <<>>, [], _}, Result),
    %% Verify register_class/0 was actually called
    ?assertEqual(true, erlang:get('__bt_test_register_called')),
    %% Cleanup
    erlang:erase('__bt_test_register_called'),
    beamtalk_test_module:unload(ModuleName).

-doc "Test protocol definition success when register_class/0 is not exported.".
handle_protocol_definition_no_register_class_test() ->
    State = beamtalk_repl_state:new(),
    %% Dynamically compile a module without register_class/0
    ModuleName = '__bt_test_no_register_protocol',
    Forms = [
        {attribute, 1, module, ModuleName},
        {attribute, 2, export, []}
    ],
    {ModuleName, Binary} = beamtalk_test_module:compile(Forms),
    ProtocolInfo = #{
        binary => Binary,
        module_name => ModuleName,
        protocols => [<<"NoRegProto">>]
    },
    Result = beamtalk_repl_eval:handle_protocol_definition(ProtocolInfo, [], "", State),
    ?assertMatch({ok, <<"Protocol NoRegProto defined">>, <<>>, [], _}, Result),
    %% Cleanup
    beamtalk_test_module:unload(ModuleName).

-doc """
BT-4864: a protocol whose `-on_load` hook parks a structured refusal and fails
the load (the `stdlib_shadowing` path) must surface that refusal. A bare
`code:load_binary/3` only saw `on_load_failure` and never drained it.
""".
handle_protocol_definition_surfaces_structured_load_refusal_test() ->
    State = beamtalk_repl_state:new(),
    Suffix = beamtalk_test_unique:id(),
    ModuleName = list_to_atom("__bt_test_shadow_protocol" ++ Suffix),
    ProtoName = "Bt4864Shadow" ++ Suffix,
    ProtoAtom = list_to_atom(ProtoName),
    Call = fun(M, F, Args) ->
        {call, 4, {remote, 4, {atom, 4, M}, {atom, 4, F}}, Args}
    end,
    Forms = [
        {attribute, 1, module, ModuleName},
        {attribute, 2, export, []},
        {attribute, 3, on_load, {hook, 0}},
        {function, 4, hook, 0, [
            {clause, 4, [], [], [
                Call(beamtalk_class_registry, record_pending_load_error, [
                    {atom, 4, ProtoAtom},
                    Call(beamtalk_error, new, [{atom, 4, stdlib_shadowing}, {atom, 4, ProtoAtom}])
                ]),
                {atom, 4, false}
            ]}
        ]}
    ],
    {ModuleName, Binary} = beamtalk_test_module:compile(Forms),
    %% Create the pending-error table from this (long-lived) test process: if the
    %% on_load process creates it, the table dies with that process.
    ok = beamtalk_class_registry:record_pending_load_error(ProtoAtom, undefined),
    ok = beamtalk_class_registry:clear_pending_load_errors_by_names([ProtoAtom]),
    ProtocolInfo = #{
        binary => Binary,
        module_name => ModuleName,
        protocols => [list_to_binary(ProtoName)]
    },
    try
        Result = beamtalk_repl_eval:handle_protocol_definition(ProtocolInfo, [], "", State),
        ?assertMatch({error, #beamtalk_error{kind = stdlib_shadowing}, <<>>, [], _}, Result)
    after
        beamtalk_test_module:unload(ModuleName)
    end.

-doc """
BT-4917: `validate_run_entry/3` accepts exactly an ASCII identifier with an
optional trailing `:`. `run_entry_selector_corpus.json` pins it against Rust
`is_valid_selector` (see `source_analysis::tests::run_entry_selector_matches_shared_corpus`).
""".
run_entry_selector_matches_shared_corpus_test() ->
    Path = filename:join([
        code:lib_dir(beamtalk_workspace),
        "test",
        "fixtures",
        "run_entry_selector_corpus.json"
    ]),
    {ok, Raw} = file:read_file(Path),
    Cases = json:decode(Raw),
    ?assert(length(Cases) > 0),
    lists:foreach(
        fun(#{<<"selector">> := Sel, <<"run_entry">> := Expected, <<"why">> := Why}) ->
            Actual =
                case beamtalk_repl_eval:validate_run_entry(<<"Main">>, Sel, []) of
                    {ok, _} -> true;
                    {error, #beamtalk_error{kind = invalid_argument}} -> false
                end,
            ?assertEqual({Sel, Why, Expected}, {Sel, Why, Actual})
        end,
        Cases
    ).

%%====================================================================
%% Type alias definition tests (ADR 0108 Phase 8)
%%====================================================================

-doc "handle_type_alias_definition/3 registers the alias and echoes its name.".
handle_type_alias_definition_success_test() ->
    State = beamtalk_repl_state:new(),
    AliasInfo = #{
        alias_name => <<"Direction">>,
        expansion => <<"#north | #south | #east | #west">>,
        doc_comment => undefined
    },
    Result = beamtalk_repl_eval:handle_type_alias_definition(AliasInfo, [], State),
    ?assertMatch({ok, <<"Direction">>, <<>>, [], _}, Result),
    {ok, _, _, _, NewState} = Result,
    ?assertEqual(
        #{
            expansion => <<"#north | #south | #east | #west">>,
            doc_comment => undefined,
            declared_in => <<"REPL">>,
            params => [],
            recursive => false
        },
        maps:get(<<"Direction">>, beamtalk_repl_state:get_alias_table(NewState))
    ).

-doc "handle_type_alias_definition/3 keeps a parametric alias's parameters (ADR 0164).".
handle_type_alias_definition_keeps_params_test() ->
    State = beamtalk_repl_state:new(),
    AliasInfo = #{
        alias_name => <<"Table">>,
        params => [<<"K">>, <<"V">>],
        expansion => <<"Dictionary(K, V)">>,
        doc_comment => undefined
    },
    {ok, <<"Table">>, _, _, NewState} =
        beamtalk_repl_eval:handle_type_alias_definition(AliasInfo, [], State),
    ?assertMatch(
        #{params := [<<"K">>, <<"V">>]},
        maps:get(<<"Table">>, beamtalk_repl_state:get_alias_table(NewState))
    ).

-doc "handle_type_alias_definition/3 keeps the compiler's recursion flag, so `:help` marks it (BT-6625).".
handle_type_alias_definition_keeps_recursive_flag_test() ->
    State = beamtalk_repl_state:new(),
    Info = fun(Name, Recursive) ->
        #{
            alias_name => Name,
            expansion => <<"Integer | Array(", Name/binary, ")">>,
            doc_comment => undefined,
            recursive => Recursive
        }
    end,
    {ok, _, _, _, S1} =
        beamtalk_repl_eval:handle_type_alias_definition(Info(<<"Tree">>, true), [], State),
    {ok, _, _, _, S2} =
        beamtalk_repl_eval:handle_type_alias_definition(Info(<<"Plain">>, false), [], S1),
    Table = beamtalk_repl_state:get_alias_table(S2),
    ?assertMatch(#{recursive := true}, maps:get(<<"Tree">>, Table)),
    ?assertMatch(#{recursive := false}, maps:get(<<"Plain">>, Table)),
    ?assertMatch(
        {match, _},
        re:run(
            beamtalk_repl_eval:format_alias_help(<<"Tree">>, maps:get(<<"Tree">>, Table)),
            "Recursive: yes"
        )
    ).

-doc "handle_type_alias_definition/3 overwrites an existing entry on redefinition.".
handle_type_alias_definition_redefine_overwrites_test() ->
    State0 = beamtalk_repl_state:new(),
    First = #{
        alias_name => <<"Direction">>,
        expansion => <<"#north | #south">>,
        doc_comment => undefined
    },
    {ok, _, _, _, State1} = beamtalk_repl_eval:handle_type_alias_definition(First, [], State0),
    Second = #{
        alias_name => <<"Direction">>,
        expansion => <<"#north | #south | #east | #west">>,
        doc_comment => undefined
    },
    {ok, _, _, _, State2} = beamtalk_repl_eval:handle_type_alias_definition(Second, [], State1),
    ?assertEqual(
        #{
            expansion => <<"#north | #south | #east | #west">>,
            doc_comment => undefined,
            declared_in => <<"REPL">>,
            params => [],
            recursive => false
        },
        maps:get(<<"Direction">>, beamtalk_repl_state:get_alias_table(State2))
    ).

-doc "format_alias_help/2 omits the comment block when there is no doc comment.".
format_alias_help_without_doc_comment_test() ->
    Entry = #{
        expansion => <<"#north | #south | #east | #west">>,
        doc_comment => undefined,
        declared_in => <<"REPL">>
    },
    Result = beamtalk_repl_eval:format_alias_help(<<"Direction">>, Entry),
    ?assertEqual(
        <<"type Direction = #north | #south | #east | #west\n\nDeclared in: REPL">>,
        Result
    ).

-doc "A session alias is answered from the session table, without a project scan (BT-6589).".
help_for_alias_prefers_session_table_test() ->
    State = beamtalk_repl_state:put_alias(
        <<"Shadowed">>,
        #{
            params => [],
            expansion => <<"Integer">>,
            doc_comment => undefined,
            declared_in => <<"REPL">>
        },
        beamtalk_repl_state:new()
    ),
    ?assertEqual(
        {ok, <<"type Shadowed = Integer\n\nDeclared in: REPL">>},
        beamtalk_repl_eval:maybe_help_for_alias("Beamtalk help: Shadowed", State)
    ).

-doc "format_alias_help/2 marks a recursive alias above `Declared in:` (ADR 0164).".
format_alias_help_marks_recursive_alias_test() ->
    Entry = #{
        params => [],
        recursive => true,
        expansion => <<"Integer | List(Tree)">>,
        doc_comment => undefined,
        declared_in => <<"src/tree.bt">>
    },
    ?assertEqual(
        <<"type Tree = Integer | List(Tree)\n\nRecursive: yes\n\nDeclared in: src/tree.bt">>,
        beamtalk_repl_eval:format_alias_help(<<"Tree">>, Entry)
    ),
    ?assertEqual(
        <<"type Tree = Integer\n\nDeclared in: src/tree.bt">>,
        beamtalk_repl_eval:format_alias_help(
            <<"Tree">>, Entry#{recursive := false, expansion := <<"Integer">>}
        )
    ).

-doc "format_alias_help/2 renders the indented doc comment block when present.".
format_alias_help_with_doc_comment_test() ->
    Entry = #{
        expansion => <<"#temporary | #transient | #permanent">>,
        doc_comment => <<"How a supervised child restarts after exit.">>,
        declared_in => <<"REPL">>
    },
    Result = beamtalk_repl_eval:format_alias_help(<<"RestartStrategy">>, Entry),
    ?assertEqual(
        <<
            "type RestartStrategy = #temporary | #transient | #permanent\n\n"
            "  How a supervised child restarts after exit.\n\n"
            "Declared in: REPL"
        >>,
        Result
    ).

-doc "format_alias_help/2 renders the stdlib provenance line.".
format_alias_help_stdlib_declared_in_test() ->
    Entry = #{
        expansion => <<"#oneForOne | #oneForAll | #restForOne">>,
        doc_comment => undefined,
        declared_in => <<"stdlib">>
    },
    Result = beamtalk_repl_eval:format_alias_help(<<"SupervisionStrategy">>, Entry),
    ?assertEqual(
        <<"type SupervisionStrategy = #oneForOne | #oneForAll | #restForOne\n\nDeclared in: stdlib">>,
        Result
    ).

-doc "format_alias_help/2 shows a parametric alias's declaration with its parameters (ADR 0164).".
format_alias_help_parametric_alias_test() ->
    Entry = #{
        params => [<<"K">>, <<"V">>],
        expansion => <<"Dictionary(K, V)">>,
        doc_comment => undefined,
        declared_in => <<"REPL">>
    },
    Result = beamtalk_repl_eval:format_alias_help(<<"Table">>, Entry),
    ?assertEqual(<<"type Table(K, V) = Dictionary(K, V)\n\nDeclared in: REPL">>, Result).

-doc "maybe_help_for_alias/2 answers a bare `Beamtalk help: <Alias>` for a known alias.".
maybe_help_for_alias_found_test() ->
    State0 = beamtalk_repl_state:new(),
    Entry = #{
        expansion => <<"#north | #south">>, doc_comment => undefined, declared_in => <<"REPL">>
    },
    State = beamtalk_repl_state:put_alias(<<"Direction">>, Entry, State0),
    Result = beamtalk_repl_eval:maybe_help_for_alias("Beamtalk help: Direction", State),
    ?assertEqual(
        {ok, <<"type Direction = #north | #south\n\nDeclared in: REPL">>}, Result
    ).

-doc """
BT-6184: the REPL's `:help` sends `Transcript show: (Beamtalk help: X). nil`;
that exact shape answers as Transcript output (value `nil`), and do_eval/2 turns
it into one.
""".
maybe_help_for_alias_transcript_wrapped_test() ->
    State0 = beamtalk_repl_state:new(),
    Entry = #{
        expansion => <<"#north | #south">>, doc_comment => undefined, declared_in => <<"REPL">>
    },
    State = beamtalk_repl_state:put_alias(<<"Direction">>, Entry, State0),
    Wrapped = "Transcript show: (Beamtalk help: Direction). nil",
    Text = <<"type Direction = #north | #south\n\nDeclared in: REPL">>,
    ?assertEqual({transcript, Text}, beamtalk_repl_eval:maybe_help_for_alias(Wrapped, State)),
    ?assertMatch(
        {ok, nil, Text, [], _}, beamtalk_repl_eval:do_eval(Wrapped, State)
    ),
    %% A half-wrapped or non-alias wrapped form still falls through.
    ?assertEqual(
        not_found,
        beamtalk_repl_eval:maybe_help_for_alias(
            "Transcript show: (Beamtalk help: Direction)", State
        )
    ),
    ?assertEqual(
        not_found,
        beamtalk_repl_eval:maybe_help_for_alias(
            "Transcript show: (Beamtalk help: Integer). nil", State
        )
    ).

-doc "maybe_help_for_alias/2 falls through for a name that is not a session alias.".
maybe_help_for_alias_not_an_alias_test() ->
    State = beamtalk_repl_state:new(),
    ?assertEqual(
        not_found, beamtalk_repl_eval:maybe_help_for_alias("Beamtalk help: Integer", State)
    ).

-doc """
maybe_help_for_alias/2 does not intercept the `selector:`/`class` forms
`:help` also builds, even when the receiver names a known alias (aliases
have no methods to introspect — falls through to the ordinary eval path,
which will report the usual does-not-understand/not-found error).
""".
maybe_help_for_alias_ignores_selector_and_class_forms_test() ->
    State0 = beamtalk_repl_state:new(),
    Entry = #{
        expansion => <<"#north | #south">>, doc_comment => undefined, declared_in => <<"REPL">>
    },
    State = beamtalk_repl_state:put_alias(<<"Direction">>, Entry, State0),
    ?assertEqual(
        not_found,
        beamtalk_repl_eval:maybe_help_for_alias("Beamtalk help: Direction selector: #foo", State)
    ),
    ?assertEqual(
        not_found,
        beamtalk_repl_eval:maybe_help_for_alias("Beamtalk help: Direction class", State)
    ).

%%====================================================================
%% Success-path tests (require the beamtalk_compiler + beamtalk_runtime apps)
%%
%% The tests above exercise pure helpers and the compile-error path that
%% occurs when no compiler is running. These tests start the compiler port
%% and the runtime so do_eval/do_eval_trace/do_show_codegen and the
%% class/protocol/method definition handlers reach their success branches:
%% compile -> load_binary -> eval_loaded_module -> execute_and_process.
%%====================================================================

eval_setup() ->
    beamtalk_test_boot:compiler(),
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    %% Allow the runtime to register its bootstrap classes before compiling.
    ok = beamtalk_test_wait:class('Object'),
    %% A live beamtalk_workspace_meta is needed by reload_file/1,
    %% precheck_method/4, remove_method/3,4 (non-stdlib), and a standalone
    %% method definition reached through do_eval/2 — all recompile from the
    %% class source workspace_meta records, same fixture pattern as
    %% handle_method_definition_with_source_compile_fail_test/0 above.
    %% `mode => run` avoids the disk-persistence side effect
    %% beamtalk_repl_loader_precheck_tests.erl's fixture also steers clear of.
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => <<"eval_success_ws">>,
        project_path => undefined,
        created_at => erlang:system_time(second),
        mode => run
    }),
    %% precheck_method/4's signature-diff baseline (previous/3) needs a live
    %% store — without it every diff exits `noproc`.
    beamtalk_test_boot:ensure_server(beamtalk_workspace_signature_store),
    ok.

eval_teardown(_) ->
    %% Stop the compiler app so this module's no-compiler / noproc error-path
    %% tests (and later test modules in the shared EUnit node) see the baseline
    %% "compiler not running" state this fixture started from.
    _ = application:stop(beamtalk_compiler),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_signature_store),
    ok.

%% Seed workspace_meta with `ClassSource` under `ClassNameBin` so a
%% recompile-from-recorded-source path (reload_method_definition,
%% precheck_method, remove_method) has real source to work from — mirrors
%% what `Workspace load:` does for a file-backed class.
seed_class_source(ClassNameBin, ClassSource) ->
    ok = beamtalk_workspace_meta:set_class_source(ClassNameBin, ClassSource).

eval_success_test_() ->
    {setup, fun eval_setup/0, fun eval_teardown/1, [
        {"do_eval arithmetic returns value", fun do_eval_arithmetic_value/0},
        {"do_eval captures empty output", fun do_eval_output_is_binary/0},
        {"do_eval assignment binds variable", fun do_eval_assignment_binds/0},
        {"do_eval reads existing binding", fun do_eval_reads_binding/0},
        {"do_eval multi-statement returns last", fun do_eval_multi_statement/0},
        {"do_eval multi-statement newline-separated bindings (BT-3368)",
            fun do_eval_multi_statement_newline_separated_bindings/0},
        {"do_eval multi-statement newline-separated bindings, three vars (BT-3368)",
            fun do_eval_multi_statement_newline_separated_bindings_three/0},
        {"do_eval: a comment holding a bracket does not hide the second statement (BT-4911)",
            fun do_eval_assignment_comment_bracket_second_statement/0},
        {"do_eval: a single typed or commented assignment still binds (BT-4911)",
            fun do_eval_single_assignment_shapes_bind/0},
        {"do_eval: non-assignments leave bindings alone (BT-4911)",
            fun do_eval_non_assignment_binds_nothing/0},
        {"do_eval runtime error wraps in _error", fun do_eval_runtime_error/0},
        {"do_eval inline class definition", fun do_eval_class_definition/0},
        {"do_eval protocol definition", fun do_eval_protocol_definition/0},
        {"do_eval class over earlier-turn alias is a collision error",
            fun do_eval_class_definition_over_earlier_turn_alias_is_a_collision_error/0},
        {"do_eval/3 with undefined subscriber", fun do_eval_with_undefined_subscriber/0},
        {"do_show_codegen returns core erlang", fun do_show_codegen_success/0},
        {"do_show_codegen invalid returns error", fun do_show_codegen_error/0},
        {"do_eval_trace single statement", fun do_eval_trace_single/0},
        {"do_eval_trace multi statement", fun do_eval_trace_multi/0},
        {"do_eval_trace assignment rebuilds binding", fun do_eval_trace_assignment/0},
        {"do_eval_trace: only assigning steps rebind (BT-4911)", fun do_eval_trace_mixed_steps/0},
        {"do_eval_trace runtime error wraps", fun do_eval_trace_runtime_error/0},
        %% BT-5790: traced eval shares plain eval's path.
        {"trace parity: each step is the plain value of the source so far",
            fun trace_parity_steps_match_plain_prefixes/0},
        {"trace parity: a Character step is tagged like a plain result",
            fun trace_parity_character_step_tagged/0},
        {"trace parity: step prefixes survive non-ASCII text and comments",
            fun trace_parity_utf8_and_comment_prefixes/0},
        {"trace parity: definitions answer one step with the plain value",
            fun trace_parity_definitions/0},
        {"trace parity: :help <Alias> answers one step", fun trace_parity_help_for_alias/0},
        {"trace parity: assignments announce BindingChanged like plain eval",
            %% Each case with no events waits out collect_binding_events/0.
            {timeout, 30, fun trace_parity_binding_changed/0}},
        {"Character tagging makes no per-value type query (BT-5834)",
            fun tagging_makes_no_type_queries/0},
        {"a taken ^ announces only the assignments that ran (BT-5852)",
            {timeout, 30, fun early_return_announces_only_ran_assignments/0}},
        {"a taken ^ awaits no future a skipped statement would bind (BT-5852)",
            {timeout, 30, fun early_return_does_not_await_skipped_futures/0}},
        {"a non-local ^ result is not tagged by the last statement (BT-5851)",
            fun early_return_result_not_tagged/0},
        {"trailing expressions after a class definition are tagged and announced",
            fun class_definition_trailing_statements_settled/0},
        {"compile_method on unrecorded class returns error", fun compile_method_unrecorded/0},
        {"compile_method: bare body, full and commented definitions install (BT-4911)",
            fun compile_method_bare_and_full_definitions/0},
        {"compile_method: a bare body against a protocol gets its header (BT-4911)",
            fun compile_method_protocol_bare_body/0},
        {"compile_method invalid body returns error", fun compile_method_invalid_body/0},
        {"compile_method non-method expression rejected", fun compile_method_not_a_method/0},
        {"do_show_codegen with binding known var", fun do_show_codegen_with_binding/0},
        {"reload_class_file/1 missing file", fun reload_class_file_arity1/0},
        {"handle_load/3 missing file delegates", fun handle_load3_missing/0},
        {"handle_load_source/3 invalid delegates", fun handle_load_source3_invalid/0},
        {"new_class/2 invalid delegates", fun new_class_invalid/0},
        %% `:help <Alias>` short-circuit reached through do_eval/2.
        {"do_eval routes :help through the session alias table", fun do_eval_help_for_alias/0},
        %% Standalone `Class >> selector => body` method definition.
        {"do_eval standalone method definition reloads the target class",
            fun do_eval_standalone_method_definition/0},
        %% do_dispatch/5 (connected-mode entry dispatch).
        {"do_dispatch unary success sends to the class object", fun do_dispatch_unary_success/0},
        {"do_dispatch keyword success passes argv", fun do_dispatch_keyword_success/0},
        {"do_dispatch surfaces Program exit: as script_exit", fun do_dispatch_script_exit/0},
        {"do_dispatch wraps a runtime exception", fun do_dispatch_runtime_exception/0},
        {"do_dispatch: class atom exists but names no loaded class",
            fun do_dispatch_class_not_loaded/0},
        {"do_dispatch: unknown selector is a does_not_understand error",
            fun do_dispatch_unknown_selector/0},
        %% eval_with_self/2 (ADR 0095 Inspector `evaluate:`).
        {"eval_with_self rejects a class definition",
            fun eval_with_self_rejects_class_definition/0},
        {"eval_with_self rejects a method definition",
            fun eval_with_self_rejects_method_definition/0},
        {"eval_with_self rejects a protocol definition",
            fun eval_with_self_rejects_protocol_definition/0},
        {"eval_with_self rejects a type alias definition",
            fun eval_with_self_rejects_type_alias_definition/0},
        {"eval_with_self evaluates an expression with self bound", fun eval_with_self_success/0},
        {"eval_with_self wraps a compile error", fun eval_with_self_compile_error/0},
        {"eval_with_self wraps a runtime exception", fun eval_with_self_runtime_exception/0},
        {"eval_with_self re-raises a $bt_nlr throw", fun eval_with_self_reraises_nlr/0},
        {"eval_with_self re-raises a 4-tuple (actor) $bt_nlr throw",
            fun eval_with_self_reraises_actor_nlr/0},
        {"a stale $bt_nlr re-raised by eval_with_self surfaces as a structured error",
            fun eval_with_self_stale_nlr_is_structured_error_at_boundary/0},
        %% precheck_method/4 (ADR 0105 Phase 3 precheck).
        {"precheck_method refuses a stdlib class", fun precheck_method_stdlib_refused/0},
        {"precheck_method delegates for a non-stdlib class", fun precheck_method_delegates/0},
        %% remove_method/3,4 stdlib-policy branches.
        {"remove_method/3 refuses a stdlib class", fun remove_method3_stdlib_refused/0},
        {"remove_method/4 allow_stdlib reaches the loader", fun remove_method4_allow_stdlib/0},
        {"remove_method/4 refuse_stdlib with a non-stdlib class reaches the loader",
            fun remove_method4_refuse_stdlib_non_stdlib/0},
        %% remove_class/1 both branches.
        {"remove_class/1 removes a live user class", fun remove_class_success/0},
        {"remove_class/1 unknown name is a structured error", fun remove_class_unknown/0},
        %% Thin forwarding wrappers over beamtalk_repl_loader.
        {"move_class/2 delegates to the loader", fun move_class_delegates/0},
        {"revert_remove_class/2 delegates to the loader", fun revert_remove_class_delegates/0},
        {"rewrite_sites/2 delegates to the loader", fun rewrite_sites_delegates/0},
        {"validate_sites/2 delegates to the loader", fun validate_sites_delegates/0},
        {"emit_remove_change_entry/5 delegates to the loader",
            fun emit_remove_change_entry_delegates/0},
        %% reload_file/1 (disk-revert reload).
        {"reload_file/1 reloads a class and repopulates its source cache",
            fun reload_file_success/0}
    ]}.

state0() ->
    beamtalk_repl_state:new().

do_eval_arithmetic_value() ->
    {ok, Value, Output, Warnings, _State} = beamtalk_repl_eval:do_eval("1 + 1", state0()),
    ?assertEqual(2, Value),
    ?assertEqual(<<>>, Output),
    ?assertEqual([], Warnings).

do_eval_output_is_binary() ->
    %% A non-printing expression yields an empty captured output binary.
    {ok, _Value, Output, _Warnings, _State} = beamtalk_repl_eval:do_eval("3 * 7", state0()),
    ?assertEqual(<<>>, Output).

do_eval_assignment_binds() ->
    {ok, Value, _Output, _Warnings, State} =
        beamtalk_repl_eval:do_eval("answer := 40 + 2", state0()),
    ?assertEqual(42, Value),
    Bindings = beamtalk_repl_state:get_bindings(State),
    ?assertEqual(42, maps:get(answer, Bindings)).

do_eval_reads_binding() ->
    %% A previously-bound variable is visible to a subsequent eval.
    S0 = beamtalk_repl_state:set_bindings(#{base => 100}, state0()),
    {ok, Value, _Output, _Warnings, _State} = beamtalk_repl_eval:do_eval("base + 1", S0),
    ?assertEqual(101, Value).

do_eval_multi_statement() ->
    %% Multiple statements separated by `.` — result is the final expression.
    {ok, Value, _Output, _Warnings, _State} =
        beamtalk_repl_eval:do_eval("1 + 1. 2 + 2. 10 * 5", state0()),
    ?assertEqual(50, Value).

%% A multi-statement `eval` call (statements on separate lines, no
%% `.` separators) binds every variable to its OWN value — the first
%% variable must not be silently overwritten with the call's final value.
do_eval_multi_statement_newline_separated_bindings() ->
    {ok, Value, _Output, _Warnings, State} =
        beamtalk_repl_eval:do_eval("alpha := 111\nbeta := 222", state0()),
    ?assertEqual(222, Value),
    Bindings = beamtalk_repl_state:get_bindings(State),
    ?assertEqual(111, maps:get(alpha, Bindings)),
    ?assertEqual(222, maps:get(beta, Bindings)),
    %% A later, separate eval call sees the correctly-bound first variable.
    {ok, AlphaValue, _Output2, _Warnings2, _State2} =
        beamtalk_repl_eval:do_eval("alpha", State),
    ?assertEqual(111, AlphaValue).

do_eval_multi_statement_newline_separated_bindings_three() ->
    {ok, _Value, _Output, _Warnings, State} =
        beamtalk_repl_eval:do_eval("a1 := 1\na2 := 2\na3 := 3", state0()),
    Bindings = beamtalk_repl_state:get_bindings(State),
    ?assertEqual(1, maps:get(a1, Bindings)),
    ?assertEqual(2, maps:get(a2, Bindings)),
    ?assertEqual(3, maps:get(a3, Bindings)).

do_eval_assignment_comment_bracket_second_statement() ->
    %% The `(' in the comment must not mask the real second statement: `alpha'
    %% keeps its own value instead of being rebound to `beta''s.
    {ok, 2, _, _, State} =
        beamtalk_repl_eval:do_eval("alpha := 1 // (see below\nbeta := 2", state0()),
    Bindings = beamtalk_repl_state:get_bindings(State),
    ?assertEqual(1, maps:get(alpha, Bindings)),
    ?assertEqual(2, maps:get(beta, Bindings)).

do_eval_single_assignment_shapes_bind() ->
    {ok, 5, _, _, S1} = beamtalk_repl_eval:do_eval("n :: Integer := 5", state0()),
    ?assertEqual(5, maps:get(n, beamtalk_repl_state:get_bindings(S1))),
    {ok, 1, _, _, S2} = beamtalk_repl_eval:do_eval("m := 1 // trailing note", state0()),
    ?assertEqual(1, maps:get(m, beamtalk_repl_state:get_bindings(S2))),
    {ok, 3, _, _, S3} = beamtalk_repl_eval:do_eval("k := [:a | a + 1. a + 2] value: 1", state0()),
    ?assertEqual(3, maps:get(k, beamtalk_repl_state:get_bindings(S3))).

do_eval_non_assignment_binds_nothing() ->
    {ok, 3, _, _, State} = beamtalk_repl_eval:do_eval("1 + 2", state0()),
    ?assertEqual(#{}, beamtalk_repl_state:get_bindings(State)).

do_eval_runtime_error() ->
    %% Sending an unknown message raises a does_not_understand; do_eval catches
    %% it, wraps it, and stores it under '_error' in the returned bindings.
    {error, _Reason, _Output, _Warnings, State} =
        beamtalk_repl_eval:do_eval("1 frobnicate: 2", state0()),
    Bindings = beamtalk_repl_state:get_bindings(State),
    ?assert(maps:is_key('_error', Bindings)).

do_eval_class_definition() ->
    %% An inline class definition loads the class module and returns its name.
    Source = "Actor subclass: EvalSuccessCls\n  value => 5",
    {ok, ClassName, Output, _Warnings, _State} = beamtalk_repl_eval:do_eval(Source, state0()),
    ?assertEqual(<<"EvalSuccessCls">>, ClassName),
    ?assertEqual(<<>>, Output).

do_eval_protocol_definition() ->
    Source = "Protocol define: EvalSuccessProto",
    {ok, Display, _Output, _Warnings, _State} = beamtalk_repl_eval:do_eval(Source, state0()),
    ?assert(is_binary(Display)),
    ?assert(binary:match(Display, <<"EvalSuccessProto">>) =/= nomatch).

%% ADR 0108 Semantics: the concrete repro, exercised through the real
%% `do_eval/2` REPL path end to end — turn 1 declares `type
%% EvalCollisionPoint = Integer` (a session-local alias, via the SAME
%% `type_alias_definition` handling `do_eval_type_alias_definition`
%% exercises); turn 2 (threading turn 1's resulting `State`, exactly how a
%% real multi-turn session chains) sends `Object subclass:
%% EvalCollisionPoint` — `compile`/`compile_method` must thread
%% `known_type_aliases` (not just `compile_expression`), so
%% `AliasRegistry::add_pre_loaded`'s collision check runs and the class
%% define fails with a namespace-collision error instead of silently
%% shadowing the alias.
do_eval_class_definition_over_earlier_turn_alias_is_a_collision_error() ->
    AliasSource = "type EvalCollisionPoint = Integer",
    {ok, <<"EvalCollisionPoint">>, _Output0, _Warnings0, State1} =
        beamtalk_repl_eval:do_eval(AliasSource, state0()),

    ClassSource = "Object subclass: EvalCollisionPoint\n  hello => 42",
    Result = beamtalk_repl_eval:do_eval(ClassSource, State1),
    ?assertMatch({error, #beamtalk_error{}, _, _, _}, Result),
    {error, #beamtalk_error{message = Msg}, _, _, _} = Result,
    ?assert(
        binary:match(element(2, Msg), <<"EvalCollisionPoint">>) =/= nomatch,
        io_lib:format("expected the collision message to name the alias, got: ~p", [Msg])
    ),
    ?assert(
        binary:match(element(2, Msg), <<"namespace">>) =/= nomatch orelse
            binary:match(element(2, Msg), <<"collides">>) =/= nomatch,
        io_lib:format("expected a namespace-collision message, got: ~p", [Msg])
    ).

do_eval_with_undefined_subscriber() ->
    %% do_eval/3 with an explicit undefined subscriber exercises the streaming arg.
    {ok, Value, _Output, _Warnings, _State} =
        beamtalk_repl_eval:do_eval("6 * 7", state0(), undefined),
    ?assertEqual(42, Value).

do_show_codegen_success() ->
    {ok, CoreErlang, Warnings, _State} = beamtalk_repl_eval:do_show_codegen("1 + 2", state0()),
    ?assert(binary:match(CoreErlang, <<"'erlang':'+'">>) =/= nomatch),
    ?assertEqual([], Warnings).

do_show_codegen_error() ->
    {error, _Reason, Warnings, _State} = beamtalk_repl_eval:do_show_codegen("+++", state0()),
    ?assertEqual([], Warnings).

do_eval_trace_single() ->
    {ok, Steps, Output, _Warnings, _State} = beamtalk_repl_eval:do_eval_trace("21 * 2", state0()),
    ?assertMatch([{_Src, 42}], Steps),
    ?assertEqual(<<>>, Output).

do_eval_trace_multi() ->
    {ok, Steps, _Output, _Warnings, _State} =
        beamtalk_repl_eval:do_eval_trace("1 + 1. 2 + 3", state0()),
    %% One step per top-level statement.
    ?assertEqual(2, length(Steps)),
    [{_, FirstVal}, {_, SecondVal}] = Steps,
    ?assertEqual(2, FirstVal),
    ?assertEqual(5, SecondVal).

do_eval_trace_assignment() ->
    {ok, _Steps, _Output, _Warnings, State} =
        beamtalk_repl_eval:do_eval_trace("total := 30 + 12", state0()),
    Bindings = beamtalk_repl_state:get_bindings(State),
    ?assertEqual(42, maps:get(total, Bindings)).

do_eval_trace_mixed_steps() ->
    {ok, Steps, _, _, State} =
        beamtalk_repl_eval:do_eval_trace("a := 1. a + 1. b := 2", state0()),
    ?assertMatch([{_, 1}, {_, 2}, {_, 2}], Steps),
    Bindings = beamtalk_repl_state:get_bindings(State),
    ?assertEqual(1, maps:get(a, Bindings)),
    ?assertEqual(2, maps:get(b, Bindings)).

do_eval_trace_runtime_error() ->
    %% A runtime error (does_not_understand) during trace execution is caught,
    %% wrapped, and stored under '_error', returning a structured error tuple.
    {error, _Reason, Output, _Warnings, State} =
        beamtalk_repl_eval:do_eval_trace("1 frobnicate: 2", state0()),
    ?assert(is_binary(Output)),
    Bindings = beamtalk_repl_state:get_bindings(State),
    ?assert(maps:is_key('_error', Bindings)).

%%--------------------------------------------------------------------
%% BT-5790: traced eval vs plain eval over the same inputs.
%%--------------------------------------------------------------------

%% Each input is a list of statements. A traced eval of them all answers, for
%% each statement, what a plain eval of the statements up to it answers, and
%% leaves the same bindings as a plain eval of them all.
trace_parity_steps_match_plain_prefixes() ->
    Inputs = [
        ["21 * 2"],
        ["$A"],
        ["c := $A", "c"],
        ["a := 1", "a + 1", "b := 2"],
        ["s := \"hi\"", "s size", "s"],
        ["x := $A", "x", "x := 1", "x"],
        %% BT-5851: from a statement holding a `^` (here not taken) on, no value
        %% is tagged, in either mode.
        ["c := $C", "false ifTrue: [^ 1]", "c"],
        ["#(1, 2, 3) inject: 0 into: [:acc :x | acc + x]"]
    ],
    lists:foreach(
        fun(Statements) ->
            Source = lists:join(". ", Statements),
            {ok, Steps, _, _, TraceState} =
                beamtalk_repl_eval:do_eval_trace(lists:flatten(Source), state0()),
            Plain = [
                plain_value(lists:flatten(lists:join(". ", lists:sublist(Statements, N))))
             || N <- lists:seq(1, length(Statements))
            ],
            ?assertEqual({Statements, Plain}, {Statements, [V || {_, V} <- Steps]}),
            {ok, _, _, _, PlainState} =
                beamtalk_repl_eval:do_eval(lists:flatten(Source), state0()),
            ?assertEqual(
                beamtalk_repl_state:get_bindings(PlainState),
                beamtalk_repl_state:get_bindings(TraceState)
            )
        end,
        Inputs
    ).

plain_value(Source) ->
    {ok, Value, _, _, _} = beamtalk_repl_eval:do_eval(Source, state0()),
    Value.

%% Parity alone would pass if neither path tagged: pin that both do.
trace_parity_character_step_tagged() ->
    ?assertEqual({beamtalk_character, $A}, plain_value("$A")),
    {ok, Steps, _, _, State} = beamtalk_repl_eval:do_eval_trace("c := $B. c. 1", state0()),
    ?assertMatch(
        [{_, {beamtalk_character, $B}}, {_, {beamtalk_character, $B}}, {_, 1}], Steps
    ),
    %% Bindings keep the raw codepoint, as for plain eval.
    ?assertEqual($B, maps:get(c, beamtalk_repl_state:get_bindings(State))).

%% A step's "source so far" is cut at the compiler's byte offset, so non-ASCII
%% text before it and a comment holding its text cannot move the cut. The code
%% arrives as UTF-8 bytes, as `beamtalk_repl_ops_eval` passes it.
trace_parity_utf8_and_comment_prefixes() ->
    Code = binary_to_list(<<"c := $A. s := \"café\". n := 66. // c\nc"/utf8>>),
    {ok, Steps, _, _, _} = beamtalk_repl_eval:do_eval_trace(Code, state0()),
    ?assertMatch(
        [
            {<<"c := $A">>, {beamtalk_character, $A}},
            {<<"s := \"café\""/utf8>>, _},
            {<<"n := 66">>, 66},
            {<<"c">>, {beamtalk_character, $A}}
        ],
        Steps
    ),
    {_, Last} = lists:last(Steps),
    ?assertEqual(plain_value(Code), Last).

%% A definition a plain eval accepts, a traced eval accepts too: one step whose
%% source is the whole definition and whose value is the plain eval's.
trace_parity_definitions() ->
    ClassSource = "Value subclass: TraceParityCls\n  value => 5",
    {ok, ClassName, _, _, State1} = beamtalk_repl_eval:do_eval(ClassSource, state0()),
    seed_class_source(<<"TraceParityCls">>, ClassSource),
    Definitions = [
        ClassSource,
        "TraceParityCls >> value2 => 6",
        "Protocol define: TraceParityProto",
        "type TraceParityAlias = Integer"
    ],
    lists:foreach(
        fun(Source) ->
            {ok, PlainValue, _, _, _} = beamtalk_repl_eval:do_eval(Source, State1),
            Traced = beamtalk_repl_eval:do_eval_trace(Source, State1),
            SourceBin = list_to_binary(Source),
            ?assertMatch({ok, [{SourceBin, PlainValue}], _, _, _}, Traced)
        end,
        Definitions
    ),
    ?assertEqual(<<"TraceParityCls">>, ClassName),
    %% The traced class definition really defined the class.
    {ok, [{_, 6}], _, _, _} =
        beamtalk_repl_eval:do_eval_trace("TraceParityCls new value2", State1),
    %% A traced type alias is recorded in the session, as for plain eval.
    {ok, _, _, _, AliasState} =
        beamtalk_repl_eval:do_eval_trace("type TraceParityAlias2 = Integer", state0()),
    ?assert(maps:is_key(<<"TraceParityAlias2">>, beamtalk_repl_state:get_alias_table(AliasState))).

trace_parity_help_for_alias() ->
    {ok, _, _, _, State1} = beamtalk_repl_eval:do_eval("type TraceHelpAlias = Integer", state0()),
    Source = "Beamtalk help: TraceHelpAlias",
    {ok, HelpText, _, _, _} = beamtalk_repl_eval:do_eval(Source, State1),
    ?assertMatch(
        {ok, [{<<"Beamtalk help: TraceHelpAlias">>, HelpText}], <<>>, [], _},
        beamtalk_repl_eval:do_eval_trace(Source, State1)
    ).

%% Plain and traced eval of the same source announce the same BindingChanged
%% events: once per assigned variable, in first-assignment order, with its
%% final value (BT-5833: plain multi-statement eval used to announce none).
trace_parity_binding_changed() ->
    ok = beamtalk_announcements:ensure_started(),
    {ok, SubRef} = beamtalk_announcements:subscribe(
        'BindingChanged', self(), binding_events_inert_handler, false
    ),
    Cases = [
        {"tp := 7", [{tp, 7}]},
        {"tq := 1. tq + 1. tr := 2", [{tq, 1}, {tr, 2}]},
        {"ts := 1. ts := ts + 1. tu := ts", [{ts, 2}, {tu, 2}]},
        {"1 + 2", []}
    ],
    try
        lists:foreach(
            fun({Source, Expected}) ->
                {ok, _, _, _, _} = beamtalk_repl_eval:do_eval(Source, state0()),
                ?assertEqual({plain, Source, Expected}, {plain, Source, collect_binding_events()}),
                {ok, _, _, _, _} = beamtalk_repl_eval:do_eval_trace(Source, state0()),
                ?assertEqual({trace, Source, Expected}, {trace, Source, collect_binding_events()})
            end,
            Cases
        )
    after
        beamtalk_announcements:unsubscribe(SubRef)
    end.

%% BT-5834: Character tagging takes each statement's class from the compile
%% itself, so neither a plain nor a traced eval makes a separate
%% `resolve_completion_type` call per value.
tagging_makes_no_type_queries() ->
    {{Steps, Plain}, Calls} = beamtalk_test_trace:calls_during(
        fun() ->
            {ok, TraceSteps, _, _, _} =
                beamtalk_repl_eval:do_eval_trace("1. 2. 3. $D. 5", state0()),
            {TraceSteps, plain_value("$E")}
        end,
        [{beamtalk_compiler, resolve_completion_type, 1}]
    ),
    ?assertMatch([{_, 1}, {_, 2}, {_, 3}, {_, {beamtalk_character, $D}}, {_, 5}], Steps),
    ?assertEqual({beamtalk_character, $E}, Plain),
    ?assertEqual([], Calls).

%% BT-5851: `^` ends the eval with its own value, so the last statement's
%% Character class must not tag it, in plain or traced eval.
early_return_result_not_tagged() ->
    Source = "#(65) do: [:e | ^ e]. $B",
    ?assertEqual(65, plain_value(Source)),
    ?assertMatch(
        {ok, [{_, 65}], _, _, _}, beamtalk_repl_eval:do_eval_trace(Source, state0())
    ),
    %% A traced `^` taken in a later statement answers one step and keeps the
    %% bindings it left: `c` was bound before it, `d` never was.
    {ok, Steps, _, _, State} = beamtalk_repl_eval:do_eval_trace(
        "c := 1. #(65) do: [:e | ^ e]. d := 2", state0()
    ),
    ?assertMatch([{_, 65}], Steps),
    ?assertEqual(1, maps:get(c, beamtalk_repl_state:get_bindings(State))),
    ?assertNot(maps:is_key(d, beamtalk_repl_state:get_bindings(State))),
    %% Without the `^`, the same last statement is still tagged.
    ?assertEqual({beamtalk_character, $B}, plain_value("#(65) do: [:e | e]. $B")).

%% BT-5852: a `^` that ends the eval skips the statements after it, so a
%% variable only they assign is not announced, in plain or traced eval; every
%% assignment that ran is, even to the value the variable already held. A `^`
%% that is not taken (a conditional arm) skips nothing.
early_return_announces_only_ran_assignments() ->
    ok = beamtalk_announcements:ensure_started(),
    {ok, SubRef} = beamtalk_announcements:subscribe(
        'BindingChanged', self(), binding_events_inert_handler, false
    ),
    {ok, _, _, _, Bound} = beamtalk_repl_eval:do_eval("ery := 1. erz := 5", state0()),
    _ = collect_binding_events(),
    Taken = "erx := 1. erz := 5. #(65) do: [:e | ^ e]. ery := 2",
    NotTaken = "erx := 1. 1 > 2 ifTrue: [^ 3]. ery := 2",
    try
        lists:foreach(
            fun({Source, Expected}) ->
                {ok, _, _, _, _} = beamtalk_repl_eval:do_eval(Source, Bound),
                ?assertEqual({plain, Source, Expected}, {plain, Source, collect_binding_events()}),
                {ok, _, _, _, _} = beamtalk_repl_eval:do_eval_trace(Source, Bound),
                ?assertEqual({trace, Source, Expected}, {trace, Source, collect_binding_events()})
            end,
            [
                {Taken, [{erx, 1}, {erz, 5}]},
                {NotTaken, [{erx, 1}, {ery, 2}]},
                %% A `^` unwinding through an `ensure:` still records its statement.
                {"ez := 0. [#(1) do: [:e | ^ e]] ensure: [ez := 3]. ery := 4", [{ez, 3}]}
            ]
        ),
        %% The skipped assignment leaves its variable alone, and the marker the
        %% `^` set never reaches the bindings.
        {ok, _, _, _, After} = beamtalk_repl_eval:do_eval(Taken, Bound),
        _ = collect_binding_events(),
        Bindings = beamtalk_repl_state:get_bindings(After),
        ?assertEqual(1, maps:get(ery, Bindings)),
        ?assertNot(maps:is_key(?BT_REPL_RETURN_TAKEN_KEY, Bindings))
    after
        beamtalk_announcements:unsubscribe(SubRef)
    end.

%% BT-5852: traced eval, like plain eval, leaves alone a variable only a
%% skipped statement assigns, even when it holds a future that would reject.
early_return_does_not_await_skipped_futures() ->
    State0 = state0(),
    Rejecting = {beamtalk_future, spawn(fun() -> ok end)},
    Bound = beamtalk_repl_state:set_bindings(
        maps:put(ery, Rejecting, beamtalk_repl_state:get_bindings(State0)), State0
    ),
    Source = "erx := 1. #(65) do: [:e | ^ e]. ery := 2",
    {ok, _, _, _, Plain} = beamtalk_repl_eval:do_eval(Source, Bound),
    {ok, _, _, _, Traced} = beamtalk_repl_eval:do_eval_trace(Source, Bound),
    lists:foreach(
        fun(After) ->
            Bindings = beamtalk_repl_state:get_bindings(After),
            ?assertEqual(1, maps:get(erx, Bindings)),
            ?assertEqual(Rejecting, maps:get(ery, Bindings))
        end,
        [Plain, Traced]
    ).

%% The trailing statements after an inline class definition are settled like a
%% plain eval's: Character-tagged by their compile-time class and their
%% assignments announced (BT-5833, BT-5834).
class_definition_trailing_statements_settled() ->
    ok = beamtalk_announcements:ensure_started(),
    {ok, SubRef} = beamtalk_announcements:subscribe(
        'BindingChanged', self(), binding_events_inert_handler, false
    ),
    try
        {ok, Value, _, _, _} = beamtalk_repl_eval:do_eval(
            "Value subclass: TrailingSettledCls\n  v => 1\ntc := $C. tc", state0()
        ),
        ?assertEqual({beamtalk_character, $C}, Value),
        ?assertEqual([{tc, $C}], collect_binding_events())
    after
        beamtalk_announcements:unsubscribe(SubRef)
    end.

%% The BindingChanged events delivered so far, oldest first. Delivery is async:
%% wait for the first, then drain what follows it. Subscribers use an inert
%% handler so each event is a direct `Pid ! Msg` from the announcing process
%% (ordered); a fun handler runs in a fresh process per delivery, so order is
%% unspecified (ADR 0093, BT-5995).
collect_binding_events() ->
    receive
        {beamtalk_announcement, _SubRef, 'BindingChanged', _Handler, #{
            name := Name, value := Value
        }} ->
            [{Name, Value} | drain_binding_events()]
    after 2000 -> []
    end.

drain_binding_events() ->
    receive
        {beamtalk_announcement, _SubRef, 'BindingChanged', _Handler, #{
            name := Name, value := Value
        }} ->
            [{Name, Value} | drain_binding_events()]
    after 200 -> []
    end.

compile_method_unrecorded() ->
    %% Compiling a method onto a class whose source is not recorded compiles the
    %% standalone definition (method_definition path) then fails to install
    %% because there is no recorded source — returns {error, _}.
    Result = beamtalk_repl_eval:compile_method(<<"Object">>, <<"doubled">>, <<"self">>, ephemeral),
    ?assertMatch({error, _}, Result).

compile_method_bare_and_full_definitions() ->
    %% `compile:source:' passes a bare body, the IDE a full (possibly
    %% comment-led) definition; the compiler synthesises the header itself.
    ClassSource = "Actor subclass: EvalBareBodyCls\n  v => 1",
    {ok, <<"EvalBareBodyCls">>, _, _, _} = beamtalk_repl_eval:do_eval(ClassSource, state0()),
    seed_class_source(<<"EvalBareBodyCls">>, ClassSource),
    ?assertEqual(
        {ok, <<"EvalBareBodyCls">>},
        beamtalk_repl_eval:compile_method(<<"EvalBareBodyCls">>, <<"v">>, <<"2">>, ephemeral)
    ),
    ?assertEqual(
        {ok, <<"EvalBareBodyCls">>},
        beamtalk_repl_eval:compile_method(
            <<"EvalBareBodyCls">>, <<"v">>, <<"// note\nv => 3">>, ephemeral
        )
    ),
    %% A body that declares another selector is still rejected loudly.
    ?assertMatch(
        {error, _},
        beamtalk_repl_eval:compile_method(
            <<"EvalBareBodyCls">>, <<"v">>, <<"other => 3">>, ephemeral
        )
    ).

compile_method_protocol_bare_body() ->
    %% A protocol provision patch splices the text into the protocol's file, so a
    %% bare body must reach it with its header (the compiler's
    %% `complete_method_source'), and a full definition must pass through.
    ?assertEqual(
        {ok, <<"provide => 1">>},
        beamtalk_compiler:complete_method_source(<<"1">>, <<"provide">>)
    ),
    ?assertEqual(
        {ok, <<"provide => 1">>},
        beamtalk_compiler:complete_method_source(<<"provide => 1">>, <<"provide">>)
    ).

compile_method_invalid_body() ->
    Result = beamtalk_repl_eval:compile_method(
        <<"Object">>, <<"bad">>, <<"+++ garbage">>, ephemeral
    ),
    ?assertMatch({error, _}, Result).

compile_method_not_a_method() ->
    %% A plain expression body for a class that exists but whose source is not a
    %% method definition still routes through compile_expression; a bare unary
    %% body is wrapped as `bad => <body>` and may fail to install. Assert error.
    Result = beamtalk_repl_eval:compile_method(
        <<"Object">>, <<"plainExpr">>, <<"1 + 1">>, ephemeral
    ),
    ?assertMatch({error, _}, Result).

do_show_codegen_with_binding() ->
    %% A non-internal binding key is forwarded as a known var to the codegen
    %% compiler (exercises the KnownVars comprehension in do_show_codegen).
    S = beamtalk_repl_state:set_bindings(#{myvar => 5}, state0()),
    {ok, CoreErlang, _Warnings, _State} = beamtalk_repl_eval:do_show_codegen("myvar + 1", S),
    ?assert(is_binary(CoreErlang)),
    %% The known var name appears in the generated Core Erlang lookup.
    ?assert(binary:match(CoreErlang, <<"myvar">>) =/= nomatch).

reload_class_file_arity1() ->
    %% reload_class_file/1 (no expected class name) delegates to the loader.
    Result = beamtalk_repl_loader_reload:reload_class_file("/nonexistent/reload1.bt"),
    ?assertEqual({error, {file_not_found, "/nonexistent/reload1.bt"}}, Result).

handle_load3_missing() ->
    %% handle_load/3 with prebuilt indexes delegates to beamtalk_repl_loader.
    Result = beamtalk_repl_loader:handle_load("/nonexistent/load3.bt", state0(), #{}),
    ?assertMatch({error, {file_not_found, _}, _}, Result).

handle_load_source3_invalid() ->
    %% handle_load_source/3 delegates to the loader; invalid source fails to compile.
    Result = beamtalk_repl_loader:handle_load_source(<<"+++ not valid">>, "inline-label", state0()),
    ?assertMatch({error, _, _}, Result).

new_class_invalid() ->
    %% new_class/2 delegates to the loader; an invalid target path is rejected.
    Result = beamtalk_repl_loader_newclass:new_class(
        <<"Actor subclass: NewClsInvalid\n  v => 1">>, <<"/nonexistent/dir/x.bt">>
    ),
    ?assertMatch({error, _}, Result).

%%====================================================================
%% do_eval/2 branches not reached by the tests above:
%% the `:help <Alias>` short-circuit, a standalone method definition, and a
%% live actor-registry pid threaded into bindings.
%%====================================================================

do_eval_help_for_alias() ->
    AliasSource = "type EvalHelpAlias = Integer",
    {ok, <<"EvalHelpAlias">>, _, _, State1} =
        beamtalk_repl_eval:do_eval(AliasSource, state0()),
    Result = beamtalk_repl_eval:do_eval("Beamtalk help: EvalHelpAlias", State1),
    ?assertMatch({ok, _HelpText, <<>>, [], _}, Result),
    {ok, HelpText, _, _, _} = Result,
    ?assert(binary:match(HelpText, <<"EvalHelpAlias">>) =/= nomatch).

do_eval_standalone_method_definition() ->
    ClassSource = "Actor subclass: EvalStandaloneMethodCls\n  value => 5",
    {ok, <<"EvalStandaloneMethodCls">>, _, _, State1} =
        beamtalk_repl_eval:do_eval(ClassSource, state0()),
    %% reload_method_definition recompiles from the recorded class source
    %% (mirroring `Workspace load:`) — seed it the same way an on-disk load
    %% would have.
    seed_class_source(<<"EvalStandaloneMethodCls">>, ClassSource),
    MethodSource = "EvalStandaloneMethodCls >> value2 => 6",
    Result = beamtalk_repl_eval:do_eval(MethodSource, State1),
    ?assertMatch({ok, _, <<>>, _, _}, Result).

%%====================================================================
%% do_dispatch/5 (connected-mode `beamtalk run` entry
%% dispatch): success (unary + keyword), Program exit:, a wrapped runtime
%% exception, and resolve_entry/3's remaining error branches.
%%====================================================================

do_dispatch_unary_success() ->
    ClassSource =
        "Object subclass: EvalDispatchCls\n"
        "  class run => 42",
    {ok, <<"EvalDispatchCls">>, _, _, _} = beamtalk_repl_eval:do_eval(ClassSource, state0()),
    Result = beamtalk_repl_eval:do_dispatch(
        <<"EvalDispatchCls">>, <<"run">>, [], undefined, state0()
    ),
    ?assertMatch({ok, 42, _, _, _}, Result).

do_dispatch_keyword_success() ->
    ClassSource =
        "Object subclass: EvalDispatchMainCls\n"
        "  class main: args :: List(String) -> Integer =>\n"
        "    args size",
    {ok, <<"EvalDispatchMainCls">>, _, _, _} =
        beamtalk_repl_eval:do_eval(ClassSource, state0()),
    Result = beamtalk_repl_eval:do_dispatch(
        <<"EvalDispatchMainCls">>, <<"main:">>, [<<"a">>, <<"b">>, <<"c">>], undefined, state0()
    ),
    ?assertMatch({ok, 3, _, _, _}, Result).

do_dispatch_script_exit() ->
    %% A REPL session runs under a workspace supervisor, which records `shared`
    %% capabilities; without them `Program exit:` raises #program_exit (BT-3634).
    Prev = beamtalk_capability:recorded(),
    ok = beamtalk_capability:set(#{
        mode => workspace, include_compiler => true, node_owning => false
    }),
    try
        do_dispatch_script_exit_shared()
    after
        case Prev of
            none -> beamtalk_capability:clear();
            {ok, Caps} -> beamtalk_capability:set(Caps)
        end
    end.

do_dispatch_script_exit_shared() ->
    ClassSource =
        "Object subclass: EvalDispatchExitCls\n"
        "  class run => Program exit: 7",
    {ok, <<"EvalDispatchExitCls">>, _, _, _} =
        beamtalk_repl_eval:do_eval(ClassSource, state0()),
    Result = beamtalk_repl_eval:do_dispatch(
        <<"EvalDispatchExitCls">>, <<"run">>, [], undefined, state0()
    ),
    ?assertMatch({script_exit, 7, _, _, _}, Result).

do_dispatch_runtime_exception() ->
    ClassSource =
        "Object subclass: EvalDispatchBoomCls\n"
        "  class run => 1 zork",
    {ok, <<"EvalDispatchBoomCls">>, _, _, _} =
        beamtalk_repl_eval:do_eval(ClassSource, state0()),
    Result = beamtalk_repl_eval:do_dispatch(
        <<"EvalDispatchBoomCls">>, <<"run">>, [], undefined, state0()
    ),
    ?assertMatch({error, {eval_error, _Class, _ExObj}, _, _, _}, Result).

do_dispatch_class_not_loaded() ->
    %% `ok` already exists as an atom (it is used everywhere in this test
    %% suite) but names no loaded class — resolve_entry/3's whereis_class
    %% `undefined` branch, distinct from an atom that does not exist at all.
    Result = beamtalk_repl_eval:do_dispatch(<<"ok">>, <<"run">>, [], undefined, state0()),
    ?assertMatch({error, #beamtalk_error{kind = class_not_found}, <<>>, [], _}, Result).

do_dispatch_unknown_selector() ->
    ClassSource =
        "Object subclass: EvalDispatchDnuCls\n"
        "  class run => 42",
    {ok, <<"EvalDispatchDnuCls">>, _, _, _} =
        beamtalk_repl_eval:do_eval(ClassSource, state0()),
    Result = beamtalk_repl_eval:do_dispatch(
        <<"EvalDispatchDnuCls">>,
        <<"__bt3337_never_atom_selector__">>,
        [],
        undefined,
        state0()
    ),
    ?assertMatch({error, #beamtalk_error{kind = does_not_understand}, <<>>, [], _}, Result),
    {error, #beamtalk_error{message = Msg}, _, _, _} = Result,
    ?assert(binary:match(element(2, Msg), <<"EvalDispatchDnuCls">>) =/= nomatch).

%%====================================================================
%% eval_with_self/2 (ADR 0095 §1): every
%% definition-shaped rejection, a successful evaluate-in-context, a compile
%% error, and a wrapped runtime exception.
%%====================================================================

eval_with_self_rejects_class_definition() ->
    Result = beamtalk_repl_eval:eval_with_self(42, "Actor subclass: EvalSelfRejCls\n  v => 1"),
    ?assertMatch({error, #beamtalk_error{kind = eval_failed}}, Result).

eval_with_self_rejects_method_definition() ->
    Result = beamtalk_repl_eval:eval_with_self(42, "EvalSelfRejCls >> foo => 1"),
    ?assertMatch({error, #beamtalk_error{kind = eval_failed}}, Result).

eval_with_self_rejects_protocol_definition() ->
    Result = beamtalk_repl_eval:eval_with_self(42, "Protocol define: EvalSelfRejProto"),
    ?assertMatch({error, #beamtalk_error{kind = eval_failed}}, Result).

eval_with_self_rejects_type_alias_definition() ->
    Result = beamtalk_repl_eval:eval_with_self(42, "type EvalSelfRejAlias = Integer"),
    ?assertMatch({error, #beamtalk_error{kind = eval_failed}}, Result).

eval_with_self_success() ->
    Result = beamtalk_repl_eval:eval_with_self(42, "self + 1"),
    ?assertEqual({ok, 43}, Result).

eval_with_self_compile_error() ->
    Result = beamtalk_repl_eval:eval_with_self(42, "+++ not valid"),
    ?assertMatch({error, #beamtalk_error{}}, Result).

eval_with_self_runtime_exception() ->
    Result = beamtalk_repl_eval:eval_with_self(42, "self zork"),
    ?assertMatch({error, #beamtalk_error{}}, Result).

%% BT-3735: a `^` out of a captured block run by `evaluate:` is a `$bt_nlr` throw
%% aimed at a catch frame further up the caller's stack. `evaluate:` must re-raise
%% it (not swallow it into `{error, _}`).
eval_with_self_reraises_nlr() ->
    Token = make_ref(),
    Block = fun() -> erlang:throw({'$bt_nlr', Token, 1}) end,
    ?assertThrow({'$bt_nlr', Token, 1}, beamtalk_repl_eval:eval_with_self(Block, "self value")).

eval_with_self_reraises_actor_nlr() ->
    Token = make_ref(),
    State = #{n => 1},
    Block = fun() -> erlang:throw({'$bt_nlr', Token, 7, State}) end,
    ?assertThrow(
        {'$bt_nlr', Token, 7, State}, beamtalk_repl_eval:eval_with_self(Block, "self value")
    ).

%% A stale NLR (home frame already gone) matches no catch frame. `evaluate:`
%% cannot tell (tokens are opaque), so it re-raises; the outermost boundary
%% (REPL eval / dispatch) wraps it through `ensure_wrapped/3` into a structured
%% error rather than letting a bare throw escape.
eval_with_self_stale_nlr_is_structured_error_at_boundary() ->
    Stale = {'$bt_nlr', make_ref(), 1},
    Block = fun() -> erlang:throw(Stale) end,
    Result =
        try
            beamtalk_repl_eval:eval_with_self(Block, "self value")
        catch
            Class:Reason:Stacktrace ->
                ExObj = beamtalk_exception_handler:ensure_wrapped(Class, Reason, Stacktrace),
                {error, beamtalk_repl_errors:ensure_structured_error(ExObj)}
        end,
    ?assertMatch({error, #beamtalk_error{}}, Result).

%%====================================================================
%% precheck_method/4 (ADR 0105 Phase 3): the stdlib
%% refusal and the non-stdlib delegate-to-loader branch.
%%====================================================================

precheck_method_stdlib_refused() ->
    %% `Object` ships as a stdlib class, so its methods are read-only.
    Result = beamtalk_repl_eval:precheck_method(<<"Object">>, <<"foo">>, <<"1">>, instance),
    ?assertMatch({error, #beamtalk_error{kind = runtime_error}}, Result).

precheck_method_delegates() ->
    ClassSource = "Actor subclass: EvalPrecheckCls\n  v => 1",
    {ok, <<"EvalPrecheckCls">>, _, _, _} = beamtalk_repl_eval:do_eval(ClassSource, state0()),
    seed_class_source(<<"EvalPrecheckCls">>, ClassSource),
    Result = beamtalk_repl_eval:precheck_method(
        <<"EvalPrecheckCls">>, <<"v">>, <<"2">>, instance
    ),
    ?assertMatch({ok, _}, Result).

%%====================================================================
%% remove_method/3,4 (ADR 0112 Phase 1): the stdlib-policy
%% branches.
%%====================================================================

remove_method3_stdlib_refused() ->
    Result = beamtalk_repl_eval:remove_method(<<"Object">>, <<"printString">>, instance),
    ?assertMatch({error, #beamtalk_error{kind = runtime_error}}, Result).

remove_method4_allow_stdlib() ->
    %% allow_stdlib skips the gate entirely and reaches the loader — whatever
    %% it returns for a selector this class does not locally define.
    Result = beamtalk_repl_eval:remove_method(
        <<"Object">>, <<"__bt3337_no_such_selector__">>, instance, allow_stdlib
    ),
    ?assertMatch({error, _}, Result).

remove_method4_refuse_stdlib_non_stdlib() ->
    ClassSource = "Actor subclass: EvalRemoveMethodCls\n  v => 1",
    {ok, <<"EvalRemoveMethodCls">>, _, _, _} = beamtalk_repl_eval:do_eval(ClassSource, state0()),
    seed_class_source(<<"EvalRemoveMethodCls">>, ClassSource),
    Result = beamtalk_repl_eval:remove_method(
        <<"EvalRemoveMethodCls">>, <<"v">>, instance, refuse_stdlib
    ),
    ?assertMatch({ok, <<"EvalRemoveMethodCls">>}, Result).

%%====================================================================
%% remove_class/1 (new-class revert case).
%%====================================================================

remove_class_success() ->
    ClassSource = "Actor subclass: EvalRemoveClassCls\n  v => 1",
    {ok, <<"EvalRemoveClassCls">>, _, _, _} = beamtalk_repl_eval:do_eval(ClassSource, state0()),
    Result = beamtalk_repl_eval:remove_class(<<"EvalRemoveClassCls">>),
    ?assertMatch({ok, _Module}, Result).

remove_class_unknown() ->
    Result = beamtalk_repl_eval:remove_class(<<"__bt3337_never_a_class__">>),
    ?assertMatch({error, #beamtalk_error{kind = class_not_found}}, Result).

%%====================================================================
%% Thin forwarding wrappers over beamtalk_repl_loader: only the
%% delegating call site itself needs to be reached (the loader owns the
%% loader's own branch coverage).
%%====================================================================

move_class_delegates() ->
    Result = beamtalk_repl_loader_rewrite:move_class('EvalNoSuchMoveCls', <<"new/path.bt">>),
    ?assertMatch({error, _}, Result).

revert_remove_class_delegates() ->
    %% A target path that does not exist yet is not itself a failure —
    %% revert_remove_class/2 reuses new_class/2's install chokepoint, which
    %% happily creates the class fresh (mirroring what a genuine `changes
    %% revert:` of a `'remove-class'` entry does). Clean the class back up
    %% so it does not linger for later tests in the shared EUnit node.
    Result = beamtalk_repl_loader_newclass:revert_remove_class(
        <<"Actor subclass: EvalRevertRemoveClassCls\n  v => 1">>,
        <<"eval_revert_remove_class_cls.bt">>
    ),
    ?assertMatch({ok, _}, Result),
    beamtalk_repl_eval:remove_class(<<"EvalRevertRemoveClassCls">>).

rewrite_sites_delegates() ->
    Result = beamtalk_repl_loader_rewrite:rewrite_sites(undefined, []),
    ?assertMatch({error, _}, Result).

validate_sites_delegates() ->
    Result = beamtalk_repl_loader_rewrite:validate_sites(undefined, []),
    ?assertMatch({error, _}, Result).

emit_remove_change_entry_delegates() ->
    %% BT-5084: no ChangeLog server runs here, so the append fails; the emitter
    %% reports that as a warning instead of the old silent `ok`.
    Result = beamtalk_repl_loader_changelog_entries:emit_remove_change_entry(
        <<"__bt3337_never_a_class__">>, foo, instance, <<"repl">>, human
    ),
    ?assertMatch({warning, <<"The change is live", _/binary>>}, Result).

%%====================================================================
%% reload_file/1 (disk-revert reload): the success path, which also exercises
%% class_name_binaries/1. The reload itself records the class source (BT-5724).
%%====================================================================

reload_file_success() ->
    Path = filename:join(beamtalk_test_fs:base_dir(), "bt3337_reload_file_test.bt"),
    ok = file:write_file(Path, <<"Actor subclass: EvalReloadFileCls\n  v => 1\n">>),
    Result = beamtalk_repl_eval:reload_file(Path),
    file:delete(Path),
    ?assertMatch({ok, [<<"EvalReloadFileCls">>]}, Result),
    %% The reload recorded the compiled file as the stored source.
    ?assertMatch(
        Src when is_list(Src),
        beamtalk_workspace_meta:get_class_source(<<"EvalReloadFileCls">>)
    ).

%%====================================================================
%% class_name_binary/1 and class_name_binaries/1 pure-mapping
%% branches (atom / binary / string name key, unrecognised shape).
%%====================================================================

class_name_binary_atom_test() ->
    ?assertEqual(<<"Foo">>, beamtalk_repl_eval:class_name_binary(#{name => 'Foo'})).

class_name_binary_binary_test() ->
    ?assertEqual(<<"Foo">>, beamtalk_repl_eval:class_name_binary(#{name => <<"Foo">>})).

class_name_binary_string_test() ->
    ?assertEqual(<<"Foo">>, beamtalk_repl_eval:class_name_binary(#{name => "Foo"})).

class_name_binary_unrecognised_test() ->
    ?assertEqual(undefined, beamtalk_repl_eval:class_name_binary(#{})),
    ?assertEqual(undefined, beamtalk_repl_eval:class_name_binary(#{name => 42})).

class_name_binaries_filters_unrecognised_test() ->
    ?assertEqual(
        [<<"Foo">>, <<"Bar">>],
        beamtalk_repl_eval:class_name_binaries([
            #{name => 'Foo'}, #{}, #{name => <<"Bar">>}
        ])
    ).

%%====================================================================
%% announce_binding_changed payload (ADR 0093 §2)
%%====================================================================

%% The BindingChanged payload carries the evaluating session's protocol id,
%% read from the worker pdict seed (`beamtalk_repl_shell:seed_session_context/3`).
%% Subscribed with a fun handler so the veneer async dispatch invokes it and we
%% can assert on the full typed event map.
%% White-box: plants the `beamtalk_session_id` process-dictionary key that the worker seed writes and the announcement reads.
announce_binding_changed_carries_session_id_test() ->
    ok = beamtalk_announcements:ensure_started(),
    Collector = self(),
    {ok, SubRef} = beamtalk_announcements:subscribe(
        'BindingChanged', self(), fun(E) -> Collector ! {binding_evt, E} end, false
    ),
    put(beamtalk_session_id, <<"sess-bt2530">>),
    try
        ok = beamtalk_repl_eval:announce_binding_changed(x, 42),
        ?awaitMessage({binding_evt, Event}, 1000),
        ?assertMatch(
            #{
                '$beamtalk_class' := 'BindingChanged',
                name := x,
                value := 42,
                sessionId := <<"sess-bt2530">>
            },
            Event
        )
    after
        erase(beamtalk_session_id),
        beamtalk_announcements:unsubscribe(SubRef)
    end.

%% Outside a shell-spawned worker (no pdict seed) sessionId degrades to nil
%% rather than being omitted, so the typed field always exists.
%% White-box: clears the `beamtalk_session_id` process-dictionary key to test the outside-a-worker case.
announce_binding_changed_session_id_nil_outside_worker_test() ->
    ok = beamtalk_announcements:ensure_started(),
    erase(beamtalk_session_id),
    Collector = self(),
    {ok, SubRef} = beamtalk_announcements:subscribe(
        'BindingChanged', self(), fun(E) -> Collector ! {binding_evt_nil, E} end, false
    ),
    try
        ok = beamtalk_repl_eval:announce_binding_changed(y, hello),
        ?awaitMessage({binding_evt_nil, Event}, 1000),
        ?assertMatch(#{name := y, value := hello, sessionId := nil}, Event)
    after
        beamtalk_announcements:unsubscribe(SubRef)
    end.

%%====================================================================
%% Stdlib method-patch gate
%%
%% compile_method must refuse to recompile a built-in (stdlib) class: its
%% `@intrinsic'/`@primitive' bodies only compile in stdlib mode, so a
%% workspace-mode recompile cannot succeed. The refusal short-circuits before any
%% compile and is a clean structured #beamtalk_error{}, not a crash or a raw
%% compiler error.
%%====================================================================

stdlib_gate_test_() ->
    {setup, fun stdlib_gate_setup/0, fun stdlib_gate_cleanup/1, [
        {"compile_method on a stdlib class is refused", fun compile_method_stdlib_refused/0},
        {"resolve_entry finds a loaded class + selector", fun resolve_entry_loaded_class/0},
        {"run-entry resolves the Beamtalk class (BT-3612, ADR 0129)",
            fun dispatch_sync_beamtalk_singleton/0}
    ]}.

%%====================================================================
%% Connected-mode `beamtalk run` entry dispatch (do_dispatch/5)
%%====================================================================

%% The arity-1 keyword form (`main:`) carries argv; the unary form (`run`) does
%% not. A trailing `:` is the discriminator the CLI has already validated.
is_keyword_selector_test() ->
    ?assert(beamtalk_repl_eval:is_keyword_selector(<<"main:">>)),
    ?assert(beamtalk_repl_eval:is_keyword_selector(<<"runWith:">>)),
    ?assertNot(beamtalk_repl_eval:is_keyword_selector(<<"run">>)),
    ?assertNot(beamtalk_repl_eval:is_keyword_selector(<<>>)).

%% `is_keyword_selector/1` delegates to the canonical
%% `beamtalk_class_builder:is_keyword_selector/1` (via `beamtalk_runtime_api`).
%% A malformed selector with an interior colon but no trailing colon (e.g.
%% `at:put`) is NOT a keyword selector — only the last character matters.
is_keyword_selector_malformed_interior_colon_test() ->
    ?assertNot(beamtalk_repl_eval:is_keyword_selector(<<"at:put">>)).

%% A class that is not loaded resolves to a structured class_not_found error,
%% never a raise — so the connecting client gets a clean message + exit 1.
do_dispatch_class_not_found_test() ->
    State = beamtalk_repl_state:new(),
    Result = beamtalk_repl_eval:do_dispatch(
        <<"NoSuchClassBT2691">>, <<"main:">>, [<<"a">>], undefined, State
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = class_not_found}, <<>>, [], _}, Result
    ),
    {error, #beamtalk_error{message = Msg}, _, _, _} = Result,
    ?assert(binary:match(element(2, Msg), <<"NoSuchClassBT2691">>) =/= nomatch).

%% resolve_entry/3 against the live image: a loaded class + an existing selector
%% yields `{ok, {class, ClassPid}, SelectorAtom}` (the inputs `class_send/3`
%% consumes).
resolve_entry_loaded_class() ->
    ?assert(beamtalk_runtime_api:whereis_class('ErlangModule') =/= undefined),
    Result = beamtalk_repl_eval:resolve_entry(
        <<"ErlangModule">>, <<"doesNotUnderstand:args:">>, connect
    ),
    ?assertMatch({ok, {class, Pid}, 'doesNotUnderstand:args:'} when is_pid(Pid), Result),
    %% An unknown class is still a structured class_not_found error here.
    ?assertMatch(
        {error, #beamtalk_error{kind = class_not_found}},
        beamtalk_repl_eval:resolve_entry(<<"NoSuchClassBT2691">>, <<"main:">>, connect)
    ).

%% BT-3612 / ADR 0125 §1.1's headline example, verbatim: `rpc "Beamtalk
%% releaseInfo"`. `Beamtalk` is a sealed, stateless class with class-side
%% methods (ADR 0129), so run-entry resolves it like any other class and
%% answers the release Dictionary.
dispatch_sync_beamtalk_singleton() ->
    ?assertMatch(
        {ok, {class, _}, releaseInfo},
        beamtalk_repl_eval:resolve_entry(<<"Beamtalk">>, <<"releaseInfo">>, connect)
    ),
    ?assertMatch(
        {ok, #{release := nil}},
        beamtalk_repl_eval:dispatch_sync(<<"Beamtalk">>, <<"releaseInfo">>, [])
    ).

stdlib_gate_setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_stdlib),
    %% Let the stdlib classes (ErlangModule, ...) register before patching.
    ok = beamtalk_test_wait:class('ErlangModule').

stdlib_gate_cleanup(_) ->
    %% Intentional no-op: beamtalk_runtime / beamtalk_stdlib are left running for
    %% the rest of the shared EUnit node (same convention as eval_teardown, which
    %% only stops the compiler). Nothing here owns those apps exclusively.
    ok.

compile_method_stdlib_refused() ->
    %% ErlangModule is a sealed stdlib class loaded from a `bt@stdlib@' module and
    %% its DNU body is `@intrinsic erlangApply'. The gate rejects the patch up
    %% front rather than crashing on the project-mode recompile.
    ?assert(beamtalk_runtime_api:whereis_class('ErlangModule') =/= undefined),
    Result = beamtalk_repl_eval:compile_method(
        <<"ErlangModule">>, <<"doesNotUnderstand:args:">>, <<"@intrinsic erlangApply">>, ephemeral
    ),
    ?assertMatch({error, #beamtalk_error{kind = runtime_error}}, Result),
    {error, #beamtalk_error{message = Msg}} = Result,
    ?assert(binary:match(element(2, Msg), <<"read-only">>) =/= nomatch).
