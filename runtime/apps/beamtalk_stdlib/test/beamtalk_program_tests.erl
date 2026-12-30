%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_program_tests).

-moduledoc """
Unit tests for the `Program` class runtime (`beamtalk_program`), focused on the
exit policy (ADR 0099 §3, BT-3634), which `beamtalk_capability:exit_policy/0`
derives from the recorded capabilities.

The graceful stop of a program-owned node calls `init:stop/1` and cannot be
exercised under EUnit (it would stop the test VM); those paths are covered by the
release/run e2e tests. These tests pin the other three outcomes: the entry-chain
`script_exit` throw, the structured `program_exit` (no workspace) and
`program_exit_outside_entry` (actor in a shared workspace) errors, and the
value/type validation that runs before the policy gate.
""".

%% Called by `beamtalk_supervisor:start_root/2` in `while_root_starts/1`.
-export([start_link/0]).

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% Record capabilities for the duration of a test and restore whatever was
%% recorded before (a bare EUnit VM has none).
caps_setup(Caps) ->
    Prev = beamtalk_capability:recorded(),
    restore(Caps),
    Prev.

restore(none) -> beamtalk_capability:clear();
restore({ok, Caps}) -> beamtalk_capability:set(Caps);
restore(Caps) when is_map(Caps) -> beamtalk_capability:set(Caps).

caps_teardown(Prev) ->
    restore(Prev),
    ok.

with_caps(Caps, Tests) ->
    {setup, fun() -> caps_setup(Caps) end, fun caps_teardown/1, fun(_) -> Tests end}.

-define(SHARED, #{mode => workspace, include_compiler => true, node_owning => false}).
-define(OWNED, #{mode => run, include_compiler => true, node_owning => true}).

%% In a shared workspace, on the entry method's own call chain, `Program exit:
%% Code` throws the tagged `{beamtalk_script_exit, Code}` signal the session
%% evaluator catches.
shared_exit_with_code_throws_script_exit_test_() ->
    with_caps(?SHARED, [
        ?_assertThrow({beamtalk_script_exit, 5}, beamtalk_program:exit(5)),
        ?_assertThrow({beamtalk_script_exit, 0}, beamtalk_program:exit(0)),
        ?_assertThrow({beamtalk_script_exit, 255}, beamtalk_program:exit(255)),
        %% Zero-arg `exit`/`exit:` shim both route through `exit:(0)`.
        ?_assertThrow({beamtalk_script_exit, 0}, beamtalk_program:exit()),
        ?_assertThrow({beamtalk_script_exit, 7}, beamtalk_program:exit(7))
    ]).

%% A program-owned node still throws on the entry chain: the harness at the top
%% of the chain (script harness, `eval`, `rpc`) decides what to do with it.
owned_exit_on_entry_chain_throws_script_exit_test_() ->
    with_caps(?OWNED, [
        ?_assertThrow({beamtalk_script_exit, 3}, beamtalk_program:exit(3))
    ]).

%% From an actor (off any harness's call chain) in a shared workspace there is no
%% session to end: a structured error replaces the old `nocatch` crash.
shared_exit_from_actor_raises_program_exit_outside_entry_test_() ->
    with_caps(?SHARED, [
        fun() ->
            Old = beamtalk_actor_state:install(#{}),
            try
                ?assertBtErrorDetails(
                    program_exit_outside_entry, _, _, #{status := 4}, beamtalk_program:exit(4)
                )
            after
                beamtalk_actor_state:uninstall(Old)
            end
        end
    ]).

%% BT-7406: while the application's root supervisor starts in a shared workspace, an actor's
%% `initialize` throws, which makes the start fail with the status. A message or a
%% `continueWith:` step of an actor holds up no start, so it still raises, as does an
%% `initialize` at any other time.
shared_exit_from_actor_while_the_root_starts_test_() ->
    Exit = fun() -> beamtalk_program:exit(4) end,
    with_caps(?SHARED, [
        ?_assertThrow(
            {beamtalk_script_exit, 4}, while_root_starts(fun() -> in_actor(initialize, Exit) end)
        ),
        ?_test(
            ?assertBtError(
                program_exit_outside_entry,
                while_root_starts(fun() -> in_actor(message, Exit) end)
            )
        ),
        ?_test(?assertBtError(program_exit_outside_entry, in_actor(initialize, Exit)))
    ]).

%% In a supervisor's settings, which no actor runs, it throws at any time.
shared_exit_from_the_root_while_it_starts_test_() ->
    with_caps(?SHARED, [
        ?_assertThrow(
            {beamtalk_script_exit, 4}, while_root_starts(fun() -> beamtalk_program:exit(4) end)
        )
    ]).

%% Where the program owns the node, the status is recorded too: `start_root/2` stops the node
%% with it once the start has failed and the children have stopped (the release tests).
owned_exit_while_the_root_starts_records_the_status_test_() ->
    Exit = fun() -> beamtalk_program:exit(4) end,
    InInitialize = fun() -> in_actor(initialize, Exit) end,
    with_caps(?OWNED, [
        fun() ->
            ?assertEqual(none, beamtalk_script_harness:stop_requested()),
            try
                ?assertThrow({beamtalk_script_exit, 4}, while_root_starts(From)),
                ?assertEqual({ok, 4}, beamtalk_script_harness:stop_requested())
            after
                beamtalk_script_harness:clear_stop_requested()
            end
        end
     || From <- [Exit, InInitialize]
    ]).

%% A sync send of the start that timed out waits no more, so the start may end while the exit
%% records its status.
owned_exit_as_the_start_ends_stops_the_node_test_() ->
    with_caps(?OWNED, [
        fun() ->
            meck:new([beamtalk_supervisor, beamtalk_script_harness], [passthrough]),
            try
                meck:expect(beamtalk_supervisor, root_starting, [], meck:seq([true, false])),
                meck:expect(beamtalk_script_harness, stop_node, fun(Code) ->
                    throw({stopped, Code})
                end),
                ?assertThrow(
                    {stopped, 4}, in_actor(initialize, fun() -> beamtalk_program:exit(4) end)
                )
            after
                meck:unload(),
                beamtalk_script_harness:clear_stop_requested()
            end
        end
    ]).

%% The start does not wait for an actor that a message or a `continueWith:` step spawns
%% meanwhile, so its `initialize` ends no start.
shared_exit_from_an_actor_the_start_does_not_wait_for_test_() ->
    with_caps(?SHARED, [
        fun() ->
            Unrelated = fun() ->
                {Pid, Ref} = spawn_monitor(fun() ->
                    exit(
                        try in_actor(initialize, fun() -> beamtalk_program:exit(4) end) of
                            _ -> returned
                        catch
                            Class:Reason -> {Class, Reason}
                        end
                    )
                end),
                ?awaitMessage({'DOWN', Ref, process, Pid, Raised}, 2000),
                throw({unrelated, Raised})
            end,
            ?assertThrow(
                {unrelated,
                    {error, #{error := #beamtalk_error{kind = program_exit_outside_entry}}}},
                while_root_starts(Unrelated)
            )
        end
    ]).

%% Run `Fun` where a root supervisor runs its settings: this module stands in for the root's,
%% whose `start_link/0` is `Fun`.
while_root_starts(Fun) ->
    put(?MODULE, Fun),
    try
        beamtalk_supervisor:start_root('ProgramTestsRoot', ?MODULE)
    after
        erase(?MODULE)
    end.

start_link() ->
    (get(?MODULE))().

%% Run `Fun` as an actor's `initialize`, for which a starter waits, or as a message.
in_actor(initialize, Fun) ->
    _ = beamtalk_actor:take_init_ack(#{?BT_INIT_ACK_KEY => {self(), make_ref()}}, initializing),
    try
        in_actor(message, Fun)
    after
        beamtalk_actor:ack_initialized(initialize, failed)
    end;
in_actor(message, Fun) ->
    Old = beamtalk_actor_state:install(#{}),
    try
        Fun()
    after
        beamtalk_actor_state:uninstall(Old)
    end.

%% With no workspace (`beamtalk test`, a bare runtime) it raises a structured,
%% assertable `program_exit` error carrying the status, never a raw throw.
no_workspace_exit_raises_program_exit_test_() ->
    with_caps(none, [
        ?_test(
            ?assertBtErrorDetails(program_exit, _, _, #{status := 3}, beamtalk_program:exit(3))
        ),
        ?_test(?assertBtErrorDetails(program_exit, _, _, #{status := 0}, beamtalk_program:exit()))
    ]).

%% Out-of-range is a wrong *value*, validated before the node-owning gate, so it
%% raises a structured error in any context (consistent with `System halt:`).
exit_out_of_range_raises_invalid_argument_test_() ->
    with_caps(?SHARED, [
        ?_test(?assertBtError(invalid_argument, beamtalk_program:exit(999))),
        ?_test(?assertBtError(invalid_argument, beamtalk_program:exit(-1)))
    ]).

%% Non-integer is a wrong *type*, also validated before the node-owning gate.
exit_non_integer_raises_type_error_test_() ->
    with_caps(?SHARED, [
        ?_test(?assertBtError(type_error, beamtalk_program:exit(<<"two">>)))
    ]).

%%====================================================================
%% commandName/0
%%====================================================================

%% When `program_name` is set as a binary it is returned as a String (line 52).
commandName_returns_string_when_set_as_binary_test() ->
    Prev = application:get_env(beamtalk_runtime, program_name),
    application:set_env(beamtalk_runtime, program_name, <<"my_app">>),
    try
        ?assertEqual({beamtalk_string, <<"my_app">>}, beamtalk_program:commandName())
    after
        case Prev of
            undefined -> application:unset_env(beamtalk_runtime, program_name);
            {ok, V} -> application:set_env(beamtalk_runtime, program_name, V)
        end
    end.

%% When `program_name` is set as a charlist it is converted via
%% `list_to_binary/1` and returned as a String (line 53).
commandName_returns_string_when_set_as_list_test() ->
    Prev = application:get_env(beamtalk_runtime, program_name),
    application:set_env(beamtalk_runtime, program_name, "my_escript"),
    try
        ?assertEqual({beamtalk_string, <<"my_escript">>}, beamtalk_program:commandName())
    after
        case Prev of
            undefined -> application:unset_env(beamtalk_runtime, program_name);
            {ok, V} -> application:set_env(beamtalk_runtime, program_name, V)
        end
    end.

%%====================================================================
%% package/0
%%====================================================================

%% Helpers to save and restore the `root_package` app-env key.
save_root_package() ->
    application:get_env(beamtalk_runtime, root_package).

restore_root_package(undefined) ->
    application:unset_env(beamtalk_runtime, root_package);
restore_root_package({ok, V}) ->
    application:set_env(beamtalk_runtime, root_package, V).

%% When no root package has been set `package/0` raises `no_program_package`.
package_raises_no_program_package_when_undefined_test() ->
    Prev = save_root_package(),
    application:unset_env(beamtalk_runtime, root_package),
    try
        ?assertBtError(no_program_package, beamtalk_program:package())
    after
        restore_root_package(Prev)
    end.

%% When the root package is set to `ambiguous` (several packages under test),
%% `package/0` raises `ambiguous_program_package` (line 93).
package_raises_ambiguous_program_package_test() ->
    Prev = save_root_package(),
    beamtalk_package:set_ambiguous_root_package(),
    try
        ?assertBtError(ambiguous_program_package, beamtalk_program:package())
    after
        restore_root_package(Prev)
    end.

%% When a root package name is recorded but its OTP application is not on the
%% code path, `package/0` raises `package_not_loaded` (lines 82, 86).
package_raises_package_not_loaded_when_app_missing_test() ->
    Prev = save_root_package(),
    application:set_env(beamtalk_runtime, root_package, <<"bt_nonexistent_pkg_eunit">>),
    try
        ?assertBtError(package_not_loaded, beamtalk_program:package())
    after
        restore_root_package(Prev)
    end.

%%====================================================================
%% rootSupervisor (moved from Workspace, BT-3633)
%%====================================================================

root_supervisor_returns_nil_when_not_registered_test() ->
    %% rootSupervisor/0 returns nil when no root supervisor has been registered.
    ok = beamtalk_supervisor:clear_root(),
    ?assertEqual(nil, beamtalk_program:rootSupervisor()).

root_supervisor_returns_registered_value_test() ->
    %% rootSupervisor/0 returns the tuple registered via beamtalk_supervisor:register_root/1.
    ok = beamtalk_supervisor:clear_root(),
    SupTuple = {beamtalk_supervisor, 'AppSup', 'bt@my_app@app_sup', self()},
    beamtalk_supervisor:register_root(SupTuple),
    try
        ?assertEqual(SupTuple, beamtalk_program:rootSupervisor())
    after
        ok = beamtalk_supervisor:clear_root()
    end.
