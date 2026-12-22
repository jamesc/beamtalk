%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_ets_heir_tests).

-moduledoc """
EUnit tests for `beamtalk_ets_heir` (BT-3787).

The headline property: when a table owner dies, its table survives under
`beamtalk_ets_heir` and `beamtalk_runtime_sup` receives no `'ETS-TRANSFER'`
message (an OTP supervisor logs every such message as an error). Also covers
the shared helpers (`heir_option/0`, `maybe_set_heir/1`, `adopt_owned_tables/0`,
`ensure_table/2`), the `reclaim/1` hand-back, and the real restartable owners
(`beamtalk_trace_store`, `beamtalk_announcements`) reclaiming their tables after
a crash.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-define(TABLE, bt3787_heir_test_table).
%% Inside EUnit's 5 s per-test limit (BT-6199).
-define(RESTART_BUDGET_MS, 3500).

%%====================================================================
%% Fixture
%%====================================================================

heir_test_() ->
    {setup, fun setup/0, fun cleanup/1,
        {foreach, fun delete_test_table/0, fun cleanup/1, [
            {"heir_option/0 names the running heir", fun heir_option_names_heir/0},
            {"owner death: table survives under the heir, supervisor gets no message",
                fun owner_death_survives_without_supervisor_message/0},
            {"reclaim/1 hands an inherited table back", fun reclaim_hands_table_back/0},
            {"reclaim/1 refuses a table the heir does not own", fun reclaim_not_owner/0},
            {"maybe_set_heir/1 sets the heir on a caller-owned table",
                fun maybe_set_heir_sets_heir/0},
            {"maybe_set_heir/1 leaves another process's table alone",
                fun maybe_set_heir_skips_foreign_table/0},
            {"adopt_owned_tables/0 sets the heir on every caller-owned table",
                fun adopt_owned_tables_sets_heir/0},
            {"ensure_table/2 creates, then reclaims after the owner dies",
                fun ensure_table_creates_then_reclaims/0},
            {"ensure_shared_table/2 creates with the heir, then adopts idempotently",
                fun ensure_shared_table_creates_then_adopts/0},
            {"ensure_shared_table/2 tolerates a creation race",
                fun ensure_shared_table_tolerates_race/0},
            {"ensure_heir_owned_table/2: the heir owns it, whoever asks",
                fun ensure_heir_owned_table_owner/0},
            {"ensure_heir_owned_table/2 with bad options leaves the heir alive",
                fun ensure_heir_owned_table_bad_options/0},
            {"ensure_table/2 on a caller-owned table does not call the heir",
                fun ensure_table_owned_skips_heir_call/0},
            {"trace store crash: tables survive and are reclaimed by the new store",
                fun trace_store_reclaims_after_crash/0},
            {"announcements crash: tables survive and are reclaimed by the new bus",
                fun announcements_reclaims_after_crash/0},
            {"boot-time tables name the heir", fun boot_tables_name_heir/0}
        ]}}.

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    delete_test_table(),
    ok.

cleanup(_) ->
    delete_test_table(),
    ok.

%%====================================================================
%% Tests
%%====================================================================

heir_option_names_heir() ->
    HeirPid = whereis(beamtalk_ets_heir),
    ?assert(is_pid(HeirPid)),
    ?assertEqual([{heir, HeirPid, undefined}], beamtalk_ets_heir:heir_option()).

%% White-box: uses the runtime table name `beamtalk_class_metadata` as a scratch table the test creates, to pin that rows survive the owner's death via the heir; bare rows, so no metadata API applies.
owner_death_survives_without_supervisor_message() ->
    HeirPid = whereis(beamtalk_ets_heir),
    with_supervisor_receive_trace(fun() ->
        Owner = spawn_table_owner(?TABLE, beamtalk_ets_heir:heir_option()),
        ets:insert(?TABLE, {key, value}),
        beamtalk_test_proc:kill_and_wait(Owner),
        sync_heir(),
        ?assertEqual(HeirPid, ets:info(?TABLE, owner)),
        ?assertEqual([{key, value}], ets:lookup(?TABLE, key))
    end),
    delete_test_table().

reclaim_hands_table_back() ->
    HeirPid = whereis(beamtalk_ets_heir),
    Owner = spawn_table_owner(?TABLE, beamtalk_ets_heir:heir_option()),
    beamtalk_test_proc:kill_and_wait(Owner),
    sync_heir(),
    ?assertEqual(HeirPid, ets:info(?TABLE, owner)),
    ?assertEqual(ok, beamtalk_ets_heir:reclaim(?TABLE)),
    ?assertEqual(self(), ets:info(?TABLE, owner)),
    %% The heir option is a table property: it survives the hand-back.
    ?assertEqual(HeirPid, ets:info(?TABLE, heir)),
    ?awaitMessage({'ETS-TRANSFER', ?TABLE, HeirPid, reclaimed}, 1000),
    delete_test_table().

reclaim_not_owner() ->
    _ = ets:new(?TABLE, [named_table, public]),
    ?assertEqual({error, not_owner}, beamtalk_ets_heir:reclaim(?TABLE)),
    ?assertEqual({error, not_owner}, beamtalk_ets_heir:reclaim(bt3787_no_such_table)),
    delete_test_table().

maybe_set_heir_sets_heir() ->
    HeirPid = whereis(beamtalk_ets_heir),
    _ = ets:new(?TABLE, [named_table, public]),
    ?assertEqual(none, ets:info(?TABLE, heir)),
    ok = beamtalk_ets_heir:maybe_set_heir(?TABLE),
    ?assertEqual(HeirPid, ets:info(?TABLE, heir)),
    %% Idempotent.
    ok = beamtalk_ets_heir:maybe_set_heir(?TABLE),
    ?assertEqual(HeirPid, ets:info(?TABLE, heir)),
    delete_test_table().

maybe_set_heir_skips_foreign_table() ->
    Owner = spawn_table_owner(?TABLE, []),
    ok = beamtalk_ets_heir:maybe_set_heir(?TABLE),
    ?assertEqual(none, ets:info(?TABLE, heir)),
    beamtalk_test_proc:kill_and_wait(Owner),
    ?assertEqual(undefined, ets:info(?TABLE)).

adopt_owned_tables_sets_heir() ->
    HeirPid = whereis(beamtalk_ets_heir),
    Self = self(),
    Parent = self(),
    %% Run in a fresh process so it owns only the tables made here.
    Worker = spawn(fun() ->
        _ = ets:new(?TABLE, [named_table, public]),
        Anon = ets:new(bt3787_anon, [public]),
        ok = beamtalk_ets_heir:adopt_owned_tables(),
        Parent ! {adopted, Anon, ets:info(?TABLE, heir), ets:info(Anon, heir)},
        receive
            stop -> ok
        end
    end),
    ?awaitMessage({adopted, Anon, NamedHeir, AnonHeir}, 1000),
    ?assertEqual(HeirPid, NamedHeir),
    ?assertEqual(HeirPid, AnonHeir),
    %% Tables this process owns are untouched by another's adoption.
    ?assertNotEqual(Self, ets:info(?TABLE, owner)),
    beamtalk_test_proc:kill_and_wait(Worker),
    sync_heir(),
    ?assertEqual(HeirPid, ets:info(?TABLE, owner)),
    ?assertEqual(HeirPid, ets:info(Anon, owner)),
    ets:delete(Anon),
    delete_test_table().

%% White-box: uses the runtime table name `beamtalk_class_metadata` as a scratch table the test creates, to pin that `ensure_shared_table` keeps rows and adds an heir; bare rows, so no metadata API applies.
ensure_shared_table_creates_then_adopts() ->
    HeirPid = whereis(beamtalk_ets_heir),
    Opts = [named_table, public, set],
    ?assertEqual(ok, beamtalk_ets_heir:ensure_shared_table(?TABLE, Opts)),
    ?assertEqual(HeirPid, ets:info(?TABLE, heir)),
    ets:insert(?TABLE, {kept, 1}),
    %% Second call adopts the existing table; contents survive.
    ?assertEqual(ok, beamtalk_ets_heir:ensure_shared_table(?TABLE, Opts)),
    ?assertEqual([{kept, 1}], ets:lookup(?TABLE, kept)),
    %% A table created without an heir gets one retroactively.
    ets:delete(?TABLE),
    ?TABLE = ets:new(?TABLE, Opts),
    ?assertNotEqual(HeirPid, ets:info(?TABLE, heir)),
    ?assertEqual(ok, beamtalk_ets_heir:ensure_shared_table(?TABLE, Opts)),
    ?assertEqual(HeirPid, ets:info(?TABLE, heir)),
    ets:delete(?TABLE).

ensure_shared_table_tolerates_race() ->
    %% Many processes create the same table at once: exactly one `ets:new/2`
    %% wins, every caller returns `ok`.
    Parent = self(),
    Opts = [named_table, public, set],
    Pids = [
        spawn_link(fun() ->
            Parent ! {done, self(), beamtalk_ets_heir:ensure_shared_table(?TABLE, Opts)},
            receive
                stop -> ok
            end
        end)
     || _ <- lists:seq(1, 20)
    ],
    Results = [
        receive
            {done, Pid, R} -> R
        after 2000 -> timeout
        end
     || Pid <- Pids
    ],
    %% Release the workers before asserting, so a failure leaves none blocked.
    [P ! stop || P <- Pids],
    ?assertEqual(lists:duplicate(20, ok), Results),
    ?assertNotEqual(undefined, ets:whereis(?TABLE)).

%% White-box: ?TABLE is a scratch table this test creates, to pin that a second call keeps its rows.
ensure_heir_owned_table_owner() ->
    HeirPid = whereis(beamtalk_ets_heir),
    Opts = [named_table, public, set],
    ?assertEqual(ok, beamtalk_ets_heir:ensure_heir_owned_table(?TABLE, Opts)),
    ?assertEqual(HeirPid, ets:info(?TABLE, owner)),
    ets:insert(?TABLE, {kept, 1}),
    ?assertEqual(ok, beamtalk_ets_heir:ensure_heir_owned_table(?TABLE, Opts)),
    ?assertEqual([{kept, 1}], ets:lookup(?TABLE, kept)).

ensure_heir_owned_table_bad_options() ->
    HeirPid = whereis(beamtalk_ets_heir),
    ?assertEqual(
        {error, badarg},
        beamtalk_ets_heir:ensure_heir_owned_table(?TABLE, [named_table, no_such_option])
    ),
    ?assertEqual(HeirPid, whereis(beamtalk_ets_heir)).

restart_diagnostics(Name, OldPid) ->
    Sup = whereis(beamtalk_runtime_sup),
    #{
        name => Name,
        old_pid => OldPid,
        registered => whereis(Name),
        heir => whereis(beamtalk_ets_heir),
        supervisor => Sup,
        %% White-box: a diagnostic read of the supervisor, only on failure.
        supervisor_info =>
            case Sup of
                undefined -> undefined;
                _ -> erlang:process_info(Sup, [status, message_queue_len, current_stacktrace])
            end
    }.

%% White-box: drops the scratch `beamtalk_class_metadata` table the test created itself; it pins that `ensure_table` skips the heir call for an owned table.
ensure_table_owned_skips_heir_call() ->
    HeirPid = whereis(beamtalk_ets_heir),
    ?TABLE = ets:new(?TABLE, [named_table, public, set]),
    ok = sys:suspend(HeirPid),
    try
        %% A suspended heir cannot answer reclaim/1; the owner check must
        %% short-circuit before any gen_server:call, else this exits on timeout.
        ?assertEqual(ok, beamtalk_ets_heir:ensure_table(?TABLE, [named_table, public, set])),
        ?assertEqual(self(), ets:info(?TABLE, owner))
    after
        ok = sys:resume(HeirPid),
        ets:delete(?TABLE)
    end.

%% White-box: uses the runtime table name `beamtalk_class_metadata` as a scratch table the test creates, to pin that rows survive an owner crash and are reclaimed; bare rows, so no metadata API applies.
ensure_table_creates_then_reclaims() ->
    HeirPid = whereis(beamtalk_ets_heir),
    Parent = self(),
    Run = fun() ->
        spawn(fun() ->
            ok = beamtalk_ets_heir:ensure_table(?TABLE, [named_table, public, set]),
            Parent ! {owned, self(), ets:info(?TABLE, owner), ets:info(?TABLE, heir)},
            receive
                stop -> ok
            end
        end)
    end,
    First = Run(),
    ?awaitMessage({owned, First, Owner1, Heir1}, 1000),
    ?assertEqual(First, Owner1),
    ?assertEqual(HeirPid, Heir1),
    ets:insert(?TABLE, {survives, crash}),
    with_supervisor_receive_trace(fun() ->
        beamtalk_test_proc:kill_and_wait(First),
        sync_heir()
    end),
    ?assertEqual(HeirPid, ets:info(?TABLE, owner)),
    Second = Run(),
    ?awaitMessage({owned, Second, Owner2, Heir2}, 1000),
    ?assertEqual(Second, Owner2),
    ?assertEqual(HeirPid, Heir2),
    ?assertEqual([{survives, crash}], ets:lookup(?TABLE, survives)),
    beamtalk_test_proc:kill_and_wait(Second),
    delete_test_table().

trace_store_reclaims_after_crash() ->
    owner_restart_reclaims(
        beamtalk_trace_store,
        [
            beamtalk_agg_class_stats,
            beamtalk_agg_pid,
            beamtalk_agg_pid_keys,
            beamtalk_agg_free_slots,
            beamtalk_trace_events
        ]
    ).

announcements_reclaims_after_crash() ->
    owner_restart_reclaims(
        beamtalk_announcements,
        [beamtalk_announcement_subs, beamtalk_announcement_by_class]
    ).

boot_tables_name_heir() ->
    %% Other suites run in the same VM (e.g. beamtalk_class_registry_tests)
    %% recreate this table from a test process, which would then own it.
    %% Restart the app with the table removed so it is created by
    %% beamtalk_runtime_app:start/2, whatever ran before.
    ok = application:stop(beamtalk_runtime),
    try
        %% White-box on purpose: removes the runtime-owned warnings table so app start recreates it with the heir.
        ets:delete(beamtalk_class_warnings)
    catch
        error:badarg -> ok
    end,
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    HeirPid = whereis(beamtalk_ets_heir),
    %% beamtalk_class_warnings is created by beamtalk_runtime_app:start/2
    %% (owned by the application master), not by the first class gen_server,
    %% and adopt_owned_tables/0 made the heir its heir. (Other boot tables
    %% are recreated by many test fixtures, so they are not asserted here.)
    Owner = ets:info(beamtalk_class_warnings, owner),
    ?assertEqual(
        {initial_call, {application_master, start_it, 4}},
        erlang:process_info(Owner, initial_call)
    ),
    ?assertEqual(HeirPid, ets:info(beamtalk_class_warnings, heir)),
    %% ADR 0153 Phase 3e: the class-state snapshot table is no longer created.
    ?assertEqual(undefined, ets:info(beamtalk_class_state_snapshot)).

%%====================================================================
%% Helpers
%%====================================================================

owner_restart_reclaims(Name, Tables) ->
    lists:foreach(fun(T) -> ?assertNotEqual(undefined, ets:info(T)) end, Tables),
    OldPid = whereis(Name),
    ?assert(is_pid(OldPid)),
    with_supervisor_receive_trace(fun() ->
        beamtalk_test_proc:kill_and_wait(OldPid),
        NewPid = wait_for_restart(Name, OldPid),
        lists:foreach(
            fun(T) ->
                ?assertEqual({T, NewPid}, {T, ets:info(T, owner)}),
                ?assertEqual({T, whereis(beamtalk_ets_heir)}, {T, ets:info(T, heir)})
            end,
            Tables
        )
    end).

%% Run `Fun` while tracing every message `beamtalk_runtime_sup` receives, then
%% assert none of them was an `'ETS-TRANSFER'`.
with_supervisor_receive_trace(Fun) ->
    SupPid = whereis(beamtalk_runtime_sup),
    ?assert(is_pid(SupPid)),
    1 = erlang:trace(SupPid, true, ['receive', {tracer, self()}]),
    try
        Fun()
    after
        erlang:trace(SupPid, false, ['receive'])
    end,
    %% A trace message for a delivery that happened before trace-off is in
    %% our mailbox once the trace delivery is flushed.
    Ref = erlang:trace_delivered(SupPid),
    ?awaitMessage({trace_delivered, SupPid, Ref}),
    ?assertEqual([], drain_transfer_traces(SupPid, [])).

drain_transfer_traces(SupPid, Acc) ->
    receive
        {trace, SupPid, 'receive', {'ETS-TRANSFER', _, _, _} = Msg} ->
            drain_transfer_traces(SupPid, [Msg | Acc]);
        {trace, SupPid, 'receive', _Other} ->
            drain_transfer_traces(SupPid, Acc)
    after 0 ->
        lists:reverse(Acc)
    end.

spawn_table_owner(Table, HeirOpts) ->
    Parent = self(),
    Pid = spawn(fun() ->
        _ = ets:new(Table, [named_table, public, set | HeirOpts]),
        Parent ! {table_created, self()},
        receive
            stop -> ok
        end
    end),
    ?awaitMessage({table_created, Pid}, 1000),
    Pid.

%% A synchronous call is processed after the 'ETS-TRANSFER' already queued.
sync_heir() ->
    beamtalk_test_wait:sync(beamtalk_ets_heir).

wait_for_restart(Name, OldPid) ->
    %% BT-6199: the budget is inside EUnit's 5 s per-test limit. The default
    %% 6 s `until/1` budget outlasts it, so a slow restart surfaced as an
    %% anonymous EUnit `*timed out*` with no state. Here a miss raises
    %% `restart_timeout` carrying what the supervisor was doing.
    try
        beamtalk_test_wait:until(
            fun() ->
                case whereis(Name) of
                    Pid when is_pid(Pid), Pid =/= OldPid -> true;
                    _ -> false
                end
            end,
            ?RESTART_BUDGET_MS
        )
    catch
        error:{wait_timeout, _} ->
            error({restart_timeout, restart_diagnostics(Name, OldPid)})
    end,
    Pid = whereis(Name),
    %% init/1 has returned once the process answers a sys call.
    ok = beamtalk_test_wait:sync(Pid),
    Pid.

%% White-box: drops the scratch `beamtalk_class_metadata` table the heir tests create themselves.
delete_test_table() ->
    case ets:info(?TABLE) of
        undefined -> ok;
        _ -> ets:delete(?TABLE)
    end,
    ok.
