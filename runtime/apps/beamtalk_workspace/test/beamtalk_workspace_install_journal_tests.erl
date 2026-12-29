%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_install_journal_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
Unit tests for the install journal (ADR 0157, A1b, BT-5927). The recovery
rule per marker, run against a real install, is in
`beamtalk_repl_loader_tests` (`t_kill_job_*`).
""".

-include_lib("eunit/include/eunit.hrl").

journal_test_() ->
    {setup, fun() -> ok = beamtalk_workspace_install_journal:ensure_table(undefined) end,
        fun(_) ->
            %% White-box on purpose: this module tests the journal table; drops the table the setup created.
            _ = ets:delete(beamtalk_workspace_install_journal),
            ok
        end,
        [
            {"markers are in install order", fun markers_in_order/0},
            {"open is a no-op outside an install job", fun open_outside_job_is_noop/0},
            {"a job's entry is found by its owner and dropped by recovery", fun owner_recovery/0},
            {"a loaded-module md5 mismatch discards the entry", fun md5_mismatch_discards/0},
            {"a newer edit's module is never finished or rolled back over",
                fun a_newer_edit_supersedes_the_entry/0},
            {"a removed class that was defined again meanwhile is not called removed",
                fun a_define_during_a_removal/0},
            {"recovery logs for a request that may not save, as the job would have",
                fun recovery_keeps_the_save_mark/0},
            {"mark and close accept an undefined id", fun undefined_id_is_noop/0}
        ]}.

markers_in_order() ->
    ?assertEqual(
        [journaled, loaded, activating, activated, stored, logged],
        beamtalk_workspace_install_journal:markers()
    ).

open_outside_job_is_noop() ->
    ?assertEqual(undefined, beamtalk_workspace_install_journal:open(step(lists))).

undefined_id_is_noop() ->
    ?assertEqual(ok, beamtalk_workspace_install_journal:mark(undefined, loaded)),
    ?assertEqual(ok, beamtalk_workspace_install_journal:close(undefined)).

owner_recovery() ->
    Owner = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    Id = insert_as(Owner, journaled, (step(lists))#{md5_before => live(lists)}),
    ?assert(beamtalk_workspace_install_journal:has_entries(Owner)),
    ?assertNot(beamtalk_workspace_install_journal:has_entries(self())),
    ?assert(lists:keymember(Id, 1, beamtalk_workspace_install_journal:entries())),
    Owner ! stop,
    %% `lists` is loaded with a different md5 than the journaled one: nothing
    %% of this entry took effect.
    ?assertEqual([discarded], beamtalk_workspace_install_journal:recover(Owner)),
    ?assertNot(beamtalk_workspace_install_journal:has_entries(Owner)).

md5_mismatch_discards() ->
    Owner = self(),
    _ = insert_as(Owner, journaled, step(no_such_module_for_journal_test)),
    ?assertEqual([discarded], beamtalk_workspace_install_journal:recover(Owner)),
    ?assertEqual([], beamtalk_workspace_install_journal:entries()).

%% The live module is neither the journaled binary nor what it was before the
%% step (a newer edit loaded it in the gap after the job's lock was released):
%% every marker, `journaled` included, drops the entry and touches nothing.
a_newer_edit_supersedes_the_entry() ->
    Owner = self(),
    lists:foreach(
        fun(Marker) ->
            _ = insert_as(Owner, Marker, (step(lists))#{md5_before => <<"older">>}),
            ?assertEqual([superseded], beamtalk_workspace_install_journal:recover(Owner))
        end,
        beamtalk_workspace_install_journal:markers()
    ),
    ?assertEqual([], beamtalk_workspace_install_journal:entries()).

a_define_during_a_removal() ->
    Step = #{
        module => 'Bt7208NoSuchClass',
        classes => [],
        sources => [],
        removes => 'Bt7208NoSuchClass',
        finish => fun(_) -> retry end,
        logged_before => []
    },
    _ = insert_as(self(), journaled, Step),
    ?assertEqual([superseded], beamtalk_workspace_install_journal:recover(self())).

recovery_keeps_the_save_mark() ->
    Test = self(),
    Step = #{
        module => 'Bt7274NoSuchClass',
        classes => [],
        sources => [],
        removes => 'Bt7274NoSuchClass',
        finish => fun(_) ->
            Test ! {save_mark, beamtalk_refactor_support:save_mark()},
            retry
        end,
        logged_before => []
    },
    [
        begin
            _ = insert_as(self(), journaled, maps:merge(Step, Mark)),
            _ = beamtalk_workspace_install_journal:recover(self()),
            ?assertEqual(Expected, receive_save_mark())
        end
     || {Mark, Expected} <- [
            {#{save_mark => {no_save, undefined}}, {no_save, undefined}},
            {#{save_mark => {no_save, <<"q1">>}}, {no_save, <<"q1">>}},
            {#{save_mark => may_save}, may_save},
            {#{}, may_save}
        ]
    ].

receive_save_mark() ->
    receive
        {save_mark, Mark} -> Mark
    after 0 -> none
    end.

live(Module) ->
    erlang:get_module_info(Module, md5).

%% A step with a bogus md5, so `journaled` recovery takes the "not loaded" branch.
step(Module) ->
    #{
        module => Module,
        classes => [],
        md5 => <<"not the md5 of anything">>,
        md5_before => undefined,
        sources => [],
        method_info => #{},
        capture => not_captured,
        side => instance
    }.

%% Insert as `Owner` would have (`open/1` only journals inside a job).
insert_as(Owner, Marker, Step) ->
    Id = make_ref(),
    %% White-box on purpose: `open/1` journals only inside an install job, so a row owned by another process is written directly.
    true = ets:insert(beamtalk_workspace_install_journal, {Id, Owner, Marker, Step}),
    Id.
