%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
-module(cc_heir_tests).
-export([claim_vs_death/0, kill_while_claiming/0, two_claimants/0]).

%% BT-6417: `beamtalk_ets_heir` taking over a named table when its owner dies and handing
%% it back to a restarted owner. The test process is the restarted owner ("B"); the
%% first owners ("A") are spawned. After every schedule:
%%  - the table exists (none lost or deleted);
%%  - B owns it, and the heir does not (exactly one owner);
%%  - every row an A reported as written is still there.
-define(T, cc_heir_table).

start_heir() ->
    {ok, Heir} = beamtalk_ets_heir:start_link(),
    Heir.

%% An owner: claims the table, writes `Row`, tells `Parent`, then runs `After`. Monitored from
%% the spawn, as a supervisor's link is: B learns of the death by a signal that was already
%% in place, which ERTS sends only after the dead owner's tables went to the heir.
owner(Parent, Row, After) ->
    spawn_opt(fun() ->
        ok = beamtalk_ets_heir:ensure_table(?T, [named_table, public, set]),
        true = ets:insert(?T, Row),
        Parent ! {wrote, Row},
        After()
    end, [monitor]).

%% The restart: B claims the table once every A is gone, then checks the contract.
restart_and_check(Heir, Mons) ->
    [receive {'DOWN', M, process, _, _} -> ok end || M <- Mons],
    ok = beamtalk_ets_heir:ensure_table(?T, [named_table, public, set]),
    Self = self(),
    Self = ets:info(?T, owner),
    Heir = ets:info(?T, heir),
    [[R] = ets:lookup(?T, element(1, R)) || R <- drain_wrote([])],
    %% Concuerror reports a process still blocked in `receive` when the test ends.
    unlink(Heir),
    exit(Heir, kill),
    ok.

%% The `{wrote, Row}` reports are all in the mailbox once the DOWNs are: a process's
%% messages arrive before its exit signal.
drain_wrote(Acc) ->
    receive {wrote, R} -> drain_wrote([R | Acc])
    after 0 -> Acc
    end.

%% A claims and writes, then dies; the restart races the heir's `'ETS-TRANSFER'`.
claim_vs_death() ->
    Heir = start_heir(),
    {_, Mon} = owner(self(), {a, 1}, fun() -> ok end),
    restart_and_check(Heir, [Mon]).

%% A is killed at any point of its claim: before the table exists, between the create
%% and the write, or after.
kill_while_claiming() ->
    Heir = start_heir(),
    {A, Mon} = owner(self(), {a, 1}, fun() -> receive never -> ok end end),
    exit(A, kill),
    restart_and_check(Heir, [Mon]).

%% Two owners claim the same table name; both die; the restart still finds every row.
two_claimants() ->
    Heir = start_heir(),
    {_, M1} = owner(self(), {a, 1}, fun() -> ok end),
    {_, M2} = owner(self(), {b, 2}, fun() -> ok end),
    restart_and_check(Heir, [M1, M2]).
