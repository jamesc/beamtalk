%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_class_registry_model_tests).

-moduledoc """
The class registry model (ADR 0162, decision 2; BT-6425): a state-machine model
of what the class registry and the class row answer while a class is defined,
redefined, removed and killed.

It is a `proper_statem` callback module that builds every generator through
`beamtalk_test_model` and so includes no PropEr header.

## State

A map from class name to the class's own instance selectors, for every class that
exists, plus bookkeeping the postconditions need (`kills`, `stale`, and `handles`: the
class objects a `resolve` returned, each with the status of the pid it holds).
The pool is small on purpose: three names (two with a backing stub module, one
without) and three selectors. Collisions are where the bugs are.

## Commands

| Command | Runtime call |
|---|---|
| `define/2`, `redefine/2` | `beamtalk_object_class:start/2` then `update_class/2`, as `beamtalk_class_builder:start_or_update/2` does; `update_class/2` |
| `remove/1` | the runtime's removal order: `beamtalk_class_monitor:unwatch/1`, then a stop of the class process |
| `kill/1` | `beamtalk_test_proc:kill_and_wait/1` on the class process; the pull-request form then waits until the class is live again or its row is gone |
| `lookup/1`, `responds/2`, `method_at/2` | readers that take the class **name** and resolve it themselves (`ensure_class/1`, `classCanUnderstandFromName/2`, `>>`): one command each |
| `resolve/1`, then `class_methods/1`, `class_local_methods/1`, `class_includes/2` | readers that take a class **object**, which holds a pid: resolve, then use, with a kill allowed between the two (finding 6 of the ADR evidence) |

## Forms

`kill/1` has two forms (decision 4). The pull-request form (the fixture of the
sequential `_test_`) waits until the class is a live process again or its row is
gone. The nightly form (the soak) returns at the `'DOWN'`, so the commands that
follow run inside the recovery window. A reader that holds a class object may then
still see the row of the killed incarnation, which `stale` in the state allows.
""".

-include("beamtalk.hrl").
-include_lib("eunit/include/eunit.hrl").

-export([
    initial_state/0,
    command/1,
    precondition/2,
    next_state/3,
    postcondition/3,
    reset/0,
    around_case/1,
    real_time_order/0,
    setup/1,
    teardown/1
]).
-export([
    define/2,
    redefine/2,
    remove/1,
    kill/1,
    lookup/1,
    responds/2,
    method_at/2,
    resolve/1,
    class_methods/1,
    class_local_methods/1,
    class_includes/2
]).

-define(M, beamtalk_test_model).
-define(NAMES, ['BT0162RegA', 'BT0162RegB', 'BT0162RegC']).
-define(SELS, [alpha, beta, gamma]).
%% The two backed classes and the selectors their module compiles in.
-define(MODS, #{'BT0162RegA' => bt0162_reg_a, 'BT0162RegB' => bt0162_reg_b}).
-define(COMPILED, #{'BT0162RegA' => [alpha], 'BT0162RegB' => [beta, gamma]}).
-define(FORM_KEY, {?MODULE, form}).
%% Decision 2: at most two kills of one class per case, under the restart limit of three.
-define(MAX_KILLS, 2).

%%% ===========================================================================
%%% EUnit
%%% ===========================================================================

%% 100 sequential cases, each from its own seed (decision 4). `check/2` skips it, and
%% says so, until `pull_request_enabled/0` is exported (stage 1, phase 3).
sequential_test_() ->
    {setup, fun() -> setup(settled) end, fun teardown/1, fun() ->
        beamtalk_test_model:check(sequential, ?MODULE)
    end}.

%% Only when BT_MODEL_CASES is set (the nightly run and `just test-models-soak`).
soak_test_() ->
    beamtalk_test_model:soak(?MODULE, fun() -> setup(recovery_window) end, fun teardown/1).

%% The parallel property also checks real-time order (BT-6436).
real_time_order() -> true.

%%% ===========================================================================
%%% Fixture
%%% ===========================================================================

setup(Form) ->
    ok = persistent_term:put(?FORM_KEY, Form),
    beamtalk_test_boot:registry(),
    Sup = beamtalk_test_boot:ensure_server(beamtalk_class_sup),
    Mon = beamtalk_test_boot:ensure_server(beamtalk_class_monitor),
    maps:foreach(
        fun(Name, Mod) ->
            beamtalk_test_module:meta_module(Mod, #{
                module_abi => beamtalk_module_abi:abi(),
                superclass => nil,
                fields => [],
                method_info => maps:from_list([
                    {S, #{arity => 0}}
                 || S <- maps:get(Name, ?COMPILED)
                ])
            })
        end,
        ?MODS
    ),
    reset(),
    #{sup => Sup, mon => Mon}.

%% Teardown order (decision 2): unwatch, deliberate stop, sync on the monitor, unload.
teardown(#{sup := Sup, mon := Mon}) ->
    reset(),
    maps:foreach(fun(_, Mod) -> beamtalk_test_module:unload(Mod) end, ?MODS),
    beamtalk_test_boot:stop_server(Mon),
    beamtalk_test_boot:stop_server(Sup),
    persistent_term:erase(?FORM_KEY),
    ok.

form() -> persistent_term:get(?FORM_KEY, settled).

%% Per case, by name (decision 2): each class is removed the way the runtime removes
%% one (`unwatch`, then a deliberate stop of a live process, or a direct removal of a
%% dead class's row). A deliberate stop runs `terminate/2`, which forgets the class's
%% restart-limit history. Then the monitor is synced, so that no queued `'DOWN'`
%% restarts a class after this, and each class is checked once more.
reset() ->
    lists:foreach(fun reset_class/1, ?NAMES),
    beamtalk_test_wait:sync(beamtalk_class_monitor),
    lists:foreach(fun reset_class/1, ?NAMES),
    ok.

reset_class(Name) ->
    reset_class(Name, 20).

reset_class(Name, 0) ->
    erlang:error({class_not_reset, Name});
reset_class(Name, Left) ->
    ok = beamtalk_class_monitor:unwatch(Name),
    case beamtalk_class_registry:whereis_class(Name) of
        Pid when is_pid(Pid) ->
            %% A class that dies on its own while it is stopped is a pid that is gone:
            %% look again.
            beamtalk_test_proc:stop(Pid),
            reset_class(Name, Left - 1);
        undefined ->
            case
                beamtalk_object_class_teardown:remove_dead_class_registration(
                    Name, maps:get(Name, ?MODS, undefined)
                )
            of
                {alive, _} ->
                    reset_class(Name, Left - 1);
                _ ->
                    %% The restart history is per name, so one case's kills would count
                    %% against the next case's restarts (`restart_limit`); a case starts
                    %% with a clean history, as a removed class does.
                    beamtalk_class_restart_limit:forget(Name)
            end
    end.

%% Decision 2: `beamtalk_test_log:quietly/1` per case. The helper calls this around the
%% commands of one case, after `reset/0`.
around_case(Fun) ->
    beamtalk_test_log:quietly(Fun).

%%% ===========================================================================
%%% Model
%%% ===========================================================================

backed(Name) -> maps:is_key(Name, ?MODS).

killed_status(Name) ->
    case backed(Name) of
        true -> crashed;
        false -> lost
    end.

%% A module-backed class takes its selectors from its module (`update_class/2` and
%% `start/2` read `__beamtalk_meta/0`, not the `instance_methods` of the `ClassInfo`),
%% so a definition does not change them. Phase 0 measured this (ADR 0162 evidence).
sels_of(Name, Sels) ->
    maps:get(Name, ?COMPILED, Sels).

name() -> ?M:elements(?NAMES).
sel() -> ?M:elements(?SELS).
sels() -> ?M:bind(?M:list(sel()), fun lists:usort/1).

initial_state() ->
    #{classes => #{}, kills => #{}, stale => #{}, handles => []}.

command(#{handles := Handles}) ->
    Readers = [
        {3, ?M:call(?MODULE, lookup, [name()])},
        {2, ?M:call(?MODULE, responds, [name(), sel()])},
        {2, ?M:call(?MODULE, method_at, [name(), sel()])},
        {2, ?M:call(?MODULE, resolve, [name()])}
    ],
    HeldReaders =
        case Handles of
            [] ->
                [];
            _ ->
                H = ?M:elements([Handle || {Handle, _, _} <- Handles]),
                [
                    {2, ?M:call(?MODULE, class_methods, [H])},
                    {2, ?M:call(?MODULE, class_local_methods, [H])},
                    {2, ?M:call(?MODULE, class_includes, [H, sel()])}
                ]
        end,
    ?M:frequency(
        [
            {4, ?M:call(?MODULE, define, [name(), sels()])},
            {2, ?M:call(?MODULE, redefine, [name(), sels()])},
            {2, ?M:call(?MODULE, remove, [name()])},
            {2, ?M:call(?MODULE, kill, [name()])}
        ] ++ Readers ++ HeldReaders
    ).

precondition(#{kills := Kills}, {call, _, kill, [N]}) ->
    maps:get(N, Kills, 0) < ?MAX_KILLS;
%% EXCLUDED, contract undecided (BT-6432): a read through a class object whose process
%% crashed and whose class was then removed (the status `lost`). The answer depends on
%% whether the pid's reverse index entry has been purged yet: the current row, `[]`, or
%% an exit `noproc`. Only handles with a decided answer are generated.
precondition(#{handles := Handles, classes := C}, {call, _, F, [H | _]}) when
    F =:= class_methods; F =:= class_local_methods; F =:= class_includes
->
    case lists:keyfind(H, 1, Handles) of
        {H, N, live} -> maps:is_key(N, C);
        {H, N, crashed} -> maps:is_key(N, C);
        {H, _, removed} -> true;
        _ -> false
    end;
precondition(_, _) ->
    true.

next_state(S = #{classes := C, stale := St}, _R, {call, _, define, [N, Sels]}) ->
    S#{classes := C#{N => sels_of(N, Sels)}, stale := maps:remove(N, St)};
next_state(S = #{classes := C, stale := St}, _R, {call, _, redefine, [N, Sels]}) ->
    case C of
        #{N := _} -> S#{classes := C#{N => sels_of(N, Sels)}, stale := maps:remove(N, St)};
        _ -> S
    end;
next_state(S = #{classes := C, stale := St, handles := Hs}, _R, {call, _, remove, [N]}) ->
    S#{
        classes := maps:remove(N, C),
        stale := maps:remove(N, St),
        handles := [
            case {HN, Status} of
                {N, live} -> {H, HN, removed};
                {N, crashed} -> {H, HN, lost};
                _ -> Handle
            end
         || Handle = {H, HN, Status} <- Hs
        ]
    };
next_state(S = #{classes := C, kills := K, stale := St, handles := Hs}, _R, {call, _, kill, [N]}) ->
    case C of
        #{N := Before} ->
            %% A backed class restarts from its module, and a handle to the crashed pid
            %% still reads that class's row. An unbacked class is removed by the monitor.
            Hs1 = [
                case {HN, Status} of
                    {N, live} -> {H, HN, killed_status(N)};
                    {N, crashed} -> {H, HN, killed_status(N)};
                    _ -> Handle
                end
             || Handle = {H, HN, Status} <- Hs
            ],
            %% The killed incarnation's row stays readable by a held class object
            %% until the restart replaces it (the nightly form).
            S1 = S#{
                handles := Hs1,
                kills := K#{N => maps:get(N, K, 0) + 1},
                stale := St#{N => lists:usort([Before | maps:get(N, St, [])])}
            },
            case backed(N) of
                true -> S1#{classes := C#{N => maps:get(N, ?COMPILED)}};
                false -> S1#{classes := maps:remove(N, C)}
            end;
        _ ->
            S
    end;
next_state(S = #{classes := C, handles := Hs}, R, {call, _, resolve, [N]}) ->
    case C of
        #{N := _} -> S#{handles := [{R, N, live} | Hs]};
        _ -> S
    end;
next_state(S, _R, _Call) ->
    S.

postcondition(_S, {call, _, define, _}, R) ->
    R =:= ok;
postcondition(#{classes := C}, {call, _, redefine, [N, _]}, R) ->
    case C of
        #{N := _} -> R =:= ok;
        _ -> R =:= not_found
    end;
postcondition(_S, {call, _, remove, _}, R) ->
    R =:= ok;
%% Two killers may both find the process alive: a kill has no postcondition.
postcondition(_S, {call, _, kill, _}, _R) ->
    true;
postcondition(#{classes := C}, {call, _, lookup, [N]}, R) ->
    is_pid(R) =:= maps:is_key(N, C);
postcondition(#{classes := C}, {call, _, responds, [N, Sel]}, R) ->
    case C of
        #{N := Sels} -> R =:= lists:member(Sel, Sels);
        _ -> R =:= false
    end;
postcondition(#{classes := C}, {call, _, method_at, [N, Sel]}, R) ->
    case C of
        #{N := Sels} -> R =:= {ok, lists:member(Sel, Sels)};
        _ -> R =:= not_found
    end;
postcondition(#{classes := C}, {call, _, resolve, [N]}, R) ->
    (R =/= undefined) =:= maps:is_key(N, C);
postcondition(S, {call, _, class_methods, [H]}, R) ->
    held(S, H, fun(Sels) -> {ok, Sels} end, R, exact);
postcondition(S, {call, _, class_local_methods, [H]}, R) ->
    held(S, H, fun(Sels) -> {ok, Sels} end, R, row);
postcondition(S, {call, _, class_includes, [H, Sel]}, R) ->
    held(S, H, fun(Sels) -> {ok, lists:member(Sel, Sels)} end, R, row).

%% A reader that holds a class object holds a pid. For a pid whose class was removed
%% deliberately (`removed`), the reverse index is purged and the read exits `noproc`,
%% which `read_published/3` documents (finding 6 of the evidence: a contract gap, not a
%% runtime bug). Otherwise it answers what the model has now. A row reader (`row`) may
%% in the nightly form also answer from the killed incarnation's row (`stale`) until the
%% restart replaces it; `allMethods` (`exact`) walks by name and recovers the class.
held(#{classes := C, stale := St, handles := Hs}, H, Answer, R, Kind) ->
    case lists:keyfind(H, 1, Hs) of
        {H, _, removed} ->
            R =:= {exit, noproc};
        {H, N, _} ->
            Now = [Answer(maps:get(N, C))],
            Window =
                case {form(), Kind} of
                    {recovery_window, row} -> [Answer(Sels) || Sels <- maps:get(N, St, [])];
                    _ -> []
                end,
            lists:member(R, Now ++ Window)
    end.

%%% ===========================================================================
%%% The calls the commands make
%%% ===========================================================================

%% `ClassInfo` of a pool class. A backed class names its module, as the compiler does.
info(Name, Sels) ->
    Base = #{
        superclass => none,
        instance_methods => maps:from_list([{S, #{arity => 0}} || S <- Sels]),
        class_methods => #{}
    },
    case maps:find(Name, ?MODS) of
        {ok, Mod} -> Base#{module => Mod};
        error -> Base
    end.

%%% ---------------------------------------------------------------------------
%%% Excluded sequences (ADR 0162, decision 6)
%%%
%%% A runtime bug or an undecided contract is filed as its own issue, and the sequence
%%% is not generated until it is settled. Two commands on one class name are kept apart
%%% by a named lock; only the pairs listed here are, so every other overlap still runs.
%%% The locks are always taken in the order of `?LOCK_ORDER`, so they cannot deadlock.
%%% ---------------------------------------------------------------------------

%% EXCLUDED, contract undecided (BT-6432): a read through a held class object that
%% overlaps a `define` of the same class. A define that re-creates a removed class
%% changes what the old pid's read answers (`noproc`, or the new class's row through the
%% reverse index). Lock `read_define`: the held-object readers, `define`.
%%
%% EXCLUDED, contract undecided (BT-6444): a `define` that overlaps a `remove` of the same
%% class. A reload that meets the removal in flight (`class_being_removed`) answers
%% `{error, update_class, ...}`; the decision is that it waits for the removal and starts
%% the class fresh. Lock `define_remove`: `define`, `remove`.
%%
%% EXCLUDED, contract undecided (BT-6436 finding): `lookup` (`ensure_class/1`) that
%% overlaps a `kill` of the same class answers `undefined` while the class is between its
%% death and its restart, and the model says the class exists. Found once branches start
%% together (the real-time check's runner). Lock `read_kill`: `lookup`, `resolve` (the same `ensure_class/1`, BT-6467), `kill`. The held
%% readers that exit `normal` instead of `noproc` are read as `noproc` in `held_call/1`.
-define(LOCK_ORDER, [read_kill, read_define, define_remove]).

excluding(Name, Locks, Fun) ->
    Ordered = [L || L <- ?LOCK_ORDER, lists:member(L, Locks)],
    Locked = lists:foldr(
        fun(Lock, Inner) ->
            fun() -> global:trans({{?MODULE, Lock, Name}, self()}, Inner, [node()]) end
        end,
        Fun,
        Ordered
    ),
    Locked().

%% The class builder's own start-or-update, which is what a reload runs
%% (`beamtalk_class_builder:start_or_update/2`, exported for tests).
define(Name, Sels) ->
    excluding(Name, [read_define, define_remove], fun() -> define(Name, Sels, retry) end).

%% `start_or_update/2` retries a start that was killed once (BT-6433). A kill command that
%% follows another kill of the same class can kill the retry too; the contract is then
%% `{error, start, killed}` with no class left behind (no row, no process). The command
%% checks that, and defines again, so a define overlapping kills still answers `ok` once
%% the kills are over, which is what the model says.
define(Name, Sels, Again) ->
    case beamtalk_class_builder:start_or_update(Name, info(Name, Sels)) of
        {ok, _Pid} ->
            ok;
        {error, start, killed} when Again =:= retry ->
            case
                beamtalk_class_registry:whereis_class(Name) =:= undefined andalso
                    beamtalk_class_metadata:lookup_owner(Name) =:= not_found
            of
                true -> define(Name, Sels, no_retry);
                false -> {start_or_update, {error, start, killed, class_left_behind}}
            end;
        Other ->
            {start_or_update, Other}
    end.

redefine(Name, Sels) ->
    case update(Name, info(Name, Sels)) of
        {ok, _} -> ok;
        not_found -> not_found;
        Other -> {update_class, Other}
    end.

%% `update_class/2` documents two answers for a class that is not there:
%% `class_not_found` when there is no row, and `class_unavailable` when the class has a
%% row and "cannot be recovered". A killed class that has no backing module is the
%% second answer until the monitor removes its row (BT-4646), so in the recovery window
%% (`{no_module_for_class, Name}`, or `{module_less_class_removed, Name}` once the
%% monitor has removed it; both are documented on `beamtalk_class_registry:restart_class/1`)
%% the class is not found for the model's purposes.
%% This is a contract gap, not a runtime bug (decision 6): the function's own
%% documentation lists this answer.
update(Name, Info) ->
    case beamtalk_object_class:update_class(Name, maps:remove(module, Info)) of
        {error, {class_not_found, Name}} -> not_found;
        {error, {class_unavailable, Name, {no_module_for_class, Name}}} -> not_found;
        {error, {class_unavailable, Name, {module_less_class_removed, Name}}} -> not_found;
        %% A removal that has marked the class (BT-6427) and not yet finished: the class
        %% is on its way out, which `restart_class/1` documents as `class_being_removed`.
        {error, {class_unavailable, Name, {class_being_removed, Name}}} -> not_found;
        Other -> Other
    end.

remove(Name) ->
    excluding(Name, [define_remove], fun() -> remove_class(Name) end).

%% The runtime's removal order: unwatch, then the class removal's own stop
%% (`stop_class_gen_server/2`, which tolerates a class that dies first, BT-6420). A class
%% that is already dead has its registration removed directly, as that stop does.
remove_class(Name) ->
    %% `removeFromSystem` marks the class first (BT-6427), so that a lazy restart that is
    %% part-way through cannot revive it, and unmarks when the removal is done.
    ok = beamtalk_class_removal:mark(Name),
    try
        ok = beamtalk_class_monitor:unwatch(Name),
        case beamtalk_class_registry:whereis_class(Name) of
            Pid when is_pid(Pid) ->
                beamtalk_behaviour_intrinsics:stop_class_gen_server(Name, Pid);
            undefined ->
                %% A restart can register the name between the look-up and the teardown:
                %% stop the replacement, as the runtime's own removal does.
                case
                    beamtalk_object_class_teardown:remove_dead_class_registration(
                        Name, maps:get(Name, ?MODS, undefined)
                    )
                of
                    {alive, Revived} ->
                        beamtalk_behaviour_intrinsics:stop_class_gen_server(Name, Revived);
                    _ ->
                        ok
                end
        end
    after
        beamtalk_class_removal:unmark(Name)
    end.

kill(Name) ->
    excluding(Name, [read_kill], fun() -> kill_class(Name) end).

kill_class(Name) ->
    case beamtalk_class_registry:whereis_class(Name) of
        Pid when is_pid(Pid) ->
            ok = beamtalk_test_proc:kill_and_wait(Pid),
            case form() of
                settled -> settle(Name, Pid);
                recovery_window -> ok
            end;
        undefined ->
            ok
    end.

%% The pull-request form: return once the class is a live (new) process again, or its
%% row is gone. Nothing here resolves the class, so only the monitor restarts it.
settle(Name, Old) ->
    beamtalk_test_wait:until(fun() ->
        case beamtalk_class_registry:whereis_class(Name) of
            Pid when is_pid(Pid) -> Pid =/= Old;
            undefined -> beamtalk_class_metadata:lookup_owner(Name) =:= not_found
        end
    end).

lookup(Name) ->
    excluding(Name, [read_kill], fun() -> beamtalk_class_registry:ensure_class(Name) end).

%% `Foo respondsTo:`: the runtime resolves the name itself.
responds(Name, Sel) ->
    beamtalk_behaviour_intrinsics:classCanUnderstandFromName(Name, Sel).

%% `Foo >> #sel`: the runtime resolves the name itself; an unknown class raises.
method_at(Name, Sel) ->
    try beamtalk_method_resolver:resolve(Name, Sel) of
        nil -> {ok, false};
        _Method -> {ok, true}
    catch
        error:Raised -> raised_not_found(Raised)
    end.

%% The raise `>>` makes for a class that is not there: a `does_not_understand` error.
%% Anything else is not an answer the model knows, so it re-raises.
raised_not_found(#{error := #beamtalk_error{kind = does_not_understand}}) -> not_found;
raised_not_found(Other) -> erlang:error(Other).

%% Resolve: the class object (a pid in a tuple) a caller would hold.
resolve(Name) ->
    excluding(Name, [read_kill], fun() ->
        case beamtalk_class_registry:ensure_class(Name) of
            undefined -> undefined;
            Pid -> beamtalk_class_object:new(Name, Pid)
        end
    end).

%% `allMethods` walks the hierarchy BY NAME (`ensure_class/1`), so it is a by-name reader
%% after the first step: it recovers a killed class, and it does not answer from the
%% killed incarnation's row. A class that is gone answers `[]` or exits `noproc`
%% depending on whether the monitor has purged the pid's reverse index yet, which the
%% runtime does not decide (BT-6432): the command needs a class that exists.
class_methods(Obj) ->
    {?BT_CLASS_OBJECT_TAG, Name, _Pid} = Obj,
    excluding(Name, [read_define], fun() ->
        held_call(fun() -> lists:usort(beamtalk_behaviour_intrinsics:classMethods(Obj)) end)
    end).

class_local_methods(Obj) ->
    {?BT_CLASS_OBJECT_TAG, Name, _Pid} = Obj,
    excluding(Name, [read_define], fun() ->
        held_call(fun() -> lists:usort(beamtalk_behaviour_intrinsics:classLocalMethods(Obj)) end)
    end).

class_includes(Obj, Sel) ->
    {?BT_CLASS_OBJECT_TAG, Name, _Pid} = Obj,
    excluding(Name, [read_define], fun() ->
        held_call(fun() -> beamtalk_behaviour_intrinsics:classIncludesSelector(Obj, Sel) end)
    end).

%% The documented exit of a read by a pid that has no row (`read_published/3`).
held_call(Fun) ->
    try Fun() of
        Answer -> {ok, Answer}
    catch
        exit:{noproc, _} -> {exit, noproc};
        %% BT-6436 finding (ADR 0162 decision 6, contract undecided): a reader that is inside
        %% `gen_server:call/2` on a class that is removed at that moment exits `normal`, not
        %% `noproc`. Read as the same answer until the contract says which.
        exit:{normal, {gen_server, call, _}} -> {exit, noproc}
    end.
