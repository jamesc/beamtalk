%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_ets_heir).
-behaviour(gen_server).

%%% **DDD Context:** Object System Context

-moduledoc """
Dedicated `{heir, ...}` process for every runtime ETS table (BT-3787).

An ETS table dies with its owner unless it names an heir. The runtime's tables
are created by whichever process first needs them — the application master,
`beamtalk_class_registrar`, `beamtalk_trace_store`, `beamtalk_announcements`, or (in
tests) an EUnit process — so each one names this process as its heir and
survives its owner's death.

Why not `beamtalk_runtime_sup`: an OTP `supervisor`'s `handle_info/2` is fixed
in `supervisor.erl` and logs every unknown message, including
`{'ETS-TRANSFER', ...}`, at error level, and a supervisor can never hand a
table back. This process accepts the transfer quietly (debug level) and hands
a table back to a restarting owner through `reclaim/1`.

Started as the first child of `beamtalk_runtime_sup`, before any child that
creates a table. It holds no state of its own and does no work beyond owning
tables, so it has nothing to crash on. If it is killed from outside anyway,
two things are lost: every table it currently holds (inherited from a crashed
owner and not yet reclaimed, or created by `ensure_heir_owned_table/2`) is
destroyed, and the boot tables owned by the app master (class registry,
metadata, protocol tables) lose their heir permanently, because `adopt_owned_tables/0` runs once at app start and
`maybe_set_heir/1` is a no-op for any caller that does not own the table. The
tables of live restartable owners (trace store, announcements bus) are in the
same position until those owners next restart, so the crash that triggers that
restart loses their data. Recovery is a runtime restart.

A table that must never belong to whichever process first needs it is created by
this process itself (`ensure_heir_owned_table/2`), at any time after boot.

The shared helpers — `heir_option/0`, `maybe_set_heir/1`, `ensure_table/2`,
`ensure_shared_table/2` and `ensure_heir_owned_table/2` — are the one place the
runtime decides a table's owner and heir.
""".

-include_lib("kernel/include/logger.hrl").

%% API
-export([
    start_link/0,
    heir_option/0,
    maybe_set_heir/1,
    adopt_owned_tables/0,
    reclaim/1,
    drop/1,
    drop_later/1,
    ensure_table/2,
    ensure_shared_table/2,
    ensure_heir_owned_table/2
]).
%% gen_server callbacks
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc "Start the heir process (called by beamtalk_runtime_sup).".
-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc "The heir process's pid, or `undefined` when it is not running.".
-spec heir_pid() -> pid() | undefined.
heir_pid() ->
    whereis(?MODULE).

-doc """
Return the ETS `{heir, ...}` option for a new table: `[{heir, Pid, undefined}]`
when the heir process is running, `[]` otherwise.

Before the heir exists (early boot from `beamtalk_runtime_app:start/2`, or a
test without the runtime app) the table is created without an heir and owned
by the caller; `maybe_set_heir/1` adds the heir once the process is up.
""".
-spec heir_option() -> [{heir, pid(), undefined}].
heir_option() ->
    case heir_pid() of
        undefined -> [];
        Pid -> [{heir, Pid, undefined}]
    end.

-doc """
Retroactively set the heir on an existing table if it is not set.

Only the table owner can call `ets:setopts/2`, so this is a no-op unless the
caller owns `Table`; the owner sets it on its own next `ensure_*` call. Also a
no-op when the heir process is not running, or when the caller *is* the heir
(a process cannot be heir of its own table).
""".
-spec maybe_set_heir(ets:table()) -> ok.
maybe_set_heir(Table) ->
    case heir_pid() of
        undefined ->
            ok;
        HeirPid ->
            case ets:info(Table, heir) of
                HeirPid ->
                    ok;
                _ ->
                    Self = self(),
                    case ets:info(Table, owner) of
                        Self when Self =/= HeirPid ->
                            try
                                ets:setopts(Table, {heir, HeirPid, undefined})
                            catch
                                %% Heir died between whereis and setopts (TOCTOU).
                                error:badarg -> ok
                            end,
                            ok;
                        _ ->
                            ok
                    end
            end
    end.

-doc """
Make the heir process the heir of every ETS table the caller owns.

Called once by `beamtalk_runtime_app:start/2` after `beamtalk_runtime_sup` is
up: every table the app master created before the heir existed (class registry,
metadata, protocol registry, supervisor tables) gets the heir in
one pass, without a hand-kept list of table names to fall out of date.
""".
-spec adopt_owned_tables() -> ok.
adopt_owned_tables() ->
    Self = self(),
    lists:foreach(
        fun(Table) ->
            case ets:info(Table, owner) of
                Self -> maybe_set_heir(Table);
                _ -> ok
            end
        end,
        ets:all()
    ).

-doc """
Ask the heir to hand `Table` back to the calling process with
`ets:give_away/3`.

For an owner that restarts and expects its tables back (`beamtalk_trace_store`,
`beamtalk_announcements`). Returns `ok` once the caller owns the table — it
then receives `{'ETS-TRANSFER', Table, HeirPid, reclaimed}`. Returns
`{error, not_owner}` when the heir does not own `Table` (it was never handed
over, or another process owns it), and `{error, no_heir}` when the heir is not
running. The heir option is a table property, so it survives the hand-back.
""".
-spec reclaim(atom()) -> ok | {error, not_owner | no_heir}.
reclaim(Table) ->
    case heir_pid() of
        undefined ->
            {error, no_heir};
        HeirPid when HeirPid =:= self() ->
            {error, not_owner};
        _HeirPid ->
            beamtalk_call_failure:tolerate_gone(
                fun() -> gen_server:call(?MODULE, {reclaim, Table}) end,
                {error, no_heir},
                #{stopping => true}
            )
    end.

-doc """
Delete `Table` if the heir owns it: a table inherited from a process that crashed and that
nothing will take back. `{error, not_owner}` when another process owns it or it is gone.
""".
-spec drop(ets:table()) -> ok | {error, not_owner | no_heir}.
drop(Table) ->
    beamtalk_call_failure:tolerate_gone(
        fun() -> gen_server:call(?MODULE, {drop, Table}) end,
        {error, no_heir},
        #{stopping => true}
    ).

-doc """
`drop/1` for a caller that must not wait for the heir (`beamtalk_class_registrar`). A heir that is
gone, or dies first, takes the table with it.
""".
-spec drop_later(ets:table()) -> ok.
drop_later(Table) ->
    gen_server:cast(?MODULE, {drop, Table}).

-doc """
Create a named table owned by the caller, or take it back from the heir.

For a restartable owner: when `Name` does not exist it is created with `Opts`
plus `heir_option/0`; when it does (it survived the previous owner's death
under the heir) the caller reclaims it, so the table follows the live owner
and the heir can inherit it again on the next crash. The heir is
(re)set either way. A table owned by some other process is left where it is —
the tables are `public`, so reads and writes still work.
""".
-spec ensure_table(atom(), [term()]) -> ok.
ensure_table(Name, Opts) ->
    case ets:whereis(Name) of
        undefined -> create_table(Name, Opts);
        _Tid -> claim_existing(Name, Opts)
    end.

%% The table exists: take it back from the heir (unless the caller owns it) and
%% make sure it still has the heir.
-spec claim_existing(atom(), [term()]) -> ok.
claim_existing(Name, Opts) ->
    %% Skip the round-trip to the heir when this process already owns
    %% the table (e.g. a hot code upgrade on a live owner).
    _ =
        case ets:info(Name, owner) =:= self() of
            true -> ok;
            false -> reclaim_awaiting_exit(Name)
        end,
    %% BT-6131: the heir can exit while the call is in flight (the
    %% runtime supervisor shutting down), and the tables it owned go
    %% with it. `reclaim_awaiting_exit/1` returns only once such a
    %% heir is gone, so look again: carrying on would leave the caller
    %% alive without the table.
    case ets:whereis(Name) of
        undefined -> create_table(Name, Opts);
        _Tid2 -> maybe_set_heir(Name)
    end.

%% `reclaim/1`, and when the heir that owned `Name` fails to answer because it
%% is exiting, wait for its `'DOWN'`. A process loses its registered name
%% before ERTS deletes its tables, so `{error, no_heir}` alone does not mean
%% the tables are already gone; the `'DOWN'` does.
-spec reclaim_awaiting_exit(atom()) -> ok | {error, not_owner | no_heir}.
reclaim_awaiting_exit(Name) ->
    Owner = ets:info(Name, owner),
    case heir_pid() of
        Owner when is_pid(Owner) ->
            MRef = erlang:monitor(process, Owner),
            Result = reclaim(Name),
            case Result of
                {error, no_heir} ->
                    receive
                        {'DOWN', MRef, process, Owner, _} -> ok
                    after 5000 ->
                        erlang:demonitor(MRef, [flush])
                    end;
                _ ->
                    erlang:demonitor(MRef, [flush])
            end,
            Result;
        _ ->
            reclaim(Name)
    end.

-spec create_table(atom(), [term()]) -> ok.
create_table(Name, Opts) ->
    try
        _ = ets:new(Name, Opts ++ heir_option()),
        ok
    catch
        %% BT-6417: another process created `Name` between the caller's
        %% `ets:whereis/1` and here (two claimants of one name). Claim the
        %% table that now exists, as if it had been there all along. A
        %% `badarg` that leaves no such table is a real one (bad options).
        error:badarg:Stack ->
            case ets:whereis(Name) of
                undefined -> erlang:raise(error, badarg, Stack);
                _Tid -> claim_existing(Name, Opts)
            end
    end.

-doc """
Create a named table, or adopt one that already exists (BT-4891).

For the boot tables that any process may create first and that are never
reclaimed from the heir (class registry, metadata, protocol registry, ...).
When `Name` does not exist it is created with `Opts` plus `heir_option/0`;
losing a creation race to another process (`ets:new/2` raises `badarg`) is
tolerated, because the winner's table is the same table. When it already
exists the heir is set if the caller owns it and the heir is not already the
running heir process (`maybe_set_heir/1`).

Unlike `ensure_table/2` this never reclaims the table from the heir.
""".
-spec ensure_shared_table(atom(), [term()]) -> ok.
ensure_shared_table(Name, Opts) ->
    case ets:whereis(Name) of
        undefined ->
            try
                _ = ets:new(Name, Opts ++ heir_option()),
                ok
            catch
                error:badarg -> ok
            end;
        _Tid ->
            maybe_set_heir(Name)
    end.

-doc """
Create a named table owned by the heir process itself, unless it exists.

For a table made on first use by a process that must not own it, not even until
its own death (`beamtalk_atomic_counter`, ADR 0167 §4). It works at any time
after boot, so also for code hot loaded into a running node. `Opts` must make
the table `named_table`, and `public` if anyone else writes it. Answers
`{error, no_heir}` when the heir is not running, and `{error, badarg}` when
`ets:new/2` refuses `Opts`.
""".
-spec ensure_heir_owned_table(atom(), [term()]) -> ok | {error, no_heir | badarg}.
ensure_heir_owned_table(Name, Opts) ->
    case ets:whereis(Name) of
        undefined ->
            beamtalk_call_failure:tolerate_gone(
                fun() -> gen_server:call(?MODULE, {create_table, Name, Opts}) end,
                {error, no_heir},
                #{stopping => true}
            );
        _Tid ->
            ok
    end.

%%% ============================================================================
%%% gen_server callbacks
%%% ============================================================================

init([]) ->
    beamtalk_logging_config:set_domain(runtime),
    {ok, #{}}.

handle_call({reclaim, Table}, {CallerPid, _Tag}, State) ->
    Reply =
        case ets:info(Table, owner) =:= self() of
            true ->
                try ets:give_away(Table, CallerPid, reclaimed) of
                    true ->
                        ?LOG_DEBUG("ETS heir handed table back", #{
                            table => Table, to => CallerPid
                        }),
                        ok
                catch
                    %% Caller died while the call was in flight.
                    error:badarg -> {error, not_owner}
                end;
            false ->
                {error, not_owner}
        end,
    {reply, Reply, State};
handle_call({drop, Table}, _From, State) ->
    {reply, drop_owned(Table), State};
handle_call({create_table, Name, Opts}, _From, State) ->
    %% A bad request must never crash this process: its tables would go with it.
    Reply =
        try ets:new(Name, Opts) of
            _ -> ok
        catch
            error:badarg ->
                %% Another process created it first, or the options are bad.
                case ets:whereis(Name) of
                    undefined -> {error, badarg};
                    _Tid -> ok
                end
        end,
    {reply, Reply, State};
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast({drop, Table}, State) ->
    _ = drop_owned(Table),
    {noreply, State};
handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info({'ETS-TRANSFER', Table, FromPid, _HeirData}, State) ->
    ?LOG_DEBUG("ETS heir inherited table", #{table => Table, from => FromPid}),
    {noreply, State};
handle_info(_Info, State) ->
    {noreply, State}.

-spec drop_owned(ets:table()) -> ok | {error, not_owner}.
drop_owned(Table) ->
    case ets:info(Table, owner) =:= self() of
        true ->
            true = ets:delete(Table),
            ok;
        false ->
            {error, not_owner}
    end.
