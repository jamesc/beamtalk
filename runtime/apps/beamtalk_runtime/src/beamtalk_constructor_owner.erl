%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_constructor_owner).
-behaviour(gen_server).

%%% **DDD Context:** Object System Context

-moduledoc """
The constructor owner of a class (ADR 0167 §4): the process that runs, and so owns the
resources of, a class-side constructor that is not proven to create nothing tied to the
process that runs it (`new`, `new:`, `startLink`, `startLink:`).

There is at most one owner in use per class. It is started the first time such a constructor
of the class runs (`ensure/1`, under `beamtalk_constructor_owner_sup`) and lives until the
class is removed or the node stops, so an ETS table, a port or a linked process a constructor
made outlives the caller. A class whose constructors all run in the caller never gets one.

## What an owner does with a constructor

- It mirrors the caller's session context, group leader and pid for the call
  (`beamtalk_class_session:with_caller/3`).
- An error is the caller's: it is answered, and the owner goes on.
- It traps exits. The exit of a process a constructor linked is logged and dropped.
- An ETS table the constructor made, and gave no heir, gets `beamtalk_ets_heir` as its heir,
  so it also survives a crash of the owner.
- A constructor of the same class that the running one makes runs directly
  (`is_owner_of/1`), without a call back into the busy owner.

A constructor of another class runs in that class's owner. Two classes whose constructors
each construct the other wait for one another until the call times out.

## Registry

`?TABLE`, owned by the ETS heir, holds everything that must outlive an owner:

- `{ClassName, Pid}`: the owner in use;
- `{{owner, Pid}, ClassName}`: every live owner and its class. An owner reads its class from
  here, so a rename is a change of rows (`class_gone/1`). A class renamed to a name that
  already has an owner has two: the new name's stays in use and the other only holds what it
  made;
- `{{calls, ClassName}, N}`: the constructors run for the class (`stats/0`);
- `{{table, Tid}, ClassName}`: an ETS table that got the heir here, for the removal of the
  class.

## The class changes

- **Reloaded or redefined:** the owner stays, and the next constructor runs the new code.
- **Renamed:** the owner follows the class to its new name (`class_gone/1`).
- **Removed:** `stop_all/1` stops the owner and deletes the tables, before the class's code is
  unloaded. The links and the ports of the owner end with it.
- **Killed owner:** its links and ports end with it; its tables stay, with the heir. The next
  constructor starts another owner.
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

%% API
-export([
    start_link/1,
    lookup/1,
    registered/1,
    ensure/1,
    construct/4,
    is_owner_of/1,
    is_owner/0,
    owned_tables/0,
    owners/1,
    stop_all/1,
    responsive_timeout/0,
    class_gone/1,
    forget_gone_classes/0,
    stats/0,
    ensure_table/0
]).

%% gen_server callbacks
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).

-define(TABLE, beamtalk_constructor_owners).
%% The exit reason of an owner whose class is removed: its tables go too.
-define(CLASS_REMOVED, {shutdown, class_removed}).
%% How long an owner is idle before it looks for a table it may have missed
%% (`adopt_tables/1`).
-define(IDLE_SCAN_MS, 1000).
%% How long a removal waits for a constructor that runs (`responsive_timeout/0`).
-define(RESPONSIVE_TIMEOUT_MS, 5000).

-type class_name() :: atom().
-type stats() :: #{
    owners := non_neg_integer(),
    calls := non_neg_integer(),
    classes := #{class_name() => non_neg_integer()}
}.
-export_type([stats/0]).

%%====================================================================
%% API
%%====================================================================

-doc "Start the owner of `ClassName` (called by `beamtalk_constructor_owner_sup`).".
-spec start_link(class_name()) -> gen_server:start_ret().
start_link(ClassName) ->
    gen_server:start_link(?MODULE, ClassName, []).

-doc "The live owner of `ClassName`, if it has one.".
-spec lookup(class_name()) -> {ok, pid()} | not_found.
lookup(ClassName) ->
    case registered(ClassName) of
        {ok, Pid} = Found ->
            case is_process_alive(Pid) of
                true -> Found;
                false -> not_found
            end;
        not_found ->
            not_found
    end.

-doc """
The registered owner of `ClassName`, which may have died: for a caller that sends to it and
handles `noproc`. A liveness check here would wait until the owner has handled the signals the
caller sent it before, which is most of the cost of a constructor.
""".
-spec registered(class_name()) -> {ok, pid()} | not_found.
registered(ClassName) ->
    try ets:lookup(?TABLE, ClassName) of
        [{_, Pid}] -> {ok, Pid};
        [] -> not_found
    catch
        error:badarg -> not_found
    end.

-doc """
The owner of `ClassName`, started when it has none. `class_gone` when no class holds the
name, or its removal is running. `{error, noproc}` when the supervisor of the owners is not
running: before the runtime application has started it, or once it is stopping.
""".
-spec ensure(class_name()) -> {ok, pid()} | class_gone | {error, term()}.
ensure(ClassName) ->
    case lookup(ClassName) of
        {ok, _} = Found ->
            Found;
        not_found ->
            Started = beamtalk_call_failure:tolerate_gone(
                fun() -> beamtalk_constructor_owner_sup:start_child(ClassName) end,
                {error, noproc},
                #{stopping => true}
            ),
            case Started of
                {ok, Pid} when is_pid(Pid) -> {ok, Pid};
                %% `init/1` refused: the class is gone, or another caller's owner won.
                {ok, undefined} ->
                    case lookup(ClassName) of
                        {ok, _} = Found -> Found;
                        not_found -> class_gone
                    end;
                {error, Reason} ->
                    {error, Reason}
            end
    end.

-doc """
Run the constructor `Selector` of the class of `Owner` and answer its reply
(`beamtalk_class_constructor:run/4`; `no_method` or `gone` when nothing ran). Exits as `gen_server:call/3`
does.
""".
-spec construct(
    pid(), beamtalk_class_constructor:kind(), {atom(), list()}, timeout()
) -> {ok, term()} | {error, term()} | no_method | gone.
construct(Owner, Kind, {Selector, Args}, Timeout) ->
    gen_server:call(
        Owner,
        {construct, Kind, Selector, Args, beamtalk_class_session:caller_context()},
        Timeout
    ).

-doc "Whether the calling process is an owner of `ClassName`.".
-spec is_owner_of(class_name()) -> boolean().
is_owner_of(ClassName) ->
    owned_class() =:= {ok, ClassName}.

-doc "Whether the calling process is a constructor owner, of whatever class.".
-spec is_owner() -> boolean().
is_owner() ->
    owned_class() =/= not_found.

-doc "The ETS tables that the calling process owns. Looks at every table of the node.".
-spec owned_tables() -> [ets:table()].
owned_tables() ->
    Self = self(),
    [Table || Table <- ets:all(), ets:info(Table, owner) =:= Self].

-doc "Every live owner of `ClassName`: the one in use, and those a rename brought with it.".
-spec owners(class_name()) -> [pid()].
owners(ClassName) ->
    try
        [Pid || [Pid] <- ets:match(?TABLE, {{owner, '$1'}, ClassName}), is_process_alive(Pid)]
    catch
        error:badarg -> []
    end.

-doc """
Stop the owners of a class whose removal is marked (`beamtalk_class_removal:mark/1`), wait
for them, and delete the ETS tables its constructors made. No new owner starts meanwhile:
`init/1` sees the mark.

A constructor that is running is waited for, for `responsive_timeout/0` at most in all: it can
wait for the caller, or never end. `{error, timeout}` then, and its owner stays, with all it holds.
(Of the two owners that a class can have after a rename, the other may have ended.) An owner that
has begun to stop is waited for without a limit: it runs no constructor any more.
""".
-spec stop_all(class_name()) -> ok | {error, timeout}.
stop_all(ClassName) ->
    Deadline = erlang:monotonic_time(millisecond) + responsive_timeout(),
    stop_all(owners(ClassName), Deadline, ClassName).

-spec stop_all([pid()], integer(), class_name()) -> ok | {error, timeout}.
stop_all([], _Deadline, ClassName) ->
    forget(ClassName);
stop_all([Owner | Rest], Deadline, ClassName) ->
    case stop(Owner, Deadline) of
        ok -> stop_all(Rest, Deadline, ClassName);
        {error, timeout} = Error -> Error
    end.

%% The owner and the remover both claim the request, and the first one has it: the owner to stop,
%% the remover to give up. So a removal that gave up leaves an owner that goes on, however late
%% that one reads the request. (The one `gen_server:stop/3` sends is always obeyed.)
-spec stop(pid(), integer()) -> ok | {error, timeout}.
stop(Owner, Deadline) ->
    Ref = monitor(process, Owner),
    Request = atomics:new(1, []),
    gen_server:cast(Owner, {class_removed, Request}),
    receive
        %% Whatever it died of: a constructor can kill it.
        {'DOWN', Ref, process, Owner, _Reason} -> ok
    after max(0, Deadline - erlang:monotonic_time(millisecond)) ->
        case claim(Request) of
            true ->
                demonitor(Ref, [flush]),
                {error, timeout};
            false ->
                receive
                    {'DOWN', Ref, process, Owner, _Reason} -> ok
                end
        end
    end.

%% Whether this process is the first to claim the request.
-spec claim(atomics:atomics_ref()) -> boolean().
claim(Request) ->
    atomics:exchange(Request, 1, 1) =:= 0.

-doc """
How long (ms) the removal of a class waits for a constructor of the class that is running: 5000
unless the `beamtalk_runtime` application variable `class_responsive_timeout_ms` says
otherwise. The override is for tests (BT-6081); nothing sets it in production.
""".
-spec responsive_timeout() -> pos_integer().
responsive_timeout() ->
    application:get_env(beamtalk_runtime, class_responsive_timeout_ms, ?RESPONSIVE_TIMEOUT_MS).

-doc """
`ClassName` has lost its row other than by `removeFromSystem`. After a rename its owners,
their tables and the call count go to the class's new name; otherwise the owners are told to
stop, without waiting for them. Called once the row is gone, so an owner that is starting for the
old name is either seen here or refuses itself.
""".
-spec class_gone(class_name()) -> ok.
class_gone(ClassName) ->
    case beamtalk_class_registry:current_name(ClassName) of
        {ok, ClassName} -> ok;
        {ok, NewName} -> move(ClassName, NewName);
        not_found -> retire(ClassName)
    end.

-doc """
`class_gone/1` for every class that has an owner or a table here and has lost its row: a new
registrar does this for the removal that the one before it did not finish.
""".
-spec forget_gone_classes() -> ok.
forget_gone_classes() ->
    try
        Owned = ets:match(?TABLE, {{owner, '_'}, '$1'}),
        Made = ets:match(?TABLE, {{table, '_'}, '$1'}),
        lists:foreach(fun class_gone/1, lists:usort(lists:append(Owned ++ Made)))
    catch
        %% No registry: no class ever had an owner.
        error:badarg -> ok
    end.

-doc """
How many owners are alive and how many constructors they have run, in all and per class.
Read from the registry: no owner is asked, so a busy one does not hold it up.
""".
-spec stats() -> stats().
stats() ->
    try
        Classes = maps:from_list(
            [{Name, N} || [Name, N] <- ets:match(?TABLE, {{calls, '$1'}, '$2'})]
        ),
        Owners = [
            Pid
         || [Pid] <- ets:match(?TABLE, {{owner, '$1'}, '_'}), is_process_alive(Pid)
        ],
        #{
            owners => length(Owners),
            calls => lists:sum(maps:values(Classes)),
            classes => Classes
        }
    catch
        error:badarg -> #{owners => 0, calls => 0, classes => #{}}
    end.

-doc "Create the registry, owned by the ETS heir.".
-spec ensure_table() -> ok | {error, no_heir | badarg}.
ensure_table() ->
    beamtalk_ets_heir:ensure_heir_owned_table(?TABLE, [
        named_table, public, set, {read_concurrency, true}
    ]).

%%====================================================================
%% gen_server callbacks
%%====================================================================

init(ClassName) ->
    process_flag(trap_exit, true),
    beamtalk_logging_config:set_domain(runtime),
    case ensure_table() of
        ok ->
            case lookup(ClassName) of
                {ok, _Another} -> ignore;
                not_found -> register_owner(ClassName)
            end;
        {error, Reason} ->
            {stop, Reason}
    end.

%% Written before the class is looked at: a removal marks the class before it looks for
%% owners, and a rename drops the row before it does, so one of the two sees the other.
register_owner(ClassName) ->
    drop_dead_owners(),
    true = ets:insert(?TABLE, [{{owner, self()}, ClassName}, {ClassName, self()}]),
    case
        beamtalk_class_metadata:lookup_module(ClassName) =:= not_found orelse
            beamtalk_class_removal:in_progress(ClassName)
    of
        true ->
            drop_rows(self()),
            ignore;
        false ->
            {ok, no_state}
    end.

handle_call(
    {construct, Kind, Selector, Args, Context}, {CallerPid, _Tag}, State
) ->
    {ok, ClassName} = owned_class(),
    TablesBefore = erlang:system_info(ets_count),
    Reply = beamtalk_class_session:with_caller(CallerPid, Context, fun() ->
        beamtalk_class_constructor:run(Kind, Selector, Args, ClassName)
    end),
    %% Read again: the class can have been renamed meanwhile, also by the constructor.
    {ok, NameNow} = owned_class(),
    _ = ets:update_counter(?TABLE, {calls, NameNow}, 1, {{calls, NameNow}, 0}),
    case erlang:system_info(ets_count) of
        TablesBefore ->
            %% A table that another process deleted meanwhile hides one made here, so look
            %% once the owner is idle.
            {reply, Reply, State, ?IDLE_SCAN_MS};
        _ ->
            ok = adopt_tables(NameNow),
            {reply, Reply, State}
    end;
%% What a process that the owner is waiting on asks before it removes the class
%% (`beamtalk_refactor_support:require_class_responsive/3`).
handle_call(class_name, _From, State) ->
    {ok, ClassName} = owned_class(),
    {reply, ClassName, State};
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast(class_removed, State) ->
    {stop, ?CLASS_REMOVED, State};
handle_cast({class_removed, Request}, State) ->
    case claim(Request) of
        true -> {stop, ?CLASS_REMOVED, State};
        %% The message ended a wait for the idle scan, so wait again.
        false -> {noreply, State, ?IDLE_SCAN_MS}
    end;
handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info(timeout, State) ->
    {ok, ClassName} = owned_class(),
    ok = adopt_tables(ClassName),
    {noreply, State};
handle_info({'EXIT', Pid, Reason}, State) ->
    log_linked_exit(Pid, Reason),
    %% The message ended a wait for the idle scan, so wait again.
    {noreply, State, ?IDLE_SCAN_MS};
handle_info(_Info, State) ->
    {noreply, State}.

terminate(?CLASS_REMOVED, _State) ->
    {ok, ClassName} = owned_class(),
    %% While this process is still on record as an owner: another owner that ends now leaves the
    %% tables of a recorded owner alone, and could not delete them.
    ok = drop_own_tables(ClassName),
    %% So is the count: once the owner in use is off the record, a class defined again can get
    %% an owner that counts for the new class.
    registered(ClassName) =:= {ok, self()} andalso drop_calls(ClassName),
    drop_rows(self()),
    %% The last owner takes the tables of killed owners with it. `stop_all/1` does this again
    %% for a class that has no owner left.
    case owners(ClassName) of
        [] -> forget_tables(ClassName, fun beamtalk_ets_heir:drop/1);
        _ -> ok
    end;
terminate(_Reason, _State) ->
    ok.

%%====================================================================
%% Registry
%%====================================================================

-spec owned_class() -> {ok, class_name()} | not_found.
owned_class() ->
    class_of(self()).

%% The class of the owner `Pid`; `not_found` for anything else.
-spec class_of(pid() | undefined) -> {ok, class_name()} | not_found.
class_of(Pid) ->
    try
        {ok, ets:lookup_element(?TABLE, {owner, Pid}, 2)}
    catch
        error:badarg -> not_found
    end.

%% The rows of owners that were killed.
-spec drop_dead_owners() -> ok.
drop_dead_owners() ->
    lists:foreach(
        fun([Pid]) -> is_process_alive(Pid) orelse drop_rows(Pid) end,
        ets:match(?TABLE, {{owner, '$1'}, '_'})
    ).

-spec drop_rows(pid()) -> ok.
drop_rows(Pid) ->
    case ets:take(?TABLE, {owner, Pid}) of
        [{_, ClassName}] -> true = ets:delete_object(?TABLE, {ClassName, Pid});
        [] -> true
    end,
    ok.

-spec retire(class_name()) -> ok.
retire(ClassName) ->
    case owners(ClassName) of
        %% The registrar comes here, and waits for nobody.
        [] -> forget(ClassName, fun beamtalk_ets_heir:drop_later/1);
        Pids -> lists:foreach(fun(Pid) -> gen_server:cast(Pid, class_removed) end, Pids)
    end.

%% Delete the tables the constructors of `ClassName` made, and everything known of it. The
%% class can be defined again meanwhile: a new owner keeps its rows, and those of its tables.
%% The count goes first, as deleting the tables takes a while and a new owner counts from 0.
-spec forget(class_name()) -> ok.
forget(ClassName) ->
    forget(ClassName, fun beamtalk_ets_heir:drop/1).

%% `HeirDrop` deletes a table that the heir has.
-spec forget(class_name(), fun((ets:tid()) -> term())) -> ok.
forget(ClassName, HeirDrop) ->
    try
        ok = drop_calls(ClassName),
        ok = forget_tables(ClassName, HeirDrop),
        drop_dead_owners()
    catch
        %% No registry: no class ever had an owner.
        error:badarg -> ok
    end.

-spec drop_calls(class_name()) -> ok.
drop_calls(ClassName) ->
    true = ets:delete(?TABLE, {calls, ClassName}),
    ok.

-spec forget_tables(class_name(), fun((ets:tid()) -> term())) -> ok.
forget_tables(ClassName, HeirDrop) ->
    lists:foreach(
        fun([Tid]) ->
            Owner = ets:info(Tid, owner),
            case class_of(Owner) of
                {ok, ClassName} when Owner =/= self() ->
                    ok;
                %% A constructor gave the table to the owner of another class: it is that
                %% class's now, and goes with it.
                {ok, Other} when Other =/= ClassName ->
                    record_table(Tid, Owner, Other);
                _ ->
                    ok = drop_table(Tid, HeirDrop),
                    ets:delete(?TABLE, {table, Tid})
            end
        end,
        ets:match(?TABLE, {{table, '$1'}, ClassName})
    ).

-spec drop_own_tables(class_name()) -> ok.
drop_own_tables(ClassName) ->
    lists:foreach(
        fun([Tid]) ->
            case ets:info(Tid, owner) =:= self() of
                true ->
                    true = ets:delete(Tid),
                    true = ets:delete(?TABLE, {table, Tid});
                false ->
                    ok
            end
        end,
        ets:match(?TABLE, {{table, '$1'}, ClassName})
    ).

%% A table a constructor gave to another process is that process's.
-spec drop_table(ets:tid(), fun((ets:tid()) -> term())) -> ok.
drop_table(Tid, HeirDrop) ->
    Self = self(),
    case ets:info(Tid, owner) of
        Self ->
            true = ets:delete(Tid),
            ok;
        undefined ->
            ok;
        _ ->
            _ = HeirDrop(Tid),
            ok
    end.

-spec move(class_name(), class_name()) -> ok.
move(OldName, NewName) ->
    try
        lists:foreach(
            fun(Pid) ->
                true = ets:insert(?TABLE, {{owner, Pid}, NewName}),
                true = ets:delete_object(?TABLE, {OldName, Pid}),
                case lookup(NewName) of
                    {ok, _InUse} -> ok;
                    not_found -> true = ets:insert(?TABLE, {NewName, Pid})
                end
            end,
            owners(OldName)
        ),
        lists:foreach(
            fun([Tid]) -> ets:insert(?TABLE, {{table, Tid}, NewName}) end,
            ets:match(?TABLE, {{table, '$1'}, OldName})
        ),
        case ets:take(?TABLE, {calls, OldName}) of
            [{_, N}] ->
                _ = ets:update_counter(?TABLE, {calls, NewName}, N, {{calls, NewName}, 0}),
                ok;
            [] ->
                ok
        end
    catch
        error:badarg -> ok
    end.

%%====================================================================
%% Resources of a constructor
%%====================================================================

%% Give every table this process owns, and that has no heir, the ETS heir, and record it. A
%% table whose constructor chose an heir keeps it. The rows of deleted tables go.
%%
%% This looks at every table of the node (about 77 µs for 319 tables, ADR 0167 §4), after each
%% constructor during which the node's table count changed: accepted, as only constructors that
%% are not proven to create nothing come here.
-spec adopt_tables(class_name()) -> ok.
adopt_tables(ClassName) ->
    lists:foreach(
        fun(Table) ->
            case ets:info(Table, heir) of
                none ->
                    %% In this order: an owner killed in between leaves the row of a table that
                    %% died with it, and not a table that nobody knows of.
                    ok = record_table(ets:info(Table, id), self(), ClassName),
                    beamtalk_ets_heir:maybe_set_heir(Table);
                _ ->
                    ok
            end
        end,
        owned_tables()
    ),
    lists:foreach(
        fun([Tid]) ->
            ets:info(Tid, owner) =:= undefined andalso ets:delete(?TABLE, {table, Tid})
        end,
        ets:match(?TABLE, {{table, '$1'}, ClassName})
    ).

%% A rename moves the owner's row and then the rows of the tables (`move/2`). One that ran since
%% `ClassName` was read has not seen this table's row, so the name is read again after it.
%% `not_found`: `Owner` is another process and has ended since.
-spec record_table(ets:tid(), pid(), class_name()) -> ok.
record_table(Tid, Owner, ClassName) ->
    true = ets:insert(?TABLE, {{table, Tid}, ClassName}),
    case class_of(Owner) of
        {ok, NewName} when NewName =/= ClassName -> record_table(Tid, Owner, NewName);
        _ -> ok
    end.

-spec log_linked_exit(pid() | port(), term()) -> ok.
log_linked_exit(Pid, Reason) ->
    {ok, ClassName} = owned_class(),
    Meta = #{class => ClassName, linked => Pid, reason => Reason},
    case beamtalk_class_registry:is_deliberate_stop(Reason) of
        true -> ?LOG_DEBUG("Process linked by a constructor ended", Meta);
        false -> ?LOG_WARNING("Process linked by a constructor crashed", Meta)
    end.
