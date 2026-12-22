%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_registry).

%%% **DDD Context:** Object System Context

-moduledoc """
Class registry and hierarchy management for Beamtalk.

Provides stateless lookup and hierarchy functions for the class system.
These functions don't require gen_server state and are used across many
runtime modules (dispatch, primitive, stdlib, beamtalk_interface, REPL).

Extracted from `beamtalk_object_class` for single-responsibility.

## Responsibilities

- Class process lookup via Erlang registry
- Class enumeration from the owners of the metadata rows
- Class hierarchy ETS table management
- Inheritance queries (inherits_from/2)
- Class-redefinition collision-warning tracking (record/drain)
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([
    whereis_class/1,
    all_classes/0,
    live_class_entries/0,
    user_classes/0,
    class_object_from_pid/1,
    resolve_class_object/1,
    backing_module/1,
    registry_name/1,
    registered_class_name/1,
    ensure_pg_started/0,
    ensure_class_warnings_table/0,
    record_class_collision_warning/3,
    drain_class_warnings_by_names/1,
    record_pending_load_error/2,
    drain_pending_load_errors_by_names/1,
    clear_pending_load_errors_by_names/1,
    validate_class_update/3,
    is_stdlib_module/1,
    is_bootstrap_stub_module/1,
    class_name_for_module/1,
    module_to_class_map/0,
    inherits_from/2,
    direct_subclasses/1,
    all_subclasses/1,
    class_object_tag/1,
    class_side_key_parse/1,
    get_method_return_type/2,
    get_class_method_return_type/2,
    restart_class/1,
    ensure_class/1,
    ensure_available/1,
    raise_if_down/1,
    raise_if_down/2,
    recover_class/1,
    in_class_process/0,
    ensure_available_for_row/1,
    ensure_class_for_row/1,
    is_deliberate_stop/1,
    is_gone_reason/1,
    call_resolved/4,
    ensure_pid_table/0,
    ensure_pending_errors_table/0,
    record_class_pid/2,
    class_name_for_pid/1,
    removed_class_name/1,
    forget_class_pids/2,
    forget_dead_incarnations/1,
    forget_renames_to/1,
    dead_pids_named/1,
    move_class_pids/3,
    mark_renaming/2,
    clear_renaming/2,
    await_rename/1,
    await_rename/2,
    rename_wait_deadline/0,
    rename_in_flight/1,
    record_rename/2,
    record_rename/3,
    move_renames/3,
    renames_leading_to/1,
    current_name/1,
    forget_rename_from/2,
    record_rename_from/4,
    loaded_class_entries/0,
    meta_backing_module/1,
    ensure_static_call_keys_table/0,
    record_static_call_tag/1,
    forget_static_call_tag/1,
    static_call_key_tags/0
]).

-ifdef(TEST).
-export([
    class_identity/1,
    prune_dead_class_pids/1,
    %% No production caller (BT-6486: an in-place rename moves the rows it snapshotted).
    rename_class_pids/2,
    repoint_renames/2,
    %% No production caller; definitions are test-only too (BT-4903).
    loaded_class_names/0,
    drain_class_warnings_by_qualified_names/1
]).
-endif.

-export_type([
    class_entry/0,
    user_class_entry/0
]).

-type class_name() :: atom().
%% A rename record a rename has seen: its key and its token, the identity of the record
%% (`{Earlier, Target, Token}` in `beamtalk_class_renames`; BT-6486).
-type rename_ref() :: {class_name(), integer()}.

%%====================================================================
%% Class Lookup
%%====================================================================

-doc """
Look up a class's process by its registered name. This is the raw process lookup: it
sees a first start from before `init/1` runs, which readers by name treat as no class
until the start is acknowledged (BT-6484). Ask `ensure_class/1` whether a class exists.
""".
-spec whereis_class(class_name()) -> pid() | undefined.
whereis_class(ClassName) ->
    RegName = registry_name(ClassName),
    erlang:whereis(RegName).

-doc """
Look up a class by name, recovering it when its process has crashed (BT-6250).

`whereis_class/1` answers `undefined` for a class whose process crashed and has
not been restarted yet, though the class still exists (its metadata row
survives). A caller that treats `undefined` as "no such class" then misreports
the class. This answers the pid: the live process, or the one `restart_class/1`
starts (or finds already started by the monitor's eager restart). `undefined`
means no such class, or a class that cannot be recovered; `recover_class/1`
says which.

Use `whereis_class/1` where `undefined` must stay `undefined`: a liveness probe,
a teardown, a wait for registration.

A kill is not a removal (BT-6467). A class that is killed while this runs is
restarting, not gone, so it answers the restarted process, never `undefined`.
A restart that another caller (the monitor's eager restart, another lookup) has
in flight is waited for: the starts queue on `beamtalk_class_sup`, and the later
one finds the class registered. A restart of this call's own that is killed
during `init/1` is attempted again. Every attempt spends a slot of the restart
limit, and at most `max` kills are retried: once the limit is spent the class is
down (BT-6442) and this answers `undefined`, which `recover_class/1` reports as the
restart-limit error. A class still killed as fast as it restarts after `max`
retries answers `undefined` too (`recover_class/1`: `{error, killed}`).

A read-only caller (REPL completion, browse, docs) restarts a crashed class too,
and spends a slot of the restart limit the first time it does; a class whose
`init/1` always crashes stops being tried once the limit is spent.

A class whose first start has not returned does not exist yet (BT-6484). A define
(`beamtalk_object_class:start/2`) registers the name before `init/1` runs, but the
class is acknowledged only once its `init/1` has returned, by `start/2` when it has
`{ok, Pid}` back or by the class process itself
(`beamtalk_class_metadata:is_acknowledged/1`). Until then this answers `undefined`
at once, without waiting: the define is not linearized yet, and the answer is that
of a read before the define. A kill inside that `init/1`, which makes
`beamtalk_class_builder:start_or_update/2` start the class again, is then never seen
by a reader: kill-then-define holds for readers too. A restart of a class that
existed stays visible while its `init/1` runs (BT-6467): its row is acknowledged,
and nothing clears the mark.
""".
-spec ensure_class(class_name()) -> pid() | undefined.
ensure_class(ClassName) ->
    ensure_class(ClassName, wait).

-spec ensure_class(class_name(), wait_mode()) -> pid() | undefined.
ensure_class(ClassName, Mode) ->
    case recover_class(ClassName, Mode) of
        {ok, Pid} -> Pid;
        {error, _} -> undefined
    end.

-doc """
`ensure_class/1` for a read or a send that must not treat a class that is down as gone
(BT-6490). A class whose restart limit is spent has its row and no process: it exists but
is unavailable (ADR 0162, the registry model). Every read or send that reaches it raises the
restart-limit error (`beamtalk_class_restart_limit:limit_error/1`, the one `removeFromSystem`
raises), including a walk up the superclass chain, and including inside a class process
(BT-6495: there `recover_class/1` starts nothing and answers `in_class_process`, so the
limit's own history is asked, as `raise_if_down/1` does). A removal in flight is waited for
(BT-6499): the class is not gone until the removal returns, so this blocks the caller for at
most `class_removal_wait_ms` (5 s by default; an accepted cost, and never inside a class
process) and then answers as the class stands, `undefined` once it is removed. Answers
`undefined` for every other class that has no process (not there, a removal still running at
that deadline, a class that is down but still has restarts left and is read from inside a
class process), as `ensure_class/1` does.
""".
-spec ensure_available(class_name()) -> pid() | undefined.
ensure_available(ClassName) ->
    ensure_available(ClassName, wait).

-spec ensure_available(class_name(), wait_mode()) -> pid() | undefined.
ensure_available(ClassName, Mode) ->
    Ask = fun() -> recover_class(ClassName, Mode) end,
    available_answer(ClassName, Ask(), wait, Ask).

%% BT-6499: a class whose removal is in flight is not gone until the removal returns: its
%% row is still read as the class. A caller that answered `undefined` at the mark would be
%% followed by a read that still finds the class. So the first answer of the restart that
%% the mark refused waits for the removal (`beamtalk_class_removal:await/1`, woken by the
%% removal, bounded by `class_removal_wait_ms`) and asks again (`Ask`), once; a removal
%% still running at the deadline answers `undefined`. The removal's own process never
%% waits for itself, and nor does a class process (it never restarts a class).
-spec available_answer(
    class_name(), {ok, pid()} | {error, term()}, wait | no_wait, fun(
        () -> {ok, pid()} | {error, term()}
    )
) -> pid() | undefined.
available_answer(ClassName, Recovered, Wait, Ask) ->
    case Recovered of
        {ok, Pid} ->
            Pid;
        {error, {restart_limit, _, _, _} = Limit} ->
            beamtalk_error:raise(beamtalk_class_restart_limit:limit_error(Limit));
        {error, in_class_process} ->
            ok = raise_if_down(ClassName),
            undefined;
        {error, {class_being_removed, _}} when Wait =:= wait ->
            case beamtalk_class_removal:await(ClassName) of
                ok -> available_answer(ClassName, Ask(), no_wait, Ask);
                {error, timeout} -> undefined
            end;
        {error, _} ->
            undefined
    end.

-doc """
`ensure_available/1` for a by-name read that answers from the class's row (BT-6501). A rename
in flight is not waited for: the row is the class's until the rename has registered the new
name, so the read answers as if it ran before the rename, as it did before the registry waited
for renames. Waiting would resolve the name before the rename and read the row after it, which
no order of the two explains. Every other answer is `ensure_available/1`'s.
""".
-spec ensure_available_for_row(class_name()) -> pid() | undefined.
ensure_available_for_row(ClassName) ->
    ensure_available(ClassName, row).

-doc "`ensure_class/1` for a by-name read that answers from the row: see `ensure_available_for_row/1`.".
-spec ensure_class_for_row(class_name()) -> pid() | undefined.
ensure_class_for_row(ClassName) ->
    ensure_class(ClassName, row).

-doc """
Raise the restart-limit error when `ClassName` is down, else `ok` (BT-6490): the class
has no process and its restart limit is spent. It starts nothing, reads only the registered
name and the limit's history, and so is safe inside a class process: the class-side
walk up the superclass chain calls it at every level.
""".
-spec raise_if_down(class_name()) -> ok.
raise_if_down(ClassName) ->
    raise_if_down(ClassName, undefined).

-doc "`raise_if_down/1` for a send of `Selector` (`undefined`: no send).".
-spec raise_if_down(class_name(), atom() | undefined) -> ok.
raise_if_down(ClassName, Selector) ->
    case whereis_class(ClassName) of
        Pid when is_pid(Pid) ->
            ok;
        undefined ->
            case beamtalk_class_restart_limit:check(ClassName) of
                ok ->
                    ok;
                {error, Limit} ->
                    beamtalk_error:raise(beamtalk_class_restart_limit:limit_error(Limit, Selector))
            end
    end.

-doc """
`ensure_class/1` with the reason.

Returns `{ok, Pid}` for a live or restarted class; `{error, not_registered}` when
there is no class of that name (no metadata row, or a first start not yet
acknowledged, BT-6484); `{error, in_class_process}`
when the caller is itself a class process and the class is down (a class process
must not start a class: `beamtalk_class_sup:start_child/2` blocks the supervisor
for the whole of the new class's `init/1`, which can call back); 
`{error, unregistered_alive}` when a live process still owns the class's row but
holds no registered name and no rename of the class is in flight (not a crash), or when a
rename is still in flight after the wait below; or the
`{error, _}` of `restart_class/1`, including `{restart_limit, ...}` for a class
that is down (BT-6442).

A rename of the class that is in flight (`mark_renaming/2`) is waited for, up to one second
(monotonic), as `beamtalk_object_class:update_class/2` waits (BT-6492, BT-6501): the answer is
that of a call before the rename (the class) or after it (`not_registered` for the old name),
never `unregistered_alive`. `ensure_available_for_row/1` is the exception, for a read that
answers from the row.

A kill that overlaps the call never makes it answer an error for a class that
still exists (BT-6467). A restart that registers while the row is checked is
answered (the row's new owner is that restart, not a rename), and a row owner
killed while it is checked is recovered from. A restart of this call's own that is
killed during `init/1` (`{error, killed}`) is attempted again, the kills counted
together at most `max` times (`beamtalk_class_restart_limit:limit/0`). Each attempt
spends a slot of the limit, so the retries normally end in the restart-limit error:
the class is down. If the kills were more than the limit counts (row owners killed
while checked spend no slot, and a short window forgets slots), the last answer is
`{error, killed}`: a class killed as fast as it restarts, which is not yet down.
""".
%% How long (ms, monotonic) `recover_class/1` waits for a rename in flight to register the
%% new name (BT-6492, BT-6501).
-define(RENAME_WAIT_MS, 1000).

-spec recover_class(class_name()) -> {ok, pid()} | {error, term()}.
recover_class(ClassName) ->
    recover_class(ClassName, wait).

-spec recover_class(class_name(), wait_mode()) -> {ok, pid()} | {error, term()}.
recover_class(ClassName, Mode) ->
    %% BT-6570: a live, acknowledged class (every send's common case) answers
    %% without reading the restart limit, whose `application:get_env/2` was the
    %% largest single cost of a `super` send. Only a recovery needs it.
    case beamtalk_class_metadata:is_acknowledged(ClassName) of
        false ->
            {error, not_registered};
        true ->
            case whereis_class(ClassName) of
                Pid when is_pid(Pid) ->
                    {ok, Pid};
                undefined ->
                    {Max, _WindowMs} = beamtalk_class_restart_limit:limit(),
                    recover_class(ClassName, Max, Mode)
            end
    end.

-spec recover_class(class_name(), non_neg_integer(), wait_mode()) -> {ok, pid()} | {error, term()}.
recover_class(ClassName, KilledLeft, Mode) ->
    %% BT-6484: a first start not yet acknowledged is no class, whether its process is
    %% inside `init/1` or was killed there (no row is an unacknowledged row too).
    case beamtalk_class_metadata:is_acknowledged(ClassName) of
        false -> {error, not_registered};
        true -> recover_acknowledged(ClassName, KilledLeft, Mode)
    end.

-spec recover_acknowledged(class_name(), non_neg_integer(), wait_mode()) ->
    {ok, pid()} | {error, term()}.
recover_acknowledged(ClassName, KilledLeft, Mode) ->
    case whereis_class(ClassName) of
        Pid when is_pid(Pid) ->
            {ok, Pid};
        undefined ->
            case beamtalk_class_metadata:lookup_module(ClassName) of
                not_found ->
                    {error, not_registered};
                {ok, _Module} ->
                    case in_class_process() of
                        true ->
                            {error, in_class_process};
                        false ->
                            case owner_alive(ClassName) of
                                true -> registered_since(ClassName, KilledLeft, Mode);
                                false -> restart_unless_killed(ClassName, KilledLeft, Mode)
                            end
                    end
            end
    end.

%% BT-6467: the row's live owner may be a restart (the monitor's, or another
%% caller's) that registered after this call read the name: answer it. An owner
%% that has died since `owner_alive/1` was killed, not renamed: the class still
%% exists, so recover it from the top, counted like a killed restart. Only an owner
%% that is still alive and still holds no name is a rename or reload in flight.
-spec registered_since(class_name(), non_neg_integer(), wait_mode()) ->
    {ok, pid()} | {error, term()}.
registered_since(ClassName, KilledLeft, Mode) ->
    case whereis_class(ClassName) of
        Pid when is_pid(Pid) ->
            {ok, Pid};
        undefined ->
            case owner_alive(ClassName) of
                true -> unregistered_or_renamed(ClassName, KilledLeft, Mode);
                false -> recover_after_kill(ClassName, KilledLeft, Mode)
            end
    end.

%% `wait`: a send or a lookup that needs the class's process (the default). `row`: a by-name
%% read that answers from the class's row, which a rename keeps until it has registered the
%% new name (`ensure_available_for_row/1`); it takes the answer of before the rename at once.
-type wait_mode() :: wait | row.

%% BT-6501: a live owner that holds no name is a rename's window between its unregister and
%% its register. A rename of this class that is in flight (`mark_renaming/2`) is waited for
%% (`beamtalk_class_removal:await_mark/3`), as `beamtalk_object_class:update_class/2` waits
%% (BT-6492), and the class is then resolved again from the top, so a send or a by-name read
%% answers as if it ran before the rename (the class) or after it (`not_registered` for the
%% old name), never `unregistered_alive`. Any other live owner without a name is answered
%% `unregistered_alive` at once. The wait is bounded (`?RENAME_WAIT_MS`, monotonic); the
%% deadline is per rename: a call that resolves again after the rename finished and meets
%% another rename of the name starts a new wait. Past a deadline the answer is
%% `unregistered_alive`.
-spec unregistered_or_renamed(class_name(), non_neg_integer(), wait_mode()) ->
    {ok, pid()} | {error, term()}.
unregistered_or_renamed(_ClassName, _KilledLeft, row) ->
    {error, unregistered_alive};
unregistered_or_renamed(ClassName, KilledLeft, wait) ->
    case renamer(ClassName) of
        none ->
            {error, unregistered_alive};
        _Renamer ->
            case await_rename(ClassName) of
                ok -> recover_class(ClassName, KilledLeft, wait);
                {error, timeout} -> {error, unregistered_alive}
            end
    end.

-doc """
Wait until no rename of `ClassName` is in flight (`mark_renaming/2`), bounded by the rename
wait (one second, monotonic): `ok` at once when there is none, `ok` once it has finished, or
`{error, timeout}`. A rename has finished when the class holds its new name, the new name's
row is published and the old name's row and records are settled (`clear_renaming/2`).

A reader that finds the class alive and nameless waits here (BT-6501), and so does the
starter of a first start of the old name (BT-6520, `beamtalk_object_class:start/2`): the
start can register the name the rename has released, and its define must answer after the
rename, not inside it. The starter waits outside the class supervisor, never in `init/1`.
""".
-spec await_rename(class_name()) -> ok | {error, timeout}.
await_rename(ClassName) ->
    await_rename(ClassName, rename_wait_deadline()).

-doc """
`await_rename/1` bounded by the monotonic `Deadline` (ms) instead of a fresh rename wait: a
caller that waits for several renames in turn (a ClassBuilder define following its
superclass through renames, BT-6558) takes one `rename_wait_deadline/0` for all of them.
""".
-spec await_rename(class_name(), integer()) -> ok | {error, timeout}.
await_rename(ClassName, Deadline) ->
    beamtalk_class_removal:await_mark(
        {rename, ClassName}, fun() -> renamer(ClassName) end, Deadline
    ).

-doc "The monotonic deadline (ms) of a rename wait that starts now (one second).".
-spec rename_wait_deadline() -> integer().
rename_wait_deadline() ->
    erlang:monotonic_time(millisecond) + ?RENAME_WAIT_MS.

%% BT-6467: a kill is not a removal. A restart killed during its `init/1` leaves the
%% class's row (`beamtalk_object_class:restart/2` keeps it), so the class still
%% exists: recover it again, from the top, so that a restart someone else has
%% registered meanwhile is answered and a removal that began meanwhile is seen. Each
%% killed attempt has spent a slot of the restart limit (`start_restarted_class_1/4`
%% records it), so `restart_class/1` itself answers the limit once it is spent; the
%% count bounds the loop when the limit's window is shorter than the attempts.
-spec restart_unless_killed(class_name(), non_neg_integer(), wait_mode()) ->
    {ok, pid()} | {error, term()}.
restart_unless_killed(ClassName, KilledLeft, Mode) ->
    case restart_class(ClassName) of
        {error, killed} -> recover_after_kill(ClassName, KilledLeft, Mode);
        Answer -> Answer
    end.

%% The last step is one more real restart, and its answer is the limit's own, never
%% one made up from the count: a caller that only saw a row owner die recorded no
%% restart. `restart_class/1` asks the limit (`check/1`), so a class with slots left is
%% restarted and a class whose slots are spent answers the limit's error. If that
%% restart is killed too, the limit is asked again: spent, the class is down; not
%% spent, the answer is the kill itself.
-spec recover_after_kill(class_name(), non_neg_integer(), wait_mode()) ->
    {ok, pid()} | {error, term()}.
recover_after_kill(ClassName, KilledLeft, Mode) when KilledLeft > 1 ->
    recover_class(ClassName, KilledLeft - 1, Mode);
recover_after_kill(ClassName, _KilledLeft, _Mode) ->
    case restart_class(ClassName) of
        {error, killed} ->
            case beamtalk_class_restart_limit:check(ClassName) of
                ok -> {error, killed};
                {error, _} = Spent -> Spent
            end;
        Answer ->
            Answer
    end.

%% A live process wrote the class's row but holds no registered name: it is on
%% its way out, or renamed, or reloading. It is not a crashed class, and a restart
%% would start a second process under the name.
-spec owner_alive(class_name()) -> boolean().
owner_alive(ClassName) ->
    case beamtalk_class_metadata:lookup_owner(ClassName) of
        {ok, Owner} -> is_process_alive(Owner);
        not_found -> false
    end.

%% Only a class gen_server is in the pid reverse index (`init/1` records it).
%% A supervisor running a `withClassMethod:` factory is not a class process
%% and may restart a class like any caller.
-spec in_class_process() -> boolean().
in_class_process() ->
    class_name_for_pid(self()) =/= not_found.

-doc """
Get all class processes on this node.

The processes of the classes loaded on this node (`loaded_class_entries/0`): the
live owners of its class-metadata rows, which are node-local ETS and so never
name a peer's class. Listing a
peer's class processes (BT-5192) would make each caller message (or block on)
another node's classes; during a silent partition that stalls reflection for
the call timeout per remote class. A class process is always started on the
node that loads its module, so the owners are exactly this node's classes.
""".
-spec all_classes() -> [pid()].
all_classes() ->
    [Pid || {_Name, Pid} <- loaded_class_entries()].

-doc """
Fetch all live class entries from the registry.

Returns a list of {Name, ModuleName, Pid} tuples for all registered class
processes that are still alive. Dead processes (noproc, timeout) are silently
filtered out. Returns [] if the metadata table does not exist.

Sends no messages to local class processes (BT-3820): name and module come from the
metadata ETS rows (`class_name_safe/1`, `module_name_safe/1`), and a dead local
pid is dropped with `is_process_alive/1`. Only local, fully registered classes are
returned for local members (a class still inside `init/1` is skipped until it
finishes registering). `all_classes/0` lists this node's classes only, so no
remote class is ever resolved (BT-5192). This upholds the class-process
invariant (a class process never makes a blocking call into another class
process while handling a call); this function runs inside class handlers
(protocol conformance, process navigation).
""".
-type class_entry() :: {atom(), module(), pid()}.
-spec live_class_entries() -> [class_entry()].
live_class_entries() ->
    ClassPids = all_classes(),
    lists:filtermap(
        fun(Pid) ->
            %% BT-3820: ETS-backed reads only. A class process runs
            %% class-side methods that reach this function (protocol
            %% conformance, process navigation); a `gen_server:call`
            %% per class here deadlocks two such classes against each
            %% other until the 5s call timeout.
            case class_identity(Pid) of
                {ok, Name, Mod} -> {true, {Name, Mod, Pid}};
                skip -> false
            end
        end,
        ClassPids
    ).

%% Resolve a class pid's `{Name, Module}`. `skip` for a pid that is not a live,
%% fully registered class.
%%
%% Local pids are resolved from the ETS metadata only (never a message), and
%% skipped when:
%%   * dead, including one killed untrappably whose reverse-index row survives
%%     for auto-restart recovery;
%%   * inside `beamtalk_object_class:init/1`'s window before `record_class_pid/2`
%%     (the metadata row is published whole, by `beamtalk_class_publish:
%%     publish_class/5`) -- it appears once registration completes.
%% Liveness is best-effort: a class that dies right after the check is still
%% reported, exactly as a class dying right after the old call-based read.
%%
%% A remote pid is skipped without a message (BT-5192): class enumeration is
%% node-local (`all_classes/0` reads the node-local scope), so a remote pid
%% only reaches here from a caller passing one in, and the node-local ETS rows
%% cannot name it. Resolving it by `gen_server:call` cost one blocking call per
%% peer class (5 s each while the peer was silently partitioned) and broke the
%% class-process no-blocking-call invariant across nodes.
-spec class_identity(pid()) -> {ok, class_name(), module()} | skip.
class_identity(Pid) when node(Pid) =:= node() ->
    case is_process_alive(Pid) of
        false ->
            skip;
        true ->
            case class_name_for_pid(Pid) of
                not_found ->
                    skip;
                {ok, Name} ->
                    case beamtalk_class_metadata:lookup_module(Name) of
                        {ok, Mod} -> {ok, Name, Mod};
                        not_found -> skip
                    end
            end
    end;
class_identity(_RemotePid) ->
    skip.

-doc """
Return all loaded user classes (those with a source file recorded).

Excludes stdlib and ClassBuilder-created classes (they have no source file).
Returns a list of class objects (`beamtalk_class_object:new/2`) for
all user-defined classes that are still alive. Dead processes are silently
filtered out. Returns [] if the metadata table does not exist.
""".
-type user_class_entry() :: beamtalk_class_object:class_object().
-spec user_classes() -> [user_class_entry()].
user_classes() ->
    ClassPids = all_classes(),
    lists:filtermap(
        fun(Pid) ->
            case class_identity(Pid) of
                skip ->
                    false;
                {ok, ClassName, ModuleName} ->
                    case beamtalk_reflection:source_file_from_module(ModuleName) of
                        nil ->
                            false;
                        _SourceFile ->
                            {true, beamtalk_class_object:new(ClassName, Pid)}
                    end
            end
        end,
        ClassPids
    ).

-doc """
Build a canonical class object record from a class gen_server pid.

Mirrors the construction in user_classes/0. Used by the programmatic ClassBuilder `register` intrinsic
so its return value matches the shape produced by codegen class references and
beamtalk_interface:handle_class_named/1 (i.e. `beamtalk_class_object:is_class/1`
is true and it is `==` to the registry reference).
""".
-spec class_object_from_pid(pid()) -> beamtalk_class_object:class_object().
class_object_from_pid(Pid) when is_pid(Pid) ->
    beamtalk_class_object:new(beamtalk_object_class_read:class_name_safe(Pid), Pid).

-doc """
Resolve a class name atom to a class object, or
`undefined` if the class is not registered.

Promoted from `beamtalk_behaviour_intrinsics:atom_to_class_object/1`'s body
(ADR 0126 Phase 0.5 finding (e), Amendment section — this module already owns
both `whereis_class/1` and `class_object_tag/1`, the more DDD-appropriate
home than exporting an intrinsics-module internal). `atom_to_class_object/1`
is now a thin wrapper over this, converting `undefined` to the Beamtalk `nil`
sentinel it has always returned; this function stays in this module's own
`undefined`-for-absent convention (matching `whereis_class/1`).

Also `beamtalk_wire:decode/1`'s resolve step for a `{'\$beamtalk_class_ref',
ClassName}` (ADR 0126 §5.1/§5.5): a class object rewritten to a by-name
reference on encode is resolved back to **this** (the receiving) node's class
of the same name here, never a reference into the sending node.
""".
-spec resolve_class_object(class_name()) -> beamtalk_class_object:class_object() | undefined.
resolve_class_object(ClassName) when is_atom(ClassName) ->
    case ensure_class(ClassName) of
        undefined ->
            undefined;
        ClassPid ->
            beamtalk_class_object:new(ClassName, ClassPid)
    end.

-doc """
The backing Erlang module of a loaded class, or `undefined` when the class is
unknown or its process is gone. Never raises. The one place that turns a class
name into the module a `#beamtalk_object{}` for an actor needs.
""".
-spec backing_module(class_name()) -> module() | undefined.
backing_module(ClassName) ->
    try ensure_class(ClassName) of
        undefined -> undefined;
        ClassPid -> beamtalk_object_class:module_name_safe(ClassPid)
    catch
        _:_ -> undefined
    end.

%% What a class process's registered name starts with, before the class name.
-define(REGISTRY_PREFIX, "beamtalk_class_").

-doc """
The class name in the name `ClassPid` is registered under (the inverse of
`registry_name/1`), `unknown` when it holds none. For a class that is still inside its
`init/1`, which `class_name_for_pid/1` does not know yet and which answers no call.
""".
-spec registered_class_name(pid()) -> class_name() | unknown.
registered_class_name(ClassPid) ->
    case erlang:process_info(ClassPid, registered_name) of
        {registered_name, Registered} ->
            try
                <<?REGISTRY_PREFIX, Name/binary>> = atom_to_binary(Registered, utf8),
                binary_to_existing_atom(Name, utf8)
            catch
                error:_ -> unknown
            end;
        _ ->
            unknown
    end.

-doc "Compute the Erlang registry name for a class.".
-spec registry_name(class_name()) -> atom().
registry_name(ClassName) ->
    %% BT-4754: memoised per class in `persistent_term` (one read instead of an
    %% `atom_to_binary/2` + `binary_to_atom/2` pair on every `whereis_class/1`,
    %% i.e. every class reference and `isKindOf:` liveness probe). Same reasoning
    %% as `class_object_tag/1` (BT-4758): the name is a pure function of the
    %% class name, so a concurrent first write stores the same term; entries are
    %% never erased, matching the atom they hold.
    Key = {?MODULE, registry_name, ClassName},
    case persistent_term:get(Key, undefined) of
        undefined ->
            % elp:fixme W0023 intentional atom creation
            Name = binary_to_atom(
                <<?REGISTRY_PREFIX, (atom_to_binary(ClassName, utf8))/binary>>, utf8
            ),
            persistent_term:put(Key, Name),
            Name;
        Name ->
            Name
    end.

%%====================================================================
%% Process Group & ETS Bootstrap
%%====================================================================

-doc """
Ensure the node-local `pg` scope (`beamtalk_local_pg`) is started.
It holds the spawn-family supervisor-instance group (classes are enumerated from
the metadata rows, not a group).
""".
-spec ensure_pg_started() -> ok.
ensure_pg_started() ->
    beamtalk_local_pg:ensure_started().

-doc """
Ensure the class collision warnings ETS table exists.
Stores collision warnings keyed by {Package, ClassName}.
Uses bag type so multiple warnings per class are all captured.
Uses try/catch to handle concurrent creation race (TOCTOU safe).
Keyed by {Package | undefined, ClassName} so that draining warnings for one
package doesn't affect another's.
Uses {heir, ...} to prevent table loss when owner dies.
""".
-spec ensure_class_warnings_table() -> ok.
ensure_class_warnings_table() ->
    beamtalk_ets_heir:ensure_shared_table(beamtalk_class_warnings, [
        bag, public, named_table, {write_concurrency, true}
    ]).

-doc """
Record a class collision warning keyed by {Package, ClassName}.
Called by beamtalk_object_class when update_class detects a module mismatch.
Package is extracted from NewModule (the replacing module) so that
warnings can be drained per-package during selective reloads.
""".
-spec record_class_collision_warning(atom(), atom(), atom()) -> ok.
record_class_collision_warning(ClassName, OldModule, NewModule) ->
    ensure_class_warnings_table(),
    Package = beamtalk_module_name:package_of(NewModule),
    ets:insert(beamtalk_class_warnings, {{Package, ClassName}, OldModule, NewModule}),
    ok.

-doc """
Drain collision warnings for the given class names after a file load.
Called by the REPL load handler after loading a file, to collect
warnings and surface them to the client. Removes entries from the table.
Drains ALL packages for each class name.

Non-atomic (`match_object` then `delete_object`) — a concurrent
insert landing between the two survives. Acceptable
here because "ALL packages for a class name" is inherently a wider,
best-effort sweep (the caller already can't pin down which package's warning
it wants); a warning added mid-drain is picked up by the next drain instead of
being dropped.
""".
-spec drain_class_warnings_by_names([atom()]) -> [{atom(), atom(), atom()}].
drain_class_warnings_by_names(ClassNames) ->
    case ets:info(beamtalk_class_warnings) of
        undefined ->
            [];
        _ ->
            lists:flatmap(
                fun(ClassName) ->
                    %% Key is {Package, ClassName}. Use match_object
                    %% to drain all packages for this class name. Unlike the old
                    %% ets:take/2, this is not atomic — concurrent inserts between
                    %% match and delete may survive (which is correct behavior).
                    Pattern = {{'_', ClassName}, '_', '_'},
                    Matches = ets:match_object(beamtalk_class_warnings, Pattern),
                    lists:foreach(
                        fun(Entry) ->
                            ets:delete_object(beamtalk_class_warnings, Entry)
                        end,
                        Matches
                    ),
                    [{CN, OldMod, NewMod} || {{_Pkg, CN}, OldMod, NewMod} <- Matches]
                end,
                ClassNames
            )
    end.

-ifdef(TEST).
-doc """
Drain collision warnings for the given {Package, ClassName} pairs.
Package-aware drain that only removes warnings for the specified
package, leaving other packages' warnings intact. Test-only (BT-4903): no production
caller.

Atomic (`ets:take/2`) — stronger than
`drain_class_warnings_by_names/1`'s match-then-delete, since the package
context here is precise enough that a concurrent insert for the same
{Package, ClassName} key should not silently survive the drain.
""".
-spec drain_class_warnings_by_qualified_names([{binary() | undefined, atom()}]) ->
    [{atom(), atom(), atom()}].
drain_class_warnings_by_qualified_names(QualifiedNames) ->
    case ets:info(beamtalk_class_warnings) of
        undefined ->
            [];
        _ ->
            lists:flatmap(
                fun({Package, ClassName}) ->
                    %% ets:take/2 atomically removes and returns entries (OTP 21+).
                    [
                        {CN, OldMod, NewMod}
                     || {{_Pkg, CN}, OldMod, NewMod} <-
                            ets:take(beamtalk_class_warnings, {Package, ClassName})
                    ]
                end,
                QualifiedNames
            )
    end.
-endif.

-doc """
Record a structured error to be surfaced after a failed module load.
Called by beamtalk_object_class when update_class detects stdlib shadowing.
The error is keyed by class name (atom) and drained by the REPL load handler
after code:load_binary returns {error, _} due to on_load failure.
""".
-spec record_pending_load_error(atom(), #beamtalk_error{}) -> ok.
record_pending_load_error(ClassName, Error) ->
    ensure_pending_errors_table(),
    ets:insert(beamtalk_pending_load_errors, {ClassName, Error}),
    ok.

-doc """
Drain pending load errors for the given class names.
Called by the REPL load handler after a failed code:load_binary,
to retrieve any structured stdlib_shadowing errors for the attempted classes.
Removes entries from the table (atomically via ets:take/2).
""".
-spec drain_pending_load_errors_by_names([atom()]) -> [{atom(), #beamtalk_error{}}].
drain_pending_load_errors_by_names(ClassNames) ->
    case ets:info(beamtalk_pending_load_errors) of
        undefined ->
            [];
        _ ->
            lists:flatmap(
                fun(ClassName) ->
                    [{CN, Err} || {CN, Err} <- ets:take(beamtalk_pending_load_errors, ClassName)]
                end,
                ClassNames
            )
    end.

-doc """
Discard any pending load errors for the given class names (BT-3773).
Called by every loader immediately before its own `code:load_binary/3`, so the
drain that follows a failed load only sees errors parked by that attempt, assuming
no other process loads the same class at the same time (the clear, load and drain
sequence is not atomic across concurrent loaders; the worst case is a degraded
error detail, never half-applied state).
Paths that trigger the same `-on_load` gate but never drain
(`beamtalk_module_activation`, code-server autoload) otherwise leave an entry
behind that a later, unrelated failure of the same class would be blamed on.
Covers every parked kind (`abi_mismatch`, `stdlib_shadowing`).
""".
-spec clear_pending_load_errors_by_names([atom()]) -> ok.
clear_pending_load_errors_by_names(ClassNames) ->
    case ets:info(beamtalk_pending_load_errors) of
        undefined ->
            ok;
        _ ->
            lists:foreach(
                fun(ClassName) -> ets:delete(beamtalk_pending_load_errors, ClassName) end,
                ClassNames
            )
    end.

-doc """
Validate a class update for stdlib shadowing and cross-module redefinition.
Rejects updates where a user module tries to shadow a stdlib class.
Emits a warning when a class is redefined from a different module.
Returns ok if the update is permitted, {error, Error} if it must be rejected.
""".
-spec validate_class_update(atom(), atom(), map()) -> ok | {error, #beamtalk_error{}}.
validate_class_update(ClassName, OldModule, ClassInfo) ->
    NewModule = maps:get(module, ClassInfo, OldModule),
    case is_stdlib_module(OldModule) andalso not is_stdlib_module(NewModule) of
        true ->
            Error0 = beamtalk_error:new(stdlib_shadowing, ClassName),
            Error1 = beamtalk_error:with_hint(
                Error0,
                <<"Choose a different class name. Stdlib class names are protected.">>
            ),
            ?LOG_WARNING("Rejected stdlib class shadowing attempt", #{
                class => ClassName,
                stdlib_module => OldModule,
                user_module => NewModule,
                domain => [beamtalk, runtime]
            }),
            record_pending_load_error(ClassName, Error1),
            {error, Error1};
        false ->
            case OldModule =:= NewModule of
                false ->
                    %% Bootstrap stubs (Class, Metaclass, ClassBuilder) are intentionally
                    %% replaced by compiled stdlib modules during startup. This is expected
                    %% behaviour, not a collision — suppress the warning.
                    case is_bootstrap_stub_module(OldModule) andalso is_stdlib_module(NewModule) of
                        true ->
                            ?LOG_DEBUG("Bootstrap stub replaced by stdlib module", #{
                                class => ClassName,
                                stub => OldModule,
                                stdlib => NewModule,
                                domain => [beamtalk, runtime]
                            });
                        false ->
                            ?LOG_WARNING("Class redefined from different module", #{
                                class => ClassName,
                                old_module => OldModule,
                                new_module => NewModule,
                                domain => [beamtalk, runtime]
                            }),
                            record_class_collision_warning(ClassName, OldModule, NewModule)
                    end;
                true ->
                    ok
            end,
            ok
    end.

-doc """
Returns true if the given module atom belongs to the Beamtalk stdlib.
Stdlib modules have the prefix 'bt@stdlib@'.

Delegates to `beamtalk_module_name:is_stdlib_module/1`, the single
authority for this check (was byte-identical to
`beamtalk_behaviour_intrinsics:is_stdlib_module_name/1`).
""".
-spec is_stdlib_module(atom()) -> boolean().
is_stdlib_module(Module) ->
    beamtalk_module_name:is_stdlib_module(Module).

-doc """
Resolve a compiled BEAM module atom to its Beamtalk class name via the class
metadata table.

Authoritative — unlike the snake_case→CamelCase string heuristic
(`beamtalk_module_name:snake_to_class/1`), this reads each class's actual
registered name rather than guessing one from its module name, so it cannot
mis-capitalize acronym-cased classes (`bt@stdlib@beamerror` heuristically
re-capitalizes to `'Beamerror'`, but the real class is `'BEAMError'`).

Returns `not_found` when no registered class has this module, not an error —
callers should fall back to the string heuristic in that case, exactly as
`beamtalk_workspace_project_sync:module_to_class_name_map/0` already does in bulk.

Independent of the number of loaded classes on a warm read: the answer is
its own small row in `beamtalk_class_derived_cache` (key
`{module_class, Module}`, `not_found` cached too), so a hit is one ETS lookup
of a single `{ok, Name} | not_found` term. Every class write that can change
a row's module flushes the cache (the same `invalidate/0` the whole-map entry
relies on); the first read of a module afterwards derives its row from
`module_to_class_map/0`, which pays one ETS fold shared by every module until
the next class write. To resolve many modules at once, fetching that map once
(`module_to_class_map/0`) avoids even the per-module row.

A persistent_term copy of the map was rejected: replacing it triggers a global
GC, and a class load rewrites it once per class (hundreds at boot).
""".
-spec class_name_for_module(atom()) -> {ok, class_name()} | not_found.
class_name_for_module(Module) when is_atom(Module) ->
    beamtalk_class_derived_cache:fetch({module_class, Module}, fun() ->
        Answer =
            case maps:find(Module, module_to_class_map()) of
                {ok, Name} -> {ok, Name};
                error -> not_found
            end,
        {cache, Answer}
    end);
class_name_for_module(_) ->
    not_found.

-doc """
The full module→class-name map, built from the class metadata table in a
single pass and memoised in `beamtalk_class_derived_cache` (key
`module_to_class_map`; every class metadata write that can change a row's
module flushes it, so a reload or new class is seen on the next call).
`class_name_for_module/1` is a lookup in this map; use the map directly to
resolve many modules at once (e.g. `beamtalk_stack_frame:wrap/1`).

Backed by `beamtalk_class_metadata:foldl_modules/2` — a plain
`read_concurrency: true` ETS fold, not `live_class_entries/0`. The earlier
`live_class_entries/0`-based version issued a `gen_server:call` (5s default
timeout) to every live class process, sequentially; called from
`beamtalk_stack_frame:wrap/1` on every Beamtalk exception, a single
momentarily-slow or call-cycle-blocked class process could stall or deadlock
unrelated exception handling system-wide. The metadata table already carries
each registered class's module (written at registration time regardless of
whether its process is currently alive), so no process round trip is needed.
""".
-spec module_to_class_map() -> #{atom() => class_name()}.
module_to_class_map() ->
    beamtalk_class_derived_cache:fetch(module_to_class_map, fun() ->
        {cache,
            beamtalk_class_metadata:foldl_modules(
                fun({Name, Mod}, Acc) -> Acc#{Mod => Name} end,
                #{}
            )}
    end).

-doc """
Returns true if the given module atom is a bootstrap stub.
Bootstrap stubs are hand-written modules that register placeholder classes
(Class, Metaclass, ClassBuilder) before the compiled stdlib loads.
They are intentionally replaced during stdlib initialization.
""".
-spec is_bootstrap_stub_module(atom()) -> boolean().
is_bootstrap_stub_module(beamtalk_class_bt) -> true;
is_bootstrap_stub_module(beamtalk_metaclass_bt) -> true;
is_bootstrap_stub_module(beamtalk_class_builder_bt) -> true;
is_bootstrap_stub_module(beamtalk_future_class_bt) -> true;
is_bootstrap_stub_module(_) -> false.

-doc """
Ensure the pending load errors ETS table exists.
Uses {heir, ...} to prevent table loss when owner dies.
""".
-spec ensure_pending_errors_table() -> ok.
ensure_pending_errors_table() ->
    beamtalk_ets_heir:ensure_shared_table(beamtalk_pending_load_errors, [
        set, public, named_table, {write_concurrency, true}
    ]).

%%====================================================================
%% Hierarchy Queries
%%====================================================================

-doc """
Check if a class inherits from a given ancestor (walks superclass chain).

Uses ETS hierarchy table for O(1) lookups per level instead of
gen_server calls. No process messaging needed — pure ETS reads.

Returns true if ClassName is equal to or a subclass of Ancestor.
Returns false if the class is not in the hierarchy table (safe during bootstrap).
Used by beamtalk_exception_handler for hierarchy-aware matching, and (via
`beamtalk_class_derived_cache:inherits_from/2`) by `isKindOf:`.

Walked with `beamtalk_hierarchy:walk_or_warn/4`, bounded by
`?MAX_HIERARCHY_DEPTH` like every other ancestor walk: a superclass cycle in
the metadata answers `false` (with a warning) rather than looping forever on
a hot dispatch path.

A class whose first start has not returned (BT-6484, BT-6496,
`beamtalk_class_metadata:visible_superclass/1`) ends the walk as a missing class does, so
`inherits_from/2` answers `false` through it, even when it is `Ancestor`.
""".
-spec inherits_from(class_name() | none, class_name()) -> boolean().
inherits_from(ClassName, Ancestor) ->
    Step = fun(Name, _Depth) ->
        case beamtalk_class_metadata:visible_superclass(Name) of
            %% BT-6496: a class whose first start has not returned is not on the chain
            %% yet, so the walk ends there as at a class that is not there.
            hidden -> not_found;
            _ when Name =:= Ancestor -> {found, true};
            {ok, Super} -> {next, Super};
            not_found -> not_found
        end
    end,
    case beamtalk_hierarchy:walk_or_warn(ClassName, Step, inherits_from, #{ancestor => Ancestor}) of
        {found, true} -> true;
        not_found -> false;
        {cycle, _} -> false
    end.

-doc """
Return sorted list of direct subclass names for a given class.

Queries the ETS hierarchy table for all classes whose superclass
matches the given class name. Returns sorted atom list for deterministic output.
""".
-spec direct_subclasses(class_name()) -> [class_name()].
direct_subclasses(ClassName) ->
    lists:sort(beamtalk_class_metadata:match_subclasses(ClassName)).

-doc """
Return sorted list of all subclass names recursively.

Walks the hierarchy tree depth-first, collecting all transitive
subclasses. Returns sorted atom list for deterministic output.

Each class is visited once, so a superclass cycle in the metadata (nothing
stops a reload from re-parenting a class under its own descendant)
terminates instead of looping forever. That matters because the walk also
runs inside a class gen_server, from the reload-time stale-verdict warning
(BT-4126).
""".
-spec all_subclasses(class_name()) -> [class_name()].
all_subclasses(ClassName) ->
    lists:sort(all_subclasses_acc([ClassName], #{ClassName => true}, [])).

-doc "Accumulator helper for all_subclasses/1; walks hierarchy depth-first.".
-spec all_subclasses_acc([class_name()], #{class_name() => true}, [class_name()]) ->
    [class_name()].
all_subclasses_acc([], _Seen, Acc) ->
    Acc;
all_subclasses_acc([Current | Rest], Seen, Acc) ->
    Children = [C || C <- direct_subclasses(Current), not is_map_key(C, Seen)],
    Seen1 = lists:foldl(fun(C, S) -> S#{C => true} end, Seen, Children),
    all_subclasses_acc(Children ++ Rest, Seen1, Children ++ Acc).

%%====================================================================
%% Class Object Identity
%%====================================================================

-doc """
The class-side *key* of a class name: `'Point'` -> `'Point class'`.

An opaque atom for naming the class side of a class in a key (a static-call key,
the xref index, a shadow-flag key, a log-config entry). It is **not** how a class
object is built or recognised: a class object is a tagged tuple
(`beamtalk_class_object`, ADR 0158 D2) and nothing tests its name for a suffix.
`class_side_key_parse/1` is the one inverse, for the stores that persist the key.
""".
-spec class_object_tag(atom()) -> atom().
class_object_tag(ClassName) when is_atom(ClassName) ->
    %% BT-4758: memoised per class in `persistent_term` (one read, no atom-table
    %% hash or list building on the hot class-send path). The tag is a pure
    %% function of the name, so concurrent first calls store the same term (a
    %% no-op) and a stale entry can never be wrong. Adding a key never triggers
    %% a global GC; entries are never erased, matching the atom they hold.
    Key = {?MODULE, class_object_tag, ClassName},
    case persistent_term:get(Key, undefined) of
        undefined ->
            % elp:fixme W0023 intentional atom creation
            Tag = list_to_atom(atom_to_list(ClassName) ++ " class"),
            persistent_term:put(Key, Tag),
            Tag;
        Tag ->
            Tag
    end.

-doc """
Split a key built by `class_object_tag/1` into its class name and whether it
names the class side: `'Point class'` -> `{'Point', true}`, `'Point'` ->
`{'Point', false}`. The inverse of `class_object_tag/1` for stores that persist
the key (xref, log config, the REPL's class-side doc lookups); never a test on a
runtime value (a class object is recognised by its tag, `beamtalk_class_object`).
A binary is parsed without minting atoms (`error` when its base is unknown).
""".
-spec class_side_key_parse(atom() | binary()) -> {atom(), boolean()} | error.
class_side_key_parse(Key) when is_atom(Key) ->
    %% The base atom is derived from one already in the table, so this mints at
    %% most one atom per key.
    {Base, IsClassSide} = split_class_side_key(atom_to_binary(Key, utf8)),
    % elp:fixme W0023 intentional atom creation, one per class key
    {binary_to_atom(Base, utf8), IsClassSide};
class_side_key_parse(Key) when is_binary(Key) ->
    %% Caller input: never mints an atom, so an unknown name is `error`.
    {Base, IsClassSide} = split_class_side_key(Key),
    try binary_to_existing_atom(Base, utf8) of
        BaseAtom -> {BaseAtom, IsClassSide}
    catch
        error:badarg -> error
    end.

-spec split_class_side_key(binary()) -> {binary(), boolean()}.
split_class_side_key(Key) ->
    Size = byte_size(Key) - 6,
    case Size > 0 andalso binary:part(Key, Size, 6) =:= <<" class">> of
        true -> {binary:part(Key, 0, Size), true};
        false -> {Key, false}
    end.

%%====================================================================
%% Class Pid Reverse Index
%%====================================================================

-doc """
Ensure the pid→classname reverse index table exists (idempotent).

This table maps `{Pid, ClassName}` so that when a class process
crashes and the Erlang registry removes its name, we can still recover the
class name from the stale pid for auto-restart.

The one name/pid copy kept beside the metadata row's `owner` (BT-6238), because
its readers need what the name-keyed row cannot give: an O(1) pid -> name lookup
on the class-dispatch hot path (`class_name_for_pid/1`; a scan of the rows by
owner would be O(classes) per send), and the name of a *dead* incarnation that
`restart_class/1` recovers after a crash (BT-4552), and of a renamed class's old
pids, which the row (rewritten by the new process) no longer names.
Uses {heir, ...} to prevent table loss when owner dies.
""".
-spec ensure_pid_table() -> ok.
ensure_pid_table() ->
    beamtalk_ets_heir:ensure_shared_table(beamtalk_class_pids, [
        set, public, named_table, {read_concurrency, true}
    ]),
    beamtalk_ets_heir:ensure_shared_table(beamtalk_class_renames, [
        set, public, named_table, {read_concurrency, true}
    ]),
    beamtalk_ets_heir:ensure_shared_table(beamtalk_class_renaming, [
        set, public, named_table, {read_concurrency, true}
    ]).

-doc """
Mark `ClassName` as being renamed by the live class process `Pid` (BT-6501): its rename has
not registered the new name yet. `recover_class/1` waits for a marked class instead of
answering `unregistered_alive`. Written by the rename before it unregisters the old name and
cleared (`clear_renaming/2`) once the class holds a name again. A mark whose process is dead
is stale and is ignored.
""".
-spec mark_renaming(class_name(), pid()) -> ok.
mark_renaming(ClassName, Pid) ->
    ensure_pid_table(),
    ets:insert(beamtalk_class_renaming, {ClassName, Pid}),
    ok.

-doc """
Clear the mark `mark_renaming/2` set for `ClassName` by `Pid` (idempotent). Only that mark: a
class that took the old name while the rename was finishing, and began a rename of its own,
keeps its mark.
""".
-spec clear_renaming(class_name(), pid()) -> ok.
clear_renaming(ClassName, Pid) ->
    ensure_pid_table(),
    ets:delete_object(beamtalk_class_renaming, {ClassName, Pid}),
    beamtalk_class_removal:wake({rename, ClassName}).

-doc """
Whether a rename of `ClassName` is in flight (`mark_renaming/2`, by a live process). Never
blocks: a first start's `beamtalk_object_class:init/1` asks it, and refuses to publish while
it is true, so the starter waits for the rename outside the class supervisor (BT-6520).
""".
-spec rename_in_flight(class_name()) -> boolean().
rename_in_flight(ClassName) ->
    renamer(ClassName) =/= none.

%% The live process renaming `ClassName`, or `none`. A mark whose process is dead is stale.
-spec renamer(class_name()) -> pid() | none.
renamer(ClassName) ->
    ensure_pid_table(),
    case ets:lookup(beamtalk_class_renaming, ClassName) of
        [{ClassName, Pid}] ->
            case is_process_alive(Pid) of
                true -> Pid;
                false -> none
            end;
        [] ->
            none
    end.

-doc """
Record a class pid→classname mapping.

Called from `beamtalk_object_class:init/1` after the class process starts.
""".
-spec record_class_pid(pid(), class_name()) -> ok.
record_class_pid(Pid, ClassName) ->
    ensure_pid_table(),
    ets:insert(beamtalk_class_pids, {Pid, ClassName}),
    %% A class now holds the name, so a rename away from it is history: the name stands
    %% for this class (step 1 of `current_name/1`), and a record left behind would
    %% resurrect the renamed class once this one is removed. Not yet for a first start
    %% that is not acknowledged (BT-6512): it holds the name for no reader yet, so a class
    %% object held under the name still follows the record, and the acknowledgement drops
    %% it (`beamtalk_object_class`). A start killed before then leaves it. Every record goes,
    %% the class's own included: this runs in the class process, so none of its renames is
    %% recorded yet, and a record from the name to where it was renamed before (a rename
    %% back) would become a self-loop when the rename moves it (`move_renames/3`).
    case beamtalk_class_metadata:acknowledged_owner(ClassName) of
        {ok, _} -> drop_renames_from(ClassName);
        not_found -> ok
    end.

-spec drop_renames_from(class_name()) -> ok.
drop_renames_from(ClassName) ->
    try ets:delete(beamtalk_class_renames, ClassName) of
        true -> ok
    catch
        error:badarg -> ok
    end.

-doc """
Drop the rename record that leads away from `ClassName` (BT-6479, BT-6512): the class
`Holder` holds the name now, for every reader, so a record of an earlier class's rename
away from it is history. `beamtalk_object_class` calls it for a first start when its
acknowledgement makes it visible, and `record_rename_from/4` for a class that took the name
inside a rename. (`record_class_pid/2`, in the class's own process, drops every record.)

A record whose target `Holder` owns is kept: it is `Holder`'s own rename away from the name.
The starter of a first start drops after the acknowledgement, from another process, and the
class, visible from the acknowledgement, can be renamed before that drop runs.
""".
-spec forget_rename_from(class_name(), pid()) -> ok.
forget_rename_from(ClassName, Holder) ->
    try ets:lookup(beamtalk_class_renames, ClassName) of
        Records ->
            lists:foreach(
                fun({_, Target, _Token} = Record) ->
                    case beamtalk_class_metadata:lookup_owner(Target) of
                        {ok, Holder} -> ok;
                        _ -> ets:delete_object(beamtalk_class_renames, Record)
                    end
                end,
                Records
            )
    catch
        error:badarg -> ok
    end.

-doc """
Look up the class name for a (possibly dead) pid.

Returns `{ok, ClassName}` or `not_found`. The entry persists after the
process dies, which is the whole point — we need this for crash recovery.
""".
-spec class_name_for_pid(pid()) -> {ok, class_name()} | not_found.
class_name_for_pid(Pid) ->
    %% A missing table raises badarg; no `ets:info/1` existence probe on this
    %% hot path (class references, `isKindOf:`, dynamic class sends).
    try ets:lookup(beamtalk_class_pids, Pid) of
        [{_, ClassName}] -> {ok, ClassName};
        [] -> not_found
    catch
        error:badarg -> not_found
    end.

%% How many dead incarnations of one class keep their reverse-index row for
%% crash recovery (BT-4552). A class object held across more restarts than this
%% gets `class_not_found` on its next send, as every stale holder did before.
-define(MAX_DEAD_CLASS_PIDS, 8).

%% Keep only the newest `?MAX_DEAD_CLASS_PIDS` dead local rows of `ClassName`,
%% so a class that keeps crashing on a long-running node does not grow
%% `beamtalk_class_pids` without bound. Local pids order by creation in Erlang
%% term order in practice (the pid counter only grows and does not wrap on
%% 64-bit OTP), so the smallest are the oldest. The language does not promise
%% that order, so the pruning is best-effort: a wrong order only keeps an older
%% row in place of a newer one.
-spec prune_dead_class_pids(class_name()) -> ok.
prune_dead_class_pids(ClassName) ->
    try
        Dead = lists:sort([
            P
         || [P] <- ets:match(beamtalk_class_pids, {'$1', ClassName}),
            node(P) =:= node(),
            not is_process_alive(P)
        ]),
        Excess = length(Dead) - ?MAX_DEAD_CLASS_PIDS,
        _ =
            [ets:delete(beamtalk_class_pids, P) || Excess > 0, P <- lists:sublist(Dead, Excess)],
        ok
    catch
        error:badarg -> ok
    end.

-doc """
The name the class behind `Pid` had when it was removed (BT-6776), or
`not_found`. A removal drops `Pid`'s reverse-index row, so `class_name_for_pid/1`
(and `Behaviour liveName`) answer nothing for it; this record is read only by a
send that found the process gone, to say which class the held class object was
for. The newest `?MAX_DEAD_CLASS_PIDS` per name are kept.
""".
-spec removed_class_name(pid()) -> {ok, class_name()} | not_found.
removed_class_name(Pid) ->
    try ets:lookup(beamtalk_class_pids, {removed, Pid}) of
        [{_, {removed_class, ClassName}}] -> {ok, ClassName};
        [] -> not_found
    catch
        error:badarg -> not_found
    end.

%% Keyed `{removed, Pid}` with a tagged value, so no match on the `{Pid, Name}`
%% rows of the reverse index sees it.
%% The cap is per name only. A held class object can outlive any number of later
%% removals, so there is no point at which a record is known to be unused: a node
%% that keeps removing classes under fresh names keeps one small row per name,
%% and the match below reads the whole table. Accepted, as removals are rare.
-spec record_removed_pid(pid(), class_name()) -> ok.
record_removed_pid(Pid, ClassName) ->
    true = ets:insert(beamtalk_class_pids, {{removed, Pid}, {removed_class, ClassName}}),
    Removed = lists:sort([
        P
     || [P] <- ets:match(beamtalk_class_pids, {{removed, '$1'}, {removed_class, ClassName}})
    ]),
    Excess = length(Removed) - ?MAX_DEAD_CLASS_PIDS,
    _ = [
        ets:delete(beamtalk_class_pids, {removed, P})
     || Excess > 0, P <- lists:sublist(Removed, Excess)
    ],
    ok.

-doc """
Whether a class process's exit `Reason` is a deliberate stop rather than a
crash: `normal`, `shutdown` or `{shutdown, _}` — what `gen_server:stop/1`
(`removeFromSystem`, rename, reload) and supervisor shutdown use.

The one definition of that rule (BT-4622), shared by
`beamtalk_object_class:terminate/2`, which does the removal teardown
(`ClassRemoved`, metadata and index rows) only for a deliberate stop, and
`beamtalk_class_monitor`, which restarts the class for any other reason. Any
other reason — a callback exception, an untrappable kill — is a crash: the
class keeps its registration so it can be restarted.
""".
-spec is_deliberate_stop(term()) -> boolean().
is_deliberate_stop(normal) -> true;
is_deliberate_stop(shutdown) -> true;
is_deliberate_stop({shutdown, _}) -> true;
is_deliberate_stop(_) -> false.

%% A call that exits with these found its class gone: `noproc` and `killed` leave the row, so a
%% resolve restarts the class; a deliberate stop removed it, so a resolve answers no class.
-spec is_gone_reason(term()) -> boolean().
is_gone_reason(noproc) -> true;
is_gone_reason(killed) -> true;
is_gone_reason(Reason) -> is_deliberate_stop(Reason).

-doc """
The one resolve-call-handle-exit of a by-name class operation (BT-6497): writes
(`beamtalk_object_class:update_class/2`, `rename/2`), the hierarchy walk step
(`beamtalk_behaviour_intrinsics`) and the method lookup by name (`beamtalk_method_resolver`).
`Resolve()` answers the pid, or the caller's own answer, returned as it is. A
`gen_server:call` exit of `Call(Pid)` that `Retryable(Reason, Own)` accepts (`Own`: the call
was to `Pid`) resolves and calls again, `Attempts` times in all, then `exhausted`; any other
is answered `{exit, Reason, Exit, Stacktrace}`.
""".
-spec call_resolved(
    fun(() -> pid() | Unresolved),
    fun((pid()) -> Reply),
    fun((term(), boolean()) -> boolean()),
    non_neg_integer()
) -> {ok, Reply} | Unresolved | exhausted | {exit, term(), term(), list()} when
    Unresolved :: term(), Reply :: term().
call_resolved(_Resolve, _Call, _Retryable, 0) ->
    exhausted;
call_resolved(Resolve, Call, Retryable, Attempts) ->
    case Resolve() of
        Pid when is_pid(Pid) ->
            try
                {ok, Call(Pid)}
            catch
                exit:{Reason, {gen_server, call, [Callee | _]}} = Exit:Stack ->
                    case Retryable(Reason, Callee =:= Pid) of
                        true -> call_resolved(Resolve, Call, Retryable, Attempts - 1);
                        false -> {exit, Reason, Exit, Stack}
                    end
            end;
        Unresolved ->
            Unresolved
    end.

-doc """
Drop the reverse-index rows of a class that is being removed: `Pid`'s own
row and every dead local incarnation of `ClassName` that `restart_class/1`
kept for crash recovery (BT-4552).

Called from `beamtalk_object_class:terminate/2` only for a deliberate stop
(`is_deliberate_stop/1`), in the same pass that deletes the class's metadata
row, so the removed class's rows go with it. A crash (a callback exception or
an untrappable kill) keeps them, together with the metadata, so
`beamtalk_class_monitor` can restart the class and a class object holding a
dead pid still recovers (BT-4622). Rows of live pids are left alone, so a
replacement process already recorded under the same name is not clobbered
(the reason the pid-guarded forgets use `self()`).
""".
-spec forget_class_pids(pid(), class_name()) -> ok.
forget_class_pids(Pid, ClassName) ->
    try
        %% The record goes in before the row goes, so a send that finds the
        %% process gone always reads one of the two.
        record_removed_pid(Pid, ClassName),
        ets:delete(beamtalk_class_pids, Pid),
        forget_renames_to(ClassName),
        forget_dead_class_pids(ClassName)
    catch
        error:badarg -> ok
    end.

-doc """
Drop every dead local reverse-index row naming `ClassName`, without needing
the dead pid. Used by `forget_class_pids/2` and by the removal of a class whose
process is already gone (`forget_dead_incarnations/1`). Rows of live pids are
left alone, so a replacement process recorded under the same name survives.
""".
-spec forget_dead_class_pids(class_name()) -> ok.
forget_dead_class_pids(ClassName) ->
    try
        _ = [
            begin
                record_removed_pid(P, ClassName),
                ets:delete(beamtalk_class_pids, P)
            end
         || [P] <- ets:match(beamtalk_class_pids, {'$1', ClassName}),
            node(P) =:= node(),
            not is_process_alive(P)
        ],
        ok
    catch
        error:badarg -> ok
    end.

-doc """
Drop every reverse pid-index row of `ClassName` whose process is dead. The
counterpart of the pid-guarded `forget_class_pids/2`
for a class removed after its process died (`restart_class/1` on a
module-less class), where the dead pid is not at hand. Rows of a live
replacement process are never touched.
""".
-spec forget_dead_incarnations(class_name()) -> ok.
forget_dead_incarnations(ClassName) ->
    forget_renames_to(ClassName),
    forget_dead_class_pids(ClassName),
    ok.

%% A class removed on purpose is gone (BT-6479): the rename records that lead to its name go
%% with it, so a later, unrelated class under that name is not what an old class object
%% resolves to. A rename repoints earlier records first (`record_rename/2`), so removing the
%% old process of an ordinary rename drops nothing a chain still needs.
-spec forget_renames_to(class_name()) -> ok.
forget_renames_to(ClassName) ->
    %% Skipped while another live process holds the name: a caller-side teardown can run after a
    %% class was renamed to `ClassName` (or defined under it), and the records that now lead
    %% to that live class must stay. The dying class's own process (`self()`) does not count.
    case whereis_class(ClassName) of
        Holder when is_pid(Holder), Holder =/= self() ->
            ok;
        _ ->
            try
                true = ets:match_delete(beamtalk_class_renames, {'_', ClassName, '_'}),
                ok
            catch
                error:badarg -> ok
            end
    end.

-ifdef(TEST).
-doc """
Move the dead local reverse-index rows naming `OldName` to `NewName`, for a
class renamed in place (`beamtalk_object_class` rename; the renaming process
records its own row under `NewName` first). A live pid is never relabelled, so
a process restarted as `OldName` during the rename keeps its name. The dead
incarnations
`restart_class/1` kept for crash recovery (BT-4552) then recover to the
renamed class, are pruned and reclaimed under its new name, and never name a
later, unrelated class that reuses `OldName`.
""".
-spec rename_class_pids(class_name(), class_name()) -> ok.
rename_class_pids(OldName, NewName) ->
    move_class_pids(dead_pids_named(OldName), OldName, NewName).
-endif.

-doc """
The dead local pids whose reverse-index row names `Name` (BT-6486). A rename takes this
before it releases its old name and moves exactly these (`move_class_pids/3`), so a class
that takes the name in between does not contribute its rows.
""".
-spec dead_pids_named(class_name()) -> [pid()].
dead_pids_named(Name) ->
    try
        [
            P
         || [P] <- ets:match(beamtalk_class_pids, {'$1', Name}),
            node(P) =:= node(),
            not is_process_alive(P)
        ]
    catch
        error:badarg -> []
    end.

-doc "Relabel the reverse-index rows of `Pids` to `NewName` (see `dead_pids_named/1`).".
-spec move_class_pids([pid()], class_name(), class_name()) -> ok.
move_class_pids(Pids, OldName, NewName) ->
    try
        %% Compare-and-swap, as `move_renames/3`: a row dropped since the snapshot stays dropped.
        _ = [
            ets:select_replace(beamtalk_class_pids, [{{P, OldName}, [], [{{P, NewName}}]}])
         || P <- Pids
        ],
        ok
    catch
        error:badarg -> ok
    end.

-ifdef(TEST).
-doc """
Records that lead to `OldName` now lead to `NewName`, so a chain survives the old name's
removal (`forget_renames_to/1`). Test-only. An in-place rename does not call it:
it moves the records it snapshotted before it released its old name (`move_renames/3`, BT-6486).
""".
-spec repoint_renames(class_name(), class_name()) -> ok.
repoint_renames(OldName, NewName) ->
    move_renames(renames_leading_to(OldName), OldName, NewName).
-endif.

%% The records are the caller's snapshot (`renames_leading_to/1`), not read here.
-spec move_renames([rename_ref()], class_name(), class_name()) -> ok.
move_renames(Refs, OldName, NewName) ->
    ensure_pid_table(),
    %% Compare-and-swap on the record's token, not only on its target: a record dropped since
    %% the snapshot (a class registered the earlier name, `record_class_pid/2`) stays dropped,
    %% and a record written again for the same name since is another record, and stays.
    _ = [
        ets:select_replace(beamtalk_class_renames, [
            {{K, OldName, Token}, [], [{{K, NewName, Token}}]}
        ])
     || {K, Token} <- Refs
    ],
    ok.

-doc """
The names whose rename record leads to `Name` (BT-6486). A rename in place takes this
before it releases its old name and repoints exactly these, so a record another rename writes
in between (a class renamed to `Name` once it is free) is not moved with it.
""".
-spec renames_leading_to(class_name()) -> [rename_ref()].
renames_leading_to(Name) ->
    ensure_pid_table(),
    [{Earlier, Token} || [Earlier, Token] <- ets:match(beamtalk_class_renames, {'$1', Name, '$2'})].

-doc """
Record that the class named `OldName` is now named `NewName` (BT-6479), keyed by the
old name so a class object that holds `OldName` can follow the rename. Written by both
renames, in place (`beamtalk_object_class` `rename_class`) and by a new process
(`beamtalk_class_refactor:classRenameTo/3`). Dropped when a class registers `OldName`
again (`record_class_pid/2`).
""".
-spec record_rename(class_name(), class_name()) -> ok.
record_rename(OldName, NewName) ->
    record_rename(OldName, NewName, renames_leading_to(OldName)).

-doc """
`record_rename/2` for the records `Leading` (`renames_leading_to/1`, taken by the caller
before it released `OldName`).
""".
-spec record_rename(class_name(), class_name(), [rename_ref()]) -> ok.
record_rename(OldName, NewName, Leading) when OldName =/= NewName ->
    ok = move_renames(Leading, OldName, NewName),
    ets:insert(beamtalk_class_renames, {OldName, NewName, erlang:unique_integer([monotonic])}),
    ok;
record_rename(Name, Name, _Leading) ->
    ok.

-doc """
Record, for a rename in place by the class process `Renamer`, that `OldName` now leads to
`NewName` (BT-6479), with the records `Leading` that led to `OldName` (`record_rename/3`).

Not when another class holds `OldName` for readers since the rename released it: a record
from `OldName` would then outlive that class and lead its old objects here. Only those
records move on to `NewName` (`move_renames/3`). A class holds the name when it owns an
acknowledged row (BT-6512), not when it has only registered the name: a define's first
start that took the name inside the rename holds it for no reader until it is
acknowledged, so the record is written, and the acknowledgement drops it
(`forget_rename_from/2`). An acknowledgement that lands between the check
and the insert has already run its drop, so the check is made again after the insert.
""".
-spec record_rename_from(class_name(), class_name(), [rename_ref()], pid()) -> ok.
record_rename_from(OldName, NewName, Leading, Renamer) ->
    case held_by_another(OldName, Renamer) of
        {true, _Holder} ->
            move_renames(Leading, OldName, NewName);
        false ->
            ok = record_rename(OldName, NewName, Leading),
            case held_by_another(OldName, Renamer) of
                {true, Holder} -> forget_rename_from(OldName, Holder);
                false -> ok
            end
    end.

%% Whether a class other than `Renamer` holds `Name` for readers (`holds_name/1`): it owns
%% the row, and the row is acknowledged.
-spec held_by_another(class_name(), pid()) -> {true, pid()} | false.
held_by_another(Name, Renamer) ->
    case beamtalk_class_metadata:acknowledged_owner(Name) of
        {ok, Renamer} -> false;
        {ok, Holder} -> {true, Holder};
        not_found -> false
    end.

-doc """
The name a class object that holds `HeldName` stands for now (BT-6479), or `not_found`.

A class object stands for its name, and follows a rename:

1. a class holds `HeldName` (an acknowledged row: a registered process, a class that is
   down, or a row not yet unregistered by an in-flight rename; not a first start whose
   define has not returned, BT-6512): `HeldName`. A different class defined under the old
   name after a rename wins here, once its define is acknowledged;
2. else the rename record leads from `HeldName` to the class's current name (a chain of
   renames is followed; the end must hold a class);
3. else `not_found`, which a read answers empty and an edit raises as `class_not_found`.

Read-only and by name: no pid of the class object is consulted.
""".
-spec current_name(class_name()) -> {ok, class_name()} | not_found.
current_name(HeldName) ->
    follow_rename(HeldName, HeldName, 0).

%% How many renames `current_name/1` follows before it gives up.
-define(MAX_RENAME_HOPS, 64).

-spec follow_rename(class_name(), class_name(), non_neg_integer()) ->
    {ok, class_name()} | not_found.
follow_rename(Name, _Held, Depth) when Depth > ?MAX_RENAME_HOPS ->
    %% A cycle cannot be recorded (a class that takes a name drops the record from it:
    %% `record_class_pid/2`, or the acknowledgement of a first start, `forget_rename_from/2`),
    %% so this is a backstop, not a path.
    ?LOG_WARNING("Rename record chain too long", #{
        class => Name, domain => [beamtalk, runtime]
    }),
    not_found;
follow_rename(Name, Held, Depth) ->
    case holds_name(Name) of
        true ->
            {ok, Name};
        false ->
            case rename_target(Name) of
                {ok, Next} when Next =/= Held -> follow_rename(Next, Held, Depth + 1);
                _ -> not_found
            end
    end.

%% A class holds a name for a reader when it has a row that is acknowledged (BT-6512): a
%% class that is live, restarting, down, or being renamed away (its row stays until the new
%% name's is in place). A first start that is not yet acknowledged holds it for no reader
%% (BT-6484): its define is not linearized, so the name answers as before it, by the record.
-spec holds_name(class_name()) -> boolean().
holds_name(Name) ->
    beamtalk_class_metadata:is_acknowledged(Name).

-spec rename_target(class_name()) -> {ok, class_name()} | not_found.
rename_target(Name) ->
    try ets:lookup(beamtalk_class_renames, Name) of
        [{_, Next, _Token}] -> {ok, Next};
        [] -> not_found
    catch
        error:badarg -> not_found
    end.

%%====================================================================
%% Loaded-class enumeration
%%====================================================================

-ifdef(TEST).
-doc """
Return the set of currently-loaded class names (see `loaded_class_entries/0`).
""".
-spec loaded_class_names() -> sets:set(class_name()).
loaded_class_names() ->
    sets:from_list(
        [Name || {Name, _Pid} <- loaded_class_entries()], [{version, 2}]
    ).
-endif.

-doc """
Return the live `{ClassName, Pid}` pairs of every loaded class: the owners of
the class-metadata rows (`beamtalk_class_metadata:owners/0`) that are also
registered class processes (`class_name_for_pid/1` names the same class, which
`beamtalk_object_class:init/1` records once the class is fully registered; a
row written by anything else, or by a class still inside `init/1`, is not a
loaded class). One ETS scan with a local `is_process_alive/1` and an ETS lookup
per row, and no gen_server hop. `beamtalk_xref:loaded_unindexed_classes/0` uses
the pids to interrogate only the (typically empty) loaded-but-unindexed set.
""".
-spec loaded_class_entries() -> [{class_name(), pid()}].
loaded_class_entries() ->
    [
        {Name, Pid}
     || {Name, Pid} <- beamtalk_class_metadata:owners(),
        class_name_for_pid(Pid) =:= {ok, Name}
    ].

%%====================================================================
%% Backing-Module → Class Reverse Index
%%====================================================================

-doc """
Extract the native backing-module atom from a class's `__beamtalk_meta/0` map
(ADR 0056), or `none` if the class is not native-backed (no `backing_module`
key, or a non-atom / `undefined` / `none` value).

Single authority for this guard: the write side
(`beamtalk_object_class:init/1` and `apply_class_info/2`, which already hold
the class's `Meta` map) and the read side
(`beamtalk_repl_ops_browse_native:delegate_rows_for_class_name/2`, which re-derives
one class's backing module for its per-class isolation check) both call this
instead of each re-implementing the same three-way guard.
""".
-spec meta_backing_module(map()) -> atom() | none.
meta_backing_module(Meta) ->
    case maps:get(backing_module, Meta, none) of
        M when is_atom(M), M =/= none, M =/= undefined -> M;
        _ -> none
    end.

%%====================================================================
%% Class Process Recovery
%%====================================================================

-doc """
Attempt to restart a crashed class process from compiled module state.

When a class gen_server crashes, the Erlang registry automatically
unregisters its name. This function reconstructs a minimal ClassInfo from:
  1. The ETS module table (ClassName → Module mapping, survives process death)
  2. The ETS hierarchy table (ClassName → Superclass mapping)
  3. The compiled module's `__beamtalk_meta/0` (static metadata baked into BEAM)

Hot-patched methods are lost — only compiled state is recovered (a class
holds no other state of its own, ADR 0153). Logs a warning so the user knows recovery happened.

A module-less class (built at runtime through `ClassBuilder`: its module has
no code and no `__beamtalk_meta/0`) cannot be restarted. Its instance-side
funs and fields lived only in the dead process, so a restart
would register a class with every method gone. It is removed instead
(BT-4646): `ClassRemoved` is announced, every registry row is dropped, and
`{error, {module_less_class_removed, ClassName}}` is returned. The user's
`ClassBuilder` code can rebuild it.

The check is "no `__beamtalk_meta/0` and no module code", so a compiled class
whose BEAM file is gone also takes this path. Live subclasses of the removed
class are not touched (unlike `removeFromSystem`, which refuses when it has
direct subclasses).

Returns `{ok, NewPid}` on success, `{error, Reason}` on failure.
""".
-spec restart_class(class_name()) -> {ok, pid()} | {error, term()}.
restart_class(ClassName) ->
    %% BT-6427: read before the metadata check; compared after `start/2`.
    Generation = beamtalk_class_removal:generation(ClassName),
    case beamtalk_class_metadata:lookup_module(ClassName) of
        not_found ->
            {error, {no_module_for_class, ClassName}};
        {ok, Module} ->
            Superclass =
                case beamtalk_class_metadata:lookup_superclass(ClassName) of
                    {ok, S} -> S;
                    not_found -> none
                end,
            %% Read static metadata from the compiled module.
            %% This is always available as long as the BEAM file is loaded.
            %% Ensure the module is loaded so function_exported/3 returns true.
            %% The BEAM file should still be on disk even after the class process crashed.
            code:ensure_loaded(Module),
            case beamtalk_class_metadata:read_meta(Module) of
                {ok, Meta} ->
                    restart_compiled_class(ClassName, Module, Superclass, Meta, Generation);
                not_available ->
                    case code:which(Module) of
                        non_existing -> remove_module_less_class(ClassName, Module);
                        _ -> restart_compiled_class(ClassName, Module, Superclass, #{}, Generation)
                    end
            end
    end.

%% BT-4646: a crashed module-less class is removed, not restarted. A live
%% process under the name (a concurrent restart or redefinition) wins.
-spec remove_module_less_class(class_name(), module()) -> {ok, pid()} | {error, term()}.
remove_module_less_class(ClassName, Module) ->
    %% Serialised per class and re-checked under the lock: the eager monitor
    %% restart and a lazy-recovery caller can both reach here for one crash,
    %% and `ClassRemoved` must be announced exactly once. The loser finds the
    %% metadata row gone. The lock is the node-local FIFO mutex with a bounded
    %% wait (BT-3994), not `global:trans/4`: one caller is the class monitor.
    Locked = beamtalk_fifo_lock:with_lock(
        {remove_module_less_class, ClassName},
        5000,
        fun() ->
            case whereis_class(ClassName) of
                Pid when is_pid(Pid) ->
                    {ok, Pid};
                undefined ->
                    case beamtalk_class_metadata:lookup_module(ClassName) of
                        not_found ->
                            {error, {no_module_for_class, ClassName}};
                        {ok, _} ->
                            ?LOG_WARNING(
                                "Class process for module-less class '~p' crashed; it "
                                "cannot be restarted and was removed",
                                [ClassName],
                                #{
                                    class => ClassName,
                                    module => Module,
                                    domain => [beamtalk, runtime]
                                }
                            ),
                            case
                                beamtalk_object_class_teardown:remove_dead_class_registration(
                                    ClassName, Module
                                )
                            of
                                ok -> {error, {module_less_class_removed, ClassName}};
                                gone -> {error, {module_less_class_removed, ClassName}};
                                {alive, NewPid} -> {ok, NewPid}
                            end
                    end
            end
        end
    ),
    case Locked of
        {ok, Result} -> Result;
        {error, LockReason} -> {error, {remove_lock_unavailable, ClassName, LockReason}}
    end.

-spec restart_compiled_class(
    class_name(), module(), class_name() | none, map(), non_neg_integer()
) ->
    {ok, pid()} | {error, term()}.
restart_compiled_class(ClassName, Module, Superclass, Meta, Generation) ->
    ClassInfo = #{
        module => Module,
        superclass => Superclass,
        meta => Meta
    },
    %% BT-4552: the dead incarnation's `{DeadPid, ClassName}` reverse-index
    %% row is kept, never deleted here. A class object is a value: any
    %% holder of the dead pid (a variable, an `allClasses` walk taken
    %% just before the crash) recovers through
    %% `beamtalk_class_dispatch:handle_class_crash_recovery/3`, which can
    %% only name the class from this row. Deleting it on restart (the
    %% eager `beamtalk_class_monitor` restart runs immediately on the
    %% crash) turned every such send into
    %% `Class 'unknown' not found`. Only the newest
    %% `?MAX_DEAD_CLASS_PIDS` dead rows are kept
    %% (`prune_dead_class_pids/1`), and a removal's `terminate/2`
    %% reclaims the rest (`forget_class_pids/2`).
    prune_dead_class_pids(ClassName),
    %% BT-6250: one limit for every caller. A class already restarted by a
    %% concurrent caller is returned and spends no slot (`start_restarted_class/3`).
    case whereis_class(ClassName) of
        Pid when is_pid(Pid) ->
            {ok, Pid};
        undefined ->
            case beamtalk_class_restart_limit:check(ClassName) of
                ok -> start_restarted_class(ClassName, Module, ClassInfo, Generation);
                {error, _} = LimitErr -> LimitErr
            end
    end.

-spec start_restarted_class(class_name(), module(), map(), non_neg_integer()) ->
    {ok, pid()} | {error, term()}.
start_restarted_class(ClassName, Module, ClassInfo, Generation) ->
    %% BT-6427: a class being removed is not restarted. The mark is read again
    %% after `start/2` (`stop_if_removed/4`): a removal that began while the
    %% start was running finds the registered name or is seen here.
    %% BT-6485: the check and the start run under the class's restart lock, which
    %% a removal waits for once it has marked the class, so the removal cannot
    %% return before a restart that missed the mark has registered its name.
    case
        beamtalk_class_removal:with_restart_lock(ClassName, fun() ->
            case beamtalk_class_removal:changed_since(ClassName, Generation) of
                true -> {error, {class_being_removed, ClassName}};
                false -> {started, beamtalk_object_class:restart(ClassName, ClassInfo)}
            end
        end)
    of
        {started, Started} -> start_restarted_class_1(ClassName, Module, Started, Generation);
        {error, _} = NotStarted -> NotStarted
    end.

-spec start_restarted_class_1(
    class_name(), module(), {ok, pid()} | {error, term()}, non_neg_integer()
) ->
    {ok, pid()} | {error, term()}.
start_restarted_class_1(ClassName, Module, Started, Generation) ->
    case Started of
        {ok, NewPid} ->
            case stop_if_removed(ClassName, Module, NewPid, Generation) of
                {error, _} = Removing ->
                    Removing;
                ok ->
                    log_restarted_class(ClassName, Module, NewPid)
            end;
        {error, {already_started, ExistingPid}} ->
            %% Another caller already restarted this class (concurrent race).
            %% Return the existing process — no need to log an error. Nothing
            %% was started, so no slot of the restart limit is spent.
            {ok, ExistingPid};
        {error, {restart_limit, _, _, _}} = Spent ->
            %% BT-6628: the limit was spent after `restart_compiled_class/5` asked it.
            Spent;
        {error, Reason} = Err ->
            ?LOG_ERROR(
                "Failed to restart crashed class process for '~p': ~p",
                [ClassName, Reason],
                #{
                    class => ClassName,
                    module => Module,
                    domain => [beamtalk, runtime]
                }
            ),
            Err
    end.

-spec log_restarted_class(class_name(), module(), pid()) -> {ok, pid()}.
log_restarted_class(ClassName, Module, NewPid) ->
    ?LOG_WARNING(
        "Class process for '~p' crashed and was auto-restarted "
        "(hot-patched methods were lost)",
        [ClassName],
        #{
            class => ClassName,
            module => Module,
            new_pid => NewPid,
            domain => [beamtalk, runtime]
        }
    ),
    {ok, NewPid}.

%% BT-6427: a restart that finished while the class was removed must not
%% leave it live. Unwatch it (the restarted class is on the class monitor) and
%% stop it; its `terminate/2` drops the metadata and index rows it just wrote.
%% Its `init/1` also registered the derived registries (xref, compiler cache,
%% protocol index) after the removal's own purge ran, and `terminate/2` does not
%% purge them, so the purge runs again here (idempotent) once nothing holds the
%% name. The slot of the restart limit a stopped restart spent goes with the class's
%% history, which its removal forgets.
%%
%% Known, narrow window: the check is the removal generation alone. A class the
%% user redefines in place between the restart's `start/2` registering the name
%% and this check (after a removal completed) is stopped too; the user's next
%% definition recreates it.
-spec stop_if_removed(class_name(), module(), pid(), non_neg_integer()) -> ok | {error, term()}.
stop_if_removed(ClassName, Module, NewPid, Generation) ->
    case beamtalk_class_removal:changed_since(ClassName, Generation) of
        false ->
            ok;
        true ->
            beamtalk_class_monitor:unwatch(ClassName),
            try
                gen_server:stop(NewPid)
            catch
                exit:_ -> ok
            end,
            case whereis_class(ClassName) of
                undefined -> ok = beamtalk_class_lifecycle:class_removed(ClassName, Module);
                _ -> ok
            end,
            {error, {class_being_removed, ClassName}}
    end.

%%====================================================================
%% Return-Type Lookup (ADR 0045)
%%====================================================================

-doc """
Look up the return type for an instance method, walking the superclass chain.

Returns `{ok, TypeAtom}` if the method has a Simple return-type annotation anywhere
in the hierarchy, or `{error, not_found}` if none is found.

Absence means "dynamic" — the REPL should not rely on a specific type.
Chain walking follows the same superclass order as method dispatch.
""".
-spec get_method_return_type(atom(), atom()) -> {ok, atom() | tuple()} | {error, not_found}.
get_method_return_type(ClassName, Selector) ->
    walk_return_type(ClassName, Selector, fun beamtalk_class_metadata:lookup_method_return_type/2).

-doc """
Look up the return type for a class-side method, walking the superclass chain.

Same semantics as `get_method_return_type/2` but consults `class_method_return_types`.
""".
-spec get_class_method_return_type(atom(), atom()) -> {ok, atom() | tuple()} | {error, not_found}.
get_class_method_return_type(ClassName, Selector) ->
    walk_return_type(
        ClassName, Selector, fun beamtalk_class_metadata:lookup_class_method_return_type/2
    ).

%% Shared superclass-chain walk behind both lookups above. Each level is read
%% from the class's published metadata row (`beamtalk_class_metadata`), never by
%% `gen_server:call` into the class process (BT-3826): this runs inside class
%% handlers (e.g. a class method the REPL type-checks against), and a blocking
%% call into another class there deadlocks two busy classes against each other
%% until the 5s timeout. A class with no live process is "not in this class" and
%% the walk continues to its superclass, as before; only local classes are
%% reachable by `whereis_class/1`, so there is no remote-pid path here. As with
%% `module_name_safe/1`, a class killed with an untrappable `kill` keeps its ETS
%% row until the restart cleans it, so it is read as still declaring its types.
-spec walk_return_type(
    atom(),
    atom(),
    fun((atom(), atom()) -> {ok, atom() | tuple()} | not_found)
) -> {ok, atom() | tuple()} | {error, not_found}.
walk_return_type(none, _Selector, _Lookup) ->
    {error, not_found};
walk_return_type(ClassName, Selector, Lookup) ->
    case whereis_class(ClassName) of
        undefined ->
            {error, not_found};
        _Pid ->
            case Lookup(ClassName, Selector) of
                {ok, _} = Found ->
                    Found;
                not_found ->
                    case beamtalk_class_metadata:lookup_superclass(ClassName) of
                        not_found -> {error, not_found};
                        {ok, Super} -> walk_return_type(Super, Selector, Lookup)
                    end
            end
    end.

%%====================================================================
%% Static Call Key Index (BT-4316)
%%====================================================================

-define(STATIC_CALL_KEYS, beamtalk_class_static_call_keys).

-doc """
Ensure the static call key index exists (idempotent): a `set` of `{Tag}`, one
row per class tag whose per-class static call key
(`beamtalk_class_shadow_flags:static_calls_key/1`, BT-4442) may be installed.
`beamtalk_class_shadow_flags` records and forgets rows only under that tag's
lock. The index exists only so
`beamtalk_class_shadow_flags:erase_all_static_call_keys/0` can enumerate the
tags without scanning every `persistent_term`. Public, heir-protected like
`beamtalk_class_metadata:new/0`'s tables.
""".
-spec ensure_static_call_keys_table() -> ok.
ensure_static_call_keys_table() ->
    beamtalk_ets_heir:ensure_shared_table(?STATIC_CALL_KEYS, [
        set, public, named_table, {write_concurrency, true}
    ]).

-doc """
Record that the class tagged `Tag` may have a per-class static call key.
Called by `beamtalk_class_shadow_flags` under the tag lock, before it puts
the key.
""".
-spec record_static_call_tag(atom()) -> ok.
record_static_call_tag(Tag) ->
    ensure_static_call_keys_table(),
    true = ets:insert(?STATIC_CALL_KEYS, {Tag}),
    ok.

-doc """
Forget `Tag`'s row (no-op when absent, or when the index does not exist yet).
Called under the tag lock by `beamtalk_class_shadow_flags` once it has erased
the class's per-class static call key.
""".
-spec forget_static_call_tag(atom()) -> ok.
forget_static_call_tag(Tag) ->
    try ets:delete(?STATIC_CALL_KEYS, Tag) of
        true -> ok
    catch
        error:badarg -> ok
    end.

-doc """
Every class tag recorded as possibly holding a per-class static call key;
`[]` when the index does not exist yet. Used by
`beamtalk_class_shadow_flags:erase_all_static_call_keys/0` when a restarted
class monitor cannot know which classes died while it was down.
""".
-spec static_call_key_tags() -> [atom()].
static_call_key_tags() ->
    try ets:select(?STATIC_CALL_KEYS, [{{'$1'}, [], ['$1']}]) of
        Tags -> Tags
    catch
        error:badarg -> []
    end.
