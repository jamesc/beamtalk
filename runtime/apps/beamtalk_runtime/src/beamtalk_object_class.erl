%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_object_class).
-behaviour(gen_server).

%%% **DDD Context:** Object System Context

-moduledoc """
Per-class gen_server for Beamtalk class objects.

Each class in Beamtalk is a first-class object backed by a gen_server
process. Follows Smalltalk philosophy where classes are messageable objects.

Class method dispatch is handled by beamtalk_class_dispatch.
Instance creation (new/spawn) by beamtalk_class_instantiation.
Method lookup walks the class chain directly via has_method/2 + superclass/1.

## Registration

Classes register via Erlang's built-in registry (beamtalk_class_Counter)
and are enumerated through the owner of their metadata row
(`beamtalk_class_metadata:owners/0`).
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

%% BT-6484: the `ClassInfo` key `start/2` adds for `init/1`: this is a first start, whose
%% row is published unacknowledged until the starter has `{ok, Pid}` back.
-define(FIRST_START_KEY, '$first_start').
%% Set in the `ClassInfo` of a crash restart (`restart/2`): the start is held to the
%% restart limit (`within_restart_limit/3`).
-define(RESTART_KEY, '$restart').

%% BT-6484: what a first start's class process does right after `init/1` returns.
-type first_start_continue() :: acknowledge_first_start | watch_first_start.

%% API
-export([
    start/2,
    restart/2,
    start_link/1,
    start_link/2,
    new/1,
    new/2,
    methods/1,
    superclass/1,
    method/2,
    has_method/2,
    has_method_local/2,
    remove_class_method/2,
    instance_variables/1,
    is_sealed/1,
    is_typed/1,
    is_abstract/1,
    is_internal/1,
    is_constructible/1,
    shape_version/1,
    class_name/1,
    module_name/1,
    module_name_safe/1,
    class_send/3,
    class_send/4,
    local_call/3,
    update_class/2,
    local_class_methods/1,
    local_instance_methods/1,
    dispatch_caller_pid/0,
    is_field_reflection_selector/1,
    %% ADR 0114: in-place identity move for a dynamic
    %% (ClassBuilder) class's `renameTo:` — see rename/2's doc.
    rename/2
]).

%% gen_server callbacks
-export([
    init/1,
    is_waiting_for_code/1,
    handle_call/3,
    handle_continue/2,
    handle_cast/2,
    handle_info/2,
    terminate/2,
    code_change/3
]).

%% BT-5047: used by the specs of the modules split out of this one.
-export_type([class_name/0, selector/0]).

-type class_name() :: atom().
-type selector() :: atom().
%% ADR 0068: Runtime representation of types in method_info metadata.
%% Atoms for concrete types, tagged tuples for type parameters and generic types.
-type meta_type_repr() ::
    atom()
    | {type_param, Name :: atom(), Index :: integer()}
    | {generic, Base :: atom(), Params :: [meta_type_repr()]}.
-type method_info() :: #{
    arity => non_neg_integer(),
    block => fun(),
    is_sealed => boolean()
}.

%% Process dictionary key of the class process: see `is_waiting_for_code/1`.
-define(WAITING_FOR_CODE_KEY, '$beamtalk_class_waiting_for_code').

-record(class_state, {
    name :: class_name(),
    module :: atom(),
    superclass :: class_name() | none,
    is_sealed = false :: boolean(),
    is_typed = false :: boolean(),
    is_abstract = false :: boolean(),
    instance_methods = #{} :: #{selector() => method_info()},
    class_methods = #{} :: #{selector() => method_info()},
    fields = [] :: [atom()],
    %% Field name => default value map for module-less (builder-built)
    %% classes. Used by the generic instantiation path to construct an instance
    %% map when no compiled module exists. Compiled classes leave this empty and
    %% bake defaults into their generated `new/0`.
    field_defaults = #{} :: #{atom() => term()},
    method_source = #{} :: #{selector() => binary()},
    %% Class-side method source. Symmetric companion to
    %% method_source, used by SystemNavigation source-text scanners to walk
    %% class-side bodies (`sendersOf:`, `referencesTo:`, `methodsMatching:`).
    class_method_source = #{} :: #{selector() => binary()},
    %% Method display signatures for :help command
    method_signatures = #{} :: #{selector() => binary()},
    %% Class-side method display signatures for :help command
    class_method_signatures = #{} :: #{selector() => binary()},
    %% ADR 0045: Machine-readable return-type map for chain resolution.
    %% ADR 0068: Values may be atoms (concrete types) or tagged tuples:
    %%   {type_param, Name :: atom(), Index :: integer()}
    %%   {generic, Base :: atom(), Params :: [meta_type_repr()]}
    method_return_types = #{} :: #{selector() => meta_type_repr()},
    class_method_return_types = #{} :: #{selector() => meta_type_repr()},
    %% ADR 0033: Runtime-embedded documentation
    doc = none :: binary() | none,
    method_docs = #{} :: #{selector() => binary()},
    %% Class method doc comments
    class_method_docs = #{} :: #{selector() => binary()},
    %% ADR 0071 Phase 5: Class visibility (internal vs public)
    is_internal = false :: boolean(),
    %% ADR 0123 §1: declared shapeVersion: N (default 1) — same
    %% Meta-then-ClassInfo-then-existing precedence every other reflected
    %% field here uses, so a ClassBuilder `shapeVersion:` (ClassInfo, no
    %% compiled meta) and a compiled `shapeVersion:` header clause (Meta)
    %% both answer correctly from the same `shape_version/1` accessor.
    shape_version = 1 :: pos_integer(),
    %% BT-6804: whether `module`'s code was seen loaded since the class was registered or
    %% updated (`when_module_loaded/3`). Until then a request that runs module code checks.
    module_loaded = false :: boolean()
}).

%%====================================================================
%% API
%%====================================================================

-doc """
Start a class process for on_load registration.

Routes through `beamtalk_class_sup` so class processes live in the
OTP supervision tree, and registers the pid with `beamtalk_class_monitor`
for eager crash recovery. When the supervisor is not running (EUnit suites
start class processes without the runtime supervision tree), falls back to
an unlinked `gen_server:start/4` — that fallback never fires
in a running release, where `beamtalk_runtime_sup` starts the supervisor
before any class registers.

An `{error, _}` answer leaves no class behind (BT-6433). The process registers
its name before `init/1` publishes its metadata row, so a start that dies in
between (`{error, killed}`) can leave a published row that nothing watches. A
failed start removes the row it (or a concurrent start) published, including the
row of a crashed class that it overwrote (and that class's dependent
registrations, so neither incarnation leaves a trace), before it answers, so an error always means
the class does not exist, never a half-started class that the monitor does not
watch. `{error, {already_started, _}}` is the exception: the class that is
running is not this call's and is left alone.

A first start is acknowledged (BT-6484): its row is published unacknowledged, and
`start/2` marks it acknowledged once `init/1` has returned `{ok, Pid}`, before the
monitor watches the class. The class process marks it too, right after `init/1`
returns (`handle_continue/2`), so a starter that dies inside the start does not leave
the class hidden; `ClassLoaded` is announced by whichever sets the mark. Until then a reader by name
(`beamtalk_class_registry:ensure_class/1`, the `named_*` readers) treats the class as
missing, although the name is registered. A class that already existed (its crashed
process's row is still there) keeps its mark. `restart/2` publishes the row
acknowledged.
""".
-spec start(class_name(), map()) -> {ok, pid()} | {error, term()}.
start(ClassName, ClassInfo) ->
    %% ADR 0153 Phase 3: refuse a compiled module with a different
    %% `module_abi` before any process is started (see
    %% `beamtalk_module_abi:check_class_info_abi/2`).
    case beamtalk_module_abi:check_class_info_abi(ClassName, ClassInfo) of
        ok -> do_start(ClassName, ClassInfo#{?FIRST_START_KEY => true}, true);
        {error, _} = Refused -> Refused
    end.

-doc """
`start/2` for a crash restart (`beamtalk_class_registry:restart_class/1`): a failed
start leaves the dead incarnation's row where it is, so `ensure_class/1` recovers the
class later (the monitor's "failed restart leaves the class dead"). `start/2` removes it.

A restart is held to the restart limit (`beamtalk_class_restart_limit`) where the
starts are serialised: a class whose limit is spent answers
`{error, {restart_limit, Name, Max, WindowMs}}` and nothing is started.
""".
-spec restart(class_name(), map()) -> {ok, pid()} | {error, term()}.
restart(ClassName, ClassInfo) ->
    case beamtalk_module_abi:check_class_info_abi(ClassName, ClassInfo) of
        ok -> do_start(ClassName, ClassInfo#{?RESTART_KEY => true}, false);
        {error, _} = Refused -> Refused
    end.

%% BT-6520: a first start can register a name that a rename has just released, while the
%% renamed class has not yet published its new name's row or dropped the old one. Published
%% then, the start's row would inherit the old row's acknowledgement and the define could
%% answer inside the rename: a reader would then find the new class under the old name and
%% no class under the new one. So a first start's `init/1` refuses, before it publishes
%% anything, while a rename of the name is in flight (`{error, {rename_in_flight, Name}}`),
%% and the starter waits for that rename here and starts again; the define answers after
%% the rename.
%%
%% The wait is here, in the starter, and never in `init/1` (review of PR #6782):
%% `beamtalk_class_sup:start_child/2` blocks the one class supervisor for the whole of
%% `init/1`, and the renamer calls `beamtalk_class_monitor` (`unwatch/1`, `watch/2`) before it
%% clears its mark, while the monitor's eager restarts call the supervisor. A wait in `init/1`
%% made the cycle init -> renamer -> monitor -> supervisor -> init, broken only by the wait's
%% deadline. Here the supervisor is free while the starter waits, so the renamer always
%% finishes. The check in `init/1` is sound: a start registers a name a rename released only
%% after that rename marked it (`mark_renaming/2` comes before the unregister), so a start
%% that sees no mark publishes after the rename or with no rename of the name at all. Each
%% retry follows a rename that finished. A wait that times out is logged and the start fails
%% with the typed `{error, {rename_in_flight, Name}}`, never published inside the rename. A
%% restart is never of a name a live class is renaming away: its readers wait for the rename
%% first (`recover_class/1`).
-spec do_start(class_name(), map(), boolean()) -> {ok, pid()} | {error, term()}.
do_start(ClassName, ClassInfo, Cleanup) ->
    case do_start_once(ClassName, ClassInfo, Cleanup) of
        {error, {rename_in_flight, ClassName}} = InFlight ->
            start_after_rename(ClassName, ClassInfo, Cleanup, InFlight);
        Answer ->
            Answer
    end.

-spec start_after_rename(class_name(), map(), boolean(), {error, term()}) ->
    {ok, pid()} | {error, term()}.
start_after_rename(ClassName, ClassInfo, Cleanup, InFlight) ->
    case beamtalk_class_registry:await_rename(ClassName) of
        ok ->
            do_start(ClassName, ClassInfo, Cleanup);
        {error, timeout} ->
            ?LOG_WARNING(
                "start of class '~p' refused: a rename of the name did not finish in time",
                [ClassName],
                #{class => ClassName, domain => [beamtalk, runtime]}
            ),
            InFlight
    end.

-spec do_start_once(class_name(), map(), boolean()) -> {ok, pid()} | {error, term()}.
do_start_once(ClassName, ClassInfo, Cleanup) ->
    RowBefore = beamtalk_class_metadata:lookup_owner(ClassName),
    Result =
        case whereis(beamtalk_class_sup) of
            undefined ->
                %% Expected in standalone EUnit suites. In a running release
                %% this branch means beamtalk_class_sup is dead or mid-restart
                %% — the class still starts, but unsupervised; make that
                %% visible rather than silently degrading.
                case whereis(beamtalk_runtime_sup) of
                    undefined ->
                        ok;
                    _ ->
                        ?LOG_WARNING(
                            "beamtalk_class_sup not running — starting class "
                            "'~p' unsupervised",
                            [ClassName],
                            #{class => ClassName, domain => [beamtalk, runtime]}
                        )
                end,
                RegName = beamtalk_class_registry:registry_name(ClassName),
                within_restart_limit(ClassName, ClassInfo, fun() ->
                    gen_server:start({local, RegName}, ?MODULE, {ClassName, ClassInfo}, [])
                end);
            _SupPid ->
                beamtalk_class_sup:start_child(ClassName, ClassInfo)
        end,
    case Result of
        {ok, Pid} ->
            %% BT-6484: a first start is acknowledged once `init/1` has returned, before
            %% the monitor watches it: only then do readers by name see the class. A
            %% restart's row is born acknowledged.
            ok = acknowledge_first_start(Cleanup, ClassName, Pid),
            beamtalk_class_monitor:watch(ClassName, Pid),
            {ok, Pid};
        {error, {already_started, _}} = Started ->
            Started;
        {error, {rename_in_flight, ClassName}} = InFlight ->
            %% Refused before `init/1` published anything: there is no row to drop.
            InFlight;
        {error, _} = Failed ->
            %% BT-6433: the start died after publishing its row (or before): drop the
            %% row, so the error answer means "no class". A class that registered under
            %% the name meanwhile (a restart from its module) is live, and the caller
            %% sees `already_started`, so a reload applies its ClassInfo with `update_class/2`.
            drop_failed_start_row(Cleanup, ClassName, RowBefore, Failed)
    end.

%% BT-6484: the starter and the class process (`handle_continue/2`) both acknowledge a
%% first start; the one that flips the mark announces the class, so `ClassLoaded` goes
%% out once, after readers by name can see the class. When the class process set the
%% mark (or the row was born acknowledged), it also asked the monitor to watch it. The
%% starter then waits for that continue to finish, so the class's own `watch/2` reaches
%% the monitor before `start/2` returns and never lands after a caller's later
%% `beamtalk_class_monitor:unwatch/1`.
-spec acknowledge_first_start(boolean(), class_name(), pid()) -> ok.
acknowledge_first_start(true, ClassName, Pid) ->
    case acknowledge(ClassName, Pid) of
        acknowledged -> announce_loaded(ClassName);
        unchanged -> await_continue(Pid)
    end;
acknowledge_first_start(false, _ClassName, _Pid) ->
    ok.

%% The acknowledgement of a first start (BT-6484), by its starter or by the class itself.
%% The one call that flips the mark also drops the rename record that leads away from the
%% name (BT-6512): the class holds the name for every reader from here, and
%% `beamtalk_class_registry:record_class_pid/2` left the record while it held it for none.
-spec acknowledge(class_name(), pid()) -> acknowledged | unchanged.
acknowledge(ClassName, Owner) ->
    case beamtalk_class_metadata:acknowledge(ClassName, Owner) of
        acknowledged ->
            ok = beamtalk_class_registry:forget_rename_from(ClassName, Owner),
            acknowledged;
        unchanged ->
            unchanged
    end.

%% Any call is answered only after `handle_continue/2` has returned. A class that died
%% meanwhile is the monitor's to handle, as for any watched class.
-spec await_continue(pid()) -> ok.
await_continue(Pid) ->
    try gen_server:call(Pid, class_name) of
        _ -> ok
    catch
        exit:_ -> ok
    end.

%% The row a failed start left behind: its owner is the dead process that published it.
%% Only the metadata row goes (`delete_if_owner/2`, so a rebuilt class's row stays). The
%% pid-keyed index rows are kept: a holder of the dead class object recovers through them
%% (BT-4552). A class that registered under the name meanwhile is live.
-spec drop_failed_start_row(
    boolean(), class_name(), {ok, pid()} | not_found, {error, term()}
) -> {error, term()}.
drop_failed_start_row(false, _ClassName, _RowBefore, Failed) ->
    Failed;
drop_failed_start_row(true, ClassName, RowBefore, Failed) ->
    case beamtalk_class_registry:whereis_class(ClassName) of
        LivePid when is_pid(LivePid) ->
            {error, {already_started, LivePid}};
        undefined ->
            case beamtalk_class_metadata:lookup_owner(ClassName) of
                {ok, Owner} when {ok, Owner} =/= RowBefore ->
                    %% The row changed during the start, so a start process published
                    %% it. A start that died before publishing leaves the dead
                    %% predecessor's row, which `ensure_class/1` recovers from. A
                    %% concurrent failed restart's dead row can also be taken here; both
                    %% ends match "an error means no class". An owner that is alive is
                    %% another class's, and is left alone with the predecessor's rows: a
                    %% teardown then would announce the removal of a running class.
                    case is_process_alive(Owner) of
                        false ->
                            %% An `init/1` that overwrote a crashed class's dead row has
                            %% replaced it: that class is removed too.
                            forget_overwritten_predecessor(ClassName, RowBefore),
                            _ = beamtalk_class_metadata:delete_if_owner(ClassName, Owner),
                            ok;
                        true ->
                            ok
                    end,
                    Failed;
                _ ->
                    Failed
            end
    end.

%% A failed start that overwrote a crashed class's row removes that class too: the
%% predecessor's own rows (pid index, announcement, restart allowance) go, so an error
%% leaves no trace of either incarnation.
-spec forget_overwritten_predecessor(class_name(), {ok, pid()} | not_found) -> ok.
forget_overwritten_predecessor(ClassName, {ok, Old}) when is_pid(Old) ->
    case is_process_alive(Old) of
        false -> beamtalk_object_class_teardown:remove_registration_of(ClassName, Old);
        true -> ok
    end;
forget_overwritten_predecessor(_ClassName, _RowBefore) ->
    ok.

-doc "Start a class process with full options.".
-spec start_link(class_name(), map()) -> {ok, pid()} | {error, term()}.
start_link(ClassName, ClassInfo) ->
    RegName = beamtalk_class_registry:registry_name(ClassName),
    within_restart_limit(ClassName, ClassInfo, fun() ->
        gen_server:start_link({local, RegName}, ?MODULE, {ClassName, ClassInfo}, [])
    end).

%% BT-6628: the restart limit's check and record of a crash restart, around the start
%% itself. `start_link/2` runs in `beamtalk_class_sup`, which starts one class at a time,
%% so every restart (the monitor's and each lazy recovery) sees the attempts before it.
%% Checked and recorded by the callers, a restart that had passed the check could start a
%% class after another spent the last slot and the class was declared down. A name already
%% registered starts nothing and spends no slot, whatever the limit says: another caller's
%% restart won.
-spec within_restart_limit(class_name(), map(), fun(() -> {ok, pid()} | {error, term()})) ->
    {ok, pid()} | {error, term()}.
within_restart_limit(ClassName, #{?RESTART_KEY := true}, Start) ->
    case beamtalk_class_registry:whereis_class(ClassName) of
        Pid when is_pid(Pid) ->
            {error, {already_started, Pid}};
        undefined ->
            case beamtalk_class_restart_limit:check(ClassName) of
                ok ->
                    Started = Start(),
                    case Started of
                        {error, {already_started, _}} -> ok;
                        _ -> ok = beamtalk_class_restart_limit:record(ClassName)
                    end,
                    Started;
                {error, _} = Spent ->
                    Spent
            end
    end;
within_restart_limit(_ClassName, _ClassInfo, Start) ->
    Start().

-doc "Start a class process with minimal info (for testing).".
-spec start_link(map()) -> {ok, pid()} | {error, term()}.
start_link(ClassInfo) ->
    ClassName = maps:get(name, ClassInfo),
    start_link(ClassName, ClassInfo).

-doc """
Move a DYNAMIC (ClassBuilder, no backing source) class's live registration
from `OldName` to `NewName` in place — same pid, same state, just re-keyed.

Backs `classRenameTo`'s dynamic-class row (ADR 0114 § "Refusal vs
flushability": "Allowed, `flushable: false` (`\"dynamic\"`)") — a dynamic
class has no source for the shared `beamtalk_repl_loader_rewrite:rewrite_sites/2`
mechanism to recompile, so nothing ever creates a fresh `NewName`-registered
process the way an ordinary compiled class's rename does (see
`beamtalk_class_refactor:classRenameTo/2`'s doc). This is the one case
where the SAME class-object process answers under a new name, rather than
being retired in favour of a freshly-installed one.

Reuses `publish_class/5` — the function `init/1` already calls to publish a
class's whole row — so the `beamtalk_class_metadata` row and runtime
class-method funs move to `NewName` in one insert via the same path a
brand-new registration would use, not a hand-rolled duplicate. `beamtalk_class_registry`'s pid index
is updated the same way `init/1`/`terminate/2` already do for a genuinely
new/removed process.

## What moves to `NewName`

All of it is done inside the class's own `{rename_class, _}` handler, so by the time
`rename/2` answers:

- the class's row, rebuilt whole under `NewName`, with the facts that move with it
  (constructors, process-bound selectors, the explicit `isConstructible:` value);
- its registered name, pid-index entry, kept dead incarnations and class-monitor watch;
- a rename record from `OldName` (and every record that led to `OldName`) to `NewName`,
  so a class object that holds `OldName` follows the class;
- its `uses:` list (`beamtalk_protocol_registry`; BT-6544);
- every subclass's superclass (BT-6544): each row that named `OldName` names `NewName`
  (`beamtalk_class_metadata:reparent/3`), and the subclass's process is told by a cast
  so its own later publishes keep `NewName`. The rows are re-pointed before `OldName`'s
  row is dropped, so a walk up from a subclass finds a row at one name or the other.
  A ClassBuilder define of a subclass whose superclass is named `OldName` waits for the
  rename and then names `NewName` (BT-6558, `beamtalk_class_builder:register/1`). A
  subclass whose row landed inside the rename by another path (one that resolved its
  superclass before the rename marked the class) is re-pointed by a second pass after
  the drop. Such a row that lands after the second pass still names `OldName`: its
  define read the superclass before the rename began, and its publish carries that read.
  Known, accepted gap (BT-6561): a define that read `OldName` just before the rename set its
  mark and publishes after the second pass cannot be told from one that read it earlier, so it
  keeps `OldName`; if another class later takes that name, the subclass inherits from it.
  A walk that read `OldName` from a subclass just before and looks it up just after
  the drop follows the rename record (`beamtalk_behaviour_intrinsics:walk_step/5`).

What the rename does not touch: other classes' source that names `OldName`
(`beamtalk_class_refactor:classRenameTo/2` rewrites that), and the gap below.

Known, accepted gap (scoped like ADR 0114's other documented gaps): the
native-backing-module reverse index (written by `beamtalk_class_metadata:publish/3`) and
`beamtalk_compiler_server`'s ambient class cache are not migrated here —
both need `Meta`, which is only ever computed in `init/1` and not retained
in `#class_state{}` afterward. A renamed dynamic class with a native
backing is not indexed under `NewName` (it is published with no backing
module, and `OldName`'s rows are dropped with its row): an accepted gap, not a
silent correctness claim.

The class is resolved and the call retried as `update_class/2` does (BT-6494): a class
killed or removed between the look-up and the call is restarted or answered `class_not_found`/
`class_unavailable`, never an exit. A class that dies inside the rename's handler (`killed`,
`shutdown`) answers `{error, {class_crashed, OldName, Reason}}`, and one that does not
answer in time `{error, {class_timeout, OldName}}`. A rename that overlaps a kill still has
an undefined effect (the kill can land inside the move); only the answer is typed.

A define of `OldName` that starts while the rename is moving the class (BT-6520) waits for the
rename before its first start publishes a row, bounded as a reader's wait is
(`beamtalk_class_registry:await_rename/1`): the define answers after the rename, so once it
has answered the renamed class is found under `NewName`. The starter waits, outside the class
supervisor (`do_start/3`); past the deadline the define fails with
`{error, {rename_in_flight, OldName}}`.

Fails with `{error, {already_registered, NewName}}` if `NewName` is already
a live registered class — `classRenameTo/2` already checks this before
calling; this is a defensive double-check, not the primary guard.
""".
-spec rename(class_name(), class_name()) -> {ok, pid()} | {error, term()}.
rename(OldName, NewName) ->
    %% BT-6494: resolved and retried like `update_class/2`, so a class killed between the
    %% look-up and the call is restarted or answered `class_not_found`, never an exit.
    Request = fun(Pid) ->
        NewRegName = beamtalk_class_registry:registry_name(NewName),
        case erlang:whereis(NewRegName) of
            undefined ->
                %% The handler can still lose a registration race that
                %% opens between this `whereis/1` check and its own
                %% `erlang:register/2` (review feedback on PR #3523) — it
                %% replies `{error, {already_registered, NewName}}`
                %% cleanly rather than crashing when that happens.
                case gen_server:call(Pid, {rename_class, NewName}) of
                    ok -> {ok, Pid};
                    {error, _} = Err -> Err
                end;
            _ ->
                {error, {already_registered, NewName}}
        end
    end,
    %% A rename is not idempotent: only `noproc` and `normal` prove the call never reached the
    %% handler (`gen_server:stop` is handled between callbacks). A `killed` or `shutdown` can land
    %% mid-handler and move the class half way, so those are answered, not retried.
    call_class(
        OldName,
        Request,
        update_class_attempts(),
        fun(Reason) -> Reason =:= noproc orelse Reason =:= normal end
    ).

-define(UPDATE_CLASS_ATTEMPTS, 3).

-doc """
Update an existing class process with new metadata after redefinition.

The hot-reload path of the ADR 0130 `module_abi` gate: a module whose
`module_abi` differs from the running runtime's is refused with a structured
`abi_mismatch` and the class keeps its current definition.

The gate is atomic only for a caller that has not loaded the new code yet
(a module's `-on_load` hook). It does **not** roll back: a caller such as
`beamtalk_class_builder` or `beamtalk_bootstrap_stub` that has already loaded
the new module code before calling this keeps that code loaded when the gate
refuses, though the class process keeps its previous metadata.

A class whose process crashed but whose row survives is restarted first
(`beamtalk_class_registry:recover_class/1`, BT-6419). This function never
exits. It answers `{error, {class_not_found, Name}}` only when there is no row
(including a removal racing the call); `{error, {class_unavailable, Name,
Reason}}` when the class cannot be recovered (restart limit, a caller that is
itself a class process while the class is down, a rename or reload still in flight after
the wait)
or the call lost its race `retries_exhausted`; `{error, {class_timeout, Name}}`
when the class did not answer in time (the update may still be applied); and
`{error, {class_crashed, Name, Reason}}` when it died handling the update.
A retry after a lost race applies this caller's `ClassInfo` again; concurrent
reloads of one class are not ordered.

A class that a `rename/2` is moving has no registered name for a moment (BT-6492): the
caller waits for the rename, up to one second, so the answer is as if the update ran after
it (`class_not_found` for the old name), never `class_unavailable ... unregistered_alive`
while the rename is in flight.

A first start that is not acknowledged yet (BT-6484) is updated too: the call waits
for its `init/1` to return, and by then the class has acknowledged itself.
""".
-spec update_class(class_name(), map()) -> {ok, [atom()]} | {error, term()}.
update_class(ClassName, ClassInfo) ->
    case beamtalk_module_abi:check_class_info_abi(ClassName, ClassInfo) of
        ok -> update_class_resolved(ClassName, ClassInfo, update_class_attempts());
        {error, _} = Refused -> Refused
    end.

%% BT-6481: a class can die and be restarted at most `Max` times (its restart limit)
%% before `recover_class/1` answers the restart-limit error, so a caller re-resolving
%% a class that keeps being killed meets at most `Max + 1` deaths and then a final
%% answer. The bound covers those plus `?UPDATE_CLASS_ATTEMPTS` for the other races
%% (a removal or a reload under the call).
-spec update_class_attempts() -> pos_integer().
update_class_attempts() ->
    {Max, _Window} = beamtalk_class_restart_limit:limit(),
    Max + ?UPDATE_CLASS_ATTEMPTS.

%% BT-6419: resolve through `recover_class/1` (as the read paths do since
%% BT-6250), so a crashed class that still has its row is restarted and updated.
-spec update_class_resolved(class_name(), map(), non_neg_integer()) ->
    {ok, [atom()]} | {error, term()}.
update_class_resolved(ClassName, ClassInfo, Attempts) ->
    call_class(
        ClassName,
        fun(Pid) -> gen_server:call(Pid, {update_class, ClassInfo}) end,
        Attempts,
        fun beamtalk_class_registry:is_gone_reason/1
    ).

%% The resolve-and-call of a by-name write (`update_class/2`, `rename/2`; BT-6494), through
%% `beamtalk_class_registry:call_resolved/4`: an exit `Retryable` accepts re-resolves, bounded,
%% and the lookup says whether the class is gone. No exit reaches the caller: `timeout` leaves
%% the outcome unknown (`class_timeout`), any other is `class_crashed`.
%%
%% BT-6492, BT-6501: a class that a rename is moving is alive and holds no name for a moment.
%% `recover_class/1` waits for the rename, so the answer is as if the call ran before or
%% after it (`class_not_found` for the old name) and not `class_unavailable`.
-spec call_class(class_name(), fun((pid()) -> Reply), non_neg_integer(), fun((term()) -> boolean())) ->
    Reply | {error, term()}
when
    Reply :: term().
call_class(ClassName, Request, Attempts, Retryable) ->
    case
        beamtalk_class_registry:call_resolved(
            fun() -> resolve_for_write(ClassName) end,
            Request,
            fun(Reason, _Own) -> Retryable(Reason) end,
            Attempts
        )
    of
        {ok, Reply} -> Reply;
        exhausted -> {error, {class_unavailable, ClassName, retries_exhausted}};
        {exit, timeout, _, _} -> {error, {class_timeout, ClassName}};
        {exit, Reason, _, _} -> {error, {class_crashed, ClassName, Reason}};
        {error, _} = Unresolved -> Unresolved
    end.

-spec resolve_for_write(class_name()) -> pid() | {error, term()}.
resolve_for_write(ClassName) ->
    case beamtalk_class_registry:recover_class(ClassName) of
        {ok, Pid} ->
            Pid;
        {error, not_registered} ->
            %% BT-6484: `recover_class/1` answers `not_registered` for a first start that is not
            %% acknowledged yet, as for a class that does not exist. A writer, though, may reach
            %% that class: the call waits for its `init/1` to return, so a define that overlaps
            %% another define's first start updates the class it finds instead of failing. By
            %% the time the request is handled the class has acknowledged itself
            %% (`handle_continue/2` runs before any message). A start killed in `init/1` exits
            %% the call, and the retry finds no class (`class_not_found`), as before.
            case beamtalk_class_registry:whereis_class(ClassName) of
                Pid when is_pid(Pid) -> Pid;
                undefined -> {error, {class_not_found, ClassName}}
            end;
        {error, Reason} ->
            {error, {class_unavailable, ClassName, Reason}}
    end.

-doc "Create a new instance of this class.".
-spec new(pid()) -> {ok, #beamtalk_object{}} | {error, term()}.
new(ClassPid) ->
    new(ClassPid, []).

-doc "Create a new instance with initialization arguments.".
-spec new(pid(), list()) -> {ok, #beamtalk_object{}} | {error, term()}.
new(ClassPid, Args) ->
    gen_server:call(ClassPid, {new, Args}).

-doc "Get the class's own instance-method selectors, from its row (BT-6240).".
-spec methods(pid()) -> [selector()].
methods(ClassPid) ->
    beamtalk_object_class_read:instance_methods_safe(ClassPid).

-doc "Get local class-side method selectors (not inherited), from the class row.".
-spec local_class_methods(pid()) -> [selector()].
local_class_methods(ClassPid) ->
    beamtalk_object_class_read:local_class_method_selectors_safe(ClassPid).

-doc "Get local instance-side method selectors (not inherited), from the class row.".
-spec local_instance_methods(pid()) -> [selector()].
local_instance_methods(ClassPid) ->
    beamtalk_object_class_read:instance_methods_safe(ClassPid).

-doc "Get the superclass name, from the class row.".
-spec superclass(pid()) -> class_name() | none.
superclass(ClassPid) ->
    beamtalk_object_class_read:superclass_safe(ClassPid).

-doc """
Get the class name.

If called from within the class gen_server itself (self-call), read
from the process dictionary instead of gen_server:call to avoid calling_self.
""".
-spec class_name(pid()) -> class_name().
class_name(ClassPid) ->
    gen_server:call(ClassPid, class_name).

-doc """
Get the module name, from the class row (`undefined` for a class with none).

Exits `noproc` for a class with no row (a removed class), the contract
`module_name_safe/1`'s doc describes.
""".
-spec module_name(pid()) -> atom().
module_name(ClassPid) ->
    beamtalk_object_class_read:module_safe(ClassPid).

-doc """
Get the module name, preferring a deadlock-safe metadata lookup.

A class process serves no `module_name` call (BT-6240); the module is a fact of
the class row. Before that, a `gen_server:call(ClassPid, module_name)` only
guarded the *direct* self-call case (`ClassPid =:= self()`) and deadlocked when
called from a process that `ClassPid` is itself synchronously blocked
waiting on — e.g. a block that ADR 0109 runs in a foreign class's process,
where that foreign process was invoked by `ClassPid`'s own process (the
same shape fixed for `beamtalk_primitive:class_of_object_by_name/1`).

This resolves the module via `beamtalk_class_registry:class_name_for_pid/1`
(a pure ETS reverse lookup, no message send) followed by
`beamtalk_class_metadata:lookup_module/1` (same table, populated
unconditionally alongside a class's own identity at init/reload) — no
message send anywhere in the common case, so no cycle to deadlock on.
A pid with no row exits `noproc` (`beamtalk_object_class_read:read_published/3`).

`module_name/1` is the same row read, so the two differ only in the self-call
case. Callers that rely on an exit to detect a dead class process
should double-check their assumption: this function never
raises on a dead process — `beamtalk_class_pids`' reverse index is
deliberately kept for a process killed via an untrappable `kill` (it skips
`terminate/2`, so the ETS rows this function reads survive "for auto-restart
recovery"), so it will resolve a plausible module for that class name
instead of signalling death. The same holds for a callback-exception crash
(BT-4622): `terminate/2` keeps the rows of a crashed class for restart. A
deliberate stop (`gen_server:stop`, supervisor shutdown) still runs
`terminate/2`'s removal teardown first, which clears both ETS rows, so this
function then exits `noproc`, the contract a removed class has always had.
""".
-spec module_name_safe(pid()) -> atom().
module_name_safe(ClassPid) ->
    module_name(ClassPid).

-doc """
Send a message to a class object synchronously (ADR 0013 Phase 1).

Delegates to beamtalk_class_dispatch.
""".
-spec class_send(pid() | atom(), atom(), list()) -> term().
class_send(ClassPid, Selector, Args) ->
    beamtalk_class_dispatch:class_send(ClassPid, Selector, Args).

-doc """
`class_send/3` with an explicit bound on the wait for the class process
(BT-4556). Delegates to `beamtalk_class_dispatch:class_send/4`, whose doc says
which sends the bound applies to.
""".
-spec class_send(pid() | atom(), atom(), list(), timeout()) -> term().
class_send(ClassPid, Selector, Args, Timeout) ->
    beamtalk_class_dispatch:class_send(ClassPid, Selector, Args, Timeout).

-doc """
Execute a class method in the caller's process. The shape-migration runner's
entry point (`beamtalk_shape_migration`); it once backed
`performLocally:withArguments:`, removed by ADR 0153 (BT-5155).

Resolves `Selector` through the class-method chain starting at the receiving
class (`beamtalk_class_dispatch:find_class_method_from_class/2`, the walk the
class process uses), so a subclass override wins and an inherited method is
found (BT-4300), then calls DefiningModule:class_<Selector>(Receiver, Args...)
directly — bypassing the class object's gen_server. The receiver class object
is passed as `ClassSelf`. A class has no state of its own (ADR 0153), so there is
nothing to snapshot: the call is an ordinary in-caller class send.

Used by the shape-migration runner for `migrateFromVN:` steps (ADR 0123 §3).

Raises beamtalk_error if the receiver is not a class object, or if the
class does not define the requested method.
""".
-spec local_call(term(), atom(), list()) -> term().
local_call(Receiver, Selector, Args) when
    ?IS_CLASS_OBJECT(Receiver), is_atom(Selector), is_list(Args)
->
    ClassName = beamtalk_class_object:name(Receiver),
    FunName = beamtalk_class_dispatch:class_method_fun_name(Selector),
    case local_call_module(ClassName, Selector, FunName, length(Args) + 1) of
        {ok, Module} ->
            erlang:apply(Module, FunName, [Receiver | Args]);
        not_found ->
            Error = beamtalk_error:new(
                does_not_understand,
                ClassName,
                Selector,
                <<"Class does not understand this message">>
            ),
            beamtalk_error:raise(Error)
    end;
local_call(Receiver, Selector, _Args) ->
    ClassName =
        case Receiver of
            #beamtalk_object{class = C} -> C;
            _ -> erlang
        end,
    %% The selector being applied, when it is one (ADR 0153 removed
    %% `performLocally:withArguments:`, which used to be named here).
    ErrorSelector =
        case is_atom(Selector) of
            true -> Selector;
            false -> undefined
        end,
    Error = beamtalk_error:new(
        type_error,
        ClassName,
        ErrorSelector,
        <<"Receiver is not a class object">>
    ),
    beamtalk_error:raise(Error).

%% The module whose compiled `FunName/Arity` answers a class-side `Selector`
%% sent to the class tagged `Tag`: the defining class the class-method chain
%% walk reaches from the receiving class (BT-4300), or `not_found` when no
%% class in the chain defines it or its definition has no compiled export
%% (an ADR 0084 runtime fun, which `local_call/3` has never applied).
-spec local_call_module(atom(), atom(), atom(), arity()) -> {ok, module()} | not_found.
local_call_module(ClassName, Selector, FunName, Arity) ->
    case beamtalk_class_dispatch:find_class_method_from_class(Selector, ClassName) of
        {ok, _DefiningClass, Module} ->
            _ = code:ensure_loaded(Module),
            case erlang:function_exported(Module, FunName, Arity) of
                true -> {ok, Module};
                false -> not_found
            end;
        not_found ->
            not_found
    end.

-doc """
Get a compiled method object.
Delegates to beamtalk_method_resolver.
""".
-spec method(pid() | class_name() | tuple(), selector()) -> compiled_method() | 'nil'.
method(ClassRef, Selector) ->
    beamtalk_method_resolver:resolve(ClassRef, Selector).

-doc """
Check if a class is internal (ADR 0071). Message-free; see `class_flag/2`.
""".
-spec is_internal(pid()) -> boolean().
is_internal(ClassPid) ->
    class_flag(ClassPid, is_internal).

-doc """
Check if a class has a method (does not walk hierarchy).
First checks the gen_server state (instance_methods map for compiled methods),
then falls back to the module's has_method/1. The fallback is needed for
abstract/value-type classes (e.g., Behaviour) where @primitive methods appear
in the compiled module but may not be tracked in the gen_server instance_methods.
""".
-spec has_method(pid(), selector()) -> boolean().
has_method(ClassPid, Selector) ->
    probe_local_method(ClassPid, Selector, false, fun(_ModuleName) -> has_method end).

-doc """
Check if a class has a method **locally** — like `has_method/2`, but never
follows a compiled `has_method/1`'s own superclass delegation.

`has_method/2`'s module fallback answers via the class's compiled
`has_method/1`, which — for an actor class
(`SuperclassDelegation::Dynamic`) — itself walks the live hierarchy and
answers `true` for any *inherited* selector too, not just one this exact
class defines. That breaks `beamtalk_dispatch:compute_step/2`'s
per-node-probe contract: `compute_step` does its own node-by-node
ancestor walk on top of the per-level answer, and expects that answer to mean
"does *this* class define `Selector`" so it can attribute `MethodOwner`
correctly and invoke the right class's `dispatch/4`. Calling `has_method/2`
there made every level stop at the first ancestor's *dynamic* self-answer,
so `invoke_method` dispatched to the wrong owner, which fell through to its
own default case and re-entered the walk one level up via `super/5` —
compounding the hierarchy walk into O(depth²) for the common
unoverridden-selector case instead of the documented O(depth).

Falls back to `ModuleName:has_method/1` when the module has no
`has_method_local/1` export (compiled without one, or a hand-written
runtime class) — correctness is unaffected (a class's `has_method/1` is
always a superset of what it should answer locally), only the O(depth²)
compounding for such a class isn't avoided.
""".
-spec has_method_local(pid(), selector()) -> boolean().
has_method_local(ClassPid, Selector) ->
    probe_local_method(ClassPid, Selector, true, fun(ModuleName) ->
        case erlang:function_exported(ModuleName, has_method_local, 1) of
            true -> has_method_local;
            false -> has_method
        end
    end).

%% Shared body behind has_method/2 and has_method_local/2: a hit in the
%% gen_server's own dynamic method table (instance_methods, compiled or
%% hot-patched) means "locally installed" for both; otherwise fall back to a
%% module-level probe whose function name `ResolveFun` picks — `has_method/2`
%% always probes `has_method/1`, `has_method_local/2` prefers
%% `has_method_local/1` when the module exports it. `EnsureLoaded`
%% preserves `has_method/2`'s existing behavior of not force-loading the
%% module — only `has_method_local/2` needs it loaded up front, since it must
%% see whether the newer `has_method_local/1` export exists before deciding
%% which function to probe.
-spec probe_local_method(pid(), selector(), boolean(), fun((atom()) -> atom())) ->
    boolean().
probe_local_method(ClassPid, Selector, EnsureLoaded, ResolveFun) ->
    case local_method_defined(ClassPid, Selector) of
        false ->
            case module_name_safe(ClassPid) of
                undefined ->
                    false;
                ModuleName ->
                    case EnsureLoaded of
                        true ->
                            _ = beamtalk_primitive:ensure_class_module_loaded(
                                fun() ->
                                    beamtalk_object_class_read:class_name_or_undefined(ClassPid)
                                end,
                                ModuleName
                            );
                        false ->
                            ok
                    end,
                    Fun = ResolveFun(ModuleName),
                    case erlang:function_exported(ModuleName, Fun, 1) of
                        true ->
                            try
                                ModuleName:Fun(Selector)
                            catch
                                Kind:Reason:ST ->
                                    ?LOG_DEBUG(
                                        "~p check failed for ~p:~p: ~p:~p",
                                        [Fun, ModuleName, Selector, Kind, Reason],
                                        #{stacktrace => ST, domain => [beamtalk, runtime]}
                                    ),
                                    false
                            end;
                        false ->
                            false
                    end
            end;
        true ->
            true
    end.

%% Does the class's own instance-method table (compiled or hot-patched) hold
%% `Selector`? Answered from the published selector list (BT-3826): the old
%% `gen_server:call(ClassPid, {method, Selector})` made every dispatch-chain
%% probe a blocking call into the probed class, which a class handler running
%% `Foo canUnderstand:` / protocol conformance must not do. The class process no
%% longer serves that call (BT-6240); a pid with no row exits `noproc`.
-spec local_method_defined(pid(), selector()) -> boolean().
local_method_defined(ClassPid, Selector) ->
    lists:member(Selector, beamtalk_object_class_read:instance_methods_safe(ClassPid)).

-doc """
Remove a class-side runtime fun (a ClassBuilder `classMethods:` fun, BT-4438).

The selector is dropped from the class, so dispatch falls through to an
inherited method or DNU. Answers `absent` when `Selector` has no runtime fun on
this class.
""".
-spec remove_class_method(pid(), selector()) -> removed | absent.
remove_class_method(ClassPid, Selector) ->
    gen_server:call(ClassPid, {remove_class_method, Selector}).

-doc "Get instance variable names, from the class row.".
-spec instance_variables(pid()) -> [atom()].
instance_variables(ClassPid) ->
    beamtalk_object_class_read:instance_variables_safe(ClassPid).

-doc "Check if a class is sealed (cannot be subclassed). Message-free; see `class_flag/2`.".
-spec is_sealed(pid()) -> boolean().
is_sealed(ClassPid) ->
    class_flag(ClassPid, is_sealed).

-doc """
Return the class's declared shape version (ADR 0123 §1) — the compiled
`shapeVersion: N` header clause or the `ClassBuilder shapeVersion:` builder
keyword, default `1`. Backs `Behaviour >> shapeVersion`
(`beamtalk_behaviour_intrinsics:classShapeVersion/1`), which runs in the caller
and passes the pid of the class its object's name holds now. Message-free; see `class_flag/2`.
""".
-spec shape_version(pid()) -> pos_integer().
shape_version(ClassPid) ->
    class_flag(ClassPid, shape_version).

-doc "Check if a class is typed (all fields and methods require type annotations). Message-free; see `class_flag/2`.".
-spec is_typed(pid()) -> boolean().
is_typed(ClassPid) ->
    class_flag(ClassPid, is_typed).

-doc "Check if a class is abstract (cannot be instantiated). Message-free; see `class_flag/2`.".
-spec is_abstract(pid()) -> boolean().
is_abstract(ClassPid) ->
    beamtalk_object_class_read:read_published(
        ClassPid, fun beamtalk_class_metadata:lookup_is_abstract/1, is_abstract
    ).

-doc """
Check if a class can be instantiated via new/new:. Returns false for actors
(use spawn), abstract classes and sealed primitives.

Answered on demand, nothing cached (BT-6237): the explicit
`ClassBuilder isConstructible:` value in the class row, else what the module
says (`beamtalk_class_instantiation:is_constructible/2`).
""".
-spec is_constructible(pid()) -> boolean().
is_constructible(ClassPid) ->
    not is_abstract(ClassPid) andalso
        beamtalk_class_instantiation:is_constructible(
            beamtalk_object_class_read:class_name_safe(ClassPid), module_name_safe(ClassPid)
        ).

-doc """
Read a class flag from the metadata row its owner publishes (`beamtalk_class_publish:publish_class/5`).

The row is the only store for the flag (BT-6240): a pid with no row exits `noproc`
(`beamtalk_object_class_read:read_published/3`). A class process never makes a
blocking call into another class process while handling a call (BT-3820/BT-3832).
""".
-spec class_flag(pid(), is_sealed | is_typed | is_internal | shape_version) -> term().
class_flag(ClassPid, Flag) ->
    beamtalk_object_class_read:read_published(
        ClassPid, fun(ClassName) -> beamtalk_class_metadata:lookup_flag(ClassName, Flag) end, Flag
    ).

%%====================================================================
%% gen_server callbacks
%%====================================================================

init({ClassName, ClassInfo}) ->
    ok = beamtalk_logging_config:set_domain(runtime),
    ok = ensure_registry_tables(),
    Superclass = maps:get(superclass, ClassInfo, none),
    Module = maps:get(module, ClassInfo, ClassName),
    Meta = class_meta(Module, ClassInfo),
    %% ADR 0032 Phase 1: No flattened method tables — dispatch walks the chain directly.
    State = project_class_info(
        #class_state{name = ClassName, module = Module}, ClassInfo, Meta, Superclass
    ),
    %% BT-5908: the class's whole metadata row lands in one insert, *before* the
    %% class is enumerated (the row's owner is the enumeration), so nothing that
    %% finds the class by pid or by enumeration can see it without a row. (The
    %% gen_server's own registered name exists from before `init/1`; a reader
    %% that resolves it early gets `not_found` from the row lookups, the same as
    %% for a class that does not exist yet, and waits for `init/1` to return
    %% before reading again: `beamtalk_object_class_read:read_published/3`.)
    FirstStart = maps:get(?FIRST_START_KEY, ClassInfo, false),
    XrefInputs = beamtalk_class_publish:xref_inputs(ClassInfo),
    case FirstStart andalso beamtalk_class_registry:rename_in_flight(ClassName) of
        true ->
            %% BT-6520: refused before anything is published; the starter waits for the
            %% rename and starts again (`start_after_rename/3`).
            {error, {rename_in_flight, ClassName}};
        false ->
            publish_init_identity(
                State,
                FirstStart,
                Meta,
                maps:get(is_constructible, ClassInfo, undefined),
                XrefInputs
            ),
            register_class_indexes(ClassName, Meta),
            publish_init_state(State, ClassInfo, Meta),
            init_done(FirstStart, State)
    end.

%% BT-6484: a first start's row is unacknowledged until `init/1` has returned. The class
%% acknowledges itself in `handle_continue/2`, which runs right after `init/1` returns and
%% before any message, so the class is visible even when its starter died inside the
%% start; the starter acknowledges too (`do_start/3`), so the define's answer already
%% sees it. A first start over a surviving row (a crashed or down class's) keeps that
%% row's mark (`beamtalk_class_metadata:publish/3`): when it is already acknowledged no
%% one flips it, so the class is announced here, as a restart is. Nothing else can flip
%% the mark before `init/1` returns, so this check and the flip never both announce.
-spec init_done(boolean(), #class_state{}) ->
    {ok, #class_state{}} | {ok, #class_state{}, {continue, first_start_continue()}}.
init_done(true, #class_state{name = ClassName} = State) ->
    case beamtalk_class_metadata:is_acknowledged(ClassName) of
        true ->
            announce_loaded(ClassName),
            {ok, State, {continue, watch_first_start}};
        false ->
            %% BT-6814: no class held the name for a reader, so a rename record that leads
            %% here is of a class that was removed. Its removal drops the record after the
            %% row, and keeps it when a class is registered by then. Dropped before the
            %% class is visible, so an object of the removed class never answers for it.
            ok = beamtalk_class_registry:forget_renames_to(ClassName),
            {ok, State, {continue, acknowledge_first_start}}
    end;
init_done(false, #class_state{name = ClassName} = State) ->
    announce_loaded(ClassName),
    {ok, State}.

%% A first start that the class process itself makes visible also asks the monitor to
%% watch it, as `do_start/3` does once the starter has `{ok, Pid}`: a starter that died
%% inside the start would otherwise leave a visible class with no eager crash restart.
%% When the starter set the mark, it watches the class itself. `watch/2` is idempotent
%% per pid, and the starter waits for this continue (`acknowledge_first_start/3`).
handle_continue(acknowledge_first_start, #class_state{name = ClassName} = State) ->
    case acknowledge(ClassName, self()) of
        acknowledged ->
            announce_loaded(ClassName),
            ok = beamtalk_class_monitor:watch(ClassName, self());
        unchanged ->
            %% BT-6512: the starter won the flip; it drops the rename record after it, and a
            %% starter killed between the two would leave the record. This continue runs
            %% before any call, so the class has no rename of its own yet; drop it here too.
            case beamtalk_class_metadata:acknowledged_owner(ClassName) of
                {ok, Self} when Self =:= self() ->
                    ok = beamtalk_class_registry:forget_rename_from(ClassName, Self);
                _ ->
                    ok
            end
    end,
    {noreply, State};
handle_continue(watch_first_start, #class_state{name = ClassName} = State) ->
    ok = beamtalk_class_monitor:watch(ClassName, self()),
    {noreply, State}.

%% Create the shared registry tables (idempotent).
-spec ensure_registry_tables() -> ok.
ensure_registry_tables() ->
    beamtalk_class_metadata:new(),
    beamtalk_class_registry:ensure_pid_table(),
    ok.

%% The class's `__beamtalk_meta/0` map, preferring the one the compiler baked into
%% `ClassInfo` (shared by init/1 and apply_class_info/2).
%% ADR 0050 Phase 5: during on_load, erlang:function_exported/3 returns false,
%% making Module:'__beamtalk_meta'() unavailable via read_meta/1; the meta map
%% literal in BuilderState provides the same data without a function call.
%% Falls back to read_meta/1 for hot reload outside on_load and dynamic classes.
-spec class_meta(atom(), map()) -> map().
class_meta(Module, ClassInfo) ->
    case maps:get(meta, ClassInfo, undefined) of
        undefined -> read_meta(Module);
        M when is_map(M) -> M
    end.

%% The one projection of a class's facts onto `#class_state{}`, shared by init/1
%% (`Prev` is a fresh record) and a reload (`Prev` is the running state): each
%% field is the compiled `Meta`'s value, else `ClassInfo`'s, else `Prev`'s.
%% `Superclass` is the one thing the two callers decide differently: init takes
%% `ClassInfo`'s, a reload takes the corrected one from `Meta`
%% (`reload_superclass/2`). Leaves `name` and `module` as `Prev` has
%% them.
-spec project_class_info(#class_state{}, map(), map(), class_name() | none) -> #class_state{}.
project_class_info(Prev, ClassInfo, Meta, Superclass) ->
    {InstanceMethods, MethodReturnTypes} = meta_to_methods(
        maps:get(method_info, Meta, undefined),
        maps:get(instance_methods, ClassInfo, Prev#class_state.instance_methods)
    ),
    {ClassMethods, ClassMethodReturnTypes} = meta_to_methods(
        maps:get(class_method_info, Meta, undefined),
        maps:get(class_methods, ClassInfo, Prev#class_state.class_methods)
    ),
    Prev#class_state{
        superclass = Superclass,
        is_sealed = from_meta(is_sealed, Meta, ClassInfo, Prev#class_state.is_sealed),
        is_typed = from_meta(is_typed, Meta, ClassInfo, Prev#class_state.is_typed),
        is_abstract = from_meta(is_abstract, Meta, ClassInfo, Prev#class_state.is_abstract),
        instance_methods = InstanceMethods,
        class_methods = ClassMethods,
        fields = from_meta(fields, Meta, ClassInfo, Prev#class_state.fields),
        %% Disk wins (ADR 0082): a compiled reload supplies no field_defaults
        %% (they are baked into the module's new/0), so they clear; a builder
        %% re-register supplies them.
        field_defaults = maps:get(field_defaults, ClassInfo, #{}),
        method_source = maps:get(method_source, ClassInfo, Prev#class_state.method_source),
        class_method_source = maps:get(
            class_method_source, ClassInfo, Prev#class_state.class_method_source
        ),
        method_signatures = maps:get(
            method_signatures, ClassInfo, Prev#class_state.method_signatures
        ),
        class_method_signatures = maps:get(
            class_method_signatures, ClassInfo, Prev#class_state.class_method_signatures
        ),
        %% Merge: ClassInfo explicit values (from old format) are lower priority than meta.
        method_return_types = maps:merge(
            maps:get(method_return_types, ClassInfo, Prev#class_state.method_return_types),
            MethodReturnTypes
        ),
        class_method_return_types = maps:merge(
            maps:get(
                class_method_return_types, ClassInfo, Prev#class_state.class_method_return_types
            ),
            ClassMethodReturnTypes
        ),
        doc = maps:get(doc, ClassInfo, Prev#class_state.doc),
        method_docs = maps:get(method_docs, ClassInfo, Prev#class_state.method_docs),
        class_method_docs = maps:get(
            class_method_docs, ClassInfo, Prev#class_state.class_method_docs
        ),
        is_internal = is_internal_from(Meta, ClassInfo, Prev#class_state.is_internal),
        shape_version = from_meta(shape_version, Meta, ClassInfo, Prev#class_state.shape_version)
    }.

%% `Meta`'s value for `Key`, else `ClassInfo`'s, else `Default`.
-spec from_meta(atom(), map(), map(), term()) -> term().
from_meta(Key, Meta, ClassInfo, Default) ->
    maps:get(Key, Meta, maps:get(Key, ClassInfo, Default)).

%% ADR 0071 Phase 5: Read visibility from meta (the codegen emits 'visibility' => public|internal).
%% Also support 'is_internal' boolean for direct ClassInfo usage.
-spec is_internal_from(map(), map(), boolean()) -> boolean().
is_internal_from(Meta, ClassInfo, Default) ->
    case maps:get(visibility, Meta, maps:get(visibility, ClassInfo, public)) of
        internal -> true;
        _ -> from_meta(is_internal, Meta, ClassInfo, Default)
    end.

%% Publish the class's whole metadata row in one insert (init/1's publication
%% step). The row is the only store of the class's identity and self-dispatch
%% facts (ADR 0158): self-dispatch inside this gen_server reads it like any other
%% caller, by the name the pid reverse index holds for `self()`.
%%
%% A crash of a previous incarnation keeps the class's metadata (an untrappable
%% kill skips terminate/2, and terminate/2 keeps it for a callback exception; see
%% module_name_safe/1's doc), so funs and records it left behind are not this
%% class's: `beamtalk_class_metadata:publish/3` in `create` mode drops every
%% entry another owner stamped. A module-less (ClassBuilder) class never reaches
%% here after a crash: `beamtalk_class_registry:restart_class/1` removes it
%% instead (BT-4646).
-spec publish_init_identity(
    #class_state{},
    boolean(),
    map(),
    boolean() | undefined,
    beamtalk_class_publish:xref_inputs()
) -> ok.
publish_init_identity(
    State,
    FirstStart,
    Meta,
    ExplicitConstructible,
    XrefInputs
) ->
    beamtalk_class_publish:publish_class(
        create,
        (reflection_view(State))#{first_start => FirstStart},
        Meta,
        ExplicitConstructible,
        XrefInputs
    ).

%% Record this class in the registry's reverse and index tables and tell the
%% compiler server about it.
-spec register_class_indexes(class_name(), map()) -> ok.
register_class_indexes(ClassName, Meta) ->
    %% Record pid→classname mapping for crash recovery.
    %% This entry survives process death, allowing class_send to identify
    %% which class a dead pid belonged to and attempt auto-restart.
    beamtalk_class_registry:record_class_pid(self(), ClassName),
    %% ADR 0050 Phase 3: Notify compiler server of this class registration.
    %% Use Meta map availability (not function_exported, which returns false
    %% during on_load).
    case Meta of
        CompilerMeta when is_map(CompilerMeta), map_size(CompilerMeta) > 0 ->
            beamtalk_class_publish:notify_compiler_server_register(ClassName, CompilerMeta);
        _ ->
            ok
    end.

%% Publish the rest of the freshly built state to the readers outside this
%% process: the xref index and the protocol registry (the metadata row itself was
%% published by publish_init_identity/7; the system bus hears of the class from
%% announce_loaded/1, once readers by name can see it). The order is the init/1
%% contract.
-spec publish_init_state(#class_state{}, map(), map()) -> ok.
publish_init_state(#class_state{name = ClassName}, ClassInfo, Meta) ->
    %% ADR 0087 Phase 2: Forward the per-method cross-reference index
    %% to beamtalk_xref synchronously, before init returns. Running inside init/1
    %% means the rows are registered before start/2 yields {ok, Pid}, so the
    %% class is never observable as "loaded" without its xref rows. The codegen
    %% bakes `method_xref` into the ClassInfo map (via BuilderState.methodXref);
    %% hand-coded stub classes that omit it default to [] for backward
    %% compatibility. A failure here propagates as a class-creation failure.
    {MethodXref, StateVarXref} = beamtalk_class_publish:xref_inputs(ClassInfo),
    beamtalk_class_publish:register_xref(ClassName, MethodXref),
    beamtalk_class_publish:warn_if_unindexed(ClassName, ClassInfo),
    %% Forward the per-instance-variable declaration-line index the
    %% same way, from `ClassInfo`'s `state_var_xref` key (baked by codegen via
    %% `BuilderState.stateVarXref`, the state-var analogue of `method_xref`).
    beamtalk_class_publish:register_state_var_xref(ClassName, StateVarXref),
    %% ADR 0127 §12: Register this class's `uses:` list (declaration order)
    %% with the protocol registry's users index, the same Meta-then-ClassInfo
    %% precedence and miss-safe `[]` default as `method_xref`/`state_var_xref`
    %% above — codegen does not bake `uses` into `__beamtalk_meta`/`ClassInfo`
    %% yet (ADR 0127 §10a is a later phase), so this call is a no-op for every
    %% class today, ready for codegen to start populating it.
    Uses = maps:get(uses, Meta, maps:get(uses, ClassInfo, [])),
    ok = beamtalk_protocol_registry:register_uses(ClassName, Uses),
    ok.

%% ADR 0093 §2: Announce ClassLoaded on the system bus *after* the metadata row is
%% written and, for a first start, acknowledged (BT-6484), so any subscriber that reads
%% the class hierarchy during dispatch sees a consistent view (announce-after-commit).
%% Fire-and-forget; never fails class creation.
-spec announce_loaded(class_name()) -> ok.
announce_loaded(ClassName) ->
    beamtalk_class_publish:announce_class_lifecycle('ClassLoaded', ClassName),
    %% A newly-registered class may change conforms_to/2 results for
    %% ClassName itself (a prior call, made before this class existed, could
    %% have cached `false`) — flush so the next query re-walks live state.
    beamtalk_protocol_registry:invalidate_conforms_cache(),
    ok.

handle_call({Kind, _Args} = Request, From, #class_state{module_loaded = false} = State) when
    Kind =:= new; Kind =:= spawn
->
    when_module_loaded(Request, From, State);
handle_call(
    {Kind, _Selector, _Args, _SessionCtx} = Request,
    From,
    #class_state{module_loaded = false} = State
) when
    Kind =:= class_method_call; Kind =:= metaclass_method_call
->
    when_module_loaded(Request, From, State);
handle_call(
    {spawn, Args},
    _From,
    #class_state{name = ClassName, module = Module, is_abstract = IsAbstract} = State
) ->
    {reply, beamtalk_class_instantiation:handle_spawn(Args, ClassName, Module, IsAbstract), State};
handle_call({new, Args}, _From, #class_state{name = ClassName, is_abstract = true} = State) ->
    Selector =
        case Args of
            [] -> 'new';
            _ -> 'new:'
        end,
    {reply, {error, beamtalk_class_instantiation:abstract_class_error(ClassName, Selector)}, State};
handle_call({new, Args}, _From, State) ->
    call_new(Args, State);
handle_call(class_name, _From, #class_state{name = Name} = State) ->
    {reply, Name, State};
%% ADR 0114: see rename/2's doc — the dynamic-class in-place
%% identity move `classRenameTo` calls when there is no source to recompile.
handle_call({rename_class, NewName}, _From, State) ->
    call_rename_class(NewName, State);
%% BT-4438: remove a class-side runtime fun (a ClassBuilder `classMethods:`
%% fun). The selector is dropped, so dispatch falls through to an inherited
%% method or DNU.
handle_call({remove_class_method, Selector}, _From, #class_state{name = ClassName} = State) ->
    case beamtalk_class_metadata:lookup_class_method_fun(ClassName, Selector) of
        error ->
            {reply, absent, State};
        {ok, _} ->
            {reply, removed, do_remove_class_method(Selector, State)}
    end;
%% Update class metadata after redefinition (hot reload).
%% Validation (shadowing + collision) delegated to beamtalk_class_registry.
%% ADR 0032 Phase 1: No flattened tables to rebuild or invalidate.
handle_call({update_class, ClassInfo}, _From, State) ->
    call_update_class(ClassInfo, State);
handle_call({set_doc, DocBinary}, _From, State) ->
    %% BT-4262: `doc` reads the published copy. BT-5938: whole-row publish.
    NewState = State#class_state{doc = DocBinary},
    ok = beamtalk_class_publish:publish_reflection(reflection_view(NewState)),
    {reply, ok, NewState};
handle_call({set_method_doc, Selector, DocBinary}, _From, State) ->
    NewMethodDocs = maps:put(Selector, DocBinary, State#class_state.method_docs),
    NewState = State#class_state{method_docs = NewMethodDocs},
    %% BT-3832: the doc is part of the published CompiledMethod record.
    ok = beamtalk_class_publish:publish_reflection(reflection_view(NewState)),
    {reply, ok, NewState};
%% Class method dispatch.
%% ADR 0036 Phase 2: Also handles metaclass_method_call with identical logic.
%% ADR 0032 Phase 1: Passes local class_methods; dispatch walks superclass chain.
%%
%% The 4-tuple message carries the caller's session context explicitly
%% (`{Selector, Args, {SessionPid, SessionId}}`); we seed from the tuple.
handle_call(
    {MethodCallType, Selector, Args, SessionCtx},
    From,
    #class_state{} = State
) when MethodCallType =:= class_method_call; MethodCallType =:= metaclass_method_call ->
    %% No guard on SessionCtx: `seed_session_context_from/1` accepts any term and
    %% safely no-ops on unrecognised shapes, so a malformed/empty context
    %% degrades to "no context" rather than crashing the class gen_server with a
    %% function_clause.
    Restore = beamtalk_class_session:seed_session_context_from(SessionCtx),
    dispatch_class_method(Selector, Args, From, State, Restore).

%% Run a request that runs `module`'s code once that code is loaded (BT-6804). A module's
%% `-on_load` registers or updates the class with calls to this process, and the code server
%% holds back every other caller of the module until the `-on_load` has returned. Running the
%% request here before that would make each wait for the other until a call times out. So a
%% helper process waits for the load and hands the request back (`handle_info/2`), which
%% then answers the original caller; this process stays free for the load meanwhile.
%%
%% The check runs until one request ran after it, and again after an update. A class can name
%% a module that does not exist (`moduleName:` of a ClassBuilder), and without the
%% `module_loaded` mark each of its requests would search the code path in a helper. A module whose
%% code is deleted under a live class and loads again is therefore not covered when the class
%% answered such a request before; removing a class stops its process, so only a
%% `code:delete/1` by hand does that.
-spec when_module_loaded(term(), gen_server:from(), #class_state{}) ->
    {reply, term(), #class_state{}} | {noreply, #class_state{}}.
when_module_loaded(Request, From, #class_state{name = ClassName, module = Module} = State) ->
    case beamtalk_class_metadata:is_code_loaded(ClassName, Module) of
        true ->
            handle_call(Request, From, State#class_state{module_loaded = true});
        false ->
            Class = self(),
            _ = put(?WAITING_FOR_CODE_KEY, true),
            %% Not linked or supervised on purpose: it ends when the code server ends the load.
            _ = spawn(fun() ->
                %% A load that fails is answered by the request itself, as it always was.
                _ = code:ensure_loaded(Module),
                Class ! {module_load_done, Module, Request, From}
            end),
            {noreply, State}
    end.

-doc """
Whether the class at `ClassPid` has put requests off until its module is loaded. Asks
without a call, so also while the class process is busy (BT-6804). The code server cannot
tell a load that is running from a module that does not exist.
""".
-spec is_waiting_for_code(pid()) -> boolean().
is_waiting_for_code(ClassPid) ->
    erlang:process_info(ClassPid, {dictionary, ?WAITING_FOR_CODE_KEY}) =:=
        {{dictionary, ?WAITING_FOR_CODE_KEY}, true}.

%% ADR 0114: see rename/2's doc.
-spec call_rename_class(class_name(), #class_state{}) -> {reply, term(), #class_state{}}.
call_rename_class(
    NewName,
    #class_state{name = OldName} = State
) ->
    OldRegName = beamtalk_class_registry:registry_name(OldName),
    NewRegName = beamtalk_class_registry:registry_name(NewName),
    %% BT-4808: read the facts that move with the class while `OldName` is
    %% still this process's. After the unregister below a class registered
    %% under `OldName` would answer these reads with its own row.
    Facts = renamed_class_facts(OldName),
    %% The explicit `isConstructible:` value lives in the row, which a rename
    %% rebuilds, so it moves with the class.
    ExplicitConstructible =
        case beamtalk_class_metadata:lookup_is_constructible(OldName) of
            {ok, Value} -> Value;
            unknown -> undefined
        end,
    %% BT-6486: the keys the rename moves are read here too, while `OldName` is still this
    %% class's: the rename records that lead to it, and the dead incarnations that name it.
    %% After the unregister another rename can write a record to `OldName` (a class renamed
    %% to it) or relabel a row, and a read of the tables then would move that one with this.
    Leading = beamtalk_class_registry:renames_leading_to(OldName),
    DeadPids = beamtalk_class_registry:dead_pids_named(OldName),
    %% BT-6544: so are the rows that name the class, its subclasses and its `uses:` list.
    Subclasses = beamtalk_class_metadata:match_subclasses(OldName),
    Uses = beamtalk_protocol_registry:used_protocols(OldName),
    %% BT-6501: marked before the name goes, so a reader that finds the class alive and
    %% nameless waits for the rename (`beamtalk_class_registry:recover_class/1`).
    ok = beamtalk_class_registry:mark_renaming(OldName, self()),
    true = erlang:unregister(OldRegName),
    %% TOCTOU guard (review feedback on PR #3523): `rename/2`'s own
    %% `erlang:whereis/1` check happens before this call is even sent, so a
    %% concurrent registration of `NewRegName` in between would otherwise
    %% crash this gen_server on the plain `true = erlang:register(...)` this
    %% replaced — after `OldRegName` is already gone, leaving the class
    %% unreachable under either name. Caught and rolled back here instead,
    %% so the caller gets the same clean `{error, {already_registered, _}}`
    %% `rename/2`'s pre-check is meant to produce.
    Registered =
        try
            erlang:register(NewRegName, self())
        catch
            _:_ -> false
        end,
    case Registered of
        true ->
            %% BT-5938: the renamed row lands whole in one insert, carrying the
            %% facts that move with the class (BT-4409, BT-4299, BT-5161).
            beamtalk_class_publish:publish_class(
                create,
                reflection_view(State#class_state{name = NewName}),
                renamed_class_meta(Facts),
                ExplicitConstructible,
                %% The index keeps no rows under the new name (rename never
                %% re-registers them), so the row holds none to rebuild.
                {[], []}
            ),
            beamtalk_class_registry:record_class_pid(self(), NewName),
            %% BT-6479: a class object that holds `OldName` follows the rename by name.
            ok = beamtalk_class_registry:record_rename_from(OldName, NewName, Leading, self()),
            %% BT-4552: kept dead incarnations follow the rename, so a class
            %% object taken before both recovers to this class, and none is
            %% left naming `OldName` for a later, unrelated class of that name.
            beamtalk_class_registry:move_class_pids(DeadPids, OldName, NewName),
            %% BT-6544: the subclasses and the `uses:` list follow, before the old row
            %% goes, so a walk up from a subclass finds a row at either name.
            ok = move_uses(OldName, NewName, Uses),
            ok = reparent_subclasses(Subclasses, OldName, NewName),
            %% BT-4808: only this class's own row and dependents; a class that
            %% registered `OldName` since the unregister keeps its own.
            _ = beamtalk_class_metadata:delete_if_owner(OldName, self()),
            %% A subclass whose row landed meanwhile is re-pointed too: one whose define
            %% resolved its superclass before this rename's mark (a ClassBuilder define
            %% that sees the mark waits for the rename, BT-6558) and landed before the
            %% drop above is found now.
            ok = reparent_subclasses(
                beamtalk_class_metadata:match_subclasses(OldName) -- Subclasses, OldName, NewName
            ),
            beamtalk_class_monitor:unwatch(OldName),
            beamtalk_class_monitor:watch(NewName, self()),
            ok = beamtalk_class_registry:clear_renaming(OldName, self()),
            {reply, ok, State#class_state{name = NewName}};
        false ->
            %% Residual gap, not closed here (review feedback on PR #3523):
            %% this rollback assumes `OldRegName` is still free. Another
            %% process registering under `OldRegName` in the narrow window
            %% since `erlang:unregister/1` above would crash this same
            %% gen_server the same way the guard above was written to
            %% avoid — one level deeper. Accepted as out of scope: closing
            %% it fully would need the same guard nested again with no
            %% further fallback once nesting runs out, for a race
            %% narrower than the one this function already targets.
            true = erlang:register(OldRegName, self()),
            ok = beamtalk_class_registry:clear_renaming(OldName, self()),
            {reply, {error, {already_registered, NewName}}, State}
    end.

%% BT-6544: the `uses:` list a rename read under `OldName` moves to `NewName`. No class can
%% register `OldName` before the rename finishes (its first start waits, BT-6520), so the
%% rows under `OldName` are still this class's.
-spec move_uses(class_name(), class_name(), [atom()]) -> ok.
move_uses(OldName, NewName, Uses) ->
    ok = beamtalk_protocol_registry:register_uses(NewName, Uses),
    ok = beamtalk_protocol_registry:unregister_uses(OldName),
    beamtalk_protocol_registry:invalidate_conforms_cache().

%% BT-6544: each subclass that named `OldName` names `NewName`: its row now
%% (`beamtalk_class_metadata:reparent/3`), and its process when it handles the
%% `superclass_renamed` cast, so its next publish keeps the new name. A cast, not a call: a
%% subclass's process can be inside a call to this class, which waits on this handler.
-spec reparent_subclasses([class_name()], class_name(), class_name()) -> ok.
reparent_subclasses(Subclasses, OldName, NewName) ->
    lists:foreach(
        fun(Subclass) ->
            case beamtalk_class_metadata:reparent(Subclass, OldName, NewName) of
                {ok, Owner} when is_pid(Owner) ->
                    gen_server:cast(Owner, {superclass_renamed, OldName, NewName});
                _ ->
                    ok
            end
        end,
        Subclasses
    ).

%% The `Meta` shape `publish_class/5` reads, rebuilt from the facts a rename
%% carried over from the old row.
-spec renamed_class_meta(#{atom() => term()}) -> map().
renamed_class_meta(Facts) ->
    maps:filter(
        fun(_Key, Value) -> Value =/= undefined end,
        #{
            direct_constructors => maps:get(direct_constructors, Facts),
            defines_user_class_new1 => maps:get(defines_new1, Facts),
            defines_user_class_new0 => maps:get(defines_new0, Facts),
            process_bound_class_selectors => maps:get(process_bound_selectors, Facts)
        }
    ).

%% The class-metadata facts a rename copies from `OldName` to `NewName`, read
%% before the old registered name is released (BT-4808).
-spec renamed_class_facts(class_name()) -> #{atom() => term()}.
renamed_class_facts(OldName) ->
    #{
        direct_constructors => beamtalk_class_metadata:lookup_direct_constructors(OldName),
        defines_new1 =>
            case beamtalk_class_metadata:lookup_defines_user_class_new1(OldName) of
                unknown -> undefined;
                Defines -> Defines
            end,
        defines_new0 =>
            case beamtalk_class_metadata:lookup_defines_user_class_new0(OldName) of
                unknown -> undefined;
                DefinesNew0 -> DefinesNew0
            end,
        process_bound_selectors =>
            case beamtalk_class_metadata:lookup_process_bound_selectors(OldName) of
                {ok, ProcessBound} -> ProcessBound;
                unknown -> undefined
            end
    }.

-spec call_update_class(map(), #class_state{}) ->
    {reply, {ok, [atom()]} | {error, term()}, #class_state{}}.
call_update_class(ClassInfo, #class_state{name = ClassName} = State) ->
    OldModule = State#class_state.module,
    case beamtalk_class_registry:validate_class_update(ClassName, OldModule, ClassInfo) of
        {error, Error} ->
            {reply, {error, Error}, State};
        ok ->
            %% apply_class_info/2 publishes the whole row, reflection included.
            NewState = apply_class_info(State, ClassInfo),
            %% ADR 0050 Phase 3: Notify compiler server of class redefinition.
            %% The new module is already loaded, so __beamtalk_meta/0 is fresh.
            NewModule = NewState#class_state.module,
            NewMeta = beamtalk_class_metadata:read_meta_detailed(NewModule),
            case NewMeta of
                {ok, Meta} ->
                    %% This `update_class` path is hit by ordinary
                    %% stdlib bootstrap too (the metaclass-tower
                    %% stubs are registered, then `update_class`'d
                    %% when their compiled `.bt` modules load) — not
                    %% just live hot-reload — so it needs the same
                    %% "compiler server may be absent" guard as the
                    %% on_load registration path above.
                    beamtalk_class_publish:notify_compiler_server_register(ClassName, Meta);
                {invalid, Why} ->
                    ?LOG_DEBUG(
                        "Failed to read __beamtalk_meta from ~p: ~p",
                        [NewModule, Why],
                        #{domain => [beamtalk, runtime]}
                    );
                none ->
                    ok
            end,
            %% ADR 0087 Phase 2: Refresh the xref index on class
            %% redefinition. This path is hit both by interactive/hot redefinition
            %% (Phase 4 territory) and, more importantly for Phase 2, by the normal
            %% stdlib bootstrap: the metaclass-tower stubs (Class, Metaclass, …) are
            %% registered by beamtalk_bootstrap, then `update_class`'d when their
            %% compiled .bt modules load. Without this refresh those classes would
            %% keep only their bootstrap `unindexed_runtime_fun` rows and never gain
            %% the compiled `indexed` rows. We purge first because Phase 1's
            %% register_class/2 only inserts (the old-generation sweep is Phase 4),
            %% so a plain re-register would leave stale rows behind.
            {MethodXref, StateVarXref} = beamtalk_class_publish:xref_inputs(ClassInfo),
            beamtalk_class_publish:refresh_xref(ClassName, MethodXref),
            beamtalk_class_publish:warn_if_unindexed(ClassName, ClassInfo),
            %% State-var rows were already cleared by refresh_xref's
            %% purge_class/1 above (it purges every xref table, state vars
            %% included) — a plain register (not a refresh_xref-style
            %% purge-then-register) is enough here.
            beamtalk_class_publish:register_state_var_xref(ClassName, StateVarXref),
            %% ADR 0127 §12 / BT-3593: re-register this class's `uses:`
            %% list on hot reload — `register_uses/2` itself clears the
            %% class's prior reverse-index rows first, so a changed `uses:`
            %% set never leaves stale entries in the users index. Reads the
            %% freshly-read `Meta` above first (the only place codegen bakes
            %% `uses` — see `init/1`'s identical `Meta`-then-`ClassInfo`
            %% precedence for every other codegen-baked field): `ClassInfo`
            %% here is the raw `update_class` call argument, which never
            %% carries `uses` itself, so reading it alone (as this line
            %% previously did) silently WIPED the users index on every
            %% `register_class/0` call after the very first — `on_load`'s own
            %% synchronous `register_class/0` (see `activate_module/4`'s doc)
            %% installs the correct set via `init/1`'s `Meta` read, then
            %% `activate_module/4`'s own explicit, "redundant, harmless"
            %% second `register_class/0` call reached this handler instead of
            %% `init/1` (the class already existed) and cleared it right back
            %% out — found via BT-3593's own fan-out test coverage actually
            %% exercising `users_of/1` end-to-end for the first time.
            UsesForRegistration =
                case NewMeta of
                    {ok, #{uses := Uses}} -> Uses;
                    _ -> maps:get(uses, ClassInfo, [])
                end,
            beamtalk_protocol_registry:register_uses(ClassName, UsesForRegistration),
            %% ADR 0093 §2: hot redefinition is also a ClassLoaded —
            %% announced from the handle_call reply path after the refreshed
            %% metadata is committed.
            beamtalk_class_publish:announce_class_lifecycle('ClassLoaded', ClassName),
            %% Hot reload can change ClassName's method set (and this
            %% is also the path classRemoveSelector/2 takes for a local-method
            %% removal, via beamtalk_repl_eval:remove_method/4's recompile),
            %% which changes conforms_to/2 for ClassName and every descendant
            %% re-walked through it — flush rather than tracking descendants.
            beamtalk_protocol_registry:invalidate_conforms_cache(),
            {reply, {ok, NewState#class_state.fields}, NewState}
    end.

-spec call_new(list(), #class_state{}) -> {reply, term(), #class_state{}}.
call_new(
    Args,
    #class_state{
        name = ClassName,
        module = Module,
        class_methods = ClassMethods
    } = State
) ->
    %% When Args is non-empty and the class (or any ancestor) has a user-defined
    %% `class new:` method, route the `new:` call through dispatch instead of the
    %% generic field-initialisation constructor.
    %% This lets `List new: #(1,2,3)` call `List class new:` rather than the
    %% `Object.new:` dict-initialiser (which would error on a non-map argument).
    %%
    %% Note: the `classMethods` metadata includes auto-generated `new:` for all
    %% classes, so `is_map_key/2` alone cannot distinguish user-defined from
    %% auto-generated. We check `erlang:function_exported/3` on each module in the
    %% superclass chain, which is true only when the BEAM module contains an
    %% explicit `class_new:` function — correctly supporting inherited constructors.
    %%
    %% BT-4409: an ADR 0084 runtime fun on the class
    %% itself for `new`/`new:` is honoured the same way: it is what turned the
    %% caller's direct constructor path off (`direct_call_ok/2`), so this
    %% fallback must answer it rather than the synthesized constructor.
    Selector =
        case Args of
            [] -> 'new';
            _ -> 'new:'
        end,
    %%
    %% BT-4479: `new` honours an inherited user class-side `new` the same way
    %% (`Announcer subclass: MyAnnouncer`, `MyAnnouncer new`): when an ancestor
    %% published `defines_user_class_new0` and this class has no `new` of its
    %% own, the send goes through class dispatch to that ancestor's `class new`
    %% instead of the class's synthesized `new/0`. Fail-open: should dispatch
    %% find no `new` (a stale fact), fall back to the constructor below.
    InheritedNew = Args =:= [] andalso beamtalk_class_metadata:inherits_user_class_new(ClassName),
    ShadowedOrChain =
        constructor_shadowed(ClassName, Selector) orelse
            (Args =/= [] andalso has_class_new_in_chain(ClassName, Module)),
    DispatchResult =
        case ShadowedOrChain orelse InheritedNew of
            true ->
                beamtalk_class_dispatch:handle_class_method_call(
                    Selector, Args, ClassName, Module, ClassMethods
                );
            false ->
                skip
        end,
    case DispatchResult of
        {reply, Result} ->
            {reply, Result, State};
        {error, not_found} when not InheritedNew orelse ShadowedOrChain ->
            Err = beamtalk_error:new(does_not_understand, ClassName, Selector),
            {reply, {error, Err}, State};
        _ ->
            %% `skip`, or an inherited-`new` fact with no `new` to run.
            case beamtalk_class_instantiation:handle_new(Args, ClassName, Module) of
                {ok, NewResult} -> {reply, {ok, NewResult}, State};
                {error, Error} -> {reply, {error, Error}, State}
            end
    end.

%% BT-6544: the superclass was renamed (`reparent_subclasses/3`). The process takes the new
%% name, so its next publish keeps it, and re-points its row again in case a publish of its own
%% put the old name back after the renaming class re-pointed it. A class that has re-parented
%% itself since keeps its superclass.
handle_cast(
    {superclass_renamed, OldName, NewName},
    #class_state{name = ClassName, superclass = OldName} = State
) ->
    _ = beamtalk_class_metadata:reparent(ClassName, OldName, NewName),
    {noreply, State#class_state{superclass = NewName}};
%% Nothing else casts to a class process (`beamtalk_message_dispatch:cast/3` answers `ok`
%% for a class receiver without sending), so every other cast is ignored.
handle_cast(_Msg, State) ->
    {noreply, State}.

%% BT-6804: a request `when_module_loaded/3` put off.
handle_info({module_load_done, Module, Request, From}, #class_state{module = Current} = State0) ->
    _ = erase(?WAITING_FOR_CODE_KEY),
    %% An update may have given the class another module since: check that one as well.
    State =
        case Module of
            Current -> State0#class_state{module_loaded = true};
            _ -> State0
        end,
    case handle_call(Request, From, State) of
        {reply, Reply, NewState} ->
            gen_server:reply(From, Reply),
            {noreply, NewState};
        {noreply, _} = NoReply ->
            NoReply
    end;
handle_info(_Info, State) ->
    {noreply, State}.

terminate(Reason, #class_state{name = ClassName}) ->
    %% BT-4622: only a deliberate stop (removeFromSystem, rename, reload:
    %% `gen_server:stop/1`) removes the class. A callback exception is a
    %% crash, like an untrappable kill (which skips this callback): the
    %% metadata and reverse-index rows stay so `beamtalk_class_monitor` (or
    %% lazy recovery on the next send) can restart the class, no
    %% `ClassRemoved` is announced, and pg and the pid-keyed indexes are left
    %% to their readers' liveness filters, as after a kill.
    case beamtalk_class_registry:is_deliberate_stop(Reason) of
        true -> beamtalk_object_class_teardown:remove_class_registration(ClassName);
        false -> ok
    end,
    ok.

%% ADR 0032 Phase 1: No flattened tables to rebuild after hot reload.
code_change(OldVsn, State, Extra) ->
    {ok, NewState} = beamtalk_hot_reload:code_change(OldVsn, State, Extra),
    {ok, NewState}.

%%====================================================================
%% Internal functions
%%====================================================================

-doc """
Run a class-method (or metaclass-method) call against this class gen_server's
state, restoring the previously-seeded session context afterwards.

`Restore` is the zero-arity closure returned by `seed_session_context_from/1`.
It is always run, even on a method-body crash, so a
concurrent call from another session never observes a stale mirrored context.

Also mirrors the caller's pid into `beamtalk_dispatch_caller_pid` for
the duration of the call. `From` is already supplied here for free by every
`handle_call` — no wire-protocol change, unlike the session context above.
`File open:mode:` reads this key to resolve tier-2 (calling-actor) FileHandle
ownership when there is no session context to fall back to (tier 1).
""".
-spec dispatch_class_method(
    atom(), list(), {pid(), term()} | term(), #class_state{}, fun(() -> ok)
) -> {reply, term(), #class_state{}} | {noreply, #class_state{}}.
%% ADR 0153 decision 7 (BT-5155): `Cls hasField:`, `Cls clearField:`,
%% `Cls fieldAt:` and `Cls fieldAt:put:` used to be answered here from the
%% class variables, ahead of the lookup (ADR 0124, BT-4148). A class has no
%% fields now, so they take the ordinary lookup: a class method of that name
%% answers, and otherwise the `Class` protocol fallthrough refuses them
%% (`beamtalk_class_dispatch:try_class_chain_fallthrough/3`), so the send
%% raises does_not_understand like any selector the class does not understand.
dispatch_class_method(Selector, Args, From, State, Restore) ->
    #class_state{
        class_methods = ClassMethods,
        instance_methods = InstanceMethods,
        name = ClassName,
        module = Module
    } = State,
    PrevCaller = put(beamtalk_dispatch_caller_pid, caller_pid(From)),
    try
        beamtalk_class_dispatch:handle_class_method_call(
            Selector, Args, ClassName, Module, ClassMethods
        )
    of
        {reply, Result} ->
            {reply, Result, State};
        test_spawn ->
            beamtalk_test_case:spawn_test_execution(
                Selector, Args, ClassName, Module, InstanceMethods, From
            ),
            {noreply, State};
        {error, not_found} ->
            {reply, {error, not_found}, State}
    after
        beamtalk_class_session:restore_dict_key(beamtalk_dispatch_caller_pid, PrevCaller),
        Restore()
    end.

-doc """
Is `Selector` an instance-field reflection selector (`hasField:`,
`clearField:`, `fieldAt:`, `fieldAt:put:`)? A class has no fields (ADR 0153
decision 7), so a class object does not understand these unless it defines a
class method of that name: the `Class` protocol fallthrough
(`beamtalk_class_dispatch:try_class_chain_fallthrough/3`) and `respondsTo:`
(`beamtalk_primitive:class_responds_to/2`) refuse them.
""".
-spec is_field_reflection_selector(atom()) -> boolean().
is_field_reflection_selector('hasField:') -> true;
is_field_reflection_selector('clearField:') -> true;
is_field_reflection_selector('fieldAt:') -> true;
is_field_reflection_selector('fieldAt:put:') -> true;
is_field_reflection_selector(_Selector) -> false.

-spec caller_pid({pid(), term()} | term()) -> pid() | undefined.
caller_pid({CallerPid, _Tag}) when is_pid(CallerPid) -> CallerPid;
caller_pid(_) -> undefined.

-doc """
Read the immediate caller's pid mirrored by `dispatch_class_method/5` for the
duration of the current class-method call, or `undefined` outside one (or on a
dispatch path — self-send, `perform:`, test-execution spawn — that reaches a
class method without going through `dispatch_class_method/5` at all).

This is the accessor consumers should use rather than reading the
`beamtalk_dispatch_caller_pid` process-dictionary key directly, so the
coupling between writer and reader is greppable/xref-visible instead of a bare
atom shared by convention between two apps.
""".
-spec dispatch_caller_pid() -> pid() | undefined.
dispatch_caller_pid() ->
    case get(beamtalk_dispatch_caller_pid) of
        Pid when is_pid(Pid) -> Pid;
        _ -> undefined
    end.

-doc """
Whether an ADR 0084 runtime class-method fun of `ClassName` answers the
constructor `Selector` (`new` or `new:`) (BT-4409). The `{new, _}` handler then
runs it like any other class method (`handle_class_method_call/5`) instead of
the synthesized constructor, so a constructor shadowed after a caller warmed up
is honoured on the path the caller falls back to. The raw shadow flag
(`beamtalk_class_shadow_flags:is_shadowed/1`, one `persistent_term` read)
pre-screens the common unshadowed class. Only the class's own runtime funs
count: an ancestor's `new:` fun is declined on the direct path through
`beamtalk_class_metadata:chain_has_user_new1/1`.
""".
-spec constructor_shadowed(class_name(), selector()) -> boolean().
constructor_shadowed(ClassName, Selector) ->
    beamtalk_class_shadow_flags:is_shadowed(ClassName) andalso
        beamtalk_class_metadata:lookup_class_method_fun(ClassName, Selector) =/= error.

-doc """
Check whether `class_new:/2` is exported anywhere in the superclass chain.

Walks the ETS hierarchy table from `ClassName` upward.  Returns `true` as soon as
a module exporting `class_new:'/2` is found, `false` if none is found in the chain.
This correctly supports inherited `class new:` constructors: a subclass that does
not override `class new:` will still route through the parent's implementation.

We use `function_exported/3` rather than checking the `classMethods` metadata map
because the metadata includes auto-generated `new:` entries for all classes,
making it impossible to distinguish user-defined from auto-generated with a map
key check alone.
""".
-spec has_class_new_in_chain(class_name(), atom()) -> boolean().
has_class_new_in_chain(ClassName, Module) ->
    %% Each ancestor's module comes from its published row: no call into
    %% another class process while this one is inside a call, and an ancestor
    %% with no row (gone) ends the chain, as an unregistered one did before.
    StepFun = fun
        (Name, 0) ->
            step_class_new(Module, Name);
        (Name, _Depth) ->
            case beamtalk_class_metadata:lookup_module(Name) of
                {ok, AncestorModule} -> step_class_new(AncestorModule, Name);
                not_found -> not_found
            end
    end,
    beamtalk_hierarchy:walk_ancestors(ClassName, StepFun, ?MAX_HIERARCHY_DEPTH) =:= {found, true}.

-spec step_class_new(atom(), class_name()) -> beamtalk_hierarchy:step_result(true).
step_class_new(Module, Name) ->
    case erlang:function_exported(Module, 'class_new:', 2) of
        true ->
            {found, true};
        false ->
            case beamtalk_class_metadata:lookup_superclass(Name) of
                {ok, Super} -> {next, Super};
                not_found -> {next, none}
            end
    end.

-doc """
Read __beamtalk_meta/0 from a compiled module.

Returns the meta map or #{} if the function is not exported or fails.
ADR 0050 Phase 5: Used by init/1 and apply_class_info/2 to read static metadata.
""".
-spec read_meta(atom()) -> map().
read_meta(Module) ->
    case beamtalk_class_metadata:read_meta(Module) of
        {ok, M} -> M;
        not_available -> #{}
    end.

-doc """
Convert a method_info map from __beamtalk_meta/0 to the internal format.

Returns {MethodMap, ReturnTypes} where:
  MethodMap: selector => #{arity => N, is_sealed => bool, ...}
  ReturnTypes: selector => atom (only for non-none return types)

Falls back to FallbackMethods when MetaMethodInfo is undefined (dynamic classes
without __beamtalk_meta/0 pass method closures via ClassInfo instead).

The full method info map is preserved (including is_sealed, param_types, etc.)
because runtime tooling (e.g. :help) reads these keys from __method_info__.
""".
-spec meta_to_methods(map() | undefined, map()) -> {map(), map()}.
meta_to_methods(undefined, FallbackMethods) ->
    %% No meta available: return fallback methods with empty return types.
    %% Callers that need to preserve explicit return_types must merge them separately.
    {FallbackMethods, #{}};
meta_to_methods(MetaMethodInfo, _FallbackMethods) when is_map(MetaMethodInfo) ->
    ReturnTypes = maps:filtermap(
        fun
            (_Sel, #{return_type := RT}) when RT =/= none -> {true, RT};
            (_, _) -> false
        end,
        MetaMethodInfo
    ),
    {MetaMethodInfo, ReturnTypes}.

-doc """
The read-only slice of `#class_state{}` that `beamtalk_class_publish` needs to
publish reflection metadata and notify the compiler of a hot-patch. Keeps the
record private to this module.
""".
-spec reflection_view(#class_state{}) -> beamtalk_class_publish:reflection_view().
reflection_view(#class_state{} = S) ->
    #{
        name => S#class_state.name,
        module => S#class_state.module,
        superclass => S#class_state.superclass,
        is_sealed => S#class_state.is_sealed,
        is_abstract => S#class_state.is_abstract,
        is_typed => S#class_state.is_typed,
        is_internal => S#class_state.is_internal,
        shape_version => S#class_state.shape_version,
        doc => S#class_state.doc,
        fields => S#class_state.fields,
        field_defaults => S#class_state.field_defaults,
        instance_methods => S#class_state.instance_methods,
        class_methods => S#class_state.class_methods,
        method_return_types => S#class_state.method_return_types,
        class_method_return_types => S#class_state.class_method_return_types,
        method_source => S#class_state.method_source,
        method_signatures => S#class_state.method_signatures,
        method_docs => S#class_state.method_docs,
        class_method_source => S#class_state.class_method_source,
        class_method_signatures => S#class_state.class_method_signatures,
        class_method_docs => S#class_state.class_method_docs
    }.

-doc """
BT-4438: remove the class-side runtime fun for `Selector`, which the caller
has found installed (a ClassBuilder `classMethods:` fun). The metadata writes
run in the order that keeps a concurrent dispatch from resolving a selector
with no body: publish the reduced selector set, then drop the fun, then close
the gate if this class has no runtime funs left.
""".
-spec do_remove_class_method(selector(), #class_state{}) -> #class_state{}.
do_remove_class_method(Selector, #class_state{name = ClassName} = State) ->
    %% ADR 0142 §2: a class-metadata write -- erase the derived direct-call
    %% flags and static call keys of this class and its descendants first.
    beamtalk_class_shadow_flags:invalidate(ClassName),
    OldClassMethods = State#class_state.class_methods,
    %% Only an entry that is itself a runtime fun is dropped: a fun that shadows
    %% a compiled method lives in the funs table alone, and removing it leaves
    %% the compiled entry (and its source and types) in place.
    DropsEntry = beamtalk_class_publish:is_runtime_fun_info(
        maps:get(Selector, OldClassMethods, undefined)
    ),
    NewState =
        case DropsEntry of
            true ->
                State#class_state{
                    class_methods = maps:remove(Selector, OldClassMethods),
                    class_method_source = maps:remove(
                        Selector, State#class_state.class_method_source
                    ),
                    class_method_signatures = maps:remove(
                        Selector, State#class_state.class_method_signatures
                    ),
                    class_method_return_types = maps:remove(
                        Selector, State#class_state.class_method_return_types
                    )
                };
            false ->
                State
        end,
    NewClassMethods = NewState#class_state.class_methods,
    %% A concurrent dispatch in another process that already resolved
    %% `Selector` to this class may read the funs table after the publish below
    %% drops the fun and run the compiled branch instead (ADR 0084's lock-free
    %% reads).
    %% BT-5938: one whole-row insert publishes the selector set and gate, then
    %% the removed fun is dropped.
    %% BT-4301 pattern: the erase after the change is visible happens inside
    %% `publish_update/2` (below), once the row has landed.
    beamtalk_class_publish:warn_stale_subclass_constructors(
        ClassName, OldClassMethods, NewClassMethods
    ),
    case DropsEntry of
        true ->
            ok = beamtalk_class_publish:purge_xref_method(ClassName, true, Selector);
        false ->
            ok
    end,
    View = reflection_view(NewState),
    ok = beamtalk_class_publish:publish_reflection(View),
    beamtalk_class_publish:notify_hot_patch(View),
    beamtalk_protocol_registry:invalidate_conforms_cache(),
    NewState.

-doc """
Apply ClassInfo map to existing State, returning updated State.
ADR 0032 Phase 1: No flattened tables to rebuild.
ADR 0050 Phase 5: Static metadata read from __beamtalk_meta/0 on the new module.
""".
-spec apply_class_info(#class_state{}, map()) -> #class_state{}.
apply_class_info(State, ClassInfo) ->
    %% ADR 0142 §2 (BT-4299): a reload is a class-metadata write; the publish
    %% below erases the derived direct-call flag (under its per-tag lock) once
    %% the new row is visible, and the next send re-derives it. The raw input
    %% that bars the in-caller fast path (`runtime_fun`) is raised before the
    %% row's gate opens; the class-method owner memo (BT-4300) is kept
    %% consistent by the derived-fact cache's generation counter.
    %% NewModule/NewIsAbstract/NewSuperclass are cached in the process
    %% dictionary and published in the ETS row below, by one publish.
    NewModule = maps:get(module, ClassInfo, State#class_state.module),

    %% ADR 0050 Phase 5: Prefer meta from ClassInfo when available (same reason as init/1:
    %% erlang:function_exported/3 returns false during on_load, so read_meta/1 returns #{}).
    %% Falls back to read_meta for explicit hot-reload calls made outside on_load.
    Meta = class_meta(NewModule, ClassInfo),

    %% ADR 0057: Fix stale superclass left by bootstrap stubs. Bootstrap stubs register
    %% abstract stdlib classes with placeholder superclasses (e.g. 'Class' → 'Object').
    %% When the compiled stdlib module loads and calls update_class, Meta now carries the
    %% correct superclass from __beamtalk_meta/0. We update both the gen_server field and
    %% the ETS hierarchy table so all hierarchy traversal code sees the right value.
    %% Dynamic classes (no compiled module) have Meta = #{} so maps:find returns error
    %% and their existing superclass is preserved unchanged.
    NewSuperclass =
        case maps:find(superclass, Meta) of
            %% key absent — keep existing
            error -> State#class_state.superclass;
            %% root class (codegen emits 'nil')
            {ok, nil} -> none;
            %% corrected value from compiled module
            {ok, S} -> S
        end,
    Projected = project_class_info(
        State#class_state{module = NewModule, module_loaded = false}, ClassInfo, Meta, NewSuperclass
    ),
    NewClassMethods = Projected#class_state.class_methods,

    NewState = Projected,
    %% ADR 0084: reload is memory-vs-disk reconciliation (ADR 0082) — disk
    %% wins. The one publish below writes the reloaded identity, selectors,
    %% constructor/constant/process-bound facts, field defaults, reflection,
    %% flags and doc in a single `ets:insert`, so dispatch and reflection never
    %% observe some of them old and some new mid-reload (all may change: new
    %% superclass, recompiled module, added class methods). It also reconciles
    %% the runtime class-method funs (a pure compiled reload purges them and
    %% closes the gate; a builder re-register seeds its funs before dropping the
    %% stale ones, so an in-caller send never sees the gap, BT-5161), reconciles
    %% the per-method records, and erases the derived direct-call flag of this
    %% class and every descendant once the row is visible (ADR 0142 §2, BT-4299,
    %% BT-4301: that flag folds in the published superclass links).
    %% Disk wins: a reload that carries no explicit `isConstructible:` clears it
    %% (the value rides in the same insert).
    beamtalk_class_publish:publish_class(
        reload,
        reflection_view(NewState),
        Meta,
        maps:get(is_constructible, ClassInfo, undefined),
        beamtalk_class_publish:xref_inputs(ClassInfo)
    ),
    %% BT-4126: the publish above re-bakes only this class's own row; say so when
    %% the reload leaves descendants' baked `direct_constructors` behind their
    %% ancestors (informational: their dynamic `new:` re-checks the chain at
    %% run time, BT-4409). Static class-method call sites are guarded by
    %% `direct_call_ok/2` (ADR 0142 §2, BT-4301), so they cannot go stale and
    %% need no warning.
    beamtalk_class_publish:warn_stale_subclass_constructors(
        State#class_state.name, State#class_state.class_methods, NewClassMethods
    ),
    %% BT-6769: a loaded subclass that overrides a method this reload sealed.
    #class_state{name = Name} = State,
    beamtalk_sealed_methods:warn_newly_sealed(
        Name, class, State#class_state.class_methods, NewClassMethods
    ),
    beamtalk_sealed_methods:warn_newly_sealed(
        Name, instance, State#class_state.instance_methods, NewState#class_state.instance_methods
    ),
    NewState.
