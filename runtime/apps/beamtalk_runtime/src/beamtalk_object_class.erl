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

%% API
-export([
    start/2,
    restart/2,
    start_process/2,
    code_replaced/1,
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
    handle_cast/2,
    handle_info/2,
    terminate/2,
    code_change/3
]).

%% BT-5047: used by the specs of the modules split out of this one.
-export_type([class_name/0, selector/0]).

-type class_name() :: atom().
-type selector() :: atom().
%% Process dictionary key of the class process: see `is_waiting_for_code/1`.
-define(WAITING_FOR_CODE_KEY, '$beamtalk_class_waiting_for_code').

%% The class's facts are in its row (ADR 0158); its name is in the registry's pid index. The
%% process keeps neither (ADR 0167 §1).
-record(class_state, {
    %% BT-6804: the module whose code was seen loaded since the class was last defined
    %% (`when_module_loaded/3`). Until then a request that runs module code checks.
    loaded_module = none :: {loaded, module()} | none
}).

%%====================================================================
%% API
%%====================================================================

-doc """
Start the class `ClassName` from the definition `ClassInfo`, or answer
`{error, {already_started, Pid}}` when it is running.

One request to `beamtalk_class_registrar`, which starts the process under
`beamtalk_class_sup` and publishes the class. `{error, _}` leaves no class behind that was not
there before.
""".
-spec start(class_name(), map()) -> {ok, pid()} | {error, term()}.
start(ClassName, ClassInfo) ->
    beamtalk_class_registrar:create(ClassName, ClassInfo).

-doc """
`start/2` for a crash restart (`beamtalk_class_registry:restart_class/1`), held to the
restart limit: a class whose limit is spent answers
`{error, {restart_limit, Name, Max, WindowMs}}` and nothing is started.
""".
-spec restart(class_name(), map()) -> {ok, pid()} | {error, term()}.
restart(ClassName, ClassInfo) ->
    beamtalk_class_registrar:restart(ClassName, ClassInfo).

-doc """
Start the bare class process, under the class's registered name: linked for
`beamtalk_class_sup`, or not, when no supervisor runs. `beamtalk_class_registrar` then
publishes the class; until it has, the class does not exist for a reader.
""".
-spec start_process(link | nolink, class_name()) -> gen_server:start_ret().
start_process(link, ClassName) ->
    gen_server:start_link(process_name(ClassName), ?MODULE, [], []);
start_process(nolink, ClassName) ->
    gen_server:start(process_name(ClassName), ?MODULE, [], []).

-spec process_name(class_name()) -> {local, atom()}.
process_name(ClassName) ->
    {local, beamtalk_class_registry:registry_name(ClassName)}.

-doc """
Tell the class at `ClassPid` that it is being redefined: its module may be loading again
(`when_module_loaded/3`). A cast, because the registrar never waits for a class process.
""".
-spec code_replaced(pid()) -> ok.
code_replaced(ClassPid) ->
    gen_server:cast(ClassPid, code_replaced).

-doc "Start a class linked to the caller (tests).".
-spec start_link(class_name(), map()) -> {ok, pid()} | {error, term()}.
start_link(ClassName, ClassInfo) ->
    case start_process(link, ClassName) of
        {ok, Pid} -> beamtalk_class_registrar:adopt(ClassName, Pid, ClassInfo);
        {error, _} = Failed -> Failed
    end.

-doc "Start a class process with minimal info (for testing).".
-spec start_link(map()) -> {ok, pid()} | {error, term()}.
start_link(ClassInfo) ->
    ClassName = maps:get(name, ClassInfo),
    start_link(ClassName, ClassInfo).

-doc """
Move a DYNAMIC (ClassBuilder, no backing source) class from `OldName` to `NewName` in
place: same process, new name.

Backs `classRenameTo`'s dynamic-class row (ADR 0114 § "Refusal vs flushability"). A dynamic
class has no source to recompile, so nothing creates a new class under `NewName` the way an
ordinary class's rename does (`beamtalk_class_refactor:classRenameTo/2`).

## What moves to `NewName`

All of it in one request to `beamtalk_class_registrar`, so by the time this answers:

- the class's row, with the facts that move with it (constructors, process-bound
  selectors, the explicit `isConstructible:` value), its registered name, pid-index entry,
  kept dead incarnations and class-monitor watch;
- a rename record from `OldName` (and every record that led to `OldName`) to `NewName`,
  so a class object that holds `OldName` follows the class;
- its `uses:` list (`beamtalk_protocol_registry`) and what its constructors made
  (`beamtalk_constructor_owner`);
- the superclass of every subclass (BT-6544). A subclass that is defined later, by a
  definition that still names `OldName`, gets the renamed class too, as long as no other
  class has taken `OldName` (`beamtalk_class_registrar`).

What the rename does not touch: other classes' source that names `OldName`
(`beamtalk_class_refactor:classRenameTo/2` rewrites that), and, as a known, accepted gap,
the native-backing-module index and the compiler server's class cache. Both come from the
class's compiled meta, which a dynamic class does not have.

A class whose process died is restarted first. The answer is
`{error, {already_registered, NewName}}` when a class holds `NewName`, and the errors of
`update_class/2` otherwise; no exit reaches the caller.
""".
-spec rename(class_name(), class_name()) -> {ok, pid()} | {error, term()}.
rename(OldName, NewName) ->
    case change_running(OldName, fun() -> beamtalk_class_registrar:rename(OldName, NewName) end) of
        {ok, _} = Renamed ->
            %% ADR 0167 §4: what the class's constructors made follows it.
            ok = beamtalk_constructor_owner:class_gone(OldName),
            Renamed;
        {error, _} = Failed ->
            Failed
    end.

%% How often a change of a running class is asked again when the class died before the
%% registrar got to it, over the restarts that its restart limit allows.
-define(CHANGE_ATTEMPTS, 3).

-doc """
Redefine an existing class. `{ok, Fields}` with its instance variables.

A module whose `module_abi` differs from the running runtime's is refused with a
structured `abi_mismatch` (ADR 0130), and the class keeps its current definition. The gate
does **not** roll back: a caller that has loaded the new module code before this keeps that
code loaded.

A class whose process crashed but whose row survives is restarted first
(`beamtalk_class_registry:recover_class/1`, BT-6419). This never exits. It answers
`{error, {class_not_found, Name}}` only when there is no such class, and
`{error, {class_unavailable, Name, Reason}}` when the class cannot be recovered (its restart
limit is spent, the caller is itself a class process while the class is down) or keeps
dying (`retries_exhausted`).

A definition that may be of a new class goes to `beamtalk_class_registrar:register/2`.
""".
-spec update_class(class_name(), map()) -> {ok, [atom()]} | {error, term()}.
update_class(ClassName, ClassInfo) ->
    case beamtalk_module_abi:check_class_info_abi(ClassName, ClassInfo) of
        ok ->
            change_running(ClassName, fun() ->
                beamtalk_class_registrar:update(ClassName, ClassInfo)
            end);
        {error, _} = Refused ->
            Refused
    end.

%% BT-6481: a class can die and be restarted at most `Max` times before
%% `recover_class/1` answers the restart-limit error, which ends the attempts.
-spec change_running(class_name(), fun(() -> {ok, T} | {error, term()})) ->
    {ok, T} | {error, term()}.
change_running(ClassName, Change) ->
    {Max, _Window} = beamtalk_class_restart_limit:limit(),
    change_running(ClassName, Change, Max + ?CHANGE_ATTEMPTS).

-spec change_running(class_name(), fun(() -> {ok, T} | {error, term()}), non_neg_integer()) ->
    {ok, T} | {error, term()}.
change_running(ClassName, _Change, 0) ->
    {error, {class_unavailable, ClassName, retries_exhausted}};
change_running(ClassName, Change, Attempts) ->
    case beamtalk_class_registry:recover_class(ClassName) of
        {ok, _Pid} ->
            case Change() of
                {error, not_running} -> change_running(ClassName, Change, Attempts - 1);
                Answer -> Answer
            end;
        {error, not_registered} ->
            {error, {class_not_found, ClassName}};
        {error, Reason} ->
            {error, {class_unavailable, ClassName, Reason}}
    end.

-doc "Create a new instance of this class.".
-spec new(pid()) -> {ok, term()} | {error, term()}.
new(ClassPid) ->
    new(ClassPid, []).

-doc """
Create a new instance with initialization arguments, in the class's constructor owner or in
the calling process (`beamtalk_class_dispatch_caller:construct/5`), and answer the reply.
""".
-spec new(pid(), list()) -> {ok, term()} | {error, term()}.
new(ClassPid, Args) ->
    Selector =
        case Args of
            [] -> 'new';
            _ -> 'new:'
        end,
    beamtalk_class_dispatch_caller:construct(ClassPid, instantiate, Selector, Args, default).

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
    ClassName = beamtalk_object_class_read:class_name_safe(ClassPid),
    case beamtalk_class_registrar:remove_class_method(ClassName, Selector) of
        {error, Reason} ->
            beamtalk_error:raise(beamtalk_class_registrar:request_error(ClassName, Reason));
        Answer ->
            Answer
    end.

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

init([]) ->
    ok = beamtalk_logging_config:set_domain(runtime),
    %% Without the runtime running, the first class process creates and owns the tables, so
    %% they outlive the process that defines the class.
    ok = beamtalk_class_metadata:new(),
    ok = beamtalk_class_registry:ensure_pid_table(),
    {ok, #class_state{}}.

handle_call(
    {Kind, _Selector, _Args, _SessionCtx} = Request,
    From,
    #class_state{loaded_module = none} = State
) when
    Kind =:= class_method_call; Kind =:= metaclass_method_call
->
    when_module_loaded(Request, From, State);
handle_call(class_name, _From, State) ->
    {reply, own_name(), State};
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
    %% No guard on SessionCtx: `with_caller/3` accepts any term, so a malformed/empty
    %% context degrades to "no context" rather than crashing the class gen_server with a
    %% function_clause.
    beamtalk_class_session:with_caller(caller_pid(From), SessionCtx, fun() ->
        dispatch_class_method(Selector, Args, From, State)
    end).

%% Run a request that runs `module`'s code once that code is loaded (BT-6804). A module's
%% `-on_load` registers or updates the class with calls to this process, and the code server
%% holds back every other caller of the module until the `-on_load` has returned. Running the
%% request here before that would make each wait for the other until a call times out. So a
%% helper process waits for the load and hands the request back (`handle_info/2`), which
%% then answers the original caller; this process stays free for the load meanwhile.
%%
%% The check runs until one request ran after it, and again after a redefinition
%% (`code_replaced/1`). A class can name
%% a module that does not exist (`moduleName:` of a ClassBuilder), and without the
%% `loaded_module` mark each of its requests would search the code path in a helper. A module whose
%% code is deleted under a live class and loads again is therefore not covered when the class
%% answered such a request before; removing a class stops its process, so only a
%% `code:delete/1` by hand does that.
-spec when_module_loaded(term(), gen_server:from(), #class_state{}) ->
    {reply, term(), #class_state{}} | {noreply, #class_state{}}.
when_module_loaded(Request, From, State) ->
    {ClassName, Module, _IsAbstract} = beamtalk_object_class_read:own_class_facts(),
    case beamtalk_class_metadata:is_code_loaded(ClassName, Module) of
        true ->
            handle_call(Request, From, State#class_state{loaded_module = {loaded, Module}});
        false ->
            Class = self(),
            Load = fun() ->
                %% A load that fails is answered by the request itself, as it always was.
                _ = code:ensure_loaded(Module),
                Class ! {module_load_done, Module, Request, From}
            end,
            %% Not linked or supervised on purpose: it ends when the code server ends the load.
            try spawn(Load) of
                _Helper ->
                    _ = put(?WAITING_FOR_CODE_KEY, true),
                    {noreply, State}
            catch
                %% The node is at its process limit (BT-6884). Only this request needs the
                %% helper, so only its sender gets the error (a `resource_error`); the
                %% class process goes on, and the next request tries again.
                error:system_limit -> {reply, {error, system_limit}, State}
            end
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

%% The class is being redefined (`code_replaced/1`): see `when_module_loaded/3`.
handle_cast(code_replaced, State) ->
    {noreply, State#class_state{loaded_module = none}};
%% Nothing else casts to a class process (`beamtalk_message_dispatch:cast/3` answers `ok`
%% for a class receiver without sending), so every other cast is ignored.
handle_cast(_Msg, State) ->
    {noreply, State}.

%% BT-6804: a request `when_module_loaded/3` put off.
handle_info({module_load_done, Module, Request, From}, State0) ->
    _ = erase(?WAITING_FOR_CODE_KEY),
    %% The class may have another module since: check that one as well.
    State =
        case beamtalk_object_class_read:own_class_facts() of
            {_ClassName, Module, _IsAbstract} ->
                State0#class_state{loaded_module = {loaded, Module}};
            _ ->
                State0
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

terminate(Reason, _State) ->
    %% BT-4622: only a deliberate stop (removeFromSystem, rename, reload:
    %% `gen_server:stop/1`) removes the class. A callback exception is a
    %% crash, like an untrappable kill (which skips this callback): the
    %% metadata and reverse-index rows stay so `beamtalk_class_monitor` (or
    %% lazy recovery on the next send) can restart the class, and no
    %% `ClassRemoved` is announced.
    %% No name: a process whose class was never published, or is removed already.
    case {beamtalk_class_registry:is_deliberate_stop(Reason), own_name()} of
        {true, ClassName} when ClassName =/= undefined ->
            beamtalk_object_class_teardown:remove_registration_of(ClassName, self());
        _ ->
            ok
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
state. The caller's session context and pid are mirrored around it
(`beamtalk_class_session:with_caller/3`).
""".
-spec dispatch_class_method(atom(), list(), {pid(), term()} | term(), #class_state{}) ->
    {reply, term(), #class_state{}} | {noreply, #class_state{}}.
%% ADR 0153 decision 7 (BT-5155): `Cls hasField:`, `Cls clearField:`,
%% `Cls fieldAt:` and `Cls fieldAt:put:` used to be answered here from the
%% class variables, ahead of the lookup (ADR 0124, BT-4148). A class has no
%% fields now, so they take the ordinary lookup: a class method of that name
%% answers, and otherwise the `Class` protocol fallthrough refuses them
%% (`beamtalk_class_dispatch:try_class_chain_fallthrough/3`), so the send
%% raises does_not_understand like any selector the class does not understand.
dispatch_class_method(Selector, Args, From, State) ->
    {ClassName, Module, _IsAbstract} = beamtalk_object_class_read:own_class_facts(),
    ClassMethods = selector_map(class_selectors, ClassName),
    case
        beamtalk_class_dispatch:handle_class_method_call(
            Selector, Args, ClassName, Module, ClassMethods
        )
    of
        {reply, Result} ->
            {reply, Result, State};
        test_spawn ->
            FlatMethods = selector_map(instance_selectors, ClassName),
            Start = fun() ->
                beamtalk_test_case:spawn_test_execution(
                    Selector, Args, ClassName, Module, FlatMethods, From
                )
            end,
            case beamtalk_late_spawn:attempt(Start) of
                {ok, _Runner} -> {noreply, State};
                system_limit -> {reply, {error, system_limit}, State}
            end;
        {error, not_found} ->
            case beamtalk_object_class_read:own_class_name() of
                ClassName ->
                    {reply, {error, not_found}, State};
                _NewName ->
                    %% Renamed since the name was read, so the lookup may have found the old
                    %% name's row gone. No method has run: look it up under the new name.
                    dispatch_class_method(Selector, Args, From, State)
            end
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

%% The name of the class this process runs: the registry's pid index has it, and so does the
%% registered name, when the index was lost with its owner. A rename moves both.
-spec own_name() -> class_name() | undefined.
own_name() ->
    case beamtalk_object_class_read:own_class_name() of
        undefined ->
            case beamtalk_class_registry:registered_class_name(self()) of
                unknown -> undefined;
                ClassName -> ClassName
            end;
        ClassName ->
            ClassName
    end.

%% The class's own selectors on one side, from its row. Only the keys are read.
-spec selector_map(instance_selectors | class_selectors, class_name() | undefined) ->
    #{selector() => true}.
selector_map(Kind, ClassName) ->
    maps:from_keys(beamtalk_object_class_read:named_selectors(Kind, ClassName), true).
