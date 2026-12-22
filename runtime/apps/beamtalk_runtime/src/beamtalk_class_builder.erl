%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_builder).

%%% **DDD Context:** Object System Context

-moduledoc """
ClassBuilder runtime backing for ADR 0038 (ClassBuilder Protocol).

This module implements the `register/1` function that is the Erlang backing
for the `@intrinsic classBuilderRegister` intrinsic. It accepts a builder
state map accumulated by the ClassBuilder gen_server, validates it, and
delegates to `beamtalk_object_class:start/2` for first registration or
`beamtalk_object_class:update_class/2` for hot reload.

All class registration requires a `moduleName` key (or defaults to className)
and uses compiled BEAM module dispatch.

## Hot Reload

When a class is already registered (module on_load runs twice or during
interactive redefinition), `start/2` returns `{error, {already_started, _}}`.
`register/1` detects this and falls back to `update_class/2`, keeping the
existing gen_server process but refreshing its metadata.

## Builder Lifecycle

After successful registration, `register/1` stops the builder gen_server
(if `builderPid` is in the state map) via `gen_server:stop/3` with a 5-second
timeout. The builder is single-use: create, configure, register, done.

## References

* ADR 0038: `docs/ADR/0038-subclass-classbuilder-protocol.md`
* Pattern: `beamtalk_class_bt.erl`, `beamtalk_metaclass_bt.erl`
* Existing registration: `beamtalk_object_class:start/2`, `update_class/2`
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

%% API
-export([
    register/1,
    validate_class_method_arities/2,
    class_method_arity_error/4,
    class_method_fun_arity/2
]).

%% Selector-shape helpers, shared with the workspace app via
%% `beamtalk_runtime_api` — see the moduledoc on `is_keyword_selector/1`.
-export([is_keyword_selector/1, selector_arity/1, is_binary_selector_char/1]).

-ifdef(TEST).
-export([builder_method_xref/1, start_or_update/2]).
-endif.

%%% ============================================================================
%%% API
%%% ============================================================================

-doc """
Register a class from a builder state map.

Accepts a map with the following keys:
  - `className`    — atom (required): name of the class to register
  - `superclassRef` — atom | pid (required, not nil): superclass reference
  - `fieldSpecs`   — map (optional): field_name => default_value
  - `methodSpecs`  — map (optional): selector => fun()
  - `modifiers`    — list (optional): [:abstract, :sealed, ...]
  - `builderPid`   — pid (optional): builder process to stop after registration
  - `shapeVersion` — integer (optional): declared shape version (ADR 0123 §1, default 1)

Additional keys for compiled classes (ADR 0038 Phase 3):
  - `moduleName`   — atom: compiled Erlang module name (default: className)
  - `classMethods` — map: class method specs (default: #{})
  - `methodSource`  — map: selector => binary source text (default: #{})
  - `classDoc`     — binary | none: class doc comment (default: none)
  - `methodDocs`   — map: selector => binary doc text (default: #{})

Programmatic metadata-parity keys (ADR 0084 Phase 3). These let a
builder- or browser-built class reach metadata parity with a file-defined one
(`:help` signatures, doc reflection, return-type metadata, `meta`, and
constructibility). Each is optional; `nil`/`undefined` falls back to the same
default the file-defined path uses when its compiler input is absent:
  - `methodSignatures`        — map: selector => binary display signature
  - `classMethodSignatures`   — map: class selector => binary display signature
  - `methodReturnTypes`       — map: selector => return-type repr
  - `classMethodReturnTypes`  — map: class selector => return-type repr
  - `classMethodDocs`         — map: class selector => binary doc text
  - `meta`                    — map: class meta map (default: read_meta/1)
  - `isConstructible`         — boolean: explicit constructibility flag

On success: registers the class with the runtime and returns `{ok, ClassPid}`.
Hot reload: if the class already exists, updates it and returns `{ok, ClassPid}`.
On failure: returns `{error, #beamtalk_error{}}` without stopping any process.

A superclass named by a class that is being renamed in place is waited for, and the class is
then defined under the renamed superclass (BT-6558, `superclass_after_rename/2`).

ADR 0038 Phase 1: Backing for `@intrinsic classBuilderRegister`.
""".
-spec register(map()) -> {ok, pid()} | {error, #beamtalk_error{}}.
register(BuilderState) when is_map(BuilderState) ->
    %% One budget for the whole registration: the time a wait for a rename of the
    %% superclass takes comes off the registration's queue deadline (`register_locked/5`).
    StartedAt = erlang:monotonic_time(millisecond),
    SuperclassRef0 = maps:get(superclassRef, BuilderState, nil),
    case superclass_after_rename(SuperclassRef0, no_deadline) of
        {ok, SuperclassRef} -> register_under(BuilderState, SuperclassRef, StartedAt);
        {error, _} = Refused -> Refused
    end.

-spec register_under(map(), term(), integer()) -> {ok, pid()} | {error, #beamtalk_error{}}.
register_under(BuilderState, SuperclassRef, StartedAt) ->
    ClassName = maps:get(className, BuilderState, nil),
    FieldSpecs = maps:get(fieldSpecs, BuilderState, #{}),
    MethodSpecs = maps:get(methodSpecs, BuilderState, #{}),
    Modifiers = maps:get(modifiers, BuilderState, []),
    BuilderPid = maps:get(builderPid, BuilderState, undefined),
    %% stdlib_mode bypasses the sealed-superclass check so stdlib classes
    %% like Character (extends sealed Integer) can load via on_load hooks.
    StdlibMode = maps:get(stdlibMode, BuilderState, false),
    case validate(ClassName, SuperclassRef, StdlibMode) of
        {error, _} = Err ->
            Err;
        ok when is_map(FieldSpecs), is_map(MethodSpecs) ->
            %% A computed (non-block) classMethods: fun of the wrong
            %% arity would otherwise install successfully and only crash with an
            %% opaque error:undef when the class method is first called. Validate
            %% each class-method fun's arity here and surface a structured
            %% #beamtalk_error{} naming the selector and expected shape instead.
            ClassMethodSpecs = maps:get(classMethods, BuilderState, #{}),
            case validate_class_method_arities(ClassName, ClassMethodSpecs) of
                {error, _} = ArityErr ->
                    ArityErr;
                ok ->
                    %% Probed before the registration (afterwards the class's module is
                    %% the new row's), logged only once it succeeded (ADR 0166 decision 12).
                    Shadowed = shadowed_compiled_class_methods(ClassName, ClassMethodSpecs),
                    SuperclassName = resolve_superclass_name(SuperclassRef),
                    %% The baseline for the check under the lock (BT-5850); a
                    %% change before this lookup is not detected.
                    SuperclassPid = beamtalk_class_registry:ensure_class(SuperclassName),
                    ClassInfo = build_class_info(
                        ClassName, SuperclassName, FieldSpecs, MethodSpecs, Modifiers, BuilderState
                    ),
                    Register = fun() ->
                        case check_sealed_methods(ClassInfo, BuilderState) of
                            ok -> do_register(ClassName, ClassInfo);
                            {error, _} = SealedErr -> SealedErr
                        end
                    end,
                    case
                        register_locked(ClassInfo, SuperclassPid, BuilderPid, StartedAt, Register)
                    of
                        {ok, ClassPid} ->
                            warn_shadowed_compiled_class_methods(ClassName, Shadowed),
                            maybe_stop_builder(BuilderPid),
                            {ok, ClassPid};
                        {error, _} = Err ->
                            Err
                    end
            end;
        ok ->
            Error1 = beamtalk_error:new(type_error, 'ClassBuilder', register),
            {error, beamtalk_error:with_hint(Error1, <<"fieldSpecs and methodSpecs must be maps">>)}
    end.

%%% ============================================================================
%%% Internal functions
%%% ============================================================================

%% Runs with the registration, under its lock, so that a reload which seals a method
%% runs before the check or after the class is in place, where the reload warns about
%% it (with no workspace running there is no queue, see `register_locked/5`). A
%% compiled class (`moduleName`) is not checked: the compiler did (BT-6769, see
%% `beamtalk_sealed_methods`).
-spec check_sealed_methods(map(), map()) -> ok | {error, #beamtalk_error{}}.
check_sealed_methods(_ClassInfo, #{moduleName := _}) ->
    ok;
check_sealed_methods(#{name := ClassName, superclass := SuperclassName} = ClassInfo, _State) ->
    #{instance_methods := InstanceMethods, class_methods := ClassMethods} = ClassInfo,
    beamtalk_sealed_methods:check_builder(
        ClassName, SuperclassName, maps:keys(InstanceMethods), maps:keys(ClassMethods)
    ).

%% BT-6558: a superclass named by a rename that is in flight (`mark_renaming/2`) is waited for
%% (`beamtalk_class_registry:await_rename/1`, bounded as a reader's wait is) and then resolved
%% by its current name (`current_name/1`, which follows the rename record), so the define
%% answers as if it ran after the rename: the subclass names the renamed class. Without the
%% wait, a subclass row that landed after the rename's second re-point pass kept the old name,
%% and an unrelated class defined later under that name silently became its superclass.
%% A rename that failed leaves the old name held, so the old name is kept; a name renamed
%% again meanwhile is followed, and a rename of the new name is waited for in turn, all within
%% the one rename wait (`rename_wait_deadline/0`, one second) taken at the first.
%% A superclass given as a pid or a class object needs no wait: its name is asked of the
%% class process (`resolve_superclass_name/1`), which answers after its rename handler.
%% Past the deadline the define is refused, and nothing changed.
-spec superclass_after_rename(term(), integer() | no_deadline) ->
    {ok, term()} | {error, #beamtalk_error{}}.
superclass_after_rename(Name, Deadline0) when is_atom(Name), Name =/= nil ->
    case beamtalk_class_registry:rename_in_flight(Name) of
        false ->
            {ok, Name};
        true ->
            Deadline =
                case Deadline0 of
                    no_deadline -> beamtalk_class_registry:rename_wait_deadline();
                    _ -> Deadline0
                end,
            case beamtalk_class_registry:await_rename(Name, Deadline) of
                ok ->
                    case beamtalk_class_registry:current_name(Name) of
                        {ok, Name} -> {ok, Name};
                        {ok, Current} -> superclass_after_rename(Current, Deadline);
                        not_found -> {ok, Name}
                    end;
                {error, timeout} ->
                    Error1 = beamtalk_error:new(class_unavailable, Name, 'superclass:'),
                    {error,
                        beamtalk_error:with_hint(
                            Error1,
                            <<"a rename of the superclass did not finish in time; nothing changed, try again">>
                        )}
            end
    end;
superclass_after_rename(Ref, _Deadline) ->
    {ok, Ref}.

%% A class built by a Beamtalk `ClassBuilder` (`register` sends the builder's
%% own pid as `builderPid`) is registered as an edit of the workspace's single
%% writer: a `renameTo:` that holds the name as its new name, or an edit of the
%% class, then runs wholly before or after the registration, never between its
%% collision check and its install (BT-5844).
%% The registration runs inside the builder actor's 5 s call, which times out,
%% so it waits in the executor's queue only up to a deadline below that: the
%% refusal is the workspace's busy error ("nothing changed, try again") rather
%% than a wait behind an edit, and a registration queued behind a rename never
%% lands on the class the rename just installed (ADR 0157 A2, BT-5956). The
%% deadline counts from `StartedAt`, the start of `register/1`, so a wait for a
%% rename of the superclass (BT-6558) is part of it, not added to it.
%%
%% A compiled module's `on_load` registration (no `builderPid`) is not queued,
%% by design (BT-5850), for two reasons. Loaded by the workspace loader, it runs
%% in its own process while the loader's edit is running, so queuing it here
%% would deadlock. Loaded any other way (boot, the code path), it is not a
%% workspace edit, and a wait taken from an arbitrary loading process risks
%% deadlock against an edit that is itself waiting on that load. So it is not
%% queued and is not checked against the superclass either. It does take one
%% bounded wait, in `register/1`: for an in-place rename of its superclass that is
%% in flight (BT-6558, at most one second). That wait cannot deadlock, because the
%% rename's handler (`beamtalk_object_class` `rename_class`) runs in the class
%% process, takes no workspace edit and waits on no code load.
%% With no workspace running there is no queue and the registration just runs.
%%
%% The superclass is checked too (BT-5850): `renameTo:` and
%% `removeFromSystem` of the superclass are edits of the same writer, so they
%% run wholly before or after the registration, and the check
%% that the superclass found by `register/1` is still registered under its name
%% is atomic with the install. If it is not, the registration is refused as
%% `class_not_found` and nothing is installed. A superclass that was not
%% registered at all when `register/1` ran stays allowed, as before (name
%% resolution fails later). A superclass restarted under the same name is
%% still registered, so it is accepted. The registration is one edit of the
%% single writer, so a rename, removal or edit of the class or its superclass
%% runs before or after it, never between the check and the install (BT-5850),
%% and it is refused as busy ("nothing changed, try again") if the queue does not
%% reach it within its deadline. Registrations of two subclasses of one
%% superclass queue behind each other and do not refuse each other (BT-5858).
-spec register_locked(
    map(),
    pid() | undefined,
    pid() | undefined,
    integer(),
    fun(() -> {ok, pid()} | {error, #beamtalk_error{}})
) ->
    {ok, pid()} | {error, #beamtalk_error{}}.
register_locked(_ClassInfo, _SuperclassPid, undefined, _StartedAt, Register) ->
    Register();
register_locked(#{name := ClassName} = ClassInfo, SuperclassPid, _BuilderPid, StartedAt, Register) ->
    try
        beamtalk_workspace_callback:with_free_class_edit_lock(
            [ClassName],
            fun() ->
                case superclass_moved(ClassInfo, SuperclassPid) of
                    {true, SuperclassName} -> {error, superclass_gone_error(SuperclassName)};
                    false -> Register()
                end
            end,
            StartedAt
        )
    catch
        %% Every refusal of the registration edit is answered, like every other
        %% refusal here, as `{error, _}`: the busy and deadline refusals (nothing
        %% changed), the class-process rule's refusal of an own-class edit
        %% (`load_error` naming the class), and the executor's stopped or
        %% job-died errors, where the edit may or may not have run (their hint
        %% says so). `do_register` returns its own errors, so nothing else is
        %% raised as this shape.
        error:#{error := #beamtalk_error{kind = load_error} = Refused} ->
            {error, Refused}
    end.

-spec superclass_moved(map(), pid() | undefined) -> {true, atom()} | false.
superclass_moved(_ClassInfo, undefined) ->
    false;
superclass_moved(#{superclass := SuperclassName}, _SuperclassPid) ->
    case beamtalk_class_registry:ensure_class(SuperclassName) of
        undefined -> {true, SuperclassName};
        _Registered -> false
    end.

-spec superclass_gone_error(atom()) -> #beamtalk_error{}.
superclass_gone_error(SuperclassName) ->
    Error1 = beamtalk_error:new(class_not_found, SuperclassName),
    beamtalk_error:with_hint(
        Error1,
        <<"the superclass was renamed or removed while the class was being registered; nothing changed, try again">>
    ).

-doc "Attempt to start or update the class gen_server.".
-spec do_register(atom(), map()) -> {ok, pid()} | {error, #beamtalk_error{}}.
do_register(ClassName, ClassInfo) ->
    case start_or_update(ClassName, ClassInfo) of
        {ok, Pid} ->
            notify_class_loaded(ClassName),
            {ok, Pid};
        {error, _Phase, #beamtalk_error{kind = abi_mismatch} = Refused} ->
            %% ADR 0130 `module_abi` gate (registration or hot reload):
            %% already structured (it names the module and says to recompile);
            %% do not bury it in an internal_error.
            {error, Refused};
        {error, Phase, Reason} ->
            ?LOG_WARNING("ClassBuilder register failed", #{
                class => ClassName,
                phase => Phase,
                reason => Reason,
                module => ?MODULE,
                domain => [beamtalk, runtime]
            }),
            Error1 = beamtalk_error:new(internal_error, 'ClassBuilder', register),
            Error = beamtalk_error:with_hint(
                Error1,
                beamtalk_error:chars_to_binary(
                    io_lib:format("~ts failed: ~tp", [
                        Phase, beamtalk_value_redaction:redact(Reason)
                    ])
                )
            ),
            {error, Error}
    end.

-doc """
Start the class gen_server, or update it in place when it already exists
(hot reload). A failure is tagged with the step that failed.

A reload that races a removal or a kill answers what one of the two orders of
the calls would have answered, so the define wins (BT-6430, BT-6433):

* `start/2` answers `already_started`, then `update_class/2` answers
  `class_not_found` because a removal finished in between: `start/2` is retried
  once.
* `update_class/2` answers that a module-less class is gone
  (`{class_unavailable, Name, {no_module_for_class | module_less_class_removed, Name}}`)
  because the class was killed or removed in between: the same retry.
* `update_class/2` answers `{class_unavailable, Name, {class_being_removed, Name}}`
  because a removal of the class is in flight (BT-6444): the call waits for that
  removal to finish (`beamtalk_class_removal:await/2`, woken by the removal, no polling,
  at most `class_removal_wait_ms` of the `beamtalk_runtime` application, 5000 by
  default), then retries `start/2` once, so the race looks like remove-then-define.
  If the removal is still running at the deadline, the answer is
  `{error, update_class, {class_unavailable, Name, {removal_stuck, Name}}}` and
  nothing was changed.
* `update_class/2` restarts a crashed class and that restart is killed
  (`{class_unavailable, Name, killed}`): the same retry.
* `start/2` answers `{error, killed}` because the class was killed during its
  `init/1`: `start/2` is retried once, so the kill behaves as kill-then-define.

Kill-then-define holds for readers too (BT-6484). A first start registers the
class's name before its `init/1` runs, but readers by name
(`beamtalk_class_registry:ensure_class/1`, `classCanUnderstandFromName/2`, `>>`, the
held class-object readers) treat the class as missing until its `init/1` has returned and
the start is acknowledged (`beamtalk_class_metadata:is_acknowledged/1`): by `start/2`
once it has `{ok, Pid}`, or by the class process itself, whichever comes first. So no
reader sees the start that the kill hit: the retry is the define's only visible
effect, and a reader that overlaps the define answers as if it ran before it. A
restart of a class that exists stays visible while its `init/1` runs (BT-6467). A
define that finds another define's first start (`already_started`) updates that
class once its `init/1` returns.

A class that is down (its restart limit is spent and it has no process) is
revived by a define, with a fresh restart budget (BT-6471): a define is a
deliberate act, like a fresh start, so its restart history is cleared and the
next kill is restarted as for any new class. `update_class/2` of a down class
is not a define: it keeps its `class_unavailable` answer with the restart-limit
reason. Removing a class clears its history the same way (BT-6470), and so does
`removeFromSystem` of a down class (BT-6480). The fresh budget is granted only
after `start/2` has succeeded, so a refused define leaves the class down.

The retry is not repeated. Its own answer is returned, as `{error, start, _}`
or `{error, update_class, _}`. An `{error, start, _}` leaves no class behind
(`beamtalk_object_class:start/2` removes what it published).
""".
-spec start_or_update(atom(), map()) ->
    {ok, pid()} | {error, start | update_class, term()}.
start_or_update(ClassName, ClassInfo) ->
    start_or_update(ClassName, ClassInfo, retry).

%% Whether a define finds the class down: no process, and the restart limit spent (BT-6471).
%% A class that is live, or only between a kill and its restart, is not down.
-spec is_down(atom()) -> boolean().
is_down(ClassName) ->
    beamtalk_class_registry:whereis_class(ClassName) =:= undefined andalso
        beamtalk_class_restart_limit:check(ClassName) =/= ok.

%% A define that succeeded on a class that was down gives it a fresh restart budget
%% (BT-6471). Only once the define has answered `ok`: an error answer has had no effect
%% (BT-6438), so a refused define leaves the class down. The budget is held once, in the
%% shared history `check/1` reads: the class monitor keeps none of its own (BT-6481). Only
%% that history is cleared, never the monitor's references (`unwatch/1`), so a restart that
%% registers meanwhile stays watched.
-spec grant_fresh_budget(boolean()) -> fun((atom()) -> ok).
grant_fresh_budget(true) ->
    fun(ClassName) -> beamtalk_class_restart_limit:forget(ClassName) end;
grant_fresh_budget(false) ->
    fun(_ClassName) -> ok end.

%% `update_class/2` answers that the class it was told exists is gone.
-spec class_gone(term()) -> boolean().
class_gone({class_not_found, _}) -> true;
class_gone({class_unavailable, _, {no_module_for_class, _}}) -> true;
class_gone({class_unavailable, _, {module_less_class_removed, _}}) -> true;
%% `update_class/2` restarted the crashed class itself and that restart was killed.
class_gone({class_unavailable, _, killed}) -> true;
class_gone(_) -> false.

%% Whether the one retry is worth making: the class is gone, or a removal in flight
%% finished (waited for, BT-6444). A removal that outlasts the deadline is not retried.
-spec retry_after(atom(), term()) -> boolean().
retry_after(ClassName, {class_unavailable, ClassName, {class_being_removed, ClassName}}) ->
    beamtalk_class_removal:await(ClassName, removal_wait_ms()) =:= ok;
retry_after(_ClassName, Reason) ->
    class_gone(Reason).

%% The answer when the retry is not made: a removal still running at the deadline is
%% named, anything else is `update_class/2`'s own answer.
-spec retry_refused(atom(), retry | no_retry, term()) -> term().
retry_refused(ClassName, retry, {class_unavailable, ClassName, {class_being_removed, ClassName}}) ->
    {class_unavailable, ClassName, {removal_stuck, ClassName}};
retry_refused(_ClassName, _Retry, Reason) ->
    Reason.

-spec removal_wait_ms() -> pos_integer().
removal_wait_ms() ->
    beamtalk_class_removal:wait_ms().

-spec start_or_update(atom(), map(), retry | no_retry) ->
    {ok, pid()} | {error, start | update_class, term()}.
start_or_update(ClassName, ClassInfo, Retry) ->
    Grant = grant_fresh_budget(is_down(ClassName)),
    case beamtalk_object_class:start(ClassName, ClassInfo) of
        {ok, Pid} ->
            ok = Grant(ClassName),
            ?LOG_DEBUG("Registered class via ClassBuilder", #{
                class => ClassName, module => ?MODULE, domain => [beamtalk, runtime]
            }),
            {ok, Pid};
        {error, {already_started, _}} ->
            case beamtalk_object_class:update_class(ClassName, ClassInfo) of
                {ok, _IVars} ->
                    ok = Grant(ClassName),
                    {ok, beamtalk_class_registry:ensure_class(ClassName)};
                {error, Reason} ->
                    case Retry =:= retry andalso retry_after(ClassName, Reason) of
                        true -> start_or_update(ClassName, ClassInfo, no_retry);
                        false -> {error, update_class, retry_refused(ClassName, Retry, Reason)}
                    end
            end;
        {error, killed} when Retry =:= retry ->
            start_or_update(ClassName, ClassInfo, no_retry);
        {error, Reason} ->
            {error, start, Reason}
    end.

-doc """
Validate the builder state before registration.

Returns ok if valid, {error, #beamtalk_error{}} otherwise.

Checks:
  1. className is an atom (Symbol in Beamtalk terms)
  2. superclassRef is set (not nil)
  3. superclassRef is a valid type (atom | pid | #beamtalk_object{})
  4. superclass is not sealed (unless StdlibMode = true)

Note: sealed-superclass enforcement is bypassed when StdlibMode = true.
The Beamtalk compiler (semantic_analysis) enforces it at compile time,
and stdlib classes compiled with stdlib_mode are explicitly permitted to
subclass sealed classes (e.g. Character extends Integer). Enforcing it
again at runtime causes stdlib on_load hooks to fail when topo-sorted
stdlib loading registers Integer (sealed) before Character.
""".
-spec validate(term(), term(), boolean()) -> ok | {error, #beamtalk_error{}}.
validate(nil, _, _) ->
    Error1 = beamtalk_error:new(missing_parameter, 'ClassBuilder', 'name:'),
    {error, beamtalk_error:with_hint(Error1, <<"className must be a Symbol (atom)">>)};
validate(ClassName, _, _) when not is_atom(ClassName) ->
    Error1 = beamtalk_error:new(type_error, 'ClassBuilder', 'name:'),
    {error, beamtalk_error:with_hint(Error1, <<"className must be a Symbol (atom)">>)};
validate(_ClassName, nil, _) ->
    Error1 = beamtalk_error:new(no_superclass, 'ClassBuilder', 'superclass:'),
    {error,
        beamtalk_error:with_hint(Error1, <<"superclassRef must be set before calling register">>)};
validate(_ClassName, SuperclassRef, _) when
    not is_atom(SuperclassRef),
    not is_pid(SuperclassRef),
    not ?IS_CLASS_OBJECT(SuperclassRef)
->
    Error1 = beamtalk_error:new(type_error, 'ClassBuilder', 'superclass:'),
    {error,
        beamtalk_error:with_hint(
            Error1,
            beamtalk_error:chars_to_binary(
                io_lib:format(
                    "superclassRef must be an atom, pid, or class object, got: ~tp",
                    [beamtalk_value_redaction:redact(SuperclassRef)]
                )
            )
        )};
validate(_ClassName, SuperclassRef, false) ->
    validate_superclass_not_sealed(SuperclassRef);
validate(_ClassName, _SuperclassRef, true) ->
    %% Stdlib mode — skip sealed check so stdlib on_load hooks succeed.
    ok.

-doc """
Check that the superclass is not sealed (user code enforcement).

Looks up the superclass class process and checks `is_sealed`. Only called
when StdlibMode = false (user-invoked classBuilder). Stdlib on_load hooks
pass StdlibMode = true and skip this check entirely.
""".
-spec validate_superclass_not_sealed(atom() | pid() | beamtalk_class_object:t()) ->
    ok | {error, #beamtalk_error{}}.
validate_superclass_not_sealed(Name) when is_atom(Name) ->
    case beamtalk_class_registry:recover_class(Name) of
        {ok, ClassPid} ->
            check_superclass_not_sealed(ClassPid);
        {error, {restart_limit, _, _, _} = Limit} ->
            %% The superclass exists but its crash-looping process is not being
            %% restarted again (BT-6254): not "unknown superclass", whose
            %% registration would go ahead without the sealed check.
            {error, beamtalk_class_restart_limit:limit_error(Limit)};
        {error, _} ->
            %% Unknown superclass — allow registration; name resolution will fail later
            ok
    end;
validate_superclass_not_sealed(Pid) when is_pid(Pid) ->
    check_superclass_not_sealed(Pid);
validate_superclass_not_sealed({?BT_CLASS_OBJECT_TAG, _Name, Pid}) ->
    check_superclass_not_sealed(Pid);
validate_superclass_not_sealed({?BT_METACLASS_OBJECT_TAG, _Name, Pid}) ->
    check_superclass_not_sealed(Pid).

-spec check_superclass_not_sealed(pid()) -> ok | {error, #beamtalk_error{}}.
check_superclass_not_sealed(ClassPid) ->
    case beamtalk_object_class:is_sealed(ClassPid) of
        true ->
            SuperclassName = beamtalk_object_class_read:class_name_safe(ClassPid),
            Error1 = beamtalk_error:new(instantiation_error, 'ClassBuilder', 'superclass:'),
            {error,
                beamtalk_error:with_hint(
                    Error1,
                    beamtalk_error:chars_to_binary(
                        io_lib:format(
                            "cannot subclass sealed class ~tp",
                            [SuperclassName]
                        )
                    )
                )};
        false ->
            ok
    end.

-doc """
Resolve a superclass reference to a class name atom.

Accepts:
  - atom: returned as-is
  - pid: class gen_server pid → resolved via class_name/1
  - class object: its class name
""".
-spec resolve_superclass_name(atom() | pid() | beamtalk_class_object:t()) -> atom().
resolve_superclass_name(Name) when is_atom(Name) ->
    Name;
resolve_superclass_name(Pid) when is_pid(Pid) ->
    beamtalk_object_class_read:class_name_safe(Pid);
resolve_superclass_name({?BT_CLASS_OBJECT_TAG, Name, Pid}) when is_pid(Pid) ->
    _ = Name,
    beamtalk_object_class_read:class_name_safe(Pid);
resolve_superclass_name({?BT_METACLASS_OBJECT_TAG, Name, Pid}) when is_pid(Pid) ->
    _ = Name,
    beamtalk_object_class_read:class_name_safe(Pid).

-doc """
Build a ClassInfo map for beamtalk_object_class:start/2.

Accepts the full builder state as the last argument to extract
additional metadata for compiled classes (moduleName, classMethods,
methodSource, classDoc, methodDocs). All classes go through the
compiled path regardless of whether moduleName is present.
""".
-spec build_class_info(atom(), atom(), map(), map(), list(), map()) -> map().
build_class_info(ClassName, SuperclassName, FieldSpecs, MethodSpecs, Modifiers, BuilderState) ->
    IsSealed = lists:member(sealed, Modifiers),
    IsAbstract = lists:member(abstract, Modifiers),
    Fields = maps:keys(FieldSpecs),
    InstanceMethods = build_method_map(MethodSpecs),
    Module = maps:get(moduleName, BuilderState, ClassName),
    %% ADR 0084: wrap class-method specs the same way instance methods
    %% are wrapped, so builder-supplied funs become dispatchable #{block, arity}
    %% entries (compiled #{arity => N} references pass through unchanged). This is
    %% what makes builder class methods callable and seedable into the retrieval
    %% store at registration time.
    ClassMethods = build_method_map(maps:get(classMethods, BuilderState, #{})),
    %% The explicit `ClassBuilder isConstructible:` value (nil/undefined when unset).
    %% Kept in the class row; with none set, constructibility is worked out from
    %% the module on demand (`beamtalk_class_instantiation:is_constructible/2`).
    IsConstructible = maps:get(isConstructible, BuilderState, undefined),
    %% Preserve the full fieldSpecs map (field => default value) so a
    %% module-less builder class can build a generic instance from the declared
    %% defaults. `fields` carries only the names (the convergence target —
    %% compiled value-type metadata also stores names only, baking the defaults
    %% into the generated `new/0`); `field_defaults` carries the initial values
    %% the runtime instantiation path needs when there is no loaded module.
    FieldDefaults = maps:get(fieldSpecs, BuilderState, #{}),
    %% ADR 0123 §1: `ClassBuilder shapeVersion:` — the programmatic
    %% counterpart to the compiler's `shapeVersion: N` header clause
    %% (`class_meta.rs`'s `'shape_version'` key), same absent-means-1
    %% default. Beamtalk's `nil` (the builder state field's own default)
    %% normalizes to `1` here rather than via `maybe_put`, since — unlike
    %% the optional keys below — `shape_version` is always present in
    %% ClassInfo, mirroring `is_sealed`/`is_abstract` above.
    ShapeVersion =
        case maps:get(shapeVersion, BuilderState, nil) of
            N when is_integer(N), N > 0 -> N;
            _ -> 1
        end,
    Base = #{
        name => ClassName,
        superclass => SuperclassName,
        module => Module,
        fields => Fields,
        field_defaults => FieldDefaults,
        instance_methods => InstanceMethods,
        class_methods => ClassMethods,
        is_sealed => IsSealed,
        is_abstract => IsAbstract,
        shape_version => ShapeVersion
    },
    %% Optional metadata, each put only when set (`maybe_put/3`). Key order in
    %% the resulting map is not significant.
    lists:foldl(
        fun({Key, Value}, Acc) -> maybe_put(Key, Value, Acc) end,
        Base,
        [
            %% Per-instance-variable declaration-line index, the state-var
            %% analogue of method_xref below. Unlike method_xref there is no
            %% source-derivation fallback for a runtime-built ClassBuilder class:
            %% it simply has no declaration lines, same as it has no source file
            %% for `beamtalk.navigateToStateVar`'s "no source file recorded" case.
            %% Defaults to [] (not undefined), which `maybe_put/3` inserts as-is.
            {state_var_xref, maps:get(stateVarXref, BuilderState, [])},
            {is_constructible, IsConstructible},
            {method_source, maps:get(methodSource, BuilderState, undefined)},
            %% Class-side method source is the symmetric companion to
            %% method_source. Used by SystemNavigation source-text scanners.
            {class_method_source, maps:get(classMethodSource, BuilderState, undefined)},
            {method_signatures, maps:get(methodSignatures, BuilderState, undefined)},
            {class_method_signatures, maps:get(classMethodSignatures, BuilderState, undefined)},
            {method_return_types, maps:get(methodReturnTypes, BuilderState, undefined)},
            {class_method_return_types, maps:get(classMethodReturnTypes, BuilderState, undefined)},
            {doc, maps:get(classDoc, BuilderState, undefined)},
            {method_docs, maps:get(methodDocs, BuilderState, undefined)},
            {class_method_docs, maps:get(classMethodDocs, BuilderState, undefined)},
            %% ADR 0050 Phase 5: pass the meta map from BuilderState so
            %% beamtalk_object_class:init/1 can use it during on_load
            %% (erlang:function_exported/3 returns false at that time).
            {meta, maps:get(meta, BuilderState, undefined)},
            %% ADR 0087 Phase 2: per-method xref index baked by codegen, or, when
            %% codegen did not bake it (a runtime-built ClassBuilder with only
            %% methodSource: populated), derived from the method sources
            %% (Phase 4) so built methods are still discoverable in
            %% beamtalk_xref. Defaults to [] so init/1 always gets a list.
            {method_xref, builder_method_xref(BuilderState)}
        ]
    ).

-doc """
Conditionally add a key to a map (skips unset values).

A value is considered unset when it is `undefined` (compiler omitted the key)
or `nil` (the ClassBuilder state field was left at its default). Beamtalk's
`nil` becomes the atom `nil` when a builder forwards its gen_server state, so
treating it as "not set" lets these metadata channels fall back to the runtime
defaults (`#{}`, `none`, lazy `is_constructible`, `read_meta/1`) exactly as the
file-defined path does when the corresponding compiler input is absent.
""".
-spec maybe_put(atom(), term(), map()) -> map().
maybe_put(_Key, undefined, Map) ->
    Map;
maybe_put(_Key, nil, Map) ->
    Map;
maybe_put(Key, Value, Map) ->
    Map#{Key => Value}.

-doc """
Compute the per-method xref index for a ClassBuilder-built class.

Prefers a codegen-baked `methodXref` list when present (the compiled path,
ADR 0087 Phase 2). When absent — a runtime-constructed ClassBuilder that only
populated `methodSource:` / `classMethodSource:` — derives the index by
re-parsing each method's source via `beamtalk_xref:build_method_entry/5`, so the
built methods still appear in `beamtalk_xref:implementors_of/1` / `senders_of/1`.
Instance methods are indexed with `ClassSide = false`, class-side methods with
`ClassSide = true`; both are tagged `provenance = class_builder`,
`source_status = indexed`. An installed selector with no source text gets an
`unindexed_runtime_fun` row (BT-6292), so no built method is missing from the index.

Returns the list (possibly empty) that `beamtalk_object_class:init/1` forwards
to `beamtalk_xref:register_class/2`.
""".
-spec builder_method_xref(map()) -> [map()].
builder_method_xref(BuilderState) ->
    case maps:get(methodXref, BuilderState, undefined) of
        Baked when is_list(Baked), Baked =/= [] ->
            Baked;
        _ ->
            %% Only advertise xref rows for selectors the class can actually
            %% dispatch: intersect the source maps with the installed
            %% methodSpecs:/classMethods: selectors. Otherwise a stray
            %% methodSource:/classMethodSource: entry with no matching install
            %% would leak a phantom implementor/sender into xref.
            InstanceSelectors = installed_selectors(maps:get(methodSpecs, BuilderState, #{})),
            ClassSelectors = installed_selectors(maps:get(classMethods, BuilderState, #{})),
            InstanceEntries = source_map_to_xref(
                maps:get(methodSource, BuilderState, #{}), false, InstanceSelectors
            ),
            ClassEntries = source_map_to_xref(
                maps:get(classMethodSource, BuilderState, #{}), true, ClassSelectors
            ),
            %% BT-6292 (D10): an installed selector with no source text (a
            %% `methods:` / `classMethods:` runtime fun) still gets a row, tagged
            %% `unindexed_runtime_fun`, the way `beamtalk_xref:build_method_entry/5`
            %% records a sourceless stub. A builder that mixes sourced and
            %% sourceless methods therefore gains implementors for the latter.
            InstanceEntries ++ ClassEntries ++
                sourceless_xref(InstanceSelectors, false, InstanceEntries) ++
                sourceless_xref(ClassSelectors, true, ClassEntries)
    end.

-doc """
`unindexed_runtime_fun` rows for the installed selectors of one method side that
have no row in `Sourced` (the entries derived from source text).
""".
-spec sourceless_xref(sets:set(atom()), boolean(), [map()]) -> [map()].
sourceless_xref(Installed, ClassSide, Sourced) ->
    Have = sets:from_list([maps:get(selector, E) || E <- Sourced]),
    [
        beamtalk_xref:build_method_entry(
            ClassSide, Selector, <<>>, unindexed_runtime_fun, class_builder
        )
     || Selector <- lists:sort(sets:to_list(sets:subtract(Installed, Have)))
    ].

-doc """
Return the set of selectors installed by a `methodSpecs:`/`classMethods:` map:
atom keys whose spec is a fun or a map (what `build_method_map/1` installs).
Non-map inputs yield the empty set.
""".
-spec installed_selectors(term()) -> sets:set(atom()).
installed_selectors(SpecMap) when is_map(SpecMap) ->
    %% Same filter `build_method_map/1` applies (a fun or a map spec installs; any
    %% other value is dropped), plus atom keys only: xref selectors are atoms, so
    %% a non-atom key is never indexed and cannot crash registration.
    sets:from_list([
        Selector
     || {Selector, Spec} <- maps:to_list(SpecMap),
        is_atom(Selector),
        is_function(Spec) orelse is_map(Spec)
    ]);
installed_selectors(_Other) ->
    sets:new().

-doc """
Derive xref entries from a `selector => Source` map for one method side.
`ClassSide` is `false` for instance methods, `true` for class-side.
Only selectors present in `Installed` (the selectors actually installed on the
class) are emitted, so xref never advertises a method the class cannot
dispatch. Non-map inputs (or non-atom/non-binary pairs) are skipped.
""".
-spec source_map_to_xref(term(), boolean(), sets:set(atom())) -> [map()].
source_map_to_xref(SourceMap, ClassSide, Installed) when is_map(SourceMap) ->
    maps:fold(
        fun
            (Selector, Source, Acc) when is_atom(Selector), is_binary(Source) ->
                case sets:is_element(Selector, Installed) of
                    true ->
                        Entry = beamtalk_xref:build_method_entry(
                            ClassSide, Selector, Source, indexed, class_builder
                        ),
                        [Entry | Acc];
                    false ->
                        Acc
                end;
            (_Selector, _Source, Acc) ->
                Acc
        end,
        [],
        SourceMap
    );
source_map_to_xref(_NotMap, _ClassSide, _Installed) ->
    [].

-doc """
Validate the arity of every class-method fun in a classMethods: spec.

A class-method fun is dispatched as `apply(Fun, [ClassSelf | Args])`
(`beamtalk_class_dispatch:apply_class_method_body/8`), so a fun for `Selector`
must have arity `selector_arity(Selector) + 1`. The compiler enforces this for
classMethods: *block* literals at compile time (a wrong-arity block is a
CodeGenError). A *computed* (non-block) fun, however, only has its arity known
at runtime: without this check it installs successfully and crashes with an
opaque `error:undef` the first time the class method is called. Here we reject
it up front with a structured #beamtalk_error{} naming the selector and the
expected arity.

Non-fun values (compiled `#{arity => N}` references, other terms) are ignored;
build_method_map/1 handles them. Returns `ok` if every fun conforms.
""".
-spec validate_class_method_arities(atom(), map()) -> ok | {error, #beamtalk_error{}}.
validate_class_method_arities(ClassName, ClassMethodSpecs) when is_map(ClassMethodSpecs) ->
    Mismatch = maps:fold(
        fun
            (_Selector, _Spec, {error, _} = Acc) ->
                %% Already found a mismatch; keep the first one.
                Acc;
            (Selector, Fun, ok) when is_atom(Selector), is_function(Fun) ->
                case class_method_fun_arity(Selector, Fun) of
                    ok -> ok;
                    {error, {Expected, Actual}} -> {error, {Selector, Expected, Actual}}
                end;
            (_Selector, _Other, ok) ->
                ok
        end,
        ok,
        ClassMethodSpecs
    ),
    case Mismatch of
        ok ->
            ok;
        {error, {Selector, Expected, Actual}} ->
            {error, class_method_arity_error(ClassName, Selector, Expected, Actual)}
    end;
validate_class_method_arities(_ClassName, _Other) ->
    ok.

-doc """
ADR 0166 decision 12: the `{Selector, Module}` pairs of `classMethods:` funs installed
under a selector that the class's current compiled module already exports.

Dynamic sends (`Class sel`, `perform:`) then run the fun, while the class's own
compiled self-sends keep running the compiled method until the next reload. The fun
is still installed (no restriction). One `erlang:function_exported/3` per fun, at
install time only, never per send. A class with no registered module, or whose
module is not loaded, has none. Read before the registration: afterwards the class's
module is the new row's (`warn_shadowed_compiled_class_methods/2` logs them).
""".
-spec shadowed_compiled_class_methods(atom(), term()) -> [{atom(), module()}].
shadowed_compiled_class_methods(ClassName, ClassMethodSpecs) when
    is_atom(ClassName), is_map(ClassMethodSpecs)
->
    case beamtalk_class_metadata:lookup_module(ClassName) of
        {ok, Module} when is_atom(Module), Module =/= undefined ->
            [
                {Selector, Module}
             || {Selector, Fun} <- lists:sort(maps:to_list(ClassMethodSpecs)),
                is_atom(Selector),
                is_function(Fun),
                erlang:function_exported(
                    Module,
                    beamtalk_class_dispatch:class_method_fun_name(Selector),
                    element(2, erlang:fun_info(Fun, arity))
                )
            ];
        _ ->
            []
    end;
shadowed_compiled_class_methods(_ClassName, _Other) ->
    [].

-spec warn_shadowed_compiled_class_methods(atom(), [{atom(), module()}]) -> ok.
warn_shadowed_compiled_class_methods(ClassName, Shadowed) ->
    lists:foreach(
        fun({Selector, Module}) ->
            ?LOG_WARNING(
                "Runtime class method replaces a compiled selector; "
                "compiled self-sends keep running the compiled method until the next reload",
                #{
                    class => ClassName,
                    selector => Selector,
                    compiled_module => Module,
                    module => ?MODULE,
                    domain => [beamtalk, runtime]
                }
            )
        end,
        Shadowed
    ).

-doc """
The single class-method arity rule: a fun for `Selector` must have arity
`selector_arity(Selector) + 1`. Returns `ok` on a match, or
`{error, {Expected, Actual}}` (dispatch arities) on a mismatch. A non-atom
`Selector` is not checked and returns `ok`, matching how
`validate_class_method_arities/2` skips non-atom keys.
""".
-spec class_method_fun_arity(term(), fun()) -> ok | {error, {non_neg_integer(), non_neg_integer()}}.
class_method_fun_arity(Selector, Fun) when is_atom(Selector), is_function(Fun) ->
    {arity, Actual} = erlang:fun_info(Fun, arity),
    Expected = selector_arity(Selector) + 1,
    case Actual =:= Expected of
        true -> ok;
        false -> {error, {Expected, Actual}}
    end;
class_method_fun_arity(_Selector, _Fun) ->
    ok.

-doc """
Build the structured #beamtalk_error{} for a wrong-arity class-method fun.

The reported arities are the dispatch arities (`selector_arity + 1`: the leading
ClassSelf plus one per selector argument). The hint frames the
expected shape in Beamtalk block terms (`:self` plus one parameter per selector
argument) so the message is actionable whether the user supplied a wrong-arity
block or a computed fun.
""".
-spec class_method_arity_error(atom(), atom(), non_neg_integer(), non_neg_integer()) ->
    #beamtalk_error{}.
class_method_arity_error(ClassName, Selector, Expected, Actual) ->
    BlockParams = Expected,
    Error1 = beamtalk_error:new(arity_mismatch, ClassName, Selector),
    Base = io_lib:format(
        "classMethods: ~p must take ~b argument(s) (ClassSelf plus one per "
        "selector slot), got ~b. A class-method block takes `self` plus one parameter "
        "per selector argument, so it needs ~b parameter(s).",
        [Selector, Expected, Actual, BlockParams]
    ),
    %% One more than expected is the pre-ADR-0130 `fun(ClassSelf, ClassVars, Args...)`.
    Extra =
        case Actual =:= Expected + 1 of
            true ->
                " This looks like the pre-ADR-0130 shape fun(ClassSelf, ClassVars, Args...); "
                "class methods no longer take or return class variables, so drop the "
                "ClassVars parameter and return the bare result.";
            false ->
                ""
        end,
    Error2 = beamtalk_error:with_details(Error1, #{expected => Expected, actual => Actual}),
    beamtalk_error:with_hint(Error2, iolist_to_binary([Base, Extra])).

-doc """
Count the selector arity of a class-method selector atom.

A keyword selector *ends* with `:` and has one argument slot per colon
(`addTo:from:` -> 2). A unary selector has no colon (`answer` -> 0). A binary
(operator) selector such as `+`, `*`, `>=` takes exactly one argument; it is
recognised by consisting entirely of operator characters (matching the lexer's
`is_binary_selector_char`).

The trailing-colon guard mirrors the compiler-side `selector_from_symbol`
(`class_builder_source.rs`), which rejects malformed selectors that contain an
interior colon without a trailing one (e.g. `'at:put'`). Such selectors are not
valid keyword selectors, so counting their interior colons would yield a
misleading expected arity and a spurious `arity_mismatch`. A malformed
selector is treated as unary (arity 0) here; the matching computed-fun arity is
then `0 + 1`, the same shape the dispatcher uses for a unary selector.
""".
-spec selector_arity(atom()) -> non_neg_integer().
selector_arity(Selector) when is_atom(Selector) ->
    Chars = atom_to_list(Selector),
    case is_keyword_selector(Chars) of
        true ->
            %% Keyword selector: one argument slot per colon.
            count_colons(Chars);
        false ->
            %% Unary or binary operator. Binary selectors consist only of
            %% operator characters (+, -, *, /, <, >, =, ~, %, &, ?, \, ,).
            %% A malformed selector with an interior colon (e.g. 'at:put')
            %% falls here too and is treated as unary (arity 0).
            case Chars =/= [] andalso lists:all(fun is_binary_selector_char/1, Chars) of
                true -> 1;
                false -> 0
            end
    end.

-doc """
True when a selector is a keyword selector — non-empty and ending with `:`
(canonical for atom, binary, and string selector representations).

`beamtalk_repl_eval:is_keyword_selector/1` and
`beamtalk_erlang_help:is_keyword_name/1` both delegate here via
`beamtalk_runtime_api:is_keyword_selector/1`, so this is the single
implementation of "non-empty and ends with `:`" (a malformed selector like
`'at:put'` — interior colon, no trailing colon — correctly answers `false`,
since only the last character is inspected). `selector_arity/1` below is what
actually needs the "malformed selector = arity 0, not 1" guard this check
enables — see its doc.
""".
-spec is_keyword_selector(atom() | binary() | string()) -> boolean().
is_keyword_selector(Selector) when is_atom(Selector) ->
    is_keyword_selector(atom_to_list(Selector));
is_keyword_selector(Selector) when is_binary(Selector) ->
    case Selector of
        <<>> -> false;
        _ -> binary:last(Selector) =:= $:
    end;
is_keyword_selector([]) ->
    false;
is_keyword_selector(Chars) when is_list(Chars) ->
    lists:last(Chars) =:= $:.

-doc "Count the `:` characters in a selector's chars (keyword argument slots).".
-spec count_colons(string()) -> non_neg_integer().
count_colons(Chars) ->
    lists:foldl(
        fun
            ($:, Acc) -> Acc + 1;
            (_, Acc) -> Acc
        end,
        0,
        Chars
    ).

-doc """
Mirror of the compiler's `is_binary_selector_char` for selector arity, and
for `beamtalk_repl_editor_context`'s operator runs via
`beamtalk_runtime_api:is_binary_selector_char/1` (BT-5726).

The two sets are pinned together by `selector_shape_conformance.json`
(read by `beamtalk_class_builder_tests` and by the compiler's
`selector_shape_conformance_tests`).
""".
-spec is_binary_selector_char(char()) -> boolean().
is_binary_selector_char($+) -> true;
is_binary_selector_char($-) -> true;
is_binary_selector_char($*) -> true;
is_binary_selector_char($/) -> true;
is_binary_selector_char($<) -> true;
is_binary_selector_char($>) -> true;
is_binary_selector_char($=) -> true;
is_binary_selector_char($~) -> true;
is_binary_selector_char($%) -> true;
is_binary_selector_char($&) -> true;
is_binary_selector_char($?) -> true;
is_binary_selector_char($,) -> true;
is_binary_selector_char($\\) -> true;
is_binary_selector_char(_) -> false.

-doc """
Convert a methodSpecs map to the instance_methods format expected by the class gen_server.

Each entry in methodSpecs is either:
  - `selector => fun()`: closure (converted to #{block, arity} format)
  - `selector => #{arity => N}`: compiled method reference (already in the right format)
""".
-spec build_method_map(map()) -> map().
build_method_map(MethodSpecs) when is_map(MethodSpecs) ->
    maps:fold(
        fun
            (Selector, Fun, Acc) when is_function(Fun) ->
                {arity, Arity} = erlang:fun_info(Fun, arity),
                Acc#{Selector => #{block => Fun, arity => Arity}};
            (Selector, MethodInfo, Acc) when is_map(MethodInfo) ->
                Acc#{Selector => MethodInfo};
            (_Selector, _Other, Acc) ->
                Acc
        end,
        #{},
        MethodSpecs
    ).

-doc """
Stop the builder gen_server process after successful registration.

Only called if builderPid is present in the builder state map.
Uses gen_server:stop/3 with a 5-second timeout. Catches exit signals for
the case where the builder exits between the call and the stop (TOCTOU).

Not called in error cases — the caller may wish to retry or inspect the builder.
""".
-spec maybe_stop_builder(pid() | undefined) -> ok.
maybe_stop_builder(undefined) ->
    ok;
maybe_stop_builder(Pid) when is_pid(Pid) ->
    case Pid =:= self() of
        true ->
            %% Builder calling register from its own gen_server handler.
            %% Cannot stop self synchronously — the process will be cleaned up
            %% when the caller drops the reference.
            ok;
        false ->
            beamtalk_call_failure:tolerate_gone(
                fun() -> gen_server:stop(Pid, normal, 5000) end,
                ok,
                #{stopping => true, timeout => true}
            )
    end.

-doc """
Notify class_load_callback module that a class was loaded.
Checks application env `class_load_callback`.
Safe to call if the callback module is not running.
""".
-spec notify_class_loaded(atom()) -> ok.
notify_class_loaded(ClassName) ->
    case application:get_env(beamtalk_runtime, class_load_callback) of
        {ok, Mod} ->
            try
                Mod:on_class_loaded(ClassName)
            catch
                error:undef ->
                    %% Callback module doesn't implement on_class_loaded/1
                    ?LOG_WARNING("Class load callback not implemented", #{
                        callback => Mod,
                        class => ClassName,
                        domain => [beamtalk, runtime]
                    });
                Kind:Reason:Stacktrace ->
                    %% Unexpected failure in callback — log but don't fail class load
                    ?LOG_WARNING("Class load callback failed", #{
                        callback => Mod,
                        class => ClassName,
                        kind => Kind,
                        reason => Reason,
                        stacktrace => Stacktrace,
                        domain => [beamtalk, runtime]
                    })
            end;
        undefined ->
            ok
    end.

%%% ============================================================================
%%% Tests
%%% ============================================================================

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

%%% --- selector_arity/1 ---

selector_arity_unary_test() ->
    %% Unary selector: no colon, not all operator chars -> 0.
    ?assertEqual(0, selector_arity(answer)),
    ?assertEqual(0, selector_arity(spawn)).

selector_arity_binary_test() ->
    %% Binary (operator) selector: all operator chars -> 1.
    ?assertEqual(1, selector_arity('+')),
    ?assertEqual(1, selector_arity('*')),
    ?assertEqual(1, selector_arity('>=')),
    ?assertEqual(1, selector_arity('//')).

selector_arity_keyword_test() ->
    %% Keyword selector: ends with `:`, one slot per colon.
    ?assertEqual(1, selector_arity('at:')),
    ?assertEqual(2, selector_arity('at:put:')),
    ?assertEqual(2, selector_arity('addTo:from:')),
    ?assertEqual(3, selector_arity('a:b:c:')).

selector_arity_malformed_interior_colon_test() ->
    %% An interior colon without a trailing one is NOT a keyword
    %% selector. It must not be counted as a keyword (would yield a misleading
    %% arity and a spurious arity_mismatch). Treated as unary (arity 0).
    ?assertEqual(0, selector_arity('at:put')),
    ?assertEqual(0, selector_arity('a:b')),
    %% Leading colon with no trailing colon is likewise malformed.
    ?assertEqual(0, selector_arity(':foo')).

selector_arity_empty_test() ->
    %% Empty selector atom: not keyword, not binary -> unary (0).
    ?assertEqual(0, selector_arity('')).

%%% --- is_keyword_selector/1 ---

is_keyword_selector_test() ->
    ?assert(is_keyword_selector("at:")),
    ?assert(is_keyword_selector("at:put:")),
    ?assertNot(is_keyword_selector("at:put")),
    ?assertNot(is_keyword_selector("answer")),
    ?assertNot(is_keyword_selector("")).

%%% --- validate_class_method_arities/2 ---

validate_class_method_arities_keyword_ok_test() ->
    %% A keyword selector 'at:put:' (arity 2) dispatches with arity 2 + 1 = 3.
    Specs = #{'at:put:' => fun(_ClassSelf, _A, _B) -> ok end},
    ?assertEqual(ok, validate_class_method_arities('Demo', Specs)).

validate_class_method_arities_unary_ok_test() ->
    %% A unary selector 'answer' (arity 0) dispatches with arity 0 + 1 = 1.
    Specs = #{answer => fun(_ClassSelf) -> 42 end},
    ?assertEqual(ok, validate_class_method_arities('Demo', Specs)).

validate_class_method_arities_keyword_mismatch_test() ->
    %% Wrong-arity keyword fun is rejected with a structured arity_mismatch.
    Specs = #{'at:put:' => fun(_ClassSelf, _A) -> ok end},
    {error, Err} = validate_class_method_arities('Demo', Specs),
    ?assertEqual(arity_mismatch, Err#beamtalk_error.kind),
    ?assertEqual('Demo', Err#beamtalk_error.class).

validate_class_method_arities_malformed_no_false_mismatch_test() ->
    %% A malformed selector 'at:put' is treated as unary (arity 0),
    %% so a fun with arity 0 + 1 = 1 validates cleanly instead of being
    %% rejected with a misleading arity_mismatch from counting the interior
    %% colon (which would expect 1 + 1 = 2).
    Specs = #{'at:put' => fun(_ClassSelf) -> ok end},
    ?assertEqual(ok, validate_class_method_arities('Demo', Specs)).

-endif.
