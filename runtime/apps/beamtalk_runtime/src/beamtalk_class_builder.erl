%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_builder).

%%% **DDD Context:** Object System Context

-moduledoc """
ClassBuilder runtime backing for ADR 0038 (ClassBuilder Protocol).

This module implements the `register/1` function that is the Erlang backing
for the `@intrinsic classBuilderRegister` intrinsic. It accepts a builder
state map accumulated by the ClassBuilder gen_server, validates it, and
hands it to `beamtalk_class_registrar:register/2`.

All class registration requires a `moduleName` key (or defaults to className)
and uses compiled BEAM module dispatch.

## Hot Reload

When the class is already registered (its module is loaded again, or it is redefined
interactively), the registrar keeps its process and replaces its metadata. Whether there is
a class to redefine is decided inside the registrar's one request.

## Builder Lifecycle

`register/1` stops the builder gen_server (if `builderPid` is in the state map), whether the class
was registered or refused: itself, as `self stop` does, when the builder is the caller, else via
`gen_server:stop/3` with a 5-second timeout. The builder is single-use: create, configure, register,
done. Most callers hold no reference to it (`Object classBuilder name: ...; register`), so nobody
could stop one that a refusal leaves running (BT-7340).

## References

* ADR 0038: `docs/ADR/0038-subclass-classbuilder-protocol.md`
* Pattern: `beamtalk_class_bt.erl`, `beamtalk_metaclass_bt.erl`
* Registration: `beamtalk_class_registrar:register/2`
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
-export([builder_method_xref/1]).
-endif.

%%% ============================================================================
%%% API
%%% ============================================================================

-doc """
Register a class from a builder state map.

Accepts a map with the following keys:
  - `className`    — atom (required): name of the class to register
  - `superclassRef` — atom | class object (required, not nil): superclass reference
  - `fieldSpecs`   — map (optional): field_name => default_value
  - `methodSpecs`  — map (optional): selector => fun()
  - `modifiers`    — list (optional): [:abstract, :sealed, ...]
  - `builderPid`   — pid (optional): builder process to stop, also after a refusal
  - `shapeVersion` — integer (optional): declared shape version (ADR 0123 §1, default 1)

Additional keys for compiled classes (ADR 0038 Phase 3):
  - `moduleName`   — atom: compiled Erlang module name (default: className)
  - `superclassPackage` — binary: the package written before the superclass
    (`json@Parser subclass: ...`), where the compiler did not know whose class it is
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

On success: registers the class with the runtime and returns `{ok, ClassName}`.
Hot reload: if the class already exists, updates it and returns `{ok, ClassName}`.
On failure: returns `{error, #beamtalk_error{}}`. The builder is stopped either way.

A superclass named by a class that is being renamed in place is waited for, and the class is
then defined under the renamed superclass (BT-6558, `superclass_after_rename/2`).

ADR 0038 Phase 1: Backing for `@intrinsic classBuilderRegister`.
""".
-spec register(map()) -> {ok, atom()} | {error, #beamtalk_error{}}.
register(BuilderState) when is_map(BuilderState) ->
    try
        register_class(BuilderState)
    after
        maybe_stop_builder(maps:get(builderPid, BuilderState, undefined))
    end.

-spec register_class(map()) -> {ok, atom()} | {error, #beamtalk_error{}}.
register_class(BuilderState) ->
    %% One budget for the whole registration: the time a wait for a rename of the
    %% superclass takes comes off the registration's queue deadline (`register_locked/5`).
    StartedAt = erlang:monotonic_time(millisecond),
    SuperclassRef0 = maps:get(superclassRef, BuilderState, nil),
    Answer =
        case superclass_after_rename(SuperclassRef0, no_deadline) of
            {ok, SuperclassRef} -> register_under(BuilderState, SuperclassRef, StartedAt);
            {error, _} = NotFound -> NotFound
        end,
    case {Answer, BuilderState} of
        {{error, _}, #{className := ClassName, moduleName := _}} when is_atom(ClassName) ->
            %% BT-7120: as for a refusal by the registrar. Compiled code that may call the module
            %% directly has to look the class up now, to say that there is none, and why. A refused
            %% definition without a module (`ClassBuilder`) leaves the class as it was.
            ok = beamtalk_class_guard:change(ClassName, refused),
            Answer;
        _ ->
            Answer
    end.

-spec register_under(map(), term(), integer()) -> {ok, atom()} | {error, #beamtalk_error{}}.
register_under(BuilderState, SuperclassName, StartedAt) ->
    ClassName = maps:get(className, BuilderState, nil),
    FieldSpecs = maps:get(fieldSpecs, BuilderState, #{}),
    MethodSpecs = maps:get(methodSpecs, BuilderState, #{}),
    Modifiers = maps:get(modifiers, BuilderState, []),
    BuilderPid = maps:get(builderPid, BuilderState, undefined),
    %% stdlib_mode bypasses the sealed-superclass check so stdlib classes
    %% like Character (extends sealed Integer) can load via on_load hooks.
    StdlibMode = maps:get(stdlibMode, BuilderState, false),
    %% The package first: the rules of a superclass that is not the package's say nothing of
    %% this class (BT-7188). The check under the lock below asks again.
    Validated =
        maybe
            ok ?= check_superclass_package_early(ClassName, SuperclassName, BuilderState),
            validate(ClassName, SuperclassName, StdlibMode)
        end,
    case Validated of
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
                    %% The baseline for the check under the lock (BT-5850); a
                    %% change before this lookup is not detected.
                    SuperclassFound = beamtalk_class_registry:class_exists(SuperclassName),
                    ClassInfo = build_class_info(
                        ClassName, SuperclassName, FieldSpecs, MethodSpecs, Modifiers, BuilderState
                    ),
                    Register = fun() ->
                        maybe
                            ok ?= check_superclass_package(ClassInfo, BuilderState),
                            ok ?= check_superclass(ClassInfo, BuilderState),
                            ok ?= check_sealed_methods(ClassInfo, BuilderState),
                            {ok, _} ?= do_register(ClassName, ClassInfo),
                            %% Still under the lock: a patch or a load that waits for
                            %% it finds the source gone, or puts its own.
                            ok = forget_source(ClassInfo, BuilderState),
                            {ok, ClassName}
                        end
                    end,
                    case
                        register_locked(ClassInfo, SuperclassFound, BuilderPid, StartedAt, Register)
                    of
                        {ok, ClassName} ->
                            warn_shadowed_compiled_class_methods(ClassName, Shadowed),
                            {ok, ClassName};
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

%% A class made here has no source. When it replaces a compiled class, the source that the
%% workspace and the compiler still have is of the class that is gone: a patch of one method,
%% or a rename of a class the source mentions, would compile that source again and undo the
%% redefinition without a word (BT-7105). What the compiler has stays when the registration
%% brought a `meta` map: the registrar has just given it that one.
-spec forget_source(map(), map()) -> ok.
forget_source(_ClassInfo, #{moduleName := _}) ->
    ok;
forget_source(#{name := ClassName} = ClassInfo, _BuilderState) ->
    CompilerKnows =
        case ClassInfo of
            #{meta := Meta} when is_map(Meta), map_size(Meta) > 0 -> new_definition;
            _ -> old_source
        end,
    beamtalk_class_lifecycle:class_source_replaced(ClassName, CompilerKnows).

%% `check_superclass_package/2` for names that are not validated yet.
-spec check_superclass_package_early(term(), term(), map()) -> ok | {error, #beamtalk_error{}}.
check_superclass_package_early(ClassName, Superclass, BuilderState) when
    is_atom(ClassName), is_atom(Superclass)
->
    check_superclass_package(#{name => ClassName, superclass => Superclass}, BuilderState);
check_superclass_package_early(_ClassName, _Superclass, _BuilderState) ->
    ok.

%% BT-7134: `json@Late subclass: X` names a class of `json` only, as `json@Late new` does. The
%% error is also parked for the loaders: inside `-on_load` the code server reports only that it
%% failed. A superclass that is not there yet passes.
-spec check_superclass_package(map(), map()) -> ok | {error, #beamtalk_error{}}.
check_superclass_package(#{name := ClassName, superclass := Superclass}, #{
    superclassPackage := Package
}) ->
    %% The registration takes the class that a renamed one is now.
    Current =
        case beamtalk_class_registry:current_name(Superclass) of
            {ok, Name} -> Name;
            not_found -> Superclass
        end,
    try
        beamtalk_class_dispatch:require_class_of_package(Package, Current, undefined)
    catch
        error:#{error := #beamtalk_error{} = NotFound} ->
            Error =
                case Current of
                    Superclass ->
                        NotFound;
                    _ ->
                        Hint = beamtalk_error:format_text(
                            "`~ts` was renamed to `~ts`, which is not from package '~ts'",
                            [Superclass, Current, Package]
                        ),
                        beamtalk_error:with_hint(NotFound, Hint)
                end,
            ok = beamtalk_class_registry:record_pending_load_error(ClassName, Error),
            {error, Error}
    end;
check_superclass_package(_ClassInfo, _BuilderState) ->
    ok.

%% The check that the compiler makes for a class with a source (BT-7100): a class that is there
%% already is not moved below a missing one. (A new class may name a superclass that comes
%% later.) Run under the lock of the registration. A superclass that is the class or below it is
%% refused where the row is written (`beamtalk_class_registrar`).
-spec check_superclass(map(), map()) -> ok | {error, #beamtalk_error{}}.
check_superclass(_ClassInfo, #{moduleName := _}) ->
    ok;
check_superclass(#{superclass := ClassName, name := ClassName}, _State) ->
    ok;
check_superclass(#{name := ClassName, superclass := Superclass}, _State) ->
    %% The registration takes the class that a renamed one is now.
    case beamtalk_class_registry:current_name(Superclass) of
        {ok, _Current} ->
            ok;
        not_found ->
            case beamtalk_class_metadata:lookup_superclass(ClassName) of
                {ok, Other} when Other =/= Superclass ->
                    {error,
                        beamtalk_error:with_hint(
                            beamtalk_error:new(class_not_found, Superclass, 'superclass:'),
                            <<"Nothing was changed. Define the superclass first">>
                        )};
                _ ->
                    ok
            end
    end.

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
superclass_after_rename(ClassObj, Deadline) when ?IS_CLASS_OBJECT(ClassObj) ->
    %% From here on the superclass is named, as an atom names it. A name may come before its
    %% class (modules load in any order); a class object stands for a class that is there.
    case superclass_after_rename(beamtalk_class_object:name(ClassObj), Deadline) of
        {ok, Name} ->
            case beamtalk_class_registry:class_exists(Name) of
                true -> {ok, Name};
                false -> {error, beamtalk_refactor_support:class_not_found_error(Name)}
            end;
        {error, _} = Error ->
            Error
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
%% rename runs in the registrar, which takes no workspace edit and waits on no code load.
%% With no workspace running there is no queue and the registration just runs.
%%
%% The superclass is checked too (BT-5850): `renameTo:` and
%% `removeFromSystem` of the superclass are edits of the same writer, so they
%% run wholly before or after the registration, and the check
%% that the superclass found by `register/1` is still registered under its name
%% is atomic with the install. If it is not, the registration is refused as
%% `class_not_found` and nothing is installed. A superclass given by its bare
%% name that was not registered at all when `register/1` ran stays allowed, as
%% before (name resolution fails later); given as a class object it is refused. A superclass restarted under the same name is
%% still registered, so it is accepted. The registration is one edit of the
%% single writer, so a rename, removal or edit of the class or its superclass
%% runs before or after it, never between the check and the install (BT-5850),
%% and it is refused as busy ("nothing changed, try again") if the queue does not
%% reach it within its deadline. Registrations of two subclasses of one
%% superclass queue behind each other and do not refuse each other (BT-5858).
-spec register_locked(
    map(),
    boolean(),
    pid() | undefined,
    integer(),
    fun(() -> {ok, atom()} | {error, #beamtalk_error{}})
) ->
    {ok, atom()} | {error, #beamtalk_error{}}.
register_locked(_ClassInfo, _SuperclassFound, undefined, _StartedAt, Register) ->
    Register();
register_locked(
    #{name := ClassName} = ClassInfo, SuperclassFound, _BuilderPid, StartedAt, Register
) ->
    try
        beamtalk_workspace_callback:with_free_class_edit_lock(
            [ClassName],
            fun() ->
                case superclass_moved(ClassInfo, SuperclassFound) of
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

-spec superclass_moved(map(), boolean()) -> {true, atom()} | false.
superclass_moved(_ClassInfo, false) ->
    false;
superclass_moved(#{superclass := SuperclassName}, true) ->
    case beamtalk_class_registry:class_exists(SuperclassName) of
        false -> {true, SuperclassName};
        true -> false
    end.

-spec superclass_gone_error(atom()) -> #beamtalk_error{}.
superclass_gone_error(SuperclassName) ->
    Error1 = beamtalk_error:new(class_not_found, SuperclassName),
    beamtalk_error:with_hint(
        Error1,
        <<"the superclass was renamed or removed while the class was being registered; nothing changed, try again">>
    ).

-doc """
Register the class: one request to `beamtalk_class_registrar`, which starts it or, when it
is running, redefines it.
""".
-spec do_register(atom(), map()) -> {ok, atom()} | {error, #beamtalk_error{}}.
do_register(ClassName, ClassInfo) ->
    case beamtalk_class_registrar:register(ClassName, ClassInfo) of
        {ok, ClassName} ->
            ?LOG_DEBUG("Registered class via ClassBuilder", #{
                class => ClassName, module => ?MODULE, domain => [beamtalk, runtime]
            }),
            notify_class_loaded(ClassName),
            {ok, ClassName};
        {error, #beamtalk_error{kind = abi_mismatch} = Refused} ->
            %% ADR 0130 `module_abi` gate (registration or hot reload):
            %% already structured (it names the module and says to recompile);
            %% do not bury it in an internal_error.
            {error, Refused};
        {error, #beamtalk_error{kind = type_error} = Refused} ->
            {error, Refused};
        {error, #beamtalk_error{kind = restart_required} = Refused} ->
            %% A stdlib method that compiled code stands in for (BT-7071): names it.
            {error, Refused};
        {error, #beamtalk_error{kind = resource_error} = Refused} ->
            %% The node has no room for a process the load needs (BT-6956): says so itself.
            {error, Refused};
        {error, Reason} ->
            ?LOG_WARNING("ClassBuilder register failed", #{
                class => ClassName,
                reason => Reason,
                module => ?MODULE,
                domain => [beamtalk, runtime]
            }),
            Error1 = beamtalk_error:new(internal_error, 'ClassBuilder', register),
            Error = beamtalk_error:with_hint(
                Error1,
                beamtalk_error:format_text("registration failed: ~tp", [Reason])
            ),
            {error, Error}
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
validate(_ClassName, SuperclassName, _) when
    not is_atom(SuperclassName)
->
    Error1 = beamtalk_error:new(type_error, 'ClassBuilder', 'superclass:'),
    {error,
        beamtalk_error:with_hint(
            Error1,
            beamtalk_error:format_text(
                "superclassRef must be an atom or class object, got: ~tp",
                [SuperclassName]
            )
        )};
validate(_ClassName, SuperclassName, false) ->
    validate_superclass_not_sealed(SuperclassName);
validate(_ClassName, _SuperclassName, true) ->
    %% Stdlib mode — skip sealed check so stdlib on_load hooks succeed.
    ok.

-doc """
Check that the superclass is not sealed (user code enforcement).

Checks `is_sealed` in the superclass's row. Only called
when StdlibMode = false (user-invoked classBuilder). Stdlib on_load hooks
pass StdlibMode = true and skip this check entirely.
""".
-spec validate_superclass_not_sealed(atom()) ->
    ok | {error, #beamtalk_error{}}.
validate_superclass_not_sealed(Name) ->
    case beamtalk_class_registry:class_exists(Name) of
        true -> check_superclass_not_sealed(Name);
        %% Unknown superclass: the registration is allowed, and name resolution fails later.
        false -> ok
    end.

-spec check_superclass_not_sealed(atom()) -> ok | {error, #beamtalk_error{}}.
check_superclass_not_sealed(SuperclassName) ->
    case beamtalk_object_class:is_sealed(SuperclassName) of
        true ->
            Error1 = beamtalk_error:new(instantiation_error, 'ClassBuilder', 'superclass:'),
            {error,
                beamtalk_error:with_hint(
                    Error1,
                    beamtalk_error:format_text(
                        "cannot subclass sealed class ~tp",
                        [SuperclassName]
                    )
                )};
        false ->
            ok
    end.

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
            %% beamtalk_class_facts:new/2 can use it during on_load
            %% (erlang:function_exported/3 returns false at that time).
            {meta, maps:get(meta, BuilderState, undefined)},
            %% ADR 0087 Phase 2: per-method xref index baked by codegen, or, when
            %% codegen did not bake it (a runtime-built ClassBuilder with only
            %% methodSource: populated), derived from the method sources
            %% (Phase 4) so built methods are still discoverable in
            %% beamtalk_xref. Defaults to [] so the registrar always gets a list.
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

Returns the list (possibly empty) that `beamtalk_class_registrar` forwards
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

Every later send runs the fun, compiled self-sends included (their guard reads the
class's flag, decision 5's R1), until a reload of the class brings the compiled method
back. The fun is still installed (no restriction). One `erlang:function_exported/3` per fun, at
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
                "every send runs it until the class is next reloaded",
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
selector_arity('=:=') ->
    %% The one operator with a colon.
    1;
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
Convert a methodSpecs map to the instance_methods format of the class facts.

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
A builder that is the caller stops after its answer. For another one it
uses gen_server:stop/3 with a 5-second timeout. Catches exit signals for
the case where the builder exits between the call and the stop (TOCTOU).

Not called in error cases — the caller may wish to retry or inspect the builder.
""".
-spec maybe_stop_builder(pid() | undefined) -> ok.
maybe_stop_builder(undefined) ->
    ok;
maybe_stop_builder(Pid) when is_pid(Pid) ->
    case Pid =:= self() of
        true ->
            %% The usual case: `register` runs in the builder. It stops once the answer of the
            %% method is out (BT-7331). A process that is no actor in a method isn't a builder.
            case beamtalk_actor_state:installed() of
                true -> ok = beamtalk_actor:sync_stop(Pid, normal, 5000, stop);
                false -> ok
            end;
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
    ?assertEqual(1, selector_arity('//')),
    ?assertEqual(1, selector_arity('=:=')),
    ?assertEqual(1, selector_arity('=/=')).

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
