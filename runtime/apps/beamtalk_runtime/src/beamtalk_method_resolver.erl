%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_method_resolver).

%%% **DDD Context:** Object System Context

-moduledoc """
Method Resolver domain service.

Resolves compiled method metadata from class references. Accepts
various class reference formats (pid, atom, class object tuple) and
returns a CompiledMethod map or nil.

This is a stateless domain service that reads the method records each class
publishes to ETS (`beamtalk_object_class_read:compiled_method_safe/3`) rather than
calling the class gen_server (BT-3832): it runs inside class handlers
(`Behaviour >>`), where a blocking call into another class process deadlocks two
busy classes until the 5s timeout.

It owns the logic for
normalizing class references and producing structured errors.

See also: beamtalk_object_class for class process management
See also: beamtalk_compiled_method_ops for CompiledMethod field access
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([resolve/2, resolve_named/2, instance_method_info/2]).

-type selector() :: atom().

-doc """
Resolve a compiled method from a class reference.

Accepts:
- Class process pid
- Class name atom (e.g., 'Counter')
- Class or metaclass object: the class of that name

Returns a CompiledMethod map or nil if the method is not found.
Raises beamtalk_error for invalid class references.
""".
-spec resolve(ClassRef, selector()) -> compiled_method() | 'nil' when
    ClassRef :: pid() | atom() | tuple().
resolve(ClassPid, Selector) when is_pid(ClassPid) ->
    resolve_with_hierarchy(beamtalk_object_class_read:class_name_safe(ClassPid), Selector);
%% Metaclass receiver — look up class-side methods of the described
%% class. The metaclass object holds the *described* class's
%% name (see beamtalk_behaviour_intrinsics:classClass/1); we
%% read that class's class methods (which walks the metaclass
%% parallel hierarchy via find_inherited_class_method/2).
resolve(Meta, Selector) when ?IS_METACLASS_OBJECT(Meta) ->
    resolve_by_name(fun resolve_class_side/2, beamtalk_class_object:name(Meta), Selector);
resolve(Class, Selector) when ?IS_CLASS_OBJECT(Class) ->
    resolve(beamtalk_class_object:name(Class), Selector);
resolve(#beamtalk_object{class = ClassTag, pid = ClassPid} = Obj, _Selector) when
    is_atom(ClassTag), is_pid(ClassPid)
->
    Error1 = beamtalk_error:new(type_error, ClassTag, '>>'),
    Error2 = beamtalk_error:with_hint(
        Error1,
        beamtalk_error:format_text(">> expects a class, got instance ~tp", [
            Obj
        ])
    ),
    beamtalk_error:raise(Error2);
resolve(ClassName, Selector) when is_atom(ClassName) ->
    resolve_by_name(fun resolve_with_hierarchy/2, ClassName, Selector);
resolve(Other, _Selector) ->
    Class = beamtalk_primitive:class_of(Other),
    Error1 = beamtalk_error:new(type_error, Class, '>>'),
    Error2 = beamtalk_error:with_hint(
        Error1,
        beamtalk_error:format_text(">> expects a class, got ~tp", [Other])
    ),
    beamtalk_error:raise(Error2).

-doc """
`resolve/2` for the class named `ClassName`, answering `class_not_found` where that raises
because no class holds the name.
""".
-spec resolve_named(atom(), selector()) -> {ok, compiled_method() | 'nil'} | class_not_found.
resolve_named(ClassName, Selector) ->
    find_by_name(fun resolve_with_hierarchy/2, ClassName, Selector).

-doc """
Resolve the `MethodInfo` (the `'__method_info__'` of the `CompiledMethod`
`resolve/2` would answer) that an instance of `ClassName` runs for `Selector`,
walking the superclass chain. For dispatch, not reflection: it builds no
`CompiledMethod` map and never touches `beamtalk_xref` (BT-4071), so a send
that falls through to `beamtalk_primitive:runtime_instance_method/2` costs a
cache read, not an xref generation snapshot.

Reads only the per-method records and superclass links each class publishes
to `beamtalk_class_metadata` (no `gen_server:call`, so it is deadlock-free
from inside any class process), memoised in `beamtalk_class_derived_cache`.
`beamtalk_class_metadata:publish/3`, `publish_update/2` and `delete_if_owner/2` invalidate that
cache, so a method added, replaced or removed at runtime is seen by the next
send.

Returns:
- `{ok, Info}` -- the nearest class in the chain that defines `Selector`.
- `not_found` -- no class in the chain defines it.
- `unpublished` -- some class on the way up has no published reflection yet
  (mid-`init/1`, or unregistered), or the chain is deeper than
  `?MAX_HIERARCHY_DEPTH`; the caller must use the authoritative pid-based
  `resolve/2`. Never cached.
""".
-spec instance_method_info(atom(), selector()) -> {ok, map()} | not_found | unpublished.
instance_method_info(ClassName, Selector) ->
    beamtalk_class_derived_cache:fetch(
        {instance_method_info, ClassName, Selector},
        fun() ->
            case published_method_info(ClassName, Selector) of
                unpublished -> {nocache, unpublished};
                Result -> {cache, Result}
            end
        end
    ).

-spec published_method_info(atom(), selector()) -> {ok, map()} | not_found | unpublished.
published_method_info(ClassName, Selector) ->
    StepFun = fun(Name, _Depth) ->
        case beamtalk_class_metadata:lookup_method_record(Name, instance, Selector) of
            {ok, #{info := Info}} ->
                {found, {ok, Info}};
            not_found ->
                %% A miss is only authoritative once the class has published
                %% its method records (`beamtalk_class_publish:publish_reflection/1` writes the
                %% instance-method selector list alongside them).
                case beamtalk_class_metadata:lookup_instance_methods(Name) of
                    {ok, _} ->
                        case beamtalk_class_metadata:lookup_superclass(Name) of
                            {ok, Root} when Root =:= none; Root =:= nil -> not_found;
                            {ok, Super} -> {next, Super};
                            not_found -> {found, unpublished}
                        end;
                    not_found ->
                        {found, unpublished}
                end
        end
    end,
    %% `+ 1`: the walk starts at `ClassName` itself, which
    %% `resolve_with_hierarchy/2` does not count against the budget (it checks
    %% the receiver's own table outside the walk, then walks `MAX` ancestors),
    %% so both budgets admit the same chain length.
    %%
    %% Deliberately `walk_ancestors/3`, not `walk_or_warn/4`: a cycle answers
    %% `unpublished`, which the caller does not cache and which falls through
    %% to `resolve_with_hierarchy/2`, whose walk warns. Warning here too would
    %% log twice per lookup.
    case beamtalk_hierarchy:walk_ancestors(ClassName, StepFun, ?MAX_HIERARCHY_DEPTH + 1) of
        {found, Result} -> Result;
        not_found -> not_found;
        {max_depth_exceeded, _} -> unpublished
    end.

-doc """
Resolve a method, walking the superclass chain if not found locally.

The walk itself (depth guard, cycle warning, advance-to-superclass)
is `beamtalk_hierarchy:walk_or_warn/4`; this function supplies only the
per-class published-record probe.

`ClassName`'s own method table is checked here, outside the depth-counted
walk — the receiver's own class is "free" and the `?MAX_HIERARCHY_DEPTH`
budget applies only to the superclass chain above it (the same split
`beamtalk_class_dispatch:find_class_super_method/2` uses). The walk
itself starts at the immediate superclass.
""".
-spec resolve_with_hierarchy(atom(), selector()) -> compiled_method() | 'nil'.
resolve_with_hierarchy(ClassName, Selector) ->
    case beamtalk_object_class_read:compiled_method_safe(ClassName, instance, Selector) of
        nil ->
            StepFun = fun(Name, _Depth) -> method_step(Name, Selector) end,
            Ctx = #{selector => Selector},
            case
                beamtalk_hierarchy:walk_or_warn(
                    available_superclass(ClassName), StepFun, resolve_with_hierarchy, Ctx
                )
            of
                {found, Method} -> Method;
                not_found -> nil;
                {cycle, _} -> nil
            end;
        Method ->
            Method
    end.

%% A name is looked up with `ensure_available/1`, which raises for a class that is down and
%% waits for one that is being removed, and then read from its row. A class removed in between
%% has no row: it is not found, as one that never was.
-spec resolve_by_name(fun((atom(), selector()) -> compiled_method() | 'nil'), atom(), selector()) ->
    compiled_method() | 'nil'.
resolve_by_name(Read, ClassName, Selector) ->
    case find_by_name(Read, ClassName, Selector) of
        {ok, Method} -> Method;
        class_not_found -> class_not_found(ClassName)
    end.

-spec find_by_name(fun((atom(), selector()) -> compiled_method() | 'nil'), atom(), selector()) ->
    {ok, compiled_method() | 'nil'} | class_not_found.
find_by_name(Read, ClassName, Selector) ->
    case beamtalk_class_registry:ensure_available(ClassName) of
        undefined ->
            class_not_found;
        _Available ->
            try
                {ok, Read(ClassName, Selector)}
            catch
                error:#{error := #beamtalk_error{kind = class_not_found, class = ClassName}} ->
                    class_not_found
            end
    end.

-spec class_not_found(atom()) -> no_return().
class_not_found(ClassName) ->
    Error1 = beamtalk_error:new(does_not_understand, ClassName, '>>'),
    Error2 = beamtalk_error:with_hint(Error1, <<"Class not found. Is it loaded?">>),
    beamtalk_error:raise(Error2).

-doc """
Resolve a class-side method on the class `ClassName`.

Reads the class-side `CompiledMethod` record (source / signature / doc) the
class published, walking the metaclass parallel hierarchy for an inherited
class method (`beamtalk_object_class_read:compiled_method_safe/3`). Returns
`nil` when no class method with the selector is defined in the chain.
""".
-spec resolve_class_side(atom(), selector()) -> compiled_method() | 'nil'.
resolve_class_side(ClassName, Selector) ->
    beamtalk_object_class_read:compiled_method_safe(ClassName, class, Selector).

-doc """
Per-node probe for the `beamtalk_hierarchy:walk_or_warn/4` walk: check
`ClassName`'s own method table for `Selector`, and if absent, answer its
superclass as the next node. An ancestor that was renamed after it was found is followed to
its new name; one that was removed ends the walk, as one that is not registered does.
""".
-spec method_step(atom(), selector()) -> beamtalk_hierarchy:step_result(compiled_method()).
method_step(ClassName, Selector) ->
    Step = fun(Name) ->
        case beamtalk_object_class_read:compiled_method_safe(Name, instance, Selector) of
            nil ->
                case available_superclass(Name) of
                    none -> not_found;
                    Super -> {next, Super}
                end;
            Method ->
                {found, Method}
        end
    end,
    case beamtalk_object_class_read:read_or_moved(ClassName, Step) of
        {ok, Result} -> Result;
        {moved, Now} -> {next, Now};
        gone -> not_found
    end.

-doc """
`ClassName`'s immediate superclass, or `none` if there is no superclass or it is
not registered. A superclass that is down is unavailable, not absent (BT-6490):
it raises.
""".
-spec available_superclass(atom()) -> atom() | none.
available_superclass(ClassName) ->
    case beamtalk_object_class_read:superclass_safe(ClassName) of
        none ->
            none;
        SuperName ->
            case beamtalk_class_registry:ensure_available(SuperName) of
                undefined -> none;
                _Available -> SuperName
            end
    end.
