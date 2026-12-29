%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_dispatch).

%%% **DDD Context:** Object System Context

-moduledoc """
Method dispatch domain service (DDD).

This module provides the unified dispatch service for Beamtalk method calls,
implementing runtime hierarchy walking and method resolution. It replaces
scattered dispatch logic with a single domain service.

## Responsibilities

- Method lookup via hierarchy walking (starts at given class, walks upward)
- Super send dispatch (starts at immediate superclass)
- Method invocation (handles compiled and dynamic classes)
- Method combinations (before/after/primary ordering)
- Structured error generation (`#beamtalk_error{}`)

## Design Principles (ADR 0006)

1. **Runtime lookup is source of truth**: All dispatch paths must use this service
2. **Hierarchy walking**: Check current class → superclass → recurse
3. **Super semantics**: Skip current class, start at immediate superclass
4. **Method combinations**: Collect before/after from full chain, primary from defining class
5. **Structured errors**: Always return `#beamtalk_error{}` (a miss) or a wrapped exception map (a raise), never bare tuples

## Integration with Other Modules (DDD Separation)

- **beamtalk_object_class**: Class registry, method storage, metadata (data layer)
- **beamtalk_dispatch**: Method lookup, hierarchy walking, invocation (domain service)
- **beamtalk_actor**: Actor lifecycle, spawn, supervision (actor domain)

## API

### lookup/5
Core dispatch entry point. Walks hierarchy from CurrentClass upward.
```erlang
lookup(Selector, Args, Self, State, CurrentClass)
    -> {reply, Result, NewState} | {error, #beamtalk_error{} | map()}
```

### super/5
Super send dispatch. Starts at immediate superclass (no double-walk).
```erlang
super(Selector, Args, Self, State, CurrentClass)
    -> {reply, Result, NewState} | {error, #beamtalk_error{} | map()}
```

### super_reply/5
`super/5` that re-raises an `{error, E}` answer instead of returning it.
Called by a method-root actor `super` send and by a block's `super` send
(`beamtalk_actor_state:super_send/5`).
```erlang
super_reply(Selector, Args, Self, State, CurrentClass)
    -> {reply, Result, NewState}
```

### Error results

`{error, E}` means one of two things, and its shape says which (BT-4593):

- `E` is a `#beamtalk_error{}` record: the walk itself failed — the selector
  was not found anywhere in the chain (`does_not_understand`) or a class in
  it is not registered (`class_not_found`).
- `E` is a wrapped exception map: the method was found and invoked, and it
  raised. This holds even when the raised error is itself a
  `does_not_understand` from inside the method body, so a consumer must apply
  its "not found" check (`beamtalk_error:is_does_not_understand/1`) to records
  only, and re-raise a map with `beamtalk_exception_handler:reraise/1`.

A `^` non-local return or a `Program exit:` throw from an invoked method is
never an `{error, _}` result: it propagates unchanged.

## References

- ADR 0006: Unified Method Dispatch with Hierarchy Walking
- docs/internal/design-self-as-object.md: Method resolution design
- runtime/src/beamtalk_object_class.erl: Class registry implementation
""".

-export([
    lookup/5,
    value_not_understood/3,
    super/5,
    super_reply/5,
    super_value/4,
    inherited_value/4,
    inherits_method/2,
    inherited_target/2,
    invoke_resolved/6,
    invoke_stateless/5,
    responds_to/2,
    overrides_object/2,
    method_owner/2
]).

-include("beamtalk.hrl").
-include("beamtalk_class_derived_cache.hrl").

-include_lib("kernel/include/logger.hrl").

-define(DNU_SELECTOR, 'doesNotUnderstand:args:').

%%% ============================================================================
%%% Types
%%% ============================================================================

-type selector() :: atom().
-type args() :: [term()].
% #beamtalk_object{} or value
-type bt_self() :: term().
-type state() :: map().
-type class_name() :: atom().
%% `{error, _}` carries a `#beamtalk_error{}` record for a walk miss, or the
%% wrapped exception map for a raise from an invoked method (BT-4593; see the
%% module doc's "Error results").
-type dispatch_result() ::
    {reply, term(), state()} | {error, #beamtalk_error{} | map()}.

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc """
Core dispatch entry point - walks hierarchy from CurrentClass upward.

This is the primary method lookup function. It:
1. Checks CurrentClass's method table for Selector
2. If not found, recursively checks superclass chain
3. If nothing in the chain defines it, calls the class's
   `doesNotUnderstand:args:` override (own or inherited, BT-6727) when the
   receiver runs in the caller: a value or a supervisor handle. For an actor
   its generated `dispatch/4` and `super/5` do that, in the actor's process.
4. Otherwise returns a structured #beamtalk_error{}

## Example

```erlang
%% Call Counter increment (defined locally)
lookup(increment, [], Self, State, 'Counter')
    -> {reply, 1, NewState}

%% Call Counter class (inherited from Object)
lookup(class, [], Self, State, 'Counter')
    -> {reply, ClassObject, State}  % walks to Object, finds method; the class
                                    % object (BT-6604), not the atom 'Counter'

%% Call Counter unknownMethod (not found anywhere)
lookup(unknownMethod, [], Self, State, 'Counter')
    -> {error, #beamtalk_error{kind=does_not_understand, class='Counter', selector=unknownMethod}}
```
""".
-spec lookup(selector(), args(), bt_self(), state(), class_name()) -> dispatch_result().
lookup(Selector, Args, Self, State, CurrentClass) ->
    case resolve_owner(CurrentClass, Selector) of
        {no_method, _} = Miss ->
            %% Only "nothing defines it" goes to the override: an unregistered
            %% class or a hierarchy cycle keeps its own error. An actor instance
            %% runs its override from its own dispatch. Class and metaclass
            %% objects also pass the guard, but no override is found for them.
            case (not is_actor_instance(Self)) andalso dnu_override(CurrentClass) of
                Override when is_tuple(Override) ->
                    act_on_outcome(
                        Override, ?DNU_SELECTOR, [Selector, Args], Self, State, CurrentClass
                    );
                _ ->
                    act_on_outcome(Miss, Selector, Args, Self, State, CurrentClass)
            end;
        Outcome ->
            act_on_outcome(Outcome, Selector, Args, Self, State, CurrentClass)
    end.

-doc """
BT-6727: the end of a value's `dispatch/3` chain. No class defines `Selector`,
so `ProtoObject`'s generated default arm asks here: the receiver's
`doesNotUnderstand:args:` override (own or inherited) answers the send, else it
raises `does_not_understand`.

Only the root asks, so a send whose method exists pays nothing, and no
class's compiled code records whether an override exists. The override is
resolved per send through the derived cache, which every class write
invalidates, so adding or removing one by a reload takes effect on the next
send, for already compiled callers and subclasses too.

A `super` send never gets here (`super_value/4` walks to the owner and raises
on a miss), so an override that sends `super` of the unknown selector cannot
re-enter itself, as on the class side (BT-5270). An exception raised in the
override propagates as from any other method.
""".
-spec value_not_understood(selector(), args(), bt_self()) -> term().
value_not_understood(Selector, Args, Self) ->
    Class = beamtalk_primitive:class_of(Self),
    case dnu_override(Class) of
        {owner, _Owner, Module} ->
            Module:dispatch(?DNU_SELECTOR, [Selector, Args], Self);
        none ->
            beamtalk_error:raise(beamtalk_error:does_not_understand(Class, Selector));
        {runtime_fun, _} = Override ->
            case act_on_outcome(Override, ?DNU_SELECTOR, [Selector, Args], Self, #{}, Class) of
                {reply, Result, _State} -> Result;
                {error, Error} -> beamtalk_exception_handler:reraise(Error)
            end
    end.

%% The definer of `ClassName`'s `doesNotUnderstand:args:`, or `none` when that
%% is `ProtoObject`'s raising default (or the class is not registered).
-spec dnu_override(class_name()) ->
    {owner, class_name(), module()} | {runtime_fun, class_name()} | none.
dnu_override(ClassName) ->
    case resolve_owner(ClassName, ?DNU_SELECTOR) of
        {owner, 'ProtoObject', _Module} -> none;
        {owner, _, _} = Owner -> Owner;
        {runtime_fun, _} = Fun -> Fun;
        _ -> none
    end.

-doc """
Super send dispatch - starts at immediate superclass.

This function implements `super` semantics. It skips the current class
and starts the hierarchy walk at the immediate superclass. This is critical
for preventing infinite recursion when a subclass method calls super.

## Implementation Note

Unlike `lookup/5`, this function does NOT check the CurrentClass's method table.
It immediately looks up the superclass and delegates to `lookup_in_class_chain/5`.

## A message that an actor doesn't know

The default arm of an actor's generated `dispatch/4` calls this for a selector
that its class doesn't define. If no superclass defines it either, the nearest
`doesNotUnderstand:args:` that the class inherits gets the message (BT-7345). The
class's own one is left to the arm, which finds it in its module. Only a miss asks,
and the class rows answer, so a reload of a superclass counts from the next
message on. A `super` send written in a method goes through `super_reply/5`,
which asks for no override.

## Example

```erlang
%% In LoggingCounter increment implementation:
%% super increment        <- calls this function
super(increment, [], Self, State, 'LoggingCounter')
    -> looks up Counter (superclass)
    -> delegates to Counter's increment implementation
    -> returns {reply, NewValue, NewState}
```
""".
-spec super(selector(), args(), bt_self(), state(), class_name()) -> dispatch_result().
super(Selector, Args, Self, State, CurrentClass) ->
    case super_send(Selector, Args, Self, State, CurrentClass) of
        {error, #beamtalk_error{kind = does_not_understand}} = Miss ->
            case is_actor_instance(Self) andalso dnu_override(CurrentClass) of
                Override when is_tuple(Override), element(2, Override) =/= CurrentClass ->
                    act_on_outcome(
                        Override, ?DNU_SELECTOR, [Selector, Args], Self, State, CurrentClass
                    );
                _ ->
                    Miss
            end;
        Outcome ->
            Outcome
    end.

%% The walk from the superclass alone. A bare `#beamtalk_error{}` is a miss: what
%% a method raises comes wrapped (`raised/4`).
-spec super_send(selector(), args(), bt_self(), state(), class_name()) -> dispatch_result().
super_send(Selector, Args, Self, State, CurrentClass) ->
    case super_target(CurrentClass, Selector) of
        {_Convention, Owner, Module} ->
            invoke_resolved(Owner, Module, Selector, Args, Self, State);
        walk ->
            super_walk(Selector, Args, Self, State, CurrentClass)
    end.

-doc """
BT-6570: the memoised owner a `super` send of `Selector` from `CurrentClass`
reaches, or `walk` when the send must take the full path (`super_walk/5`).

`{value, Owner, Module}` when the owner's method takes no actor `State` and
`Module` exports the state-less `dispatch/3` (`owner_convention/2`, the rule
`inherited_target/2` uses), so a value-context send (`super_value/4`) may call
`Module:dispatch/3` directly; `{owner, Owner, Module}` for every other owner.

Memoised in the derived cache under `{super_owner, CurrentClass, Selector}`. A
hit is the owner `super_walk/5` would reach, without its per-send class lookup,
superclass read and second cache fetch: the compute reads the same facts (the
class has a row, its superclass row, and
`resolve_owner/2` from that superclass), every one of which the cache's
invalidation covers (a metadata write: method change, reload, redefinition,
rename, removal). Only an owner is
cached, like `defining_method`; every other outcome walks, so a missing class,
a missing superclass and every error keep their exact path. A hit
re-checks the owner module's `dispatch/4` export, as `resolve_owner/2` does,
for an out-of-band purge.
""".
-spec super_target(class_name(), selector()) ->
    {value | owner, class_name(), module()} | walk.
super_target(CurrentClass, Selector) ->
    %% As `inherited_target/2`: `fetch/2` keeps a hit to the cache read; the
    %% export is checked inline and a stale verdict repaired through `fetch/3`.
    case super_verdict(CurrentClass, Selector) of
        {_, _, Module} = Verdict ->
            case erlang:function_exported(Module, dispatch, 4) of
                true ->
                    Verdict;
                false ->
                    beamtalk_class_derived_cache:fetch(
                        {super_owner, CurrentClass, Selector},
                        fun() -> compute_super_target(CurrentClass, Selector) end,
                        fun
                            ({_, _, M}) -> erlang:function_exported(M, dispatch, 4);
                            (_) -> true
                        end
                    )
            end;
        walk ->
            walk
    end.

%% The cached verdict alone, with no export check: `super_value/4` takes a
%% `value` verdict as it stands, because its remote `Module:dispatch/3` call
%% loads a purged module exactly as `inherited_target/2`'s `value` verdict
%% does. Every other use goes through `super_target/2`.
-spec super_verdict(class_name(), selector()) ->
    {value | owner, class_name(), module()} | walk.
super_verdict(CurrentClass, Selector) ->
    %% The warm-tier read inline (as `beamtalk_class_instantiation:declared_fast/2`):
    %% a hit allocates no compute closure and makes no call.
    ?DERIVED_CACHE_WARM(
        {super_owner, CurrentClass, Selector},
        Verdict,
        Verdict,
        fetch_super_verdict(CurrentClass, Selector)
    ).

-spec fetch_super_verdict(class_name(), selector()) ->
    {value | owner, class_name(), module()} | walk.
fetch_super_verdict(CurrentClass, Selector) ->
    beamtalk_class_derived_cache:fetch(
        {super_owner, CurrentClass, Selector},
        fun() -> compute_super_target(CurrentClass, Selector) end
    ).

-spec compute_super_target(class_name(), selector()) ->
    {cache, {value | owner, class_name(), module()}} | {nocache, walk}.
compute_super_target(CurrentClass, Selector) ->
    case beamtalk_class_registry:class_exists(CurrentClass) of
        false ->
            {nocache, walk};
        true ->
            case beamtalk_class_metadata:lookup_superclass(CurrentClass) of
                {ok, Super} when is_atom(Super), Super =/= none, Super =/= nil ->
                    case resolve_owner(Super, Selector) of
                        {owner, Owner, Module} ->
                            case direct_value_owner(Owner, Module, Selector) of
                                true -> {cache, {value, Owner, Module}};
                                false -> {cache, {owner, Owner, Module}}
                            end;
                        _ ->
                            {nocache, walk}
                    end;
                _ ->
                    {nocache, walk}
            end
    end.

%% Whether a value-context `super` send may call `Owner`'s `dispatch/3` in
%% place of its `dispatch/4`: the owner's method takes no actor `State`
%% (`owner_convention/2`, the rule `inherited_target/2` uses) and its
%% `dispatch/4` is the plain adapter over `dispatch/3`. `Object`'s is not: it
%% has state-aware reflection arms (`class`, `printString`, `fieldNames`, ...,
%% the codegen's `generate_object_dispatch_4`), which a `super` send to an
%% `Object` method keeps reaching through `invoke_resolved/6`.
-spec direct_value_owner(class_name(), module(), selector()) -> boolean().
direct_value_owner('Object', _Module, _Selector) ->
    false;
direct_value_owner(_Owner, Module, Selector) ->
    owner_convention(Module, Selector) =:= value.

-spec super_walk(selector(), args(), bt_self(), state(), class_name()) -> dispatch_result().
super_walk(Selector, Args, Self, State, CurrentClass) ->
    %% Look up the current class to get its superclass
    case beamtalk_class_registry:class_exists(CurrentClass) of
        false ->
            %% Class not found - return error
            {error, beamtalk_error:new(class_not_found, CurrentClass, Selector)};
        true ->
            case beamtalk_object_class_read:superclass_safe(CurrentClass) of
                none ->
                    %% No superclass - method not found
                    Error = beamtalk_error:new(
                        does_not_understand,
                        CurrentClass,
                        Selector,
                        <<"Method not found in superclass chain">>
                    ),
                    {error, Error};
                SuperclassName ->
                    %% Start lookup at superclass (skip current class)
                    lookup_in_class_chain(Selector, Args, Self, State, SuperclassName)
            end
    end.

-doc """
BT-4280 / BT-4260: the memoised verdict for an inherited send.

A compiled class's default dispatch arm asks this first, with its own class
name. The verdict names the owner method's calling convention, and each arm
takes only its own:

- `{compiled, Owner, Module}`: the send of `Selector` to an instance of
  `ClassName` reaches a compiled method of an actor class whose methods are
  cell-mode methods (ADR 0156: it stores the `State` it is given to the cell on
  entry and answers the cell). An actor class's `dispatch/4` default arm then calls
  `invoke_resolved/6` directly instead of `super/5` under
  `beamtalk_actor_state:call_foreign/3`.
- `{value, Owner, Module}` (BT-4260): it reaches a compiled method of a class
  whose methods take no actor `State` (`Object`, a Value or built-in class),
  through that module's `dispatch/3`. A value-type `dispatch/3` default arm
  (String, Binary, a `Value subclass:`, ...) then calls `Module:dispatch/3`
  directly instead of delegating one superclass `dispatch/3` at a time, each
  one superclass at a time. An actor arm treats it as `slow`, except for
  the three `Actor` methods `state_free_actor_intrinsic/3` names (BT-4995),
  which are answered `compiled` instead.
- `slow` for everything else; the arm then takes today's path byte for byte:
  an owner that does not define `Selector` among its own compiled methods (a
  runtime-patched standalone method, a catch-all `doesNotUnderstand:args:`
  class), and does-not-understand.

The owner is `resolve_owner/2` from the superclass, which probes each class
with `has_method_local/1` (own selectors and the reflection arms of its compiled
dispatch function), so it stops exactly where the
superclass-by-superclass walk would stop. A direct call to that owner's
compiled dispatch function therefore answers what the walk would have.

Memoised in the derived cache under `{inherited_target, Class, Selector}`, so
it is invalidated by every source that invalidates `resolve_owner/2`: a
method write or removal, a reload and a class removal. An out-of-band purge is caught by the export check on a `compiled`
hit (`invoke_resolved/6` would otherwise answer a wrapped `undef`). A `value`
hit needs none: the arm's remote `Module:dispatch/3` call loads a purged
module exactly as the superclass chain's own static call to it would. An
unregistered class is answered `slow` and not cached.
""".
-spec inherited_target(class_name(), selector()) ->
    {compiled | value, class_name(), module()} | slow.
inherited_target(ClassName, Selector) ->
    Key = {inherited_target, ClassName, Selector},
    Compute = fun() -> compute_inherited_target(ClassName, Selector) end,
    %% `fetch/2` keeps the hit to the cache lookup alone; only a `compiled`
    %% verdict is re-checked, inline, and a stale one is repaired through
    %% `fetch/3`, which recomputes and overwrites it.
    case beamtalk_class_derived_cache:fetch(Key, Compute) of
        {compiled, _, Module} = Verdict ->
            case erlang:function_exported(Module, dispatch, 4) of
                true ->
                    Verdict;
                false ->
                    beamtalk_class_derived_cache:fetch(Key, Compute, fun
                        ({compiled, _, M}) -> erlang:function_exported(M, dispatch, 4);
                        (_) -> true
                    end)
            end;
        Verdict ->
            Verdict
    end.

-spec compute_inherited_target(class_name(), selector()) ->
    {cache | nocache, {compiled | value, class_name(), module()} | slow}.
compute_inherited_target(ClassName, Selector) ->
    case beamtalk_class_metadata:lookup_superclass(ClassName) of
        not_found ->
            {nocache, slow};
        {ok, Super} when is_atom(Super), Super =/= none, Super =/= nil ->
            Verdict =
                case resolve_owner(Super, Selector) of
                    {owner, Owner, Module} ->
                        case owner_convention(Module, Selector) of
                            none -> slow;
                            Convention -> verdict_for(Convention, Owner, Module, Selector)
                        end;
                    _ ->
                        slow
                end,
            {cache, Verdict};
        {ok, _} ->
            {cache, slow}
    end.

%% The cached verdict for an owner of `Selector`.
%% BT-4995: the three state-free `Actor` intrinsics are answered `compiled`
%% rather than `value`.
-spec verdict_for(compiled | value, class_name(), module(), selector()) ->
    {compiled | value, class_name(), module()}.
verdict_for(value, Owner, Module, Selector) ->
    case state_free_actor_intrinsic(Owner, Module, Selector) of
        true -> {compiled, Owner, Module};
        false -> {value, Owner, Module}
    end;
verdict_for(compiled, Owner, Module, _Selector) ->
    {compiled, Owner, Module}.

%% BT-4995: the Actor methods an actor start runs through its dispatch/4
%% default arm that provably run no user code and read or write no actor
%% `State`, so they satisfy the `compiled` verdict's contract vacuously (they
%% leave the cell as they found it) and the
%% arm may call `invoke_resolved/6` instead of `super/5` under
%% `beamtalk_actor_state:call_foreign/3`:
%%
%%   - `continueWith:` and `stopWith:` are sealed `@intrinsic`s of `Actor`
%%     (`actorContinueWith`, `actorStopWith`). `beamtalk_actor:dispatch/3`
%%     maps each to `sync_send/3` to `self()`, which validates its arguments
%%     and records a pending request in the process dictionary. The reason of
%%     `stopWith:` is stored, never called.
%%   - the default `terminate:` is `Actor`'s compiled body `nil`. A stdlib
%%     class's source is not available to a live patch (`Actor >> terminate:`
%%     is refused), and an override on a class below `Actor` is
%%     seen by `compute_inherited_target/2` before this point.
%%
%% The three are named here, not derived: `actorOnExit` stores a block,
%% `actorMonitor`, `delegate` and the rest of `Actor`'s intrinsics are left on
%% the `value` route. `beamtalk_dispatch_tests` pins that each name below is an
%% `Actor` intrinsic or compiled `nil` method in `actor.bt`.
-spec state_free_actor_intrinsic(class_name(), module(), selector()) -> boolean().
state_free_actor_intrinsic('Actor', 'bt@stdlib@actor', 'continueWith:') -> true;
state_free_actor_intrinsic('Actor', 'bt@stdlib@actor', 'stopWith:') -> true;
state_free_actor_intrinsic('Actor', 'bt@stdlib@actor', 'terminate:') -> true;
state_free_actor_intrinsic(_Owner, _Module, _Selector) -> false.

%% How a direct call reaches the owner's compiled method for `Selector`, read
%% from the owner module alone: `compiled` when its meta carries
%% `threads_actor_state` (codegen flag, set from the same Rust predicate as the
%% static `CompiledSelfSend` rule), else `value` when it exports the
%% state-less `dispatch/3`; `none` unless the meta lists `Selector` among the
%% class's own compiled methods.
-spec owner_convention(module(), selector()) -> compiled | value | none.
owner_convention(Module, Selector) ->
    case beamtalk_class_metadata:read_meta(Module) of
        {ok, #{method_info := MethodInfo} = Meta} when is_map(MethodInfo) ->
            case is_map_key(Selector, MethodInfo) of
                false ->
                    none;
                true ->
                    case Meta of
                        #{threads_actor_state := true} ->
                            compiled;
                        _ ->
                            case erlang:function_exported(Module, dispatch, 3) of
                                true -> value;
                                false -> none
                            end
                    end
            end;
        _ ->
            none
    end.

-doc """
Value-context `super` send.

Resolves the owner exactly like `super/5`, but for value/primitive
types whose methods lower to state-less funs
(`fun(Args, Self) -> Result`). Such a fun has no `State` binding, so the
generated code cannot thread one. This wrapper supplies an empty state to the
shared hierarchy walk (state is meaningless for immutable value types) and
unwraps the `{reply, Value, _State}` result to a plain value, re-raising any
structured error.

BT-6570: when the memoised verdict (`super_verdict/2`) is `value` and the
receiver is not one `invoke_resolved/6` routes (`is_routed_receiver/1`), the
owner's `dispatch/3` is called directly (`value_owner_call/5`), which answers
and raises what the walk would.
""".
-spec super_value(selector(), args(), bt_self(), class_name()) -> term().
super_value(Selector, Args, Self, CurrentClass) ->
    case super_verdict(CurrentClass, Selector) of
        {value, Owner, Module} ->
            case is_routed_receiver(Self) of
                false -> value_owner_call(Owner, Module, Selector, Args, Self);
                true -> super_value_walk(Selector, Args, Self, CurrentClass)
            end;
        _ ->
            super_value_walk(Selector, Args, Self, CurrentClass)
    end.

-doc """
The send of `Selector`, which `ClassName` does not define, to a value of it or of a class below
it. The compiled default arm of `ClassName` calls this when its superclass is not in the module it
was compiled against (`beamtalk_superclass_module`, BT-7099), and otherwise that module. Both
answer the same, a miss included.
""".
-spec inherited_value(selector(), args(), bt_self(), class_name()) -> term().
inherited_value(Selector, Args, Self, ClassName) ->
    case inherited_target(ClassName, Selector) of
        {value, _Owner, Module} ->
            Module:dispatch(Selector, Args, Self);
        _ ->
            case beamtalk_class_metadata:lookup_superclass(ClassName) of
                {ok, Super} ->
                    inherited_value_walk(Selector, Args, Self, Super);
                not_found ->
                    %% The class went while one of its methods runs.
                    beamtalk_exception_handler:reraise(
                        beamtalk_error:new(class_not_found, ClassName, Selector)
                    )
            end
    end.

-spec inherited_value_walk(selector(), args(), bt_self(), class_name()) -> term().
inherited_value_walk(Selector, Args, Self, Super) ->
    case resolve_owner(Super, Selector) of
        {no_method, _Root} ->
            value_not_understood(Selector, Args, Self);
        Outcome ->
            case act_on_outcome(Outcome, Selector, Args, Self, #{}, Super) of
                {reply, Result, _State} -> Result;
                {error, Error} -> beamtalk_exception_handler:reraise(Error)
            end
    end.

-doc """
Whether a superclass of `ClassName` has an instance method `Selector`: the compiled
`has_method/1`, under the same condition as `inherited_value/4`.
""".
-spec inherits_method(selector(), class_name()) -> boolean().
inherits_method(Selector, ClassName) ->
    case beamtalk_class_metadata:lookup_superclass(ClassName) of
        {ok, Super} when Super =/= none -> responds_to(Selector, Super);
        _ -> false
    end.

-spec super_value_walk(selector(), args(), bt_self(), class_name()) -> term().
super_value_walk(Selector, Args, Self, CurrentClass) ->
    {reply, Result, _State} = super_reply(Selector, Args, Self, #{}, CurrentClass),
    Result.

%% BT-6570: a value-context `super` send whose owner takes no actor `State`
%% calls the owner's `dispatch/3` directly. It answers and raises exactly what
%% `super_reply/5` would through `invoke_resolved/6` and the owner's
%% `dispatch/4`: the owner is not `Object` (`direct_value_owner/3`, so its
%% `dispatch/4` is the plain adapter) and `super_value/4` sends a receiver
%% `invoke_resolved/6` routes (`is_routed_receiver/1`; a `Supervisor subclass:`
%% compiles in value context) the old way, so none of that routing is
%% skipped; an `error` is wrapped as `dispatch/4` wraps it
%% (with no breadcrumb), and any other exception as `raised/4` treats it (an
%% NLR or script exit passes through, anything else is wrapped with the
%% dispatch breadcrumb), then raised as an error, as `super_reply/5` does.
-spec value_owner_call(class_name(), module(), selector(), args(), bt_self()) -> term().
value_owner_call(Owner, Module, Selector, Args, Self) ->
    try
        Module:dispatch(Selector, Args, Self)
    catch
        error:Reason:Stack ->
            erlang:error(beamtalk_exception_handler:ensure_wrapped(error, Reason, Stack, #{}));
        Type:Reason:Stack ->
            {error, Error} =
                raised(Type, Reason, Stack, dispatch_context(Selector, Self, #{}, Owner)),
            beamtalk_exception_handler:reraise(Error)
    end.

-doc """
A method-root actor `super` send (BT-4592): the walk of `super/5`. Answers the
`{reply, Result, NewState}` triple the generated code unpacks, and re-raises
an `{error, E}` answer instead of handing the caller a 2-tuple.

`E` is a `#beamtalk_error{}` for a walk miss or the wrapped exception map for
a raise from an invoked method (BT-4593; see the module doc's "Error
results"); `beamtalk_exception_handler:reraise/1` raises both shapes.
""".
-spec super_reply(selector(), args(), bt_self(), state(), class_name()) ->
    {reply, term(), state()}.
super_reply(Selector, Args, Self, State, CurrentClass) ->
    case super_send(Selector, Args, Self, State, CurrentClass) of
        {reply, _Result, _NewState} = Reply -> Reply;
        {error, Error} -> beamtalk_exception_handler:reraise(Error)
    end.

-doc """
Check if a class or any of its ancestors responds to a selector.

Walks the class hierarchy from ClassName upward, checking each class's
local method table via has_method/2. Returns true if any class in the
chain has the method.

ADR 0032 Phase 3: Delegates to beamtalk_behaviour_intrinsics:classCanUnderstandFromName/2,
the single canonical hierarchy-walk implementation, removing the duplicate
responds_to_chain walk that previously lived here.

Used by Object's `respondsTo:` implementation to check the full hierarchy.
""".
-spec responds_to(selector(), class_name()) -> boolean().
responds_to(Selector, ClassName) ->
    beamtalk_behaviour_intrinsics:classCanUnderstandFromName(ClassName, Selector).

-doc """
Whether some class from `ClassName` up to, but not including, `Object` has its
own method for `Selector`: one written on the class (in source, patched with
`>>`, or given to `ClassBuilder`), so it wins over the `Object` protocol.

Read from the published method records, not from `has_method_local/1`, which
also accepts the reflection arms a compiled class's dispatch function generates
(`class`, `fieldNames`, ...). Those are not overrides.
""".
-spec overrides_object(class_name(), selector()) -> boolean().
overrides_object(ClassName, Selector) ->
    Step = fun
        (Root, _Depth) when Root =:= 'Object'; Root =:= 'ProtoObject' ->
            {found, false};
        (Name, _Depth) ->
            case beamtalk_class_metadata:lookup_method_record(Name, instance, Selector) of
                {ok, _} ->
                    {found, true};
                not_found ->
                    case beamtalk_class_metadata:lookup_superclass(Name) of
                        {ok, Super} when Super =/= none, Super =/= nil -> {next, Super};
                        _ -> {found, false}
                    end
            end
    end,
    Ctx = #{start => ClassName, selector => Selector},
    case beamtalk_hierarchy:walk_or_warn(ClassName, Step, overrides_object, Ctx) of
        {found, Overrides} -> Overrides;
        _ -> false
    end.

-doc """
The class whose method answers a send of `Selector` to an instance of
`ClassName`, and its module (`undefined` for a method held as a runtime fun, a
module-less `ClassBuilder` class), or `none`. The same resolution, and the same
memo, as the send itself (`resolve_owner/2`), so a hot reload shows at once.
""".
-spec method_owner(class_name(), selector()) ->
    {ok, class_name(), module() | undefined} | none.
method_owner(ClassName, Selector) ->
    case resolve_owner(ClassName, Selector) of
        {owner, Owner, Module} -> {ok, Owner, Module};
        {runtime_fun, Owner} -> {ok, Owner, undefined};
        _ -> none
    end.

%%% ============================================================================
%%% Internal Functions
%%% ============================================================================

-doc """
Look up a method starting at `ClassName`: one walk of the chain
(`resolve_owner/2`, usually cached) names the defining owner or says why there
is none, and the answer is acted on without walking again (BT-6237): invoke
the compiled owner, run a module-less class's runtime fun, or build the
structured error.
""".
-spec lookup_in_class_chain(selector(), args(), bt_self(), state(), class_name()) ->
    dispatch_result().
lookup_in_class_chain(Selector, Args, Self, State, ClassName) ->
    act_on_outcome(
        resolve_owner(ClassName, Selector), Selector, Args, Self, State, ClassName
    ).

%% Act on what `resolve_owner(ClassName, Selector)` answered.
-spec act_on_outcome(owner_outcome(), selector(), args(), bt_self(), state(), class_name()) ->
    dispatch_result().
act_on_outcome(Outcome, Selector, Args, Self, State, ClassName) ->
    case Outcome of
        {owner, Owner, Module} ->
            invoke_resolved(Owner, Module, Selector, Args, Self, State);
        {runtime_fun, Owner} ->
            case invoke_runtime_fun(Owner, Selector, Args, Self, State) of
                {continue, none} ->
                    {error, no_method_error(Self, State, unknown, Selector)};
                {continue, SuperclassName} ->
                    %% The fun is not the value-type shape this send needs
                    %% (`runtime_value_fun/3`): the chain goes on past it.
                    lookup_in_class_chain(Selector, Args, Self, State, SuperclassName);
                Result ->
                    Result
            end;
        {no_method, Root} ->
            %% Reached the root without finding the method.
            _ =
                Root =/= unknown andalso
                    ?LOG_DEBUG("Method not found in hierarchy", #{
                        selector => Selector,
                        root => Root,
                        domain => [beamtalk, runtime]
                    }),
            {error, no_method_error(Self, State, Root, Selector)};
        {unregistered, Unregistered} ->
            {error, beamtalk_error:new(class_not_found, Unregistered, Selector)};
        cycle ->
            {error,
                beamtalk_error:new(
                    does_not_understand,
                    ClassName,
                    Selector,
                    <<"Hierarchy depth limit exceeded; possible cycle in class hierarchy">>
                )};
        not_found ->
            %% Unreachable: the probe always resolves to `{found, _}` or
            %% `{next, _}` for a registered class, so only a `none` start gets
            %% a bare `not_found`. Fail loudly rather than hide a broken
            %% contract behind a normal-looking does_not_understand.
            erlang:error({unreachable, not_found, ClassName, Selector})
    end.

%% The does_not_understand a chain with no definer raises. The class named is
%% the receiver's (derived from `Self` when `State` is empty, as for class
%% objects), else `Fallback`: the chain's root, or `unknown` when the chain ran
%% out past a class that holds the selector but cannot dispatch it.
-spec no_method_error(bt_self(), state(), class_name() | unknown, selector()) ->
    #beamtalk_error{}.
no_method_error(Self, State, Fallback, Selector) ->
    beamtalk_error:does_not_understand(class_name_from(Self, State, Fallback), Selector).

-doc """
What one walk of the instance-side chain found for a send of `Selector`
starting at `ClassName`:

- `{owner, Class, Module}`: `Class` defines it and `Module` dispatches it. The
  only outcome that is memoised.
- `{runtime_fun, Class}`: a module-less builder class holds it as a
  runtime fun (there is no module to cache).
- `{no_method, Root}`: nothing defines it; `Root` is the chain's last class
  (`unknown` when the chain ran out past a class that holds the selector but
  cannot dispatch it).
- `{unregistered, Class}`: `Class` is on the chain but has no process.
- `cycle`: the chain is deeper than `?MAX_HIERARCHY_DEPTH` (a warning is logged).
- `not_found`: the walk was started at `none`.
""".
-type owner_outcome() ::
    {owner, class_name(), module()}
    | {runtime_fun, class_name()}
    | {no_method, class_name() | unknown}
    | {unregistered, class_name()}
    | cycle
    | not_found.

-doc """
Resolve the class that defines `Selector` for a send starting at `ClassName`.

Memoised in the derived cache: class writes invalidate it; death without restart is flushed by the class monitor and
an out-of-band purge is caught by the export guard below. Only a dispatchable
owner is cached; every other outcome is the one walk's answer for this send.
""".
-spec resolve_owner(class_name(), selector()) -> owner_outcome().
resolve_owner(ClassName, Selector) ->
    beamtalk_class_derived_cache:fetch(
        {defining_method, ClassName, Selector},
        fun() -> compute_owner(ClassName, Selector) end,
        %% The module half can only go stale out-of-band (a purge without a
        %% reload, which writes no metadata): re-check the export on a hit
        %% and recompute past it when gone. Deliberately no `ensure_loaded`
        %% here — that could run `on_load` on the hot path.
        fun
            ({owner, _, Module}) -> erlang:function_exported(Module, dispatch, 4);
            (_) -> false
        end
    ).

-spec compute_owner(class_name(), selector()) ->
    {cache, {owner, class_name(), module()}} | {nocache, owner_outcome()}.
compute_owner(ClassName, Selector) ->
    StepFun = fun(CurrentClass, _Depth) -> compute_step(CurrentClass, Selector) end,
    Ctx = #{start => ClassName, selector => Selector},
    case beamtalk_hierarchy:walk_or_warn(ClassName, StepFun, walk_in_class_chain, Ctx) of
        {found, {owner, _, _} = Owner} -> {cache, Owner};
        {found, Outcome} -> {nocache, Outcome};
        {cycle, _CycleClass} -> {nocache, cycle};
        not_found -> {nocache, not_found}
    end.

-doc """
The per-node step of the one walk: run the shared probe (`probe_class/2`) and
the dispatchable-module test (`dispatchable_module/1`), and report the owner
or why there is none. A class that is renamed while its step runs is followed to its new
name, and one that is removed is unregistered.
""".
-spec compute_step(class_name(), selector()) ->
    beamtalk_hierarchy:step_result(owner_outcome()).
compute_step(ClassName, Selector) ->
    Step = fun(Name) -> probe_step(Name, Selector) end,
    case beamtalk_object_class_read:read_or_moved(ClassName, Step) of
        {ok, Result} -> Result;
        {moved, Now} -> {next, Now};
        gone -> {found, {unregistered, ClassName}}
    end.

-spec probe_step(class_name(), selector()) ->
    beamtalk_hierarchy:step_result(owner_outcome()).
probe_step(ClassName, Selector) ->
    case probe_class(ClassName, Selector) of
        unregistered ->
            {found, {unregistered, ClassName}};
        defines ->
            case dispatchable_module(ClassName) of
                {ok, Module} ->
                    {found, {owner, ClassName, Module}};
                continue ->
                    %% A module-less class holding the selector as a runtime
                    %% fun is the owner, but there is no module to cache.
                    case
                        runtime_value_fun(
                            ClassName,
                            Selector,
                            beamtalk_class_builder:selector_arity(Selector)
                        )
                    of
                        {ok, _} ->
                            {found, {runtime_fun, ClassName}};
                        none ->
                            case beamtalk_object_class_read:superclass_safe(ClassName) of
                                none -> {found, {no_method, unknown}};
                                SuperclassName -> {next, SuperclassName}
                            end
                    end
            end;
        {inherits, none} ->
            {found, {no_method, ClassName}};
        {inherits, SuperclassName} ->
            {next, SuperclassName}
    end.

-doc """
The one per-class probe of the instance-side chain, read by the one walk
(`compute_step/2`) so that a send, the inherited-target resolution and
`displayString` cannot disagree about where a selector is defined: is `ClassName`
registered (with a row), does this exact class define `Selector` (`has_method_local/2`:
compiled methods and the reflection arms of its dispatch function), and if not, who is its superclass. `superclass_safe/1` is only read
when the class does not define the selector, as before.
""".
-spec probe_class(class_name(), selector()) ->
    unregistered | defines | {inherits, class_name() | none}.
probe_class(ClassName, Selector) ->
    case beamtalk_class_registry:class_exists(ClassName) of
        false ->
            unregistered;
        true ->
            case beamtalk_object_class:has_method_local(ClassName, Selector) of
                true ->
                    defines;
                false ->
                    {inherits, beamtalk_object_class_read:superclass_safe(ClassName)}
            end
    end.

-doc """
The runtime fun for `Selector` on a module-less class, only when it has the
value-type shape `fun(Self, Arg1..ArgN)`. Dynamic classes also register funs in
the legacy `fun(Self, Args, State)` shape; those are not value-type methods and
must keep falling through to the superclass rather than crash with badarity.
Shared by the invoking walk and `compute_step/2` so both agree.
""".
-spec runtime_value_fun(class_name(), selector(), non_neg_integer()) -> {ok, fun()} | none.
runtime_value_fun(Class, Selector, ArgCount) ->
    case beamtalk_primitive:runtime_instance_method(Class, Selector) of
        {ok, Fun} = Found when is_function(Fun, ArgCount + 1) -> Found;
        _ -> none
    end.

-doc """
A class with no dispatchable module that `has_method_local/2` accepted may
hold the method as a runtime fun (module-less builder classes, ADR 0038 /
0084). Resolve it with the same rule the direct send uses
(`beamtalk_primitive:runtime_instance_method/2`) and invoke it with the
value-type convention `fun(Self, Arg1..ArgN)`. Otherwise advance the walk.
""".
-spec invoke_runtime_fun(class_name(), selector(), args(), bt_self(), state()) ->
    dispatch_result() | {continue, class_name() | none}.
invoke_runtime_fun(MethodOwner, Selector, Args, Self, State) ->
    case runtime_value_fun(MethodOwner, Selector, length(Args)) of
        {ok, Fun} ->
            try
                {reply, erlang:apply(Fun, [Self | Args]), State}
            catch
                %% A `^` NLR throw (ADR 0041) or script exit (ADR 0099 §3) is
                %% control flow, not an error: a direct send lets both
                %% propagate, so perform: must too.
                throw:{beamtalk_script_exit, _} = ScriptExit:ScriptStack ->
                    erlang:raise(throw, ScriptExit, ScriptStack);
                throw:Nlr:NlrStack when ?IS_NLR(Nlr) ->
                    erlang:raise(throw, Nlr, NlrStack);
                Type:Reason:Stack ->
                    raised(
                        Type,
                        Reason,
                        Stack,
                        dispatch_context(Selector, Self, State, MethodOwner)
                    )
            end;
        _ ->
            case
                beamtalk_object_class_read:read_or_moved(
                    MethodOwner, fun beamtalk_object_class_read:superclass_safe/1
                )
            of
                {ok, Superclass} -> {continue, Superclass};
                {moved, Now} -> {continue, Now};
                %% The walk from here answers that the class is gone.
                gone -> {continue, MethodOwner}
            end
    end.

-doc """
The dispatchable module for a class that `has_method_local/2` already
accepted, or `continue` when the walk must advance past it (module-less or
dispatch-less classes). Shared by the invoking walk and the resolving
compute so both agree on which classes are dispatchable.
""".
-spec dispatchable_module(class_name()) -> {ok, module()} | continue.
dispatchable_module(ClassName) ->
    %% Get the module name for this class
    case beamtalk_object_class:module_name_safe(ClassName) of
        undefined ->
            %% Dynamic class or no module — continue to superclass
            continue;
        ModuleName ->
            %% Ensure the module is loaded before checking exports.
            %% BEAM lazy-loads modules, and function_exported/3 only checks
            %% loaded modules.
            _ = beamtalk_primitive:ensure_class_module_loaded(ClassName, ModuleName),
            %% Verify the module exports dispatch/4 before calling it.
            %% This avoids catching error:undef broadly, which could mask
            %% bugs inside the dispatch function itself.
            case erlang:function_exported(ModuleName, dispatch, 4) of
                false ->
                    %% Module exists but lacks dispatch/4 — continue to superclass
                    continue;
                true ->
                    {ok, ModuleName}
            end
    end.

-doc """
Invoke a resolved owner: the `printString`/`displayString`/`inspect`
interception plus the compiled `dispatch/4` call, shared by the cached and
walked paths.
""".
-spec invoke_resolved(class_name(), module(), selector(), args(), bt_self(), state()) ->
    dispatch_result().
invoke_resolved(MethodOwner, ModuleName, Selector, Args, Self, State) ->
    %% Intercept printString/displayString/inspect for actor and
    %% supervisor instances and route them to beamtalk_object_ops —
    %% but only when the method resolved to a class the instance
    %% did NOT override it on. A user subclass override is found
    %% earlier in the walk (MethodOwner is that subclass) and must
    %% be honoured.
    %%
    %% ADR 0094: a default actor's or supervisor's
    %% printString/displayString must render the kind-headed
    %% `Actor(ClassName, pid)` / `Supervisor(ClassName, pid)` /
    %% `DynamicSupervisor(ClassName, pid)` label, which only
    %% beamtalk_object_ops produces — the compiled Object methods
    %% return a bare class name. Routing here unifies all three
    %% display selectors onto the runtime renderer.
    %%
    %% For actors, an unoverridden printString/displayString/inspect
    %% resolves with MethodOwner = 'Object': compute_step/2 probes
    %% each level with beamtalk_object_class:has_method_local/2,
    %% which for a compiled actor class answers via
    %% `has_method_local/1` — a strictly local own-methods
    %% check that never delegates to a superclass, unlike `has_method/1`
    %% itself. So the hierarchy walk keeps advancing one class at a time
    %% until it reaches Object itself (see compute_step/2's own doc
    %% for the O(depth²) this costs).
    %%
    %% Supervisors match on `'Supervisor'`/`'DynamicSupervisor'` as well as
    %% `'Object'`: those stdlib bases are plain "Value" classes (`Object
    %% subclass: Supervisor`). A module compiled before BT-4260 exports no
    %% `has_method_local/1`, so `has_method_local/2` falls back to its
    %% delegating `has_method/1` and the walk stops at the stdlib base;
    %% since BT-4260 every value type exports the strictly-local probe and
    %% the walk reaches `'Object'` (a user supervisor subclass's own
    %% `has_method_local/1`, ADR 0135, answers only its own selectors, so the walk passes it either way). Without this branch,
    %% `aSupervisor printString` would fall through to the compiled Object
    %% method's bare class name instead of matching the REPL's kind-headed
    %% label.
    %%
    %% This also avoids the displayString deadlock: the compiled
    %% Object displayString sends a message back to Self
    %% (displayString calls self printString), producing a second
    %% gen_server:call on the same actor process. beamtalk_object_ops
    %% derives the label directly from the tuple with no self-sends.
    %% (Supervisors dispatch in-process — not via gen_server:call —
    %% so they're not deadlock-prone the same way, but routing them
    %% through the same renderer keeps one label authority.)
    %%
    %% ADR 0095 Phase 3: `inspect` on a default actor is
    %% also routed here. Although it returns an `Inspector` cursor
    %% (not a self-rendered string), the compiled `Object>>inspect`
    %% is `Inspector on: self`, i.e. `on/1` — which, when it runs
    %% *inside* the actor's own `handle_call`, issues
    %% `sys:get_state(self())` and dead-locks (time-out →
    %% `#unavailable`). beamtalk_object_ops:dispatch(inspect, ...)
    %% instead seeds the cursor from the in-hand `State` via
    %% `on/2` — the self-inspection-safe path. A user `inspect`
    %% override is honoured as usual.
    %% `inspect` is deliberately *not* extended to supervisors here
    %% (unlike printString/displayString above): supervisors dispatch
    %% in-process, so `Object>>inspect`'s self-send isn't deadlock-prone
    %% for them, and only the printString/displayString divergence was
    %% reported — widening `inspect`'s behaviour is out of scope.
    IsDisplaySelector =
        Selector =:= 'printString' orelse Selector =:= 'displayString',
    IsUnoverriddenSupervisorMethod =
        is_supervisor_instance(Self) andalso IsDisplaySelector andalso
            (MethodOwner =:= 'Object' orelse MethodOwner =:= 'Supervisor' orelse
                MethodOwner =:= 'DynamicSupervisor'),
    IsUnoverriddenActorMethod =
        MethodOwner =:= 'Object' andalso is_actor_instance(Self) andalso
            (IsDisplaySelector orelse Selector =:= inspect),
    case displayString_via_print_override(Selector, IsUnoverriddenActorMethod, Self) of
        {owner, PrintOwner, PrintModule} ->
            %% BT-5762: an actor that overrides only `printString` gets that
            %% text from the inherited `displayString` too (the documented
            %% default, `displayString` = `printString`). Run the override
            %% in-process, with the in-hand `State`: no self `gen_server:call`,
            %% no new send, so the caller's own send timeout is the only bound.
            invoke_resolved(PrintOwner, PrintModule, 'printString', [], Self, State);
        none ->
            invoke_unrouted_or_routed(
                IsUnoverriddenActorMethod,
                IsUnoverriddenSupervisorMethod,
                MethodOwner,
                ModuleName,
                Selector,
                Args,
                Self,
                State
            )
    end.

-doc """
The body of a generated value-context `dispatch/4` (Value and supervisor
classes): call the class's state-less `dispatch/3` and answer
`{reply, Result, State}`, or `{error, Wrapped, State}` for an `error` the method
raised. The raised term is wrapped (with its stacktrace, unless it already
carries one) as an exception map, so the walk reads it as "the invoked method
raised", never as a lookup miss, even when it is a `does_not_understand` from
inside the method body (BT-4593).

Only `error` is caught. A `throw` (a `^` non-local return in flight, ADR 0041, or
a `Program exit:`, ADR 0099 section 3) and an `exit` pass through unchanged.

The `try` lives here, not in the generated module (BT-6765): these methods run
in the caller, so a frame of the class's module would stay on the stack of every
process that waits in one, and loading the class twice would kill it.

`Dispatch` is the external fun `Module:dispatch/3`, not the module name: calling
it saves the export lookup of a dynamic `Module:dispatch(...)` on every send, and
like a remote call it always runs the current version of the module.
""".
-spec invoke_stateless(
    selector(), args(), bt_self(), state(), fun((selector(), args(), bt_self()) -> term())
) ->
    {reply, term(), state()} | {error, map(), state()}.
invoke_stateless(Selector, Args, Self, State, Dispatch) ->
    try Dispatch(Selector, Args, Self) of
        Result -> {reply, Result, State}
    catch
        error:Reason:Stack ->
            {error, beamtalk_exception_handler:ensure_wrapped(error, Reason, Stack, #{}), State}
    end.

-doc """
BT-5762: when an inherited (`Object`-owned) `displayString` reaches a live actor
whose class overrides `printString`, answer the owner of that override.
Anything else is `none` and keeps the tuple-derived label path.
""".
-spec displayString_via_print_override(selector(), boolean(), bt_self()) ->
    {owner, class_name(), module()} | none.
displayString_via_print_override('displayString', true, #beamtalk_object{class = Class}) ->
    case resolve_owner(Class, 'printString') of
        {owner, Owner, Module} when Owner =/= 'Object' -> {owner, Owner, Module};
        _ -> none
    end;
displayString_via_print_override(_Selector, _IsUnoverriddenActor, _Self) ->
    none.

-spec invoke_unrouted_or_routed(
    boolean(), boolean(), class_name(), module(), selector(), args(), bt_self(), state()
) -> dispatch_result().
invoke_unrouted_or_routed(
    IsUnoverriddenActorMethod,
    IsUnoverriddenSupervisorMethod,
    MethodOwner,
    ModuleName,
    Selector,
    Args,
    Self,
    State
) ->
    case IsUnoverriddenActorMethod orelse IsUnoverriddenSupervisorMethod of
        true ->
            %% beamtalk_object_ops:dispatch is known-safe, but wrap it
            %% with the same normalization as the slow path so callers
            %% always receive a canonical {reply,_,_} | {error,_} tuple.
            try beamtalk_object_ops:dispatch(Selector, Args, Self, State) of
                {reply, _, _} = Reply -> Reply;
                {error, Error, _State} -> {error, beamtalk_exception_handler:ensure_wrapped(Error)}
            catch
                Type:Reason:Stack ->
                    ?LOG_DEBUG("Erlang error in beamtalk_object_ops:dispatch", #{
                        selector => Selector,
                        reason => beamtalk_error:format_reason(Type, Reason),
                        domain => [beamtalk, runtime]
                    }),
                    raised(
                        Type,
                        Reason,
                        Stack,
                        dispatch_context(Selector, Self, State, MethodOwner)
                    )
            end;
        false ->
            %% Normalize the return value: dispatch/4 returns either
            %% {reply, Result, NewState} or {error, Error, State} (3-tuple).
            %% We call it inside a try/catch to translate raw Erlang exceptions
            %% into structured beamtalk errors instead of letting them escape.
            try
                case ModuleName:dispatch(Selector, Args, Self, State) of
                    {reply, _, _} = Reply ->
                        Reply;
                    %% BT-4593: the walk already resolved Selector to this
                    %% owner, so an error the owner answers is a raise, never
                    %% a miss — wrap it so a `does_not_understand` record it
                    %% returns cannot read as the walk's own miss.
                    {error, Error, _State} ->
                        {error, beamtalk_exception_handler:ensure_wrapped(Error)};
                    Other ->
                        Other
                end
            catch
                Type:Reason:Stack ->
                    ?LOG_DEBUG("Erlang error in compiled dispatch", #{
                        module => ModuleName,
                        selector => Selector,
                        reason => beamtalk_error:format_reason(Type, Reason),
                        domain => [beamtalk, runtime]
                    }),
                    raised(
                        Type,
                        Reason,
                        Stack,
                        dispatch_context(Selector, Self, State, MethodOwner)
                    )
            end
    end.

%% Build the dispatch breadcrumb handed to the error-wrap boundary so
%% raw Erlang errors escaping a compiled method are classified *and* located.
%% Computed only on the error path; the receiver's actual class is preferred
%% over the method owner so the breadcrumb names what the user sent to.
-spec dispatch_context(selector(), bt_self(), state(), class_name()) -> map().
dispatch_context(Selector, Self, State, MethodOwner) ->
    #{selector => Selector, class => class_name_from(Self, State, MethodOwner)}.

-doc """
The `dispatch_result()` for an exception an invoked method raised: always
the wrapped exception map (never unwrapped back to a `#beamtalk_error{}`),
so a consumer can tell it from the walk's own miss (BT-4593) — a
`does_not_understand` raised inside the method body must surface as itself,
not read as "the selector was not found". Wrapping here (not at the
consumer) also keeps `raw_stacktrace`, the selector/class breadcrumb and an
exception subclass's own fields.

A connected `Program exit: N` (ADR 0099 §3) and a `^` non-local return in
flight (ADR 0041) are control flow aimed at a frame further up this same
call stack, not errors: they are re-raised unchanged.
""".
-spec raised(error | exit | throw, term(), list(), map()) -> {error, map()}.
raised(throw, {beamtalk_script_exit, _} = ScriptExit, Stack, _Context) ->
    erlang:raise(throw, ScriptExit, Stack);
raised(throw, Nlr, Stack, _Context) when ?IS_NLR(Nlr) ->
    erlang:raise(throw, Nlr, Stack);
raised(Type, Reason, Stack, Context) ->
    {error, beamtalk_exception_handler:ensure_wrapped(Type, Reason, Stack, Context)}.

-doc """
Extract class name from Self or State, with a default fallback.

Delegates to beamtalk_object_ops:class_name/3 to avoid duplication.
""".
-spec class_name_from(bt_self(), state(), atom()) -> atom().
class_name_from(Self, State, Default) ->
    beamtalk_object_ops:class_name(Self, State, Default).

-doc """
Return true if Self is an actor instance (a #beamtalk_object{} with a pid).

Used to detect the deadlock-prone case where displayString/printString are sent
to an actor while inside the actor's gen_server callback. In that case the
compiled bt@stdlib@object:displayString/1 would call
beamtalk_message_dispatch:send(Self, 'printString', []), causing a second
gen_server:call on the same process → deadlock. beamtalk_object_ops handles
these methods safely without any self-sends.
""".
-spec is_actor_instance(term()) -> boolean().
is_actor_instance(#beamtalk_object{pid = Pid}) when is_pid(Pid) -> true;
is_actor_instance(_) -> false.

-doc """
Return true if Self is a live supervisor reference.

Used alongside `is_actor_instance/1` to route a default (unoverridden)
`printString`/`displayString` to `beamtalk_object_ops`, which renders the
ADR 0094 kind-headed `Supervisor(ClassName, pid)` / `DynamicSupervisor(...)`
label — matching the REPL's canonical rendering — instead of the compiled
`Object>>printString`'s bare class name.
""".
-spec is_supervisor_instance(term()) -> boolean().
is_supervisor_instance({beamtalk_supervisor, _ClassName, _Module, _Pid}) -> true;
is_supervisor_instance(_) -> false.

%% BT-6570: the receivers `invoke_resolved/6` routes by receiver (to
%% `beamtalk_object_ops`): the one test `super_value/4`'s fast path asks, so
%% the fast path never skips a receiver `invoke_resolved/6` would route.
-spec is_routed_receiver(term()) -> boolean().
is_routed_receiver(Self) ->
    is_supervisor_instance(Self) orelse is_actor_instance(Self).
