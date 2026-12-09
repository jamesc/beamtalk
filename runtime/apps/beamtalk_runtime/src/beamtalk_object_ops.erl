%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_object_ops).

%%% **DDD Context:** Object System Context

-moduledoc """
Object base class implementation (ADR 0006 Phase 1b).

This module provides the shared reflection, display, and utility methods
inherited by all Beamtalk objects. It is registered as Object's runtime
module during bootstrap, so these methods are found via hierarchy walking
rather than being duplicated in every class's generated code.

## Reflection Methods

| Selector          | Args          | Description                           |
|-------------------|---------------|---------------------------------------|
| `class`           | []            | Returns the object's class name       |
| `respondsTo:`     | [Selector]    | Checks if object understands message  |
| `fieldNames`      | []            | Returns list of field names           |
| `fieldAt:`        | [Name]        | Returns field value                   |
| `fieldAt:put:`    | [Name, Value] | Sets field value                      |
| `hasField:`       | [Name]        | Presence test, never raises (ADR 0124 §1/B4) |
| `clearField:`     | [Name]        | Returns a `late` field to unassigned (ADR 0124 §1/B4) |

## Display Methods

| Selector      | Args | Description                                       |
|---------------|------|---------------------------------------------------|
| `printString`   | []   | Class objects: bare class name; instances: `ClassName(field: value, ...)`; actors: `Actor(Counter, 0.123.0)` |
| `displayString` | []   | Delegates to `printString`                        |
| `inspect`       | []   | Returns an `Inspector` cursor on the receiver (ADR 0095) |

## Utility Methods

| Selector   | Args | Description                        |
|------------|------|------------------------------------|
| `yourself` | []   | Returns the receiver (Self)        |
| `hash`     | []   | Returns a hash value               |
| `isNil`    | []   | Returns false (non-nil objects)    |
| `notNil`   | []   | Returns true (non-nil objects)     |

## Integration

This module is invoked by `beamtalk_dispatch` when walking the hierarchy.
The dispatch service calls `beamtalk_object_ops:dispatch(Selector, Args, Self, State)`
where State is the actor's actual state map (containing `$beamtalk_class`, fields, etc.).

## References

- ADR 0006: Unified Method Dispatch with Hierarchy Walking
""".

-export([dispatch/4, try_dispatch/3, has_method/1, class_name/3]).

-include("beamtalk.hrl").

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc """
Try dispatching a base Object protocol message where the receiver is its
own state (value types, proxies, tagged maps).

Returns `{ok, Result}` if the selector is an Object protocol method
(raising the structured error if the method fails), or `false` if the
selector is not part of the base protocol so the caller can continue its
own dispatch chain.
""".
-spec try_dispatch(atom(), list(), term()) -> {ok, term()} | false.
try_dispatch(Selector, Args, Self) ->
    case has_method(Selector) of
        true ->
            case dispatch(Selector, Args, Self, Self) of
                {reply, Result, _State} -> {ok, Result};
                %% BT-4208: `perform:` reaching an invoked value-class method
                %% that raised answers an already-wrapped map, not a record.
                {error, Error, _State} -> beamtalk_exception_handler:reraise(Error)
            end;
        false ->
            false
    end.

-doc """
Dispatch a message to the Object base class.

This is called by `beamtalk_dispatch` when a method is found in Object
during hierarchy walking. State is the actor's actual state map.

When dispatched on class objects via chain fallthrough, State is
`#{}' (empty map). In that case, class identity is derived from Self
(`#beamtalk_object.class') instead of the State map.
""".
-spec dispatch(atom(), list(), term(), map()) ->
    {reply, term(), map()} | {error, term(), map()}.

%% --- Reflection methods ---

dispatch(class, [], Self, State) ->
    %% Returns class as first-class object (not just an atom).
    ClassName = class_name(Self, State),
    ClassObj = beamtalk_primitive:class_of_object_by_name(ClassName),
    {reply, ClassObj, State};
dispatch('respondsTo:', [Selector], Self, State) when is_atom(Selector) ->
    Result = responds_to_result(Selector, Self, State),
    {reply, Result, State};
dispatch('fieldNames', [], _Self, State) ->
    {reply, beamtalk_reflection:field_names(State), State};
dispatch('fieldAt:', [FieldName], _Self, State) ->
    {reply, beamtalk_reflection:read_field(FieldName, State), State};
dispatch('fieldAt:put:', [FieldName, Value], _Self, State) ->
    {WrittenValue, NewState} = beamtalk_reflection:write_field(FieldName, Value, State),
    {reply, WrittenValue, NewState};
dispatch('hasField:', [FieldName], _Self, State) ->
    %% ADR 0124 §1/B4: a presence test, never raises. No state threading
    %% (matches `fieldAt:` immediately above) — a pure read.
    {reply, beamtalk_reflection:has_field(FieldName, State), State};
dispatch('clearField:', [FieldName], Self, State) ->
    %% ADR 0124 §1/§4f/B4: a write. Returns `Self`, matching
    %% `fieldAt:put:`'s intrinsic-path convention (`generate_self_clear_field_open`)
    %% — there is no written value to hand back the way `fieldAt:put:` does.
    NewState = beamtalk_reflection:clear_field(FieldName, State),
    {reply, Self, NewState};
%% --- Display methods ---

dispatch('printString', [], Self, State) ->
    %% ADR 0094: class objects render as a bare class name; value instances
    %% render structurally via the canonical renderer (Critical Risk #4); live
    %% actor/supervisor references render kind-headed (`Actor(ClassName, pid)`).
    %% See print_string_label/2. BT-4173: labels answer Strings.
    {reply, beamtalk_primitive:string_from_binary(print_string_label(Self, State)), State};
dispatch('displayString', [], Self, State) ->
    %% ADR 0094: displayString delegates to printString — same result.
    {reply, beamtalk_primitive:string_from_binary(print_string_label(Self, State)), State};
dispatch(inspect, [], Self, State) ->
    %% ADR 0095 Phase 3: `inspect` is repurposed from `-> String` to
    %% `-> Inspector` — it mints an immutable Inspector cursor over the receiver
    %% via the inspector shim. We pass BOTH `Self` (the #beamtalk_object{} handle,
    %% which carries the kind-classifying pid) and `State` (the receiver's own
    %% live state map).
    %%
    %% Why `on/2` and not `on/1`: `anActor inspect` runs *inside the actor's own
    %% `handle_call`*, so `on/1`'s `sys:get_state(self())` would deadlock and
    %% time out (the process can't service the system message while busy in the
    %% call). `on/2` seeds the `#actor` cursor from the in-hand `State` — no
    %% self-send. For a value/collection/class object (`State` is `#{}`) it falls
    %% back to `on/1`'s normal classification (whose `sys:get_state`, if any,
    %% targets a *different* process and is safe).
    {reply, beamtalk_inspector:on(Self, State), State};
%% --- Utility methods ---

dispatch(yourself, [], Self, State) ->
    {reply, Self, State};
dispatch(hash, [], Self, State) ->
    Hash = erlang:phash2(Self),
    {reply, Hash, State};
dispatch(isNil, [], _Self, State) ->
    {reply, false, State};
dispatch(notNil, [], _Self, State) ->
    {reply, true, State};
%% --- Dynamic dispatch methods ---

dispatch('perform:', [TargetSelector], Self, State) when is_atom(TargetSelector) ->
    %% Dynamic message send with no arguments
    %% obj perform: #increment  => obj increment
    ClassName = class_name(Self, State),
    Result = beamtalk_dispatch:lookup(TargetSelector, [], Self, State, ClassName),
    normalize_dispatch_result(Result, State);
dispatch('perform:withArguments:', [TargetSelector, ArgList], Self, State) when
    is_atom(TargetSelector), is_list(ArgList)
->
    %% Dynamic message send with argument list
    %% obj perform: #'at:put:' withArguments: #(1, 'x')
    ClassName = class_name(Self, State),
    Result = beamtalk_dispatch:lookup(TargetSelector, ArgList, Self, State, ClassName),
    normalize_dispatch_result(Result, State);
dispatch('perform:withArguments:', [_TargetSelector, _ArgList], Self, State) ->
    ClassName = class_name(Self, State, 'Object'),
    Error = beamtalk_error:new(
        type_error,
        ClassName,
        'perform:withArguments:',
        <<"Expected atom selector and list of arguments">>
    ),
    {error, Error, State};
%% Dynamic message send with explicit timeout.
%% For value types, timeout is irrelevant — dispatch locally like perform:withArguments:.
%% Cross-actor sends are intercepted in beamtalk_message_dispatch:send/3.
dispatch('perform:withArguments:timeout:', [TargetSelector, ArgList, Timeout], Self, State) when
    is_atom(TargetSelector),
    is_list(ArgList),
    (is_integer(Timeout) andalso Timeout >= 0 orelse Timeout =:= infinity)
->
    ClassName = class_name(Self, State),
    Result = beamtalk_dispatch:lookup(TargetSelector, ArgList, Self, State, ClassName),
    normalize_dispatch_result(Result, State);
dispatch('perform:withArguments:timeout:', [_TargetSelector, _ArgList, _Timeout], Self, State) ->
    ClassName = class_name(Self, State, 'Object'),
    Error = beamtalk_error:new(
        type_error,
        ClassName,
        'perform:withArguments:timeout:',
        <<"Expected atom selector, list of arguments, and non-negative integer or #infinity timeout">>
    ),
    {error, Error, State};
%% Abstract method contract — mirrors object.bt pure method body.
%% Runtime clause needed until compiled stdlib dispatch is wired up
dispatch(subclassResponsibility, [], Self, State) ->
    ClassName = class_name(Self, State, 'Object'),
    Error0 = beamtalk_error:new(user_error, ClassName),
    Error1 = beamtalk_error:with_message(
        Error0, <<"This method is abstract and must be overridden by a subclass">>
    ),
    {error, Error1, State};
%% --- Fallback: method not found ---

dispatch(Selector, _Args, Self, State) ->
    ClassName = class_name(Self, State, 'Object'),
    Error = beamtalk_error:new(
        does_not_understand, ClassName, Selector, <<"Method not found in Object">>
    ),
    {error, Error, State}.

-doc "Check if Object responds to a given selector.".
-spec has_method(atom()) -> boolean().
has_method(class) -> true;
has_method('respondsTo:') -> true;
has_method('fieldNames') -> true;
has_method('fieldAt:') -> true;
has_method('fieldAt:put:') -> true;
has_method('hasField:') -> true;
has_method('clearField:') -> true;
has_method('perform:') -> true;
has_method('perform:withArguments:') -> true;
has_method('perform:withArguments:timeout:') -> true;
has_method('printString') -> true;
has_method('displayString') -> true;
has_method(inspect) -> true;
has_method(yourself) -> true;
has_method(hash) -> true;
has_method(isNil) -> true;
has_method(notNil) -> true;
has_method(subclassResponsibility) -> true;
has_method(_) -> false.

-doc """
Compute the `printString`/`displayString` label for an object dispatched
through Object (ADR 0094).

Three cases:
- **Class objects** render as a bare class name.
- **Live actor/supervisor references** (`Self` is a `#beamtalk_object{}` that
  is not a class object) render kind-headed and positional
  (`Actor(ClassName, pid)` / `Supervisor(ClassName, pid)` /
  `DynamicSupervisor(ClassName, pid)`), derived directly from the
  `#beamtalk_object{}` tuple — no message round-trip, no re-entrancy risk.
- **Value/plain-object instances** with user fields render structurally as
  `ClassName(field: value, ...)` via the canonical renderer
  (`beamtalk_object_printer`), guaranteeing byte-identical output with the
  compiled stdlib path (Critical Risk #4). Empty-state dispatch (class objects
  reached via chain fallthrough) keeps the bare class name.
""".
-spec print_string_label(term(), map()) -> binary().
print_string_label(Self, State) when ?IS_CLASS_OBJECT(Self); ?IS_METACLASS_OBJECT(Self) ->
    class_display_name(Self, State);
print_string_label(#beamtalk_object{} = Self, _State) ->
    %% Live actor instance — kind-headed positional label.
    beamtalk_primitive:process_label(Self);
print_string_label({beamtalk_supervisor, _, _, _} = Self, _State) ->
    %% Supervisors aren't #beamtalk_object{} but still get the
    %% ADR 0094 kind-headed positional label — derived directly from the
    %% tuple (no message round-trip), matching the REPL's canonical
    %% rendering instead of the compiled Object>>printString bare class name.
    beamtalk_primitive:process_label(Self);
print_string_label(Self, State) ->
    case map_size(State) =:= 0 of
        true ->
            %% Class objects (chain fallthrough, empty State) — bare class name.
            class_display_name(Self, State);
        false ->
            %% Value/object instances — structural form via canonical renderer.
            beamtalk_object_printer:structural_from_state(State)
    end.

-doc "Return a display-friendly class name binary.".
-spec class_display_name(term(), map()) -> binary().
class_display_name(Self, State) ->
    atom_to_binary(class_name(Self, State, 'Object'), utf8).

-doc """
Extract class name from Self or State.

When dispatched on class objects via chain fallthrough, State is
`#{}' (empty map). In that case, derive the class from Self.
""".
-spec class_name(term(), map()) -> atom() | undefined.
class_name(Self, _State) when ?IS_CLASS_OBJECT(Self); ?IS_METACLASS_OBJECT(Self) ->
    beamtalk_class_object:name(Self);
class_name(#beamtalk_object{class = Class}, _State) ->
    Class;
class_name(_Self, State) ->
    beamtalk_tagged_map:class_of(State).

-doc "Extract class name from Self or State, with a default fallback.".
-spec class_name(term(), map(), atom()) -> atom().
class_name(Self, _State, _Default) when ?IS_CLASS_OBJECT(Self); ?IS_METACLASS_OBJECT(Self) ->
    beamtalk_class_object:name(Self);
class_name(#beamtalk_object{class = Class}, _State, _Default) ->
    Class;
class_name(_Self, State, Default) ->
    beamtalk_tagged_map:class_of(State, Default).

-doc """
Compute the `respondsTo:` result for `Selector` against `Self`.

Class objects have a virtual metaclass tag (e.g., 'Counter class')
that is not registered in the class registry, so the generic hierarchy-walk
`beamtalk_dispatch:responds_to/2` cannot be pointed at it directly — it is
instead started from `'Class'`, reflecting the generic Class/Behaviour/
Object protocol every class object shares.

That generic-protocol answer used to be the *whole* answer for a
class-object receiver, so `SomeClass respondsTo: #aClassSpecificSelector`
was always `false` even when `SomeClass` had a matching local/inherited
class method (ADR 0084). Delegates to
`beamtalk_primitive:class_responds_to/2` — the same helper the compiled
`respondsTo:` intrinsic itself calls (`beamtalk_primitive:responds_to/2`) —
so this reflection-table path (reached via `perform:`/`perform:withArguments:`,
where the selector is a runtime value the intrinsic codegen can't see) agrees
with the direct compiled path instead of hand-copying the same
check-then-fallback logic.
""".
-spec responds_to_result(atom(), term(), map()) -> boolean().
responds_to_result(Selector, Self, _State) when ?IS_CLASS_OBJECT(Self) ->
    beamtalk_primitive:class_responds_to(beamtalk_class_object:name(Self), Selector);
responds_to_result(Selector, Self, State) when is_record(Self, beamtalk_object) ->
    _ = Self,
    beamtalk_dispatch:responds_to(Selector, beamtalk_tagged_map:class_of(State));
responds_to_result(Selector, _Self, State) ->
    beamtalk_dispatch:responds_to(Selector, beamtalk_tagged_map:class_of(State)).

normalize_dispatch_result({error, Error}, State) ->
    {error, Error, State};
normalize_dispatch_result(Other, _State) ->
    Other.

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

normalize_dispatch_result_error_test() ->
    State = #{},
    Error = beamtalk_error:new(does_not_understand, 'Test'),
    ?assertMatch(
        {error, #beamtalk_error{kind = does_not_understand}, #{}},
        normalize_dispatch_result({error, Error}, State)
    ).

normalize_dispatch_result_reply_test() ->
    State = #{},
    ?assertMatch(
        {reply, 42, #{}},
        normalize_dispatch_result({reply, 42, State}, State)
    ).

-endif.
