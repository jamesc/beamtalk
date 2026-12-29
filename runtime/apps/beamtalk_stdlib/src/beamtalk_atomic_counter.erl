%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_atomic_counter).

%%% **DDD Context:** Object System Context

-moduledoc """
AtomicCounter class implementation — named atomic integer counter.

AtomicCounter provides a shared integer counter that can be safely incremented
and decremented from multiple actors without message-passing overhead.

Each counter is one `atomics` array: slot 1 is the value, slot 2 is set to 1
when the counter is deleted. Its reference is kept, by counter name, in one ETS
table (`beamtalk_atomic_counters`) that `beamtalk_ets_heir` owns, so nothing a
counter needs belongs to the process that ran `new:` (ADR 0167 §4). A handle
carries the reference, so counting reads no table:
```
#{
  '$beamtalk_class' => 'AtomicCounter',
  name => Name :: atom(),
  ref => atomics:atomics_ref()
}
```
A handle still means "the counter with this name": when its own counter has
been deleted it looks the name up again, and is stale only if there is none.
Only `delete` never does that: it deletes the handle's own counter or nothing.

If the heir is killed the registry is lost with it. Handles held then keep
counting, but `named:` no longer finds their counters, and `new:` makes a second
counter of the same name.

An `atomics` slot is a signed 64-bit integer. An operation that would leave
that range raises `argument_error` instead of wrapping.

**Counters made by an older runtime.** Before ADR 0167 each counter was a named
ETS table of its own, holding `{value, N}`, and a handle was
`#{'$beamtalk_class' => 'AtomicCounter', table => Name}`. When this module is
hot loaded into a node with such counters they keep working where they are:
moving one would lose what another process counts meanwhile. `named:` finds
them and answers the old handle, `new:` treats the name as taken, and `delete`
deletes the table; a new counter of that name is then a current one.

## Class Methods

| Selector   | Description                                         |
|------------|-----------------------------------------------------|
| `new:`     | Create a named counter starting at 0               |
| `named:`   | Look up an existing counter by name                |

## Instance Methods

| Selector        | Description                                   |
|-----------------|-----------------------------------------------|
| `increment`     | Atomically add 1; returns new value           |
| `incrementBy:`  | Atomically add N; returns new value           |
| `decrement`     | Atomically subtract 1; returns new value      |
| `decrementBy:`  | Atomically subtract N; returns new value      |
| `compareAndSet:to:` | Set the value if it is the expected one   |
| `value`         | Read current value                            |
| `reset`         | Set to 0; returns nil                         |
| `delete`        | Delete the counter; returns nil               |

## References

- `atomics:compare_exchange/4` for atomic increment
- Existing FFI pattern: `beamtalk_ets.erl`
""".

-include_lib("beamtalk_runtime/include/beamtalk_sentinel_tags.hrl").

%% Class methods
-export([new/1, named/1]).

%% Instance methods — no-colon forms used by the FFI proxy
-export([increment/1, incrementBy/2, decrement/1, decrementBy/2, compareAndSet/3]).
-export([reset/1, delete/1]).
%% readValue/1: FFI shim for value/1 — avoids the `value:` block-eval codegen intercept.
%% The Beamtalk method `value` dispatches via `(Erlang beamtalk_atomic_counter) readValue: self`
%% because the unary `value` selector is intercepted by block-evaluation codegen (see ADR-0101).
-export([readValue/1]).

%% The registry: one `{Name, Ref}` row per live counter.
-define(TABLE, beamtalk_atomic_counters).
%% Slots of a counter's `atomics` array.
-define(VALUE, 1).
-define(DELETED, 2).
-define(MIN_VALUE, -16#8000000000000000).
-define(MAX_VALUE, 16#7FFFFFFFFFFFFFFF).

-type t() :: #{?BT_CLASS_TAG_KEY := 'AtomicCounter', atom() => term()}.
-export_type([t/0]).

%% Where a live counter keeps its value: its `atomics` array, or the named ETS
%% table an older runtime made for it.
-type store() :: atomics:atomics_ref() | {legacy_table, atom()}.

%%% ============================================================================
%%% Class Methods
%%% ============================================================================

-doc """
Create a new named counter starting at 0.

Raises `already_exists` if a counter with this name already exists.
Raises `type_error` if the argument is not an atom.
""".
-spec new(atom()) -> t().
new(Name) when is_atom(Name) ->
    ok = ensure_registry(),
    case find(Name) of
        undefined -> register_counter(Name, atomics:new(2, [{signed, true}]));
        _Store -> already_exists_error()
    end;
new(Name) ->
    beamtalk_error:raise_type_error(
        'AtomicCounter', 'new:', <<"Counter name must be a Symbol">>, #{got => Name}
    ).

-doc """
Look up an existing named counter.

Returns an AtomicCounter instance if a counter with the given name exists.
Raises `not_found` if no counter with that name has been created.
Raises `type_error` if the argument is not an atom.
""".
-spec named(atom()) -> t().
named(Name) when is_atom(Name) ->
    case find(Name) of
        undefined ->
            beamtalk_error:raise(
                beamtalk_error:new(
                    not_found, 'AtomicCounter', 'named:', <<"No counter with this name exists">>
                )
            );
        {legacy_table, Name} ->
            #{?BT_CLASS_TAG_KEY => 'AtomicCounter', table => Name};
        Ref ->
            make_counter(Name, Ref)
    end;
named(Other) ->
    beamtalk_error:raise_type_error(
        'AtomicCounter', 'named:', <<"Counter name must be a Symbol">>, #{got => Other}
    ).

%%% ============================================================================
%%% Instance Methods
%%%
%%% All instance methods receive the AtomicCounter tagged map as the first
%%% argument. The FFI proxy calls these by stripping the first keyword:
%%%   `increment: self`         → selector `increment:`  → `increment(Self)`
%%%   `incrementBy: self by: n` → selector `incrementBy:by:` → `incrementBy(Self, N)`
%%% ============================================================================

-doc "Atomically add 1. Returns the new value.".
-spec increment(t()) -> integer().
increment(#{?BT_CLASS_TAG_KEY := 'AtomicCounter'} = Self) ->
    add(Self, 'increment', 1).

-doc "Atomically add N. Returns the new value.".
-spec incrementBy(t(), By :: integer()) -> integer().
incrementBy(#{?BT_CLASS_TAG_KEY := 'AtomicCounter'} = Self, N) when is_integer(N) ->
    add(Self, 'incrementBy:', N);
incrementBy(#{?BT_CLASS_TAG_KEY := 'AtomicCounter'}, N) ->
    beamtalk_error:raise_type_error(
        'AtomicCounter', 'incrementBy:', <<"Argument must be an Integer">>, #{got => N}
    ).

-doc "Atomically subtract 1. Returns the new value.".
-spec decrement(t()) -> integer().
decrement(#{?BT_CLASS_TAG_KEY := 'AtomicCounter'} = Self) ->
    add(Self, 'decrement', -1).

-doc "Atomically subtract N. Returns the new value.".
-spec decrementBy(t(), By :: integer()) -> integer().
decrementBy(#{?BT_CLASS_TAG_KEY := 'AtomicCounter'} = Self, N) when is_integer(N) ->
    add(Self, 'decrementBy:', -N);
decrementBy(#{?BT_CLASS_TAG_KEY := 'AtomicCounter'}, N) ->
    beamtalk_error:raise_type_error(
        'AtomicCounter', 'decrementBy:', <<"Argument must be an Integer">>, #{got => N}
    ).

-doc """
Atomically set the value to `New` if it is `Expected`. Returns whether it was.

`New` must fit the counter; an `Expected` that doesn't can never be its value.
""".
-spec compareAndSet(t(), Expected :: integer(), New :: integer()) -> boolean().
compareAndSet(#{?BT_CLASS_TAG_KEY := 'AtomicCounter'} = Self, Expected, New) when
    is_integer(Expected), is_integer(New)
->
    case New >= ?MIN_VALUE andalso New =< ?MAX_VALUE of
        true -> compare_and_set(Self, Expected, New);
        false -> range_error('compareAndSet:to:')
    end;
compareAndSet(#{?BT_CLASS_TAG_KEY := 'AtomicCounter'}, _Expected, _New) ->
    beamtalk_error:raise_type_error(
        'AtomicCounter', 'compareAndSet:to:', <<"Both arguments must be Integers">>
    ).

-spec compare_and_set(t(), integer(), integer()) -> boolean().
compare_and_set(Self, Expected, New) ->
    case store(Self) of
        undefined ->
            stale_counter_error('compareAndSet:to:', Self);
        {legacy_table, Table} ->
            try
                ets:select_replace(Table, [{{value, Expected}, [], [{{value, New}}]}]) =:= 1
            catch
                error:badarg -> stale_counter_error('compareAndSet:to:', Self)
            end;
        Ref when Expected >= ?MIN_VALUE, Expected =< ?MAX_VALUE ->
            atomics:compare_exchange(Ref, ?VALUE, Expected, New) =:= ok;
        _Ref ->
            false
    end.

-doc "Read the current value.".
-spec value(t()) -> integer().
value(#{?BT_CLASS_TAG_KEY := 'AtomicCounter'} = Self) ->
    case store(Self) of
        undefined ->
            stale_counter_error('value', Self);
        {legacy_table, Table} ->
            try
                ets:lookup_element(Table, value, 2)
            catch
                error:badarg -> stale_counter_error('value', Self)
            end;
        Ref ->
            atomics:get(Ref, ?VALUE)
    end.

-doc """
FFI shim for value/1 — called via (Erlang beamtalk_atomic_counter) readValue: self.

Exists to work around a codegen quirk: the Beamtalk codegen intercepts the
keyword selector `value:` as a block evaluation before the Erlang FFI path is
reached. Using `readValue:` bypasses the intercept and calls this shim, which
delegates to `value/1`.
""".
-spec readValue(t()) -> integer().
readValue(Self) -> value(Self).

-doc "Reset the counter to 0. Returns nil.".
-spec reset(t()) -> nil.
reset(#{?BT_CLASS_TAG_KEY := 'AtomicCounter'} = Self) ->
    case store(Self) of
        undefined ->
            stale_counter_error('reset', Self);
        {legacy_table, Table} ->
            try
                true = ets:insert(Table, {value, 0}),
                nil
            catch
                error:badarg -> stale_counter_error('reset', Self)
            end;
        Ref ->
            ok = atomics:put(Ref, ?VALUE, 0),
            nil
    end.

-doc """
Delete the counter. Returns nil.

Raises `stale_counter` if it no longer exists. Of several processes deleting
one counter at once, one gets nil and the others `stale_counter`, also when a
new counter has taken the name by then: that one is not this handle's to delete.
""".
-spec delete(t()) -> nil.
delete(#{?BT_CLASS_TAG_KEY := 'AtomicCounter'} = Self) ->
    case delete_own(Self) of
        true -> nil;
        false -> stale_counter_error('delete', Self)
    end.

%% Whether this call deleted the counter the handle was made for.
-spec delete_own(t()) -> boolean().
delete_own(#{name := Name, ref := Ref}) ->
    case atomics:exchange(Ref, ?DELETED, 1) of
        0 ->
            unregister_counter(Name, Ref),
            true;
        1 ->
            false
    end;
delete_own(#{table := Name}) ->
    case find_legacy(Name) of
        {legacy_table, Name} ->
            try
                ets:delete(Name)
            catch
                error:badarg -> false
            end;
        undefined ->
            false
    end.

%%% ============================================================================
%%% FFI Shims
%%%
%%% The (Erlang beamtalk_atomic_counter) FFI and `self delegate` resolve through
%%% beamtalk_erlang_proxy:native_call, which names the function with
%%% selector_to_function/1 (first keyword, trailing colon stripped).
%%%   `(Erlang beamtalk_atomic_counter) new: name` → `new(name)`
%%%   `(Erlang beamtalk_atomic_counter) named: name` → `named(name)`
%%% ============================================================================

%%% ============================================================================
%%% Internal Helpers
%%% ============================================================================

-doc "Build the handle of the counter `Name` kept in `Ref`.".
-spec make_counter(atom(), atomics:atomics_ref()) -> t().
make_counter(Name, Ref) ->
    #{?BT_CLASS_TAG_KEY => 'AtomicCounter', name => Name, ref => Ref}.

-spec counter_name(t()) -> atom().
counter_name(#{name := Name}) -> Name;
counter_name(#{table := Name}) -> Name.

-doc """
The live counter a handle means, or `undefined` when it is stale: the handle's
own counter unless that was deleted, else whichever now has its name.
""".
-spec store(t()) -> store() | undefined.
store(#{name := Name, ref := Ref}) ->
    case is_live(Ref) of
        true -> Ref;
        false -> find(Name)
    end;
store(#{table := Name}) ->
    find(Name).

-doc "The live counter with this name, or `undefined`.".
-spec find(atom()) -> store() | undefined.
find(Name) ->
    case registered(Name) of
        undefined ->
            find_legacy(Name);
        Ref ->
            case is_live(Ref) of
                true -> Ref;
                false -> undefined
            end
    end.

-spec is_live(atomics:atomics_ref()) -> boolean().
is_live(Ref) ->
    atomics:get(Ref, ?DELETED) =:= 0.

-spec registered(atom()) -> atomics:atomics_ref() | undefined.
registered(Name) ->
    try
        ets:lookup_element(?TABLE, Name, 2, undefined)
    catch
        %% No registry yet: no counter was ever made on this node.
        error:badarg -> undefined
    end.

%% A counter made by an older runtime: a named table whose only row is
%% `{value, Integer}`.
-spec find_legacy(atom()) -> {legacy_table, atom()} | undefined.
find_legacy(Name) ->
    case ets:whereis(Name) =/= undefined andalso ets:info(Name, size) =:= 1 of
        true ->
            try ets:lookup(Name, value) of
                [{value, N}] when is_integer(N) -> {legacy_table, Name};
                _ -> undefined
            catch
                %% Someone's private table, or deleted since.
                error:badarg -> undefined
            end;
        false ->
            undefined
    end.

-spec register_counter(atom(), atomics:atomics_ref()) -> t().
register_counter(Name, Ref) ->
    case ets:insert_new(?TABLE, {Name, Ref}) of
        true ->
            make_counter(Name, Ref);
        false ->
            Existing = registered(Name),
            case Existing =:= undefined orelse not is_live(Existing) of
                true ->
                    %% Deleted since, or its deleter has yet to remove the row
                    %% (and never will, if it was killed): remove it here.
                    unregister_counter(Name, Existing),
                    register_counter(Name, Ref);
                false ->
                    already_exists_error()
            end
    end.

%% Remove the row of this very counter, never one that took its name since.
-spec unregister_counter(atom(), atomics:atomics_ref() | undefined) -> ok.
unregister_counter(Name, Ref) ->
    try
        true = ets:delete_object(?TABLE, {Name, Ref}),
        ok
    catch
        error:badarg -> ok
    end.

%% The table is made on first use, not at boot, so that it is there as well on
%% a node this module was hot loaded into. The heir makes it, never the caller.
-spec ensure_registry() -> ok.
ensure_registry() ->
    Opts = [set, named_table, public, {read_concurrency, true}],
    case beamtalk_ets_heir:ensure_heir_owned_table(?TABLE, Opts) of
        ok ->
            ok;
        {error, _} ->
            beamtalk_error:raise(
                beamtalk_error:new(
                    internal_error,
                    'AtomicCounter',
                    'new:',
                    <<"The Beamtalk runtime (beamtalk_ets_heir) is not running">>
                )
            )
    end.

-spec add(t(), atom(), integer()) -> integer().
add(Self, Selector, By) ->
    case store(Self) of
        undefined ->
            stale_counter_error(Selector, Self);
        {legacy_table, Table} ->
            try
                ets:update_counter(Table, value, By)
            catch
                error:badarg -> stale_counter_error(Selector, Self)
            end;
        Ref ->
            add_in_range(Ref, Selector, By, atomics:get(Ref, ?VALUE))
    end.

%% The range is checked before the value is written. `atomics:add_get/3` would
%% save the read, but it wraps, and undoing that afterwards lets other processes
%% see and count on from the wrapped value.
-spec add_in_range(atomics:atomics_ref(), atom(), integer(), integer()) -> integer().
add_in_range(Ref, Selector, By, Old) ->
    case Old + By of
        New when New >= ?MIN_VALUE, New =< ?MAX_VALUE ->
            case atomics:compare_exchange(Ref, ?VALUE, Old, New) of
                ok -> New;
                Changed -> add_in_range(Ref, Selector, By, Changed)
            end;
        _ ->
            range_error(Selector)
    end.

-spec range_error(atom()) -> no_return().
range_error(Selector) ->
    beamtalk_error:raise(
        beamtalk_error:new(
            argument_error,
            'AtomicCounter',
            Selector,
            <<"A counter holds a signed 64-bit integer; its value is unchanged">>
        )
    ).

-spec already_exists_error() -> no_return().
already_exists_error() ->
    beamtalk_error:raise(
        beamtalk_error:new(
            already_exists,
            'AtomicCounter',
            'new:',
            <<"A counter with this name already exists">>
        )
    ).

-doc "Raise the structured error for a stale or deleted counter.".
-spec stale_counter_error(atom(), t()) -> no_return().
stale_counter_error(Selector, Self) ->
    beamtalk_error:raise(
        beamtalk_error:new(
            stale_counter,
            'AtomicCounter',
            Selector,
            iolist_to_binary([
                <<"AtomicCounter is stale or has been deleted: ">>,
                atom_to_binary(counter_name(Self), utf8)
            ])
        )
    ).
