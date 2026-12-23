%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_behaviour_intrinsics).

%%% **DDD Context:** Object System Context

-moduledoc """
Thin Behaviour/Class intrinsics (ADR 0032 Phase 2).

These functions back the `@primitive "classXxx"` declarations in `lib/behaviour.bt`
and `lib/class.bt`. Each function receives a class object `Self`
(a `#beamtalk_object{}` tuple with a ClassPid at position 4) and exposes
either raw data from the class gen_server state / registry or small,
hierarchy-aware queries over that data.

Richer hierarchy-walking and protocol logic still lives in Beamtalk-level
code; this module provides a minimal, side-effect-free intrinsic surface
that the Behaviour/Class libraries can rely on.

## Intrinsic Table

| Erlang function             | Backing data source / derivation                          |
|-----------------------------|------------------------------------------------------------|
| classSuperclass/1           | Direct superclass from unified class metadata (ETS) |
| classAllSuperclasses/1      | Recursively walks the superclass chain from classSuperclass/1 |
| classSubclasses/1           | Direct subclasses from class registry                     |
| classAllSubclasses/1        | All subclasses from class registry                        |
| classLocalMethods/1         | Local method dictionary from class gen_server state       |
| classMethods/1              | Combined local + inherited methods via superclass chain   |
| classIncludesSelector/2     | Membership check in local method dictionary               |
| classFieldNames/1           | Field names from class gen_server state                   |
| classAllFieldNames/1        | Combined field names via superclass chain                 |
| classAllFieldNamesByName/1  | Same as classAllFieldNames/1, by ClassName (no instance needed) |
| classAllFieldTypesByName/1  | Flattened field name -> declared type (ADR 0123 Phase 2) |
| classAllFieldHasDefaultByName/1 | Flattened field name -> has-default boolean (ADR 0123 Phase 2) |
| classFieldKinds/1            | Field name -> eager/late kind, local only (ADR 0124 §9/B5b) |
| classAllFieldKinds/1         | Combined field name -> eager/late kind via superclass chain (ADR 0124 §9/B5b) |
| classAllFieldKindsByName/1   | Same as classAllFieldKinds/1, by ClassName (ADR 0124 §9/B5b)  |
| className/1                 | Class name of the receiver (its current name, BT-6479)     |
| classClass/1                | Real metaclass object (ADR 0036)                          |
| classDoc/1                  | Class doc string from published metadata (ADR 0033)       |
| classSetDoc/2               | Set class doc string (ADR 0033)                           |
| classSetMethodDoc/3         | Set method doc string for a selector (ADR 0033)           |
| classDocForMethod/2         | Get method doc string for a selector, or nil               |
| classRemoveFromSystem/1     | Remove class and cleanup runtime state                    |
| classRemoveSelector/2       | Moved to `beamtalk_class_refactor` (BT-4703)              |
| classRemoveSelectorIfAbsent/3 | Moved to `beamtalk_class_refactor` (BT-4703)            |
| classSourceFile/1           | Source file path from beamtalk_source module attr          |
| classReload/1               | Recompile from sourceFile + hot-swap                        |
| classConformsTo/2           | Check if class conforms to a protocol (ADR 0068 Phase 2c) |
| classProtocols/1            | List protocols the class conforms to (ADR 0068 Phase 2c)  |
| classUsedProtocols/1        | This class's own `uses:` list, in declaration order (ADR 0127 §12) |
| classRenameTo/2             | Moved to `beamtalk_class_refactor` (BT-4703)              |
| classRenameSelector/3       | Moved to `beamtalk_selector_refactor` (BT-4703)           |
| classRenameSelectorIfAbsent/4 | Moved to `beamtalk_selector_refactor` (BT-4703)         |
| classLiveName/1             | Registered name or nil once removed; ETS only, no message (BT-6291) |
| classShapeVersion/1         | Declared shapeVersion: N from class meta, default 1 (ADR 0123 §1) |
| classMigrateShapeFrom/3     | Run the migrateFromVN: chain + reconcile (ADR 0123 §3, wraps beamtalk_shape_migration:migrate/3) |
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([
    classSuperclass/1,
    classAllSuperclasses/1,
    classSubclasses/1,
    classAllSubclasses/1,
    classLocalMethods/1,
    classMethods/1,
    classIncludesSelector/2,
    %% BT-4703: the compiled-methods-only membership check, shared with
    %% beamtalk_class_refactor and beamtalk_selector_refactor (it needs
    %% `meta_for_module/1`, which stays here with the introspection code).
    compiled_includes_selector/2,
    classCanUnderstandFromName/2,
    selectorProviderFromName/2,
    overridesDoesNotUnderstandFromName/1,
    overridesCollectionSelectorFromName/1,
    speciesConstructionOverriddenFromName/2,
    speciesDependentThroughCollectionFromName/2,
    foldsOverDoFromName/2,
    classFieldNames/1,
    classAllFieldNames/1,
    classAllFieldNamesByName/1,
    %% ADR 0123 Phase 2 (BT-3536): flattened per-field declared metadata,
    %% for beamtalk_shape_migration's reconcile and pack/1 tier walk.
    classAllFieldTypesByName/1,
    classAllFieldHasDefaultByName/1,
    %% ADR 0124 §9/B5b (BT-3550): field name -> eager|late kind reflection
    classFieldKinds/1,
    classAllFieldKinds/1,
    classAllFieldKindsByName/1,
    className/1,
    classClass/1,
    %% BT-4065: `Object>>isKindOf:` in the caller, no class-process sends
    objectIsKindOf/2,
    primitiveIsKindOf/2,
    isKindOfBuiltin/3,
    isKindOfNamed/2,
    isKindOfNamed/3,
    %% BT-4319: `binding :: Class` match arm on a class with subclasses
    valueIsKindOfClass/2,
    %% ADR 0036: Metaclass primitives
    metaclassThisClass/1,
    metaclassSuperclass/1,
    metaclassAllMethods/1,
    metaclassClassMethods/1,
    metaclassLocalClassMethods/1,
    metaclassIncludesSelector/2,
    metaclassNew/0,
    %% ADR 0033: Runtime-embedded documentation
    classDoc/1,
    classSetDoc/2,
    classSetMethodDoc/3,
    classDocForMethod/2,
    %% Class removal
    classRemoveFromSystem/1,
    remove_class_recorded/1,
    remove_class_recorded/2,
    %% Programmatic class removal by name (for workspace/MCP unload)
    classRemoveFromSystemByName/1,
    %% ADR 0040 Phase 2 — class-based reload
    classSourceFile/1,
    classReload/1,
    %% ADR 0068 Phase 2c: Runtime protocol queries
    classConformsTo/2,
    classProtocols/1,
    %% ADR 0127 §12: trait `uses:` reflection
    classUsedProtocols/1,
    %% ADR 0123 §1/§3: shape versioning
    classShapeVersion/1,
    classMigrateShapeFrom/3,
    %% BT-6291: message-free registered name (`Behaviour liveName`)
    classLiveName/1,
    %% ADR 0079: exposed for cross-module hierarchy checks
    walk_hierarchy/3,
    publish_class_removed/2,
    %% ADR 0167 §3: stops an actor a send started while its class was being removed.
    kill_and_wait/1
]).

-ifdef(TEST).
-export([plain_value/1, kind_of_builtin/4, kind_of_named/4, stop_class_gen_server/2]).
-endif.

%%% ============================================================================
%%% Public Intrinsics
%%% ============================================================================

-doc """
Return the superclass of the receiver as a class object, or nil for roots.

ADR 0032: Returns a proper #beamtalk_object{} instead of a bare atom,
fixing the inconsistency where `Counter class` returned an object but
`Counter superclass` returned an atom.

Reads the class row (by name, `named_superclass/1`, ADR 0158; BT-6468) — the same ETS source
`beamtalk_class_dispatch` reads, with no `gen_server:call` that could disagree
with it mid-reload. Not `__beamtalk_meta/0`, which is frozen at compile time.

A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).
""".
-spec classSuperclass(beamtalk_class_object:t()) -> beamtalk_class_object:t() | 'nil'.
classSuperclass(Self) ->
    %% By name (BT-6468), as `classAllSuperclasses/1`: the two agree on a stale object.
    SuperclassName =
        case held_by_name(Self, fun named_superclass/1) of
            none -> nil;
            Name -> Name
        end,
    case SuperclassName of
        nil -> nil;
        SuperName -> atom_to_class_object(SuperName)
    end.

-doc """
Return direct subclasses of the receiver as a list of class objects.

Queries the ETS hierarchy table for O(1) lookup per level.

A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).
""".
-spec classSubclasses(beamtalk_class_object:t()) -> [beamtalk_class_object:t()].
classSubclasses(Self) ->
    %% By name (BT-6468), as `classAllSubclasses/1`: no pid of the receiver.
    Subclasses = held_by_name(Self, fun beamtalk_class_registry:direct_subclasses/1),
    lists:filtermap(
        fun(SC) ->
            case atom_to_class_object(SC) of
                nil -> false;
                Obj -> {true, Obj}
            end
        end,
        Subclasses
    ).

-doc """
Return all subclasses transitively (breadth-first) as class objects.

Queries the ETS hierarchy table recursively, by the receiver's name (BT-6468): a class
that is gone has no subclasses, and the call never exits `noproc`.

A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).
""".
-spec classAllSubclasses(beamtalk_class_object:t()) -> [beamtalk_class_object:t()].
classAllSubclasses(Self) ->
    %% By name (BT-6468): the registry's hierarchy table, no pid of the receiver.
    AllSubclasses = held_by_name(Self, fun beamtalk_class_registry:all_subclasses/1),
    lists:filtermap(
        fun(SC) ->
            case atom_to_class_object(SC) of
                nil -> false;
                Obj -> {true, Obj}
            end
        end,
        AllSubclasses
    ).

-doc """
Return the local method selectors of the receiver (non-inherited).

Returns only methods defined directly in this class, not inherited ones.
Full chain walk for all methods is implemented in Behaviour.methods (pure Beamtalk).

Reads the class row (ADR 0158), so a method installed or removed
on the live class is seen (BT-6234); `__beamtalk_meta/0` is not consulted.

**Reads by name (BT-6432).** A class object stands for its class name, not for the
process it holds: the name is resolved with `beamtalk_class_registry:ensure_class/1`
(which recovers a crashed class) and the answer is for whichever class holds the name
now, so after a removal and redefinition an old class object reads the new class. When
no class holds the name it raises the structured `class_not_found` (BT-6466), also for a
class object from another node whose class this node does not have, never a raw exit. It answers `[]` only for the instant between a class
registering its name and publishing its row at the end of `init/1`. It never exits `noproc` or
`{normal, ...}`, whether the process crashed or was removed on purpose, and never reads
by pid (`read_published/3`). A removal racing the read answers the class's data until the
removal drops the class's row and `class_not_found` after, on either side of the class
(BT-6513, BT-6517). A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).

When called on a metaclass object (Foo class methods), returns
user-defined class methods instead of instance methods.
""".
-spec classLocalMethods(beamtalk_class_object:t()) -> [atom()].
classLocalMethods(Self = {?BT_METACLASS_OBJECT_TAG, _Name, _ClassPid}) ->
    %% Metaclass receiver — return user-defined class methods.
    held_fact(class_selectors, Self);
classLocalMethods(Self) ->
    held_fact(instance_selectors, Self).

-doc """
Return all superclasses of the receiver in order (immediate parent to root).

For metaclass receivers (objects tagged `'Metaclass'`)
walks the *parallel* metaclass hierarchy and then grounds into the
instance-side `Class → Behaviour → Object → ProtoObject` tower (ADR 0036).
For `Counter class` this yields
`[Actor class, Object class, ProtoObject class, Class, Behaviour, Object, ProtoObject]`.
Consequence: `Counter class isKindOf: Object` returns `true`, agreeing with
the dispatch chain (`Counter class respondsTo: #printString` is `true` via
the same Class/Behaviour/Object protocol).

A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).
""".
%% Reads the receiver's superclass by name (BT-6468): a class that is gone answers `[]`.
-spec classAllSuperclasses(beamtalk_class_object:t()) -> [beamtalk_class_object:t()].
classAllSuperclasses(Self = {?BT_METACLASS_OBJECT_TAG, _Name, _ClassPid}) ->
    %% walk the parallel metaclass hierarchy (returns metaclass objects).
    %% Reads the receiver's superclass by name (BT-6468), never by its held pid.
    MetaSupers = held_by_name(Self, fun(ClassName) ->
        walk_superclasses(
            ClassName,
            fun(CN, CPid, Acc) ->
                MetaObj = beamtalk_class_object:new_meta(CN, CPid),
                {cont, [MetaObj | Acc]}
            end,
            []
        )
    end),
    %% Ground the parallel chain into the instance-side `Class` tower
    %% so the metaclass hierarchy merges with `Class → Behaviour → Object →
    %% ProtoObject` (ADR 0036). `Class` may be absent during early bootstrap;
    %% walk_hierarchy/3 returns the initial accumulator in that case.
    InstanceSupers = walk_hierarchy(
        'Class',
        fun(CN, CPid, Acc) ->
            ClassObj = beamtalk_class_object:new(CN, CPid),
            {cont, [ClassObj | Acc]}
        end,
        []
    ),
    lists:reverse(MetaSupers) ++ lists:reverse(InstanceSupers);
classAllSuperclasses(Self) ->
    %% Reads the receiver's superclass by name (BT-6468), never by its held pid.
    Supers = held_by_name(Self, fun(ClassName) ->
        walk_superclasses(
            ClassName,
            fun(CN, CPid, Acc) ->
                ClassObj = beamtalk_class_object:new(CN, CPid),
                {cont, [ClassObj | Acc]}
            end,
            []
        )
    end),
    lists:reverse(Supers).

-doc """
Return all method selectors understood by instances (full inheritance chain).

Reads the class row at each hierarchy level (BT-6234).

Reads by name, as `classLocalMethods/1` does (BT-6432): the receiver's name is
resolved with `ensure_class/1`, so a class that is gone raises `class_not_found`
(BT-6466) and the call never exits `noproc` or `{normal, ...}`. A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).

When called on a metaclass object (Foo class allMethods), walks
the hierarchy collecting user-defined class methods at each level instead
of instance methods.
""".
-spec classMethods(beamtalk_class_object:t()) -> [atom()].
classMethods(Self = {?BT_METACLASS_OBJECT_TAG, _Name, _ClassPid}) ->
    %% Metaclass receiver — collect class methods up the hierarchy.
    all_selectors(class_selectors, Self);
classMethods(Self) ->
    all_selectors(instance_selectors, Self).

-doc """
Test whether the class named ClassName has instances that understand Selector.

ADR 0032 Phase 3: Canonical single-source hierarchy walk used by
beamtalk_dispatch:responds_to/2. Takes ClassName directly (not a class object)
to avoid an extra gen_server:call needed to re-fetch the class name from a pid.
""".
-spec classCanUnderstandFromName(atom(), atom()) -> boolean().
classCanUnderstandFromName(ClassName, Selector) ->
    walk_hierarchy(
        ClassName,
        fun(_CN, CPid, _Acc) ->
            case beamtalk_object_class:has_method(CPid, Selector) of
                true -> {halt, true};
                false -> {cont, false}
            end
        end,
        false
    ).

-doc """
Who answers `Selector` for instances of the class named ClassName (BT-3916).

Walks the hierarchy exactly as `classCanUnderstandFromName/2` does and answers
`stdlib` when the first class on the chain that defines the selector is a
stdlib module, `user` when it is any other module (unless the method is a provision of a
stdlib protocol the class `uses:`, recorded in its meta), and `none` when nothing on the chain defines it. The receiver guard of
an inlined list-op fold (`beamtalk_collection:to_list_for_threading/2`) reads
this to tell "the stdlib's own `inject:into:`, which is the fold over `do:`"
from a class's own method the fold would otherwise bypass.
""".
-spec selectorProviderFromName(atom(), atom()) -> stdlib | user | none.
selectorProviderFromName(ClassName, Selector) ->
    walk_hierarchy(
        ClassName,
        fun(CN, CPid, _Acc) ->
            case defines_selector_locally(CN, CPid, Selector) of
                true ->
                    Module = beamtalk_object_class:module_name_safe(CPid),
                    case
                        is_stdlib_module_name(Module) orelse
                            is_stdlib_trait_provision(Module, Selector)
                    of
                        true -> {halt, stdlib};
                        false -> {halt, user}
                    end;
                false ->
                    {cont, none}
            end
        end,
        none
    ).

-doc """
Whether the class named ClassName answers an unknown message with a
`doesNotUnderstand:args:` override (BT-5236): the first class on the chain that
defines it is not `ProtoObject`, whose own definition is the default that raises.
A stdlib forwarder (`TimeoutProxy`, `ErlangModule`) counts, as a user proxy does.
""".
-spec overridesDoesNotUnderstandFromName(atom()) -> boolean().
overridesDoesNotUnderstandFromName(ClassName) ->
    walk_hierarchy(
        ClassName,
        fun(CN, CPid, _Acc) ->
            case defines_selector_locally(CN, CPid, 'doesNotUnderstand:args:') of
                true -> {halt, CN =/= 'ProtoObject'};
                false -> {cont, false}
            end
        end,
        false
    ).

%% Does this exact class (not an ancestor) define `Selector`? The published
%% local selector list answers it. A compiled value class's `has_method/1`
%% delegates to its superclass's module, and `has_method_local/2` falls back to
%% that probe for a module without `has_method_local/1` (a value class compiled
%% before BT-4260), so it would credit an inherited stdlib method to the
%% user's subclass.
-spec defines_selector_locally(atom(), pid(), atom()) -> boolean().
defines_selector_locally(ClassName, ClassPid, Selector) ->
    case beamtalk_class_metadata:lookup_instance_methods(ClassName) of
        {ok, Selectors} -> lists:member(Selector, Selectors);
        not_found -> beamtalk_object_class:has_method_local(ClassPid, Selector)
    end.

%% A provision of a stdlib protocol (`uses: Enumerable`) is flattened into the
%% using class's own module (ADR 0127), so the module is a package's, but the
%% method is the stdlib's. Codegen records those selectors in the class meta
%% (`stdlib_trait_methods`, BT-3916); a class without the key (older build,
%% dynamic class) has none.
-spec is_stdlib_trait_provision(atom(), atom()) -> boolean().
is_stdlib_trait_provision(Module, Selector) ->
    case meta_for_module(Module) of
        {ok, Meta} ->
            lists:member(Selector, maps:get(stdlib_trait_methods, Meta, []));
        not_available ->
            false
    end.

-doc """
Whether any non-stdlib class on the chain from ClassName defines, outside the
stdlib, a collection message the stdlib's own collection methods run through
(BT-3916).

Reads the `overrides_collection_selector` key codegen bakes into each class's
meta from the compiler's one list of those messages
(`state_threading_selectors::overridable_collection_selectors`). A class without
meta (dynamic, older build) counts as `false`.
""".
-spec overridesCollectionSelectorFromName(atom()) -> boolean().
overridesCollectionSelectorFromName(ClassName) ->
    walk_hierarchy(
        ClassName,
        fun(_CN, CPid, _Acc) ->
            Module = beamtalk_object_class:module_name_safe(CPid),
            case is_stdlib_module_name(Module) of
                true ->
                    {cont, false};
                false ->
                    case meta_for_module(Module) of
                        {ok, #{overrides_collection_selector := true}} -> {halt, true};
                        _ -> {cont, false}
                    end
            end
        end,
        false
    ).

-doc """
Whether a `species` or class-side `withAll:` of the receiver's class changes
what the stdlib's `Selector` answers (BT-3951).

Only `collect:`, `select:` and `reject:` end in `self species withAll:`
(`beamtalk_collection_selectors:species_dependent/0`), and only the `Collection`
provision does: a selector the class gets from a stdlib trait such as
`Enumerable` forwards to `self elements` and never reaches `species`. So this is
`false` unless the selector is species-dependent, its first definer on the chain
is not a trait provision, and a class on the chain defines a species-construction
message outside the stdlib (the `overrides_species_construction` meta key). A
class without meta counts as `false`.
""".
-spec speciesConstructionOverriddenFromName(atom(), atom()) -> boolean().
speciesConstructionOverriddenFromName(ClassName, Selector) ->
    lists:member(Selector, beamtalk_collection_selectors:species_dependent()) andalso
        reached_through_collection(ClassName, Selector) andalso
        walk_hierarchy(
            ClassName,
            fun(_CN, CPid, _Acc) ->
                Module = beamtalk_object_class:module_name_safe(CPid),
                case is_stdlib_module_name(Module) of
                    true ->
                        {cont, false};
                    false ->
                        case meta_for_module(Module) of
                            {ok, #{overrides_species_construction := true}} ->
                                {halt, true};
                            _ ->
                                {cont, false}
                        end
                end
            end,
            false
        ).

-doc """
Whether `Selector` is one of the species-dependent messages and the class gets
it from `Collection`'s own provision, for a `Bag` (BT-5136): the pure path
answers a Bag, which `beamtalk_collection:from_list_like/2` cannot rebuild, so
the stateful fold refuses it. A user `Collection` with the default `species`
and `withAll:` answers a List on both paths.
""".
-spec speciesDependentThroughCollectionFromName(atom(), atom()) -> boolean().
speciesDependentThroughCollectionFromName(ClassName, Selector) ->
    lists:member(Selector, beamtalk_collection_selectors:species_dependent()) andalso
        reached_through_collection(ClassName, Selector) andalso
        walk_hierarchy(
            ClassName,
            fun(CN, _CPid, Acc) -> {cont, Acc orelse CN =:= 'Bag'} end,
            false
        ).

-doc """
Whether the stdlib's `Selector` on this class is a fold over `do:` (BT-5190),
the only thing an in-place writing fold can stand in for: the class is a
`Collection` (whose provisions are folds over `do:`), or its first definer of
`Selector` on the chain is a stdlib trait provision such as `Enumerable`'s (a
stdlib class that `uses: Enumerable`, `Ets`, included). A stdlib `Enumerable`
user is trusted to answer a selector it defines natively as the `do:` fold does,
as every stdlib class was before this check.
A stdlib class that defines the selector natively and is neither, a `Stream`,
answers something the fold cannot: a lazy `Stream` from `select:`, a
short-circuit from `detect:`. Forcing it through `do:` never ends on an
infinite stream and answers a List.
BT-5263: `Stream inject:into:` is the exception. It is eager (it consumes the
stream to answer one value), so the in-place fold answers what the pure send does
on a finite stream. The fold drains the stream before the block runs, so an early
`^` exit or a raise partway, or an infinite stream, differs from the pure send
(which stops pulling); only `Stream` is exempt, as the one stdlib class known to
be eager here.
`beamtalk_collection:guard_species_rebuild/3` checks it for every receiver kind
(BT-5770), map-backed or not, except a raw List (folded directly) and an Array
or Set (rebuilt by `from_list_like/2`).
""".
-spec foldsOverDoFromName(atom(), atom()) -> boolean().
foldsOverDoFromName('Stream', 'inject:into:') ->
    true;
foldsOverDoFromName(ClassName, Selector) ->
    beamtalk_class_registry:inherits_from(ClassName, 'Collection') orelse
        walk_hierarchy(
            ClassName,
            fun(CN, CPid, _Acc) ->
                case defines_selector_locally(CN, CPid, Selector) of
                    true ->
                        Module = beamtalk_object_class:module_name_safe(CPid),
                        {halt,
                            is_stdlib_trait_provision(Module, Selector) orelse
                                stdlib_uses_enumerable(Module)};
                    false ->
                        {cont, false}
                end
            end,
            false
        ).

%% A stdlib class that `uses: Enumerable` (`Ets`): its `select:` and friends are
%% the protocol's provisions flattened into its own stdlib module, which records
%% no `stdlib_trait_methods` (a stdlib module's own methods all count as the
%% stdlib's), so the `uses` key stands in.
-spec stdlib_uses_enumerable(atom()) -> boolean().
stdlib_uses_enumerable(Module) ->
    is_stdlib_module_name(Module) andalso
        case meta_for_module(Module) of
            {ok, Meta} -> lists:member('Enumerable', maps:get(uses, Meta, []));
            not_available -> false
        end.

%% Is the first definer of `Selector` on the chain a stdlib class's own method
%% (`Collection`'s), rather than a stdlib trait's provision flattened into a
%% using class? Callers have already ruled out a non-stdlib definer.
-spec reached_through_collection(atom(), atom()) -> boolean().
reached_through_collection(ClassName, Selector) ->
    walk_hierarchy(
        ClassName,
        fun(CN, CPid, _Acc) ->
            case defines_selector_locally(CN, CPid, Selector) of
                true ->
                    Module = beamtalk_object_class:module_name_safe(CPid),
                    {halt, not is_stdlib_trait_provision(Module, Selector)};
                false ->
                    {cont, false}
            end
        end,
        false
    ).

-doc """
Return all field names including inherited, in slot order.

Reads the class row (`row_fact/2`) at each hierarchy level (BT-6234).

A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).
""".
-spec classAllFieldNames(beamtalk_class_object:t()) -> [atom()].
classAllFieldNames(Self) ->
    held_by_name(Self, fun all_named_field_names/1).

%% `classAllFieldNamesByName/1` with the receiver's own level read by name: its row, then the
%% walk from its superclass. The walk reads each level by pid, and a rename in flight has
%% unregistered the old name while the row is still under it, so a walk from the receiver
%% would find no class and answer `[]` for a live one (BT-6519). The row answers as before
%% the rename.
-spec all_named_field_names(atom()) -> [atom()].
all_named_field_names(ClassName) ->
    Own = named_fields(ClassName),
    walk_superclasses(ClassName, fun collect_fields/3, []) ++ Own.

-doc """
Same as `classAllFieldNames/1`, taking a class name directly instead of an
instance's class object — for callers that only have a `ClassName` atom
(e.g. `beamtalk_hot_reload`'s BT-3531 field-migration reconcile step, which
needs the flattened field set for a class it never has a
`#beamtalk_object{}` for). Returns `[]` for an unregistered class, same as
`walk_hierarchy/3`'s own empty-chain behavior.
""".
-spec classAllFieldNamesByName(atom()) -> [atom()].
classAllFieldNamesByName(ClassName) ->
    walk_hierarchy(ClassName, fun collect_fields/3, []).

%% One level of a field-name walk: the level's own fields go before the more-derived ones.
-spec collect_fields(atom(), pid(), [atom()]) -> {cont, [atom()]}.
collect_fields(_CN, CPid, Acc) ->
    {cont, row_fact(fields, CPid) ++ Acc}.

-doc """
Return the flattened field name → declared type map, including
inherited fields (ADR 0123 Phase 2, BT-3536).

Reuses `walk_hierarchy/3` — the same superclass-chain walk
`classAllFieldNamesByName/1` uses — reading each level's own `'field_types'`
key from `__beamtalk_meta/0` (`class_meta.rs`'s `meta_field_types_map`,
`'none'` for an untyped field). `beamtalk_shape_migration:pack/1` walks this
to grade each field's sendability tier before packing.

On a conflict (a field name declared at more than one hierarchy level, which
should not happen in practice), the more-derived class's entry wins — merge
order mirrors `classAllFieldNamesByName/1`'s "ancestor precedes subclass"
walk, with the accumulator (already-visited, more-derived levels) taking
precedence in `maps:merge/2`. Dynamic classes with no `__beamtalk_meta/0`
contribute no entries at their level (same `not_available` degrade as
`classFieldNames/1`); returns `#{}` for an unregistered class.
""".
-spec classAllFieldTypesByName(atom()) -> #{atom() => beamtalk_meta_type:repr()}.
classAllFieldTypesByName(ClassName) ->
    flattened_meta_map(ClassName, field_types, fun(_Pid) -> #{} end).

-doc """
Return the flattened field name → has-default boolean map, including
inherited fields (ADR 0123 Phase 2, BT-3536).

Same walk and merge-precedence rule as `classAllFieldTypesByName/1`, reading
each level's `'field_has_default'` key (`class_meta.rs`'s
`meta_field_has_default_map`). `beamtalk_shape_migration`'s reconcile step
uses this to tell "declared with no default" (fails on a `typed` class if
still absent after the chain) from "declared with a default" (falls back to
`Module:init/1`'s default) without needing the AST.
""".
-spec classAllFieldHasDefaultByName(atom()) -> #{atom() => boolean()}.
classAllFieldHasDefaultByName(ClassName) ->
    flattened_meta_map(ClassName, field_has_default, fun(_Pid) -> #{} end).

-doc """
Return the field name -> kind (`'eager'` | `'late'`) map declared in this
class (not inherited).

Backs `@primitive "classFieldKinds"` (`Behaviour>>fieldKinds`, ADR 0124 §9/B5b)
— the instance-side counterpart to `classFieldNames/1`, reading B5a's
`'field_kinds'` key from `__beamtalk_meta/0` instead of walking the AST.
Instance side only: a class has no fields (ADR 0153).

Dynamic classes built via `beamtalk_class_builder` carry no static meta,
so they answer `'eager'` for every field they report — ClassBuilder has no
`late`-slot concept — via the same
`beamtalk_object_class_read:instance_variables_safe/1` fallback `classFieldNames/1` uses.

A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).
""".
-spec classFieldKinds(beamtalk_class_object:t()) -> #{atom() => eager | late}.
classFieldKinds(Self) ->
    held_by_name(Self, fun named_field_kinds/1).

-spec named_field_kinds(atom()) -> #{atom() => eager | late}.
named_field_kinds(ClassName) ->
    _ = beamtalk_class_registry:ensure_class_for_row(ClassName),
    case meta_for_module(beamtalk_object_class_read:named_module(ClassName)) of
        {ok, Meta} ->
            maps:get(field_kinds, Meta, #{});
        not_available ->
            Fields = beamtalk_object_class_read:named_instance_variables(ClassName),
            maps:from_list([{F, eager} || F <- Fields])
    end.

-doc """
Return the flattened field name -> kind (`'eager'` | `'late'`) map,
including inherited fields (ADR 0124 §9/B5b).

Backs `@primitive "classAllFieldKinds"` (`Behaviour>>allFieldKinds`) — the
instance-side counterpart to `classAllFieldNames/1`. Delegates to
`classAllFieldKindsByName/1` for the actual hierarchy walk.

A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).
""".
-spec classAllFieldKinds(beamtalk_class_object:t()) -> #{atom() => eager | late}.
classAllFieldKinds(Self) ->
    held_by_name(Self, fun all_named_field_kinds/1).

%% `classAllFieldKindsByName/1` with the receiver's own level read by name, as
%% `all_named_field_names/1`: the more-derived entry wins, so the receiver's own map is merged
%% last.
-spec all_named_field_kinds(atom()) -> #{atom() => eager | late}.
all_named_field_kinds(ClassName) ->
    Own = named_field_kinds(ClassName),
    maps:merge(
        walk_superclasses(ClassName, collect_meta_map(field_kinds, fun eager_field_kinds/1), #{}),
        Own
    ).

-doc """
Same as `classAllFieldKinds/1`, taking a class name directly instead of an
instance's class object — mirrors `classAllFieldNamesByName/1` /
`classAllFieldTypesByName/1`'s "by name" siblings, for callers (B9's
hot-reload keep set) that only have a `ClassName` atom.

Reuses `walk_hierarchy/3` — the same superclass-chain walk
`classAllFieldTypesByName/1` uses — reading each level's own `'field_kinds'`
key from `__beamtalk_meta/0`. Same merge-precedence rule: on a conflict (a
field redeclared at more than one hierarchy level), the more-derived
class's entry wins.

A dynamic level with no `__beamtalk_meta/0` (ClassBuilder-built) contributes
`'eager'` for every field *it* reports, via that level's own
`beamtalk_object_class_read:instance_variables_safe(ClassPid)` fallback — same degrade as
`classFieldKinds/1`. Returns `#{}` for an unregistered class.
""".
-spec classAllFieldKindsByName(atom()) -> #{atom() => eager | late}.
classAllFieldKindsByName(ClassName) ->
    flattened_meta_map(ClassName, field_kinds, fun eager_field_kinds/1).

-doc """
Test whether the selector is defined locally in this class.

Does NOT check superclasses — local containment only.
Full chain walk for `canUnderstand:` is implemented in pure Beamtalk
(`Behaviour>>canUnderstand:`) on top of `classMethods/1`.

When called on a metaclass object, checks class methods instead
of instance methods.

Reads the class row: message-free, which matters for the bulk
iteration done by `SystemNavigation implementorsOf:`, and current after a live
install or removal (BT-6234).

Reads by name, as `classLocalMethods/1` does (BT-6432): a class that is gone
raises `class_not_found` (BT-6466) and the call never exits `noproc`.

A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).
""".
-spec classIncludesSelector(beamtalk_class_object:t(), atom()) -> boolean().
classIncludesSelector(Self = {?BT_METACLASS_OBJECT_TAG, _Name, _ClassPid}, Selector) ->
    %% BT-4438: a class-side ADR 0084 runtime fun is a local class method too,
    %% and the row's class selectors list it.
    lists:member(Selector, held_fact(class_selectors, Self));
classIncludesSelector(Self, Selector) ->
    lists:member(
        Selector, held_fact(instance_selectors, Self)
    ).

%% Does the class's *compiled source* define `Selector`? The refactor operations
%% (`removeSelector:`, `renameSelector:to:`) ask this to decide whether there is a
%% method to recompile away. The answer is the row (a selector the class no longer
%% lists is not compiled, whatever a stale module meta says) narrowed to what the
%% module's `__beamtalk_meta/0` lists. A class with no meta (ClassBuilder) differs
%% by side. Class side: a runtime fun (ADR 0084, a ClassBuilder `classMethods:` fun) is the only way
%% in and has no source, so the answer is the row minus runtime funs. Instance
%% side: there is no meta to narrow by, so every selector the row lists counts,
%% ClassBuilder runtime funs included.
%%
%% Reads by the class object's name, as `classIncludesSelector/2` does (BT-6443, BT-6468):
%% a class that is gone answers `false` and the call never exits `noproc`; the row is
%% answered even when `ensure_class/1` cannot reach the class, and the read may restart a
%% crashed class. The refactor operations resolve the class first
%% (`beamtalk_class_refactor:removal_target/1`), so a gone class raises `class_not_found`
%% before this is asked. A rename racing the read is followed: the read answers for the class
%% under its new name (`held_read/3`, BT-6519).
-spec compiled_includes_selector(beamtalk_class_object:t(), atom()) -> boolean().
compiled_includes_selector(Self = {?BT_METACLASS_OBJECT_TAG, _Name, _ClassPid}, Selector) ->
    held_by_name(Self, fun(ClassName) ->
        lists:member(Selector, named_fact_or_empty(class_selectors, ClassName)) andalso
            case meta_for_module(beamtalk_object_class_read:named_module(ClassName)) of
                {ok, Meta} ->
                    maps:is_key(Selector, maps:get(class_method_info, Meta, #{}));
                not_available ->
                    not beamtalk_refactor_support:has_runtime_class_fun(ClassName, Selector)
            end
    end);
compiled_includes_selector(Self, Selector) ->
    held_by_name(Self, fun(ClassName) ->
        lists:member(Selector, named_fact_or_empty(instance_selectors, ClassName)) andalso
            case meta_for_module(beamtalk_object_class_read:named_module(ClassName)) of
                {ok, Meta} -> maps:is_key(Selector, maps:get(method_info, Meta));
                not_available -> true
            end
    end).

-doc """
Return the names of fields declared in this class (not inherited).

Reads the class row (`row_fact/2`, ADR 0158).

A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).
""".
-spec classFieldNames(beamtalk_class_object:t()) -> [atom()].
classFieldNames(Self) ->
    held_by_name(Self, fun named_fields/1).

-doc "Return the name of the class as a Symbol (atom).".
-spec className(beamtalk_class_object:t()) -> atom().
className(Self) ->
    %% Not through `held_read/3`: the answer is the name itself, already resolved through
    %% every rename (`current_name/1`), and no row is read that a rename could move.
    beamtalk_class_object:current_name(Self).

-doc """
Return the metaclass object for the receiver.

ADR 0036: Replaces the sentinel atom with a real metaclass object
(`{'$beamtalk_metaclass', Name, Pid}`). Wraps the same class pid but dispatches
through the 'Metaclass' chain. No new gen_server process — virtual tag approach
from ADR 0013 continues.

Idempotent: on a metaclass object (i.e., `Metaclass class class`) it returns the
same metaclass object. This enables `Metaclass class class == Metaclass class`
(Erlang structural `==` compares the tag, name and pid).
""".
-spec classClass(beamtalk_class_object:t()) -> beamtalk_class_object:t().
classClass(Self) ->
    beamtalk_class_object:to_meta(Self).

-doc """
`Object>>isKindOf:` — answer `Receiver class includesBehaviour: Behaviour`
without messaging any class process (BT-4065).

The Beamtalk definition, `self class includesBehaviour: aClass`, sends
`includesBehaviour:`, then `inheritsFrom:` and `allSuperclasses`, to the
receiver's class object; each of those is a `gen_server:call` into that class's
process (to rule out a user class method of the same name, which `Behaviour`'s
sealing forbids) before falling through to the `Behaviour` method. Every
`isKindOf:` in the node queued on the receiver's class process.

This computes the same answer from the class table. `includesBehaviour:` is
`self == aBehaviour or: [self allSuperclasses includes: aBehaviour]`, where
`self` is `class_of_object(Receiver)` and `allSuperclasses` is
`classAllSuperclasses/1`:

* an ordinary class `C` (an instance's class): `[C's superclasses]`, as class
  objects;
* a metaclass `C class` (a class object's class): `[the metaclasses of C's
  superclasses] ++ [Class and its superclasses]`, the parallel tower grounded
  at `Class` (ADR 0036).

So for a *canonical* argument — `==` to the class or metaclass object the
registry builds for its name — the answer is `inherits_from/2` on names
(cached in `beamtalk_class_derived_cache`, invalidated on every class write):

| receiver's class | argument     | answer                         |
|------------------|--------------|--------------------------------|
| class `C`        | class `A`    | `inherits_from(C, A)`          |
| class `C`        | metaclass    | `false`                        |
| metaclass `C class` | metaclass `A class` | `inherits_from(C, A)` |
| metaclass `C class` | class `A`  | `inherits_from('Class', A)`    |

Anything else — an argument that is not a canonical class or metaclass object
(a protocol, a stale class object from a dead class process, a
package-qualified tag, a non-class value), a receiver whose class is not
registered, a future — takes the original route,
`includesBehaviour:` sent to `class_of_object(Receiver)`, so its answer
(or error) is unchanged.

One transient difference: `classAllSuperclasses/1` stops at the first
ancestor with no registered process, while `inherits_from/2` walks metadata
rows. The two disagree only while an intermediate ancestor's process has been
killed without `terminate/2` (its row survives) and before its supervisor
restarts it; this answers as if the class were still there.

A class-object receiver (`Counter isKindOf: X`) still reaches this method by a
class-side send; only the `includesBehaviour:`/`inheritsFrom:`/
`allSuperclasses` sends this used to make are gone.

**Instance fast path (BT-4221).** For a receiver that is an ordinary instance
(a primitive, a Value, an actor — anything but a class object, a metaclass or
a future), deciding the table above costs four cache lookups plus two
`class_name_for_pid` reads per call. The decision for an instance of class
`C` against a given behaviour object is a function of `(C, Behaviour)` and the
class table alone, so it is memoised in `beamtalk_class_derived_cache` under
`{is_kind_of, C, Behaviour}` — one lookup per call. Only decided answers
(both sides canonical) are cached, together with the two class pids, and a
hit is used only while both pids are alive: the same liveness rule
`canonical_class_object/1` applies, so a class process killed without a
restart still falls back to the send. Every class write (definition, reload,
restart) bumps the cache generation, which drops the entry, exactly as it
drops the `inherits_from/2` and class-object entries it was derived from.
""".
-spec objectIsKindOf(term(), term()) -> boolean().
objectIsKindOf(Receiver, Behaviour) ->
    case receiver_class_side(Receiver) of
        {instance, C} ->
            instance_is_kind_of(C, Receiver, Behaviour);
        {meta, C} ->
            case behaviour_side(Behaviour) of
                {meta, A} -> beamtalk_class_derived_cache:inherits_from(C, A);
                {class, A} -> beamtalk_class_derived_cache:inherits_from('Class', A);
                other -> is_kind_of_by_send(Receiver, Behaviour)
            end;
        other ->
            is_kind_of_by_send(Receiver, Behaviour)
    end.

-doc """
An `isKindOf:` *send* to a primitive receiver (BT-4473).

`beamtalk_message_dispatch:send/3` routes `Receiver isKindOf: Arg` here when
`Receiver` is a raw-term primitive or a `String`. The full dynamic send walks
the receiver's dispatch chain — its class's `dispatch/3`, an
`inherited_target` lookup, then `Object`'s `dispatch/3` — to arrive at
`Object>>isKindOf:`, i.e. `objectIsKindOf/2`, whose answer is one more
derived-cache lookup.

Here one lookup answers both questions: under `{primitive_is_kind_of, C,
Behaviour}` the derived cache keeps the decided `objectIsKindOf/2` answer for
an instance of `C`, recorded only when nothing on `C`'s chain overrides
`isKindOf:` (no compiled method below `Object`,
`beamtalk_default_method:owner/2`), and validated on every hit by the same
class-pid liveness check the `is_kind_of` entry uses. Every class write flushes it. Anything else — an override, an
unpublished chain, an argument that is not a canonical class or metaclass
object — takes the ordinary primitive send.
""".
-spec primitiveIsKindOf(term(), term()) -> term().
primitiveIsKindOf(Receiver, Behaviour) when
    ?IS_CLASS_OBJECT(Behaviour); ?IS_METACLASS_OBJECT(Behaviour)
->
    C = beamtalk_primitive:class_of(Receiver),
    case
        beamtalk_class_derived_cache:fetch(
            {primitive_is_kind_of, C, Behaviour},
            fun() -> decide_primitive_is_kind_of(C, Behaviour) end,
            fun primitive_kind_of_valid/1
        )
    of
        {kind_of, Answer, _, _} -> Answer;
        _SendIt -> beamtalk_primitive:send(Receiver, 'isKindOf:', [Behaviour])
    end;
primitiveIsKindOf(Receiver, Behaviour) ->
    beamtalk_primitive:send(Receiver, 'isKindOf:', [Behaviour]).

-doc """
Runtime test behind a `binding :: Class` match arm where `Class` has subclasses
(BT-4319, ADR 0107 Phase B): is `Value`'s class `Class` or a (transitive)
subclass of it?

Answers `Value isKindOf: Class` for an instance of any representation, from the
class table (`beamtalk_class_derived_cache:inherits_from/2`), without sending a
message: a match arm must not run user code or call into a class process. An
unregistered class name answers `false`.

A future handle (FFI-only, BT-5909) answers `false`: it has no class and is
never awaited, so a pending or rejected future never blocks or raises inside an
arm test (the same as an exact-class arm). `isKindOfNamed/3` answers
`undecided` for it instead, so `isKindOf:` may differ from a match arm for this
FFI-only value.
""".
-spec valueIsKindOfClass(term(), atom()) -> boolean().
valueIsKindOfClass({beamtalk_future, _}, Class) when is_atom(Class) ->
    false;
valueIsKindOfClass(Value, Class) when is_atom(Class) ->
    beamtalk_class_derived_cache:inherits_from(beamtalk_primitive:class_of(Value), Class).

-doc """
`Receiver isKindOf: Behaviour` where `Behaviour` is a class literal the
compiler resolved to a sealed built-in with an exact representation test
(BT-4473), and `TestAnswer` is that test applied to `Receiver` — the same test
a `binding :: Class` match arm uses, from the shared routing fixture.

For a plain value — anything but an actor, class object or supervisor handle,
a future (any tuple headed by one of those reserved tags), or a map the
runtime treats as tagged (`beamtalk_tagged_map:is_tagged/1`) — the class is one
of the stdlib's built-ins. So while no class other than `Object` has ever
defined `isKindOf:`
(`beamtalk_default_method:overridden_anywhere/1`, which also covers code
compiled against an older stdlib), the send would run `Object>>isKindOf:`, and
its answer is `TestAnswer`: a value passes the test exactly when its class is
`Behaviour` or one of its (stdlib, sealed) subclasses. Everything else takes
the ordinary send, unchanged.

The compiled caller (BT-4764) answers inline when the receiver's test passes
and, for a receiver that is neither a tuple nor a map, when it fails; it checks
that the class process is alive first, and takes the plain send (which raises
`class_not_found` for a dead class) otherwise. This function is the cold path
for tuple and map receivers and for strategies that cannot prove a plain value.
It does not look at `Behaviour` on its plain-value branch.
""".
-spec isKindOfBuiltin(term(), term(), boolean()) -> term().
isKindOfBuiltin(Receiver, Behaviour, TestAnswer) ->
    kind_of_builtin(
        Receiver,
        Behaviour,
        TestAnswer,
        beamtalk_default_method:overridden_anywhere('isKindOf:')
    ).

-doc """
`Receiver isKindOf: <user class literal named Name>` (BT-4757, BT-4769): the
answer when it can be given by name, else `undecided`.

The compiled caller has already checked that no class other than `Object` has
defined `isKindOf:` (the override flag, read on every execution, ADR 0142 §2)
and that `Name`'s class process is alive (BT-4768); on `undecided` it builds
the class reference and takes the ordinary send, so this function never needs
the reference. While nothing overrides `isKindOf:` the send would run
`objectIsKindOf/2`; for an ordinary instance that is `inherits_from(Class,
Name)` on the class table, answered here directly by name: no class-object
cache key. A class-object or metaclass receiver, a future, a class that is not
in the class table, or one that does not inherit `Object` (a `ProtoObject`
proxy forwarding `doesNotUnderstand:` never runs `Object>>isKindOf:`) answers
`undecided`.

One `beamtalk_class_derived_cache:fetch/2` per call, keyed `{is_kind_of_named,
Class, Name}`, holds that verdict (`true`, `false` or `undecided`); every class
write drops it, so a reloaded superclass is seen at once. An unregistered
class is never cached.

Strict (BT-4768): a dead process raises exactly as the send always did. The
caller's probe covers `Name`'s class process; here the receiver's side is
checked on every call: an actor whose process is dead, or an instance whose
class process is dead or unregistered, answers `undecided`, and the send
raises.
""".
-spec isKindOfNamed(term(), atom()) -> boolean() | undecided.
isKindOfNamed(Receiver, Name) ->
    isKindOfNamed(Receiver, Name, beamtalk_class_registry:whereis_class(Name)).

-doc """
`isKindOfNamed/2` with the registered pid of `Name`'s class process already in
hand (BT-4754): the compiled caller's liveness probe (`whereis`, BT-4768) is
the one class lookup of the call. `NamePid` is that probe's answer; when the
receiver's own class is `Name` (the common case) it is also the proof that the
receiver's class process is alive, so nothing is looked up again. A receiver
of another class still has its class process checked, and `undefined` (no
registered process) answers `undecided` for a receiver of class `Name`.

The hit path is this one function plus the cache fetch: a Value or primitive
takes no `receiver_class_side/1` hop, and the liveness checks are inline.
""".
-spec isKindOfNamed(term(), atom(), pid() | undefined) -> boolean() | undecided.
isKindOfNamed({beamtalk_future, _}, _Name, _NamePid) ->
    %% An FFI-only future handle (BT-5909) is `undecided` here, so `isKindOf:`
    %% falls back to a real send, which sees a `Future` (BT-6887). A match arm
    %% (`valueIsKindOfClass/2`) answers `false` for it. The two paths differ
    %% only for this FFI-only value.
    undecided;
isKindOfNamed(Receiver, _Name, _NamePid) when
    ?IS_CLASS_OBJECT(Receiver); ?IS_METACLASS_OBJECT(Receiver)
->
    %% A class or metaclass receiver's class is a metaclass: decided by a send.
    undecided;
isKindOfNamed(#beamtalk_object{pid = Pid} = Receiver, Name, NamePid) ->
    case receiver_class_side(Receiver) of
        {instance, C} ->
            Alive =
                (not (is_pid(Pid) andalso node(Pid) =:= node()) orelse is_process_alive(Pid)) andalso
                    class_alive(C, Name, NamePid),
            kind_of_named_verdict(Alive, C, Name);
        _ ->
            undecided
    end;
isKindOfNamed(Receiver, Name, NamePid) ->
    C = beamtalk_primitive:class_of(Receiver),
    kind_of_named_verdict(class_alive(C, Name, NamePid), C, Name).

-spec kind_of_named_verdict(boolean(), atom(), atom()) -> boolean() | undecided.
kind_of_named_verdict(true, C, Name) ->
    beamtalk_class_derived_cache:fetch(
        {is_kind_of_named, C, Name}, fun() -> decide_kind_of_named(C, Name) end
    );
kind_of_named_verdict(false, _C, _Name) ->
    undecided.

%% `C`'s registered class process is alive. The caller's probe already looked
%% `Name` up, so for `C =:= Name` its answer stands (BT-4754).
-spec class_alive(atom(), atom(), pid() | undefined) -> boolean().
class_alive(Name, Name, NamePid) ->
    is_pid(NamePid);
class_alive(C, _Name, _NamePid) ->
    is_pid(beamtalk_class_registry:whereis_class(C)).

%% The cached verdict of `isKindOfNamed/2` for an instance of `C`, from the
%% class table alone (the registry's own walk, so one cache entry answers the
%% whole call).
-spec decide_kind_of_named(atom(), atom()) -> {cache | nocache, boolean() | undecided}.
decide_kind_of_named(C, Name) ->
    case beamtalk_class_metadata:lookup_superclass(C) of
        not_found ->
            {nocache, undecided};
        {ok, _} ->
            case beamtalk_class_registry:inherits_from(C, 'Object') of
                true -> {cache, beamtalk_class_registry:inherits_from(C, Name)};
                false -> {cache, undecided}
            end
    end.

-ifdef(TEST).
%% `isKindOfNamed/2` plus the send it falls back to, with the node-wide
%% override flag passed in, for tests.
-spec kind_of_named(term(), term(), atom(), boolean()) -> term().
kind_of_named(Receiver, Behaviour, Name, false) ->
    case isKindOfNamed(Receiver, Name) of
        undecided -> beamtalk_message_dispatch:send(Receiver, 'isKindOf:', [Behaviour]);
        Answer -> Answer
    end;
kind_of_named(Receiver, Behaviour, _Name, true) ->
    beamtalk_message_dispatch:send(Receiver, 'isKindOf:', [Behaviour]).
-endif.

%% `isKindOfBuiltin/3` with the node-wide override flag passed in, so tests
%% can check both branches whatever the flag holds in their node.
-spec kind_of_builtin(term(), term(), boolean(), boolean()) -> term().
kind_of_builtin(Receiver, Behaviour, TestAnswer, Overridden) ->
    case not Overridden andalso plain_value(Receiver) of
        true -> TestAnswer;
        false -> beamtalk_message_dispatch:send(Receiver, 'isKindOf:', [Behaviour])
    end.

%% A value whose class is a stdlib built-in reached without dispatch to user
%% code: not a tuple headed by one of the routing fixture's reserved tags other
%% than `String`'s (an actor or class object, a supervisor handle, a future,
%% whatever its size) and not a map the runtime treats as tagged (a Value, an
%% Object-kind instance, a `'__class_mod__'` map, the native proxy). Pinned to
%% the fixture's `reserved_tuple_tags` by
%% `beamtalk_tagged_map_routing_conformance_tests`.
-spec plain_value(term()) -> boolean().
plain_value(Tuple) when is_tuple(Tuple), tuple_size(Tuple) >= 1 ->
    not lists:member(element(1, Tuple), [
        beamtalk_object,
        beamtalk_supervisor,
        beamtalk_future,
        ?BT_CLASS_OBJECT_TAG,
        ?BT_METACLASS_OBJECT_TAG
    ]);
plain_value(Map) when is_map(Map) ->
    not beamtalk_tagged_map:is_tagged(Map);
plain_value(_) ->
    true.

%% `objectIsKindOf/2`'s decided answer for an instance of `C`, when `C` runs
%% `Object>>isKindOf:`; `overridden` (cached: the next class write flushes it) when something on the chain overrides it.
-spec decide_primitive_is_kind_of(atom(), beamtalk_class_object:t()) ->
    {cache, {kind_of, boolean(), pid(), pid()} | overridden} | {nocache, undecided}.
decide_primitive_is_kind_of(C, Behaviour) ->
    case beamtalk_default_method:owner(C, 'isKindOf:') of
        'Object' -> decide_instance_is_kind_of(C, Behaviour);
        unpublished -> {nocache, undecided};
        _Override -> {cache, overridden}
    end.

-spec primitive_kind_of_valid({kind_of, boolean(), pid(), pid()} | overridden) -> boolean().
primitive_kind_of_valid(overridden) -> true;
primitive_kind_of_valid(Decided) -> kind_of_pids_alive(Decided).

%% The memoised decision for an instance of class `C` (see the doc above):
%% the `class C` rows of the table.
-spec instance_is_kind_of(atom(), term(), term()) -> term().
instance_is_kind_of(C, Receiver, Behaviour) when
    ?IS_CLASS_OBJECT(Behaviour); ?IS_METACLASS_OBJECT(Behaviour)
->
    case
        beamtalk_class_derived_cache:fetch(
            {is_kind_of, C, Behaviour},
            fun() -> decide_instance_is_kind_of(C, Behaviour) end,
            fun kind_of_pids_alive/1
        )
    of
        {kind_of, Answer, _, _} -> Answer;
        undecided -> is_kind_of_by_send(Receiver, Behaviour)
    end;
instance_is_kind_of(_C, Receiver, Behaviour) ->
    is_kind_of_by_send(Receiver, Behaviour).

%% Decided (and cacheable) only when `C` is a live registered class and
%% `Behaviour` is a canonical class or metaclass object.
-spec decide_instance_is_kind_of(atom(), beamtalk_class_object:t()) ->
    {cache, {kind_of, boolean(), pid(), pid()}} | {nocache, undecided}.
decide_instance_is_kind_of(C, Behaviour) ->
    BPid = beamtalk_class_object:pid(Behaviour),
    case {canonical_class_object(C), behaviour_side(Behaviour)} of
        {{?BT_CLASS_OBJECT_TAG, _, CPid}, {class, A}} ->
            {cache, {kind_of, beamtalk_class_derived_cache:inherits_from(C, A), CPid, BPid}};
        {{?BT_CLASS_OBJECT_TAG, _, CPid}, {meta, _}} ->
            {cache, {kind_of, false, CPid, BPid}};
        _ ->
            {nocache, undecided}
    end.

-spec kind_of_pids_alive({kind_of, boolean(), pid(), pid()}) -> boolean().
kind_of_pids_alive({kind_of, _, CPid, BPid}) ->
    is_process_alive(CPid) andalso is_process_alive(BPid).

%% The original `self class includesBehaviour: aClass`.
-spec is_kind_of_by_send(term(), term()) -> term().
is_kind_of_by_send(Receiver, Behaviour) ->
    beamtalk_message_dispatch:send(
        beamtalk_primitive:class_of_object(Receiver), 'includesBehaviour:', [Behaviour]
    ).

%% Which behaviour `class_of_object(Receiver)` is: `{instance, C}` for an
%% ordinary instance, whose class `C` is named by the receiver alone;
%% `{meta, Name}` for a class object or metaclass whose class is the
%% canonical metaclass of a live registered class; `other` otherwise (a
%% future, a stale or non-canonical class object).
-spec receiver_class_side(term()) -> {instance | meta, atom()} | other.
receiver_class_side({beamtalk_future, _}) ->
    other;
receiver_class_side({?BT_METACLASS_OBJECT_TAG, Name, Pid}) ->
    %% class_of_object/1 of a metaclass is the metaclass itself.
    canonical_meta(Name, Pid);
receiver_class_side({?BT_CLASS_OBJECT_TAG, Name, Pid}) ->
    %% A class object: its class is the metaclass on the same pid.
    canonical_meta(Name, Pid);
receiver_class_side(#beamtalk_object{class = Tag}) ->
    {instance, Tag};
receiver_class_side(Receiver) ->
    {instance, beamtalk_primitive:class_of(Receiver)}.

%% `{class, Name}` when `Behaviour` is `==` to the registry's class object
%% for its name, `{meta, Name}` when it is that class's metaclass object.
-spec behaviour_side(term()) -> {class | meta, atom()} | other.
behaviour_side({?BT_METACLASS_OBJECT_TAG, Name, Pid}) ->
    canonical_meta(Name, Pid);
behaviour_side({?BT_CLASS_OBJECT_TAG, Name, _Pid} = Behaviour) ->
    case canonical_class_object(Name) of
        Behaviour -> {class, Name};
        _ -> other
    end;
behaviour_side(_) ->
    other.

%% `{meta, Name}` when `Pid` is the live class `Name`'s process.
-spec canonical_meta(atom(), term()) -> {meta, atom()} | other.
canonical_meta(Name, Pid) when is_atom(Name), is_pid(Pid) ->
    case canonical_class_object(Name) of
        {?BT_CLASS_OBJECT_TAG, Name, Pid} -> {meta, Name};
        _ -> other
    end;
canonical_meta(_, _) ->
    other.

%% `beamtalk_class_registry:resolve_class_object/1` — the tuple a class
%% reference, `class_of_object/1` and `classAllSuperclasses/1` all build —
%% memoised. A class (re)start rewrites its metadata row, which invalidates
%% the entry; the liveness check covers a class process killed without a
%% restart (its registered name is gone, so the registry answers `undefined`).
-spec canonical_class_object(atom()) -> beamtalk_class_object:t() | undefined.
canonical_class_object(Name) ->
    beamtalk_class_derived_cache:fetch(
        {class_object, Name},
        fun() ->
            case beamtalk_class_registry:resolve_class_object(Name) of
                undefined -> {nocache, undefined};
                Obj -> {cache, Obj}
            end
        end,
        fun({?BT_CLASS_OBJECT_TAG, _Name, Pid}) -> is_process_alive(Pid) end
    ).

-doc """
Return the class documentation string, or nil if none set.

ADR 0033: Runtime-embedded documentation.
The class gen_server stores `none` internally; we return `nil` for Beamtalk.

A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).
""".
-spec classDoc(beamtalk_class_object:t()) -> beamtalk_string:t() | 'nil'.
classDoc(Self) ->
    case held_by_name(Self, fun named_class_doc/1) of
        %% BT-4173: `doc: nil` stores the atom `nil`; unset is `none`.
        none -> nil;
        nil -> nil;
        %% Docs store raw (compile-time) or tagged (set_doc) — normalize
        %% to a String at the read boundary.
        {beamtalk_string, _} = Tagged -> Tagged;
        Doc when is_binary(Doc) -> beamtalk_primitive:string_from_binary(Doc)
    end.

-spec named_class_doc(atom()) -> term().
named_class_doc(ClassName) ->
    _ = beamtalk_class_registry:ensure_class_for_row(ClassName),
    beamtalk_object_class_read:named_class_doc(ClassName).

-doc """
Set the class documentation string.

ADR 0033: Post-hoc setter for class-level doc.
""".
-spec classSetDoc(beamtalk_class_object:t(), binary()) -> beamtalk_class_object:t().
classSetDoc(Self, DocBinary) ->
    %% An edit, not a read: it acts on the class the name holds now (`current_class_pid/1`)
    %% and does not follow a racing rename (`held_read/2` is for reads, BT-6519).
    ClassPid = beamtalk_refactor_support:current_class_pid(Self),
    ok = beamtalk_refactor_support:refuse_in_own_class_process(ClassPid, 'doc:'),
    ok = documented(Self, beamtalk_class_registrar:set_doc(class_name_of(ClassPid), DocBinary)),
    Self.

-doc """
Set the documentation string for a specific method selector.

ADR 0033: Post-hoc setter for method-level doc.
""".
-spec classSetMethodDoc(beamtalk_class_object:t(), atom(), binary()) -> beamtalk_class_object:t().
classSetMethodDoc(Self, Selector, DocBinary) ->
    %% An edit, not a read, as `classSetDoc/2`.
    ClassPid = beamtalk_refactor_support:current_class_pid(Self),
    ok = beamtalk_refactor_support:refuse_in_own_class_process(ClassPid, 'setDocForMethod:to:'),
    ok = documented(
        Self,
        beamtalk_class_registrar:set_method_doc(class_name_of(ClassPid), Selector, DocBinary)
    ),
    Self.

-spec class_name_of(pid()) -> atom().
class_name_of(ClassPid) ->
    beamtalk_object_class_read:class_name_safe(ClassPid).

%% The class was removed between the look-up and the edit.
-spec documented(beamtalk_class_object:t(), ok | {error, term()}) -> ok.
documented(_Self, ok) ->
    ok;
documented(Self, {error, class_not_found}) ->
    beamtalk_refactor_support:raise_class_not_found(beamtalk_class_object:name(Self));
documented(Self, {error, Reason}) ->
    beamtalk_error:raise(
        beamtalk_class_registrar:request_error(beamtalk_class_object:name(Self), Reason)
    ).

-doc """
Get the documentation string for a specific method selector, or nil.

Completes the documentation API symmetry on Behaviour.
Returns the doc binary if set, nil if the method does not exist or has no
documentation. Walks the superclass chain via beamtalk_method_resolver.

A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).
""".
-spec classDocForMethod(beamtalk_class_object:t(), atom()) -> beamtalk_string:t() | 'nil'.
classDocForMethod(Self, Selector) ->
    %% By name (BT-6479): a class that is gone has no method to document.
    Method = held_by_name(Self, fun(ClassName) ->
        ClassPid = beamtalk_class_registry:ensure_class(ClassName),
        is_pid(ClassPid) andalso beamtalk_method_resolver:resolve(ClassPid, Selector)
    end),
    case Method of
        false ->
            nil;
        nil ->
            nil;
        MethodObj when is_map(MethodObj) ->
            %% BT-4173: normalize like classDoc/1 (see above).
            case maps:get('__doc__', MethodObj, nil) of
                nil -> nil;
                {beamtalk_string, _} = Tagged -> Tagged;
                Doc when is_binary(Doc) -> beamtalk_primitive:string_from_binary(Doc)
            end
    end.

-doc """
Remove this class from the system, performing full cleanup.

Implements `removeFromSystem` for class objects (Smalltalk convention).

Delegates to `remove_class_recorded/1`, which runs the by-name removal after
extracting the class name.
""".
-spec classRemoveFromSystem(beamtalk_class_object:t()) -> 'nil'.
classRemoveFromSystem(Self) ->
    _ = remove_class_recorded(Self),
    nil.

-doc """
`classRemoveFromSystem/1`, answering the seq of the `remove-class` ChangeLog
entry the removal appended, or `undefined` when it appended none (no
workspace, a failed append, or a class whose pending entries were retired
instead). The `remove-class` op reads that entry's `flushable` flag by this
seq, so it never reads another session's entry (BT-5819).
""".
-spec remove_class_recorded(beamtalk_class_object:t()) -> non_neg_integer() | undefined.
remove_class_recorded(Self) ->
    remove_class_recorded(Self, beamtalk_refactor_support:current_author_context()).

-doc """
`remove_class_recorded/1` for an author the caller already holds (ADR 0157).
""".
-spec remove_class_recorded(beamtalk_class_object:t(), beamtalk_refactor_support:author()) ->
    non_neg_integer() | undefined.
remove_class_recorded(Self, Author) ->
    {ClassName, ClassPid} = beamtalk_refactor_support:current_class(Self),
    ok = beamtalk_refactor_support:refuse_in_own_class_process(ClassPid, removeFromSystem),
    remove_class_by_name_recorded(ClassName, Author).

-doc """
Remove a class from the system by name, performing full cleanup.

Programmatic variant of removeFromSystem — used by the MCP/REPL
unload op so workspace code can trigger removal without a Beamtalk object.

Safety checks (raises errors for):
  - Class not found in registry
  - Stdlib classes (module name starts with `bt@stdlib@`)
  - Classes with direct subclasses (must remove children first)

Cleanup sequence:
  1. Stop all live actors of this class (found by the process scan)
  2. Stop the class's constructor owner, with what its constructors made (ADR 0167 §4)
  3. Stop the class gen_server (`beamtalk_class_registrar` removes what it held); for a
     class that is down (BT-6480), remove its dead registration instead
  4. Purge the BEAM module (code:soft_purge + code:delete)
  5. Purge derived registries — xref, protocol registry,
     compiler cache, workspace class_sources (via
     beamtalk_class_lifecycle:class_removed/2)
  6. Notify the workspace layer / REPL sessions (publish_class_removed/2)
""".
-spec classRemoveFromSystemByName(atom()) -> 'nil'.
classRemoveFromSystemByName(ClassName) ->
    _ = remove_class_by_name_recorded(
        ClassName, beamtalk_refactor_support:current_author_context()
    ),
    nil.

-spec remove_class_by_name_recorded(atom(), beamtalk_refactor_support:author()) ->
    non_neg_integer() | undefined.
remove_class_by_name_recorded(ClassName, Author) ->
    ok = beamtalk_refactor_support:refuse_in_own_constructor(ClassName, removeFromSystem),
    ok = beamtalk_refactor_support:require_class_capability(
        removeFromSystem, ClassName, <<"removeFromSystem">>
    ),
    %% BT-5743: the whole removal, through dropping the stored source, is one
    %% edit of the workspace's single writer, so a method save or load of it runs
    %% wholly before (and is removed) or after (and finds no class), never
    %% re-installing the class after it was removed.
    beamtalk_workspace_callback:with_class_edit_lock(ClassName, fun() ->
        remove_from_system_locked(ClassName, Author)
    end).

-spec remove_from_system_locked(atom(), beamtalk_refactor_support:author()) ->
    non_neg_integer() | undefined.
remove_from_system_locked(ClassName, Author) ->
    remove_recovered(ClassName, beamtalk_class_registry:recover_class(ClassName), Author).

-spec remove_recovered(atom(), {ok, pid()} | {error, term()}, beamtalk_refactor_support:author()) ->
    non_neg_integer() | undefined.
remove_recovered(ClassName, Recovered, Author) ->
    case Recovered of
        {error, {restart_limit, _, _, _}} ->
            %% The class exists but is not restarted again (BT-6254): it is down, and
            %% removing it is the way out (BT-6480).
            remove_down_class(ClassName, Author);
        {error, _} ->
            beamtalk_refactor_support:raise_class_not_found(ClassName);
        {ok, ClassPid} ->
            ok = beamtalk_refactor_support:require_class_responsive(
                ClassPid, ClassName, removeFromSystem
            ),
            Module = beamtalk_object_class:module_name_safe(ClassPid),
            remove_class(ClassName, Module, {live, ClassPid}, Author)
    end.

-doc """
The removal of a class, live or down (BT-6480), so the two paths cannot drift apart: the
safety checks, the actor scan and stop, the unload of the BEAM module and the registry
purge are one sequence, in one order: stop (or remove the dead rows), unload the module,
then announce, so a failed unload announces nothing. `Target` is `{live, ClassPid}` or
`down` (the process is dead and the restart limit is spent). A down class has no process
to stop; its rows go through
`beamtalk_object_class_teardown:remove_dead_class_registration/3` (`silent`), which also
clears the restart history (`beamtalk_class_restart_limit`, the only budget). Never a call
to the class monitor from that teardown (BT-6481).

A define that revives the class meanwhile does not win (a define does not take the class
edit lock): the removal runs again on the revived class (BT-6493), whether the define
registered it before the teardown (`{alive, _}`) or after it, before the module was
unloaded (the check after the unload). The rerun holds the first pass's removal mark
(BT-6497), so a caller waiting for the removal (`beamtalk_class_removal:await/1`) is woken
once, when the last pass returns. The check is the last step before the announcement,
so the pass that announces is the one that saw no class. A define whose registration lands
after that check is not undone: its class process stays. Accepted (BT-6493): the purge
and the announcement are keyed by name, so that class's derived facts (xref, workspace
class sources) are purged and `ClassRemoved` is announced for it, and if the define loaded
its module before the unload, that module was unloaded under it, so the class answers
`undef` to a send; the next define restores both. The rerun is not bounded: a define that
registers the name again on every pass keeps the removal running, as only a person's
repeated defines can. A removal that finds nothing to remove because another teardown removed the
registration after `recover_class/1` raises `class_not_found` (though this call has
already unwatched the class and stopped its instances) and announces nothing: that
teardown announced `ClassRemoved`, so it is announced once per removed class. That teardown
does not unload the BEAM module, so a class built from a module (not a module-less
`ClassBuilder` class, the one the racing teardown serves) can leave it loaded then.
""".
-spec remove_class(atom(), atom(), {live, pid()} | down, beamtalk_refactor_support:author()) ->
    non_neg_integer() | undefined.
remove_class(ClassName, Module, Target, Author) ->
    ok = require_removable(ClassName, Module),
    %% Snapshot the class's current full source and its on-disk flushability
    %% classification BEFORE any teardown step below runs:
    %% `beamtalk_class_lifecycle:class_removed/2` purges the very class_sources entry and
    %% class-registry pid this reads.
    ClassNameBin = atom_to_binary(ClassName, utf8),
    RemovalSnapshot = beamtalk_refactor_support:capture_class_removal_snapshot(ClassNameBin),
    %% BT-4936: refuse while any supervisor holds a child of this class, before anything
    %% is unwatched, killed or removed. One scan serves the supervision check, the
    %% self-kill check and the stop below. Actors are not linked to their class process,
    %% so a down class can still have instances.
    ActorPids = class_actor_pids(ClassName),
    ok = refuse_if_supervised(ClassName, Module, ActorPids),
    ok = refuse_if_caller_is_instance(ClassName, ActorPids),
    %% The constructor owner is stopped below too, so it is held to the same check as the
    %% class process (`remove_recovered/3`).
    lists:foreach(
        fun(Owner) ->
            ok = beamtalk_refactor_support:require_class_responsive(
                Owner, ClassName, removeFromSystem
            )
        end,
        beamtalk_constructor_owner:owners(ClassName)
    ),
    %% BT-6427: a lazy restart that is part-way through reads this mark and stops itself.
    ok = beamtalk_class_removal:mark(ClassName),
    try
        %% BT-6485: a lazy restart that checked the mark before it was set has
        %% registered its name (or failed) before this goes on, so the stop below
        %% finds it; a later one sees the mark.
        ok = beamtalk_class_removal:await_restarts(ClassName),
        %% Stop eager crash recovery for this class before killing its actors.
        beamtalk_class_monitor:unwatch(ClassName),
        stop_class_actors(ActorPids),
        %% Before the code is unloaded: what a constructor linked may run it.
        ok = beamtalk_constructor_owner:stop_all(ClassName),
        case remove_class_process(ClassName, Module, Target) of
            {alive, _Pid} ->
                retry;
            gone ->
                %% BT-6493: the registration vanished after `recover_class/1` (another
                %% teardown removed and announced it): this removal removed nothing,
                %% so it is the removal of a class that is not there.
                beamtalk_refactor_support:raise_class_not_found(ClassName);
            _Stopped ->
                %% Fully unload the BEAM module: soft_purge removes old-slot code of
                %% a prior reload, delete moves current code to the old slot, and a
                %% second purge frees it. Actors are stopped, so no process runs old
                %% code. BT-3895: a ClassBuilder class has no module behind it, so
                %% `delete_module_code/2` accepts "no current code".
                ok = ensure_code_step(
                    ClassName, Module, soft_purge_before_delete, code:soft_purge(Module)
                ),
                ok = delete_module_code(ClassName, Module),
                ok = ensure_code_step(
                    ClassName, Module, soft_purge_after_delete, code:soft_purge(Module)
                ),
                case beamtalk_class_registry:whereis_class(ClassName) of
                    Defined when is_pid(Defined) ->
                        %% BT-6493: a define registered the class after its rows were
                        %% torn down and before (or while) the module was unloaded; a
                        %% define does not take the class edit lock. Nothing is
                        %% announced for this pass: the removal runs again on the
                        %% defined class (stop, unload) and announces once, last.
                        retry;
                    undefined ->
                        %% Purge every derived registry (xref, protocol registry,
                        %% compiler cache, workspace class_sources), then notify the
                        %% workspace and REPL.
                        ok = announce_removal(Target, ClassName, Module),
                        beamtalk_refactor_support:log_class_removal(
                            ClassNameBin, RemovalSnapshot, Author
                        )
                end
        end
    of
        %% BT-6497: the rerun holds this removal's mark, so a waiter
        %% (`beamtalk_class_removal:await/1`) never sees the class unmarked between passes.
        %% The rerun is not a tail call: the first `unmark` to run, once the last pass is
        %% done, clears the mark and wakes the waiters; each outer one finds no row.
        %% One frame per pass is accepted; a pass only repeats while a define keeps
        %% reviving the class.
        retry -> rerun_removal(ClassName, Author);
        Seq -> Seq
    after
        beamtalk_class_removal:unmark(ClassName)
    end.

%% The rerun of a removal on a class a define revived (BT-6493), under the mark the removal
%% still holds (BT-6497). The mark refuses every restart, this one's too: a revived class that
%% died since has its dead rows removed as a down class's are. Every other answer is the
%% first pass's.
-spec rerun_removal(atom(), beamtalk_refactor_support:author()) -> non_neg_integer() | undefined.
rerun_removal(ClassName, Author) ->
    case beamtalk_class_registry:recover_class(ClassName) of
        {error, {class_being_removed, _}} -> remove_down_class(ClassName, Author);
        Recovered -> remove_recovered(ClassName, Recovered, Author)
    end.

%% Stop the class gen_server (`beamtalk_class_registrar` removes what it held) or, for a
%% down class, remove its dead registration without announcing it. `{alive, Pid}` says the
%% class was revived meanwhile. Once the row is gone, the removal records that it dropped it
%% (`beamtalk_class_removal:row_dropped/1`): from then on a read that overlapped the removal
%% answers the class gone, and a removal that raised before this point removed nothing
%% (BT-6518).
-spec remove_class_process(atom(), atom(), {live, pid()} | down) ->
    ok | gone | {alive, pid()}.
remove_class_process(ClassName, _Module, {live, ClassPid}) ->
    ok = stop_class_gen_server(ClassName, ClassPid),
    beamtalk_class_removal:row_dropped(ClassName);
remove_class_process(ClassName, Module, down) ->
    case beamtalk_object_class_teardown:remove_dead_class_registration(ClassName, Module, silent) of
        {alive, _} = Revived ->
            Revived;
        {error, Reason} ->
            %% Nothing is unloaded or announced, and the user can remove the class again. (A
            %% registrar killed right after it dropped the row leaves only the module: then
            %% the class is not found any more.)
            beamtalk_error:raise(beamtalk_class_registrar:request_error(ClassName, Reason));
        Dropped ->
            ok = beamtalk_class_removal:row_dropped(ClassName),
            Dropped
    end.

%% The registry purge and the workspace notification, after the module is unloaded, so a
%% failed unload announces nothing. A down class's announcement also flushes the derived
%% facts and announces `ClassRemoved`.
-spec announce_removal({live, pid()} | down, atom(), atom()) -> ok.
announce_removal({live, _}, ClassName, Module) ->
    ok = beamtalk_class_lifecycle:class_removed(ClassName, Module),
    publish_class_removed(ClassName, Module);
announce_removal(down, ClassName, Module) ->
    beamtalk_object_class_teardown:announce_dead_class_removed(ClassName, Module).

-doc """
The safety checks of a removal, for a live class and for a down one alike: refuse a
stdlib class and a class with direct subclasses, raising a structured error.
""".
-spec require_removable(atom(), atom()) -> ok.
require_removable(ClassName, Module) ->
    case is_stdlib_module_name(Module) of
        true ->
            Error0 = beamtalk_error:new(runtime_error, ClassName),
            Error1 = beamtalk_error:with_message(
                Error0,
                iolist_to_binary([
                    <<"Cannot remove stdlib class '">>,
                    atom_to_binary(ClassName, utf8),
                    <<"'">>
                ])
            ),
            Error2 = beamtalk_error:with_hint(
                Error1,
                <<"Stdlib classes are protected and cannot be removed.">>
            ),
            beamtalk_error:raise(Error2);
        false ->
            case beamtalk_class_registry:direct_subclasses(ClassName) of
                [] ->
                    ok;
                Subclasses ->
                    NameBins = [atom_to_binary(S, utf8) || S <- Subclasses],
                    NamesStr = iolist_to_binary(lists:join(<<", ">>, NameBins)),
                    Error0 = beamtalk_error:new(runtime_error, ClassName),
                    Error1 = beamtalk_error:with_message(
                        Error0,
                        iolist_to_binary([
                            <<"Cannot remove class '">>,
                            atom_to_binary(ClassName, utf8),
                            <<"'; it has subclasses">>
                        ])
                    ),
                    Error2 = beamtalk_error:with_hint(
                        Error1,
                        iolist_to_binary([<<"Remove subclasses first: ">>, NamesStr])
                    ),
                    beamtalk_error:raise(Error2)
            end
    end.

-doc """
`removeFromSystem` of a class that is down: its process is dead and its restart limit is
spent (BT-6480). The class is removed, not refused with the restart-limit error (BT-6254),
which stays for operations that need it running.
""".
-spec remove_down_class(atom(), beamtalk_refactor_support:author()) ->
    non_neg_integer() | undefined.
remove_down_class(ClassName, Author) ->
    Module = beamtalk_object_class_read:named_module(ClassName),
    remove_class(ClassName, Module, down, Author).

-doc """
Return the source file path for this class, or nil if not set.

Reads `beamtalk_source` module attribute embedded at compile time.
This is the definitive source-of-truth (survives workspace restarts).
Returns nil for stdlib/bootstrap/ClassBuilder-created classes.

A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).
""".
-spec classSourceFile(beamtalk_class_object:t()) -> beamtalk_string:t() | 'nil'.
classSourceFile(Self) ->
    ModuleName = held_by_name(Self, fun(ClassName) ->
        _ = beamtalk_class_registry:ensure_class_for_row(ClassName),
        beamtalk_object_class_read:named_module(ClassName)
    end),
    %% BT-4173: the source path is text — answer a String (other
    %% `source_file_from_module/1` callers keep the raw bytes they need).
    case beamtalk_reflection:source_file_from_module(ModuleName) of
        nil -> nil;
        Path -> beamtalk_primitive:string_from_binary(Path)
    end.

-doc """
Recompile from sourceFile and hot-swap the BEAM module.

ADR 0040 Phase 2.
Raises an error if sourceFile is nil (stdlib / dynamic class).
Delegates compilation to the registered workspace callback
(`beamtalk_workspace_callback:reload_class_file/2`, implemented by
`beamtalk_workspace_callback_impl`), so beamtalk_runtime keeps no compile-time
dep on beamtalk_workspace.
""".
%% ADR 0127 §11 / BT-3593: a protocol's class object is dispatched by the
%% single shared `beamtalk_protocol_object` module for EVERY protocol
%% (`beamtalk_protocol_registry:create_protocol_class/2`) — reflecting on
%% that shared dispatch module's own (internal runtime) source would never
%% find the protocol's `.bt` file, so `Greeter reload` always raised
%% `no_source_file` before this, for every protocol regardless of whether it
%% genuinely had a workspace source file. Resolve a protocol's OWN defining
%% module instead — already recorded on its registry entry at registration
%% time for exactly this purpose (see
%% `beamtalk-codegen`'s `generate_protocol_registrations`'s `module` field
%% doc, "so the runtime — and the System Browser — can resolve a protocol
%% class object's origin/source"). Falls back to the ordinary
%% `module_name_safe/1` path for a non-protocol class, or a protocol
%% registered before that field existed.
-spec protocol_or_class_module(atom(), pid()) -> atom() | undefined.
protocol_or_class_module(ClassName, ClassPid) ->
    case beamtalk_protocol_registry:is_protocol(ClassName) of
        true ->
            case beamtalk_protocol_registry:protocol_info(ClassName) of
                #{module := ModuleName} when is_atom(ModuleName) ->
                    ModuleName;
                _ ->
                    beamtalk_object_class:module_name_safe(ClassPid)
            end;
        false ->
            beamtalk_object_class:module_name_safe(ClassPid)
    end.

-spec classReload(beamtalk_class_object:t()) -> beamtalk_class_object:t().
classReload(Self) ->
    {ClassName, ClassPid} = beamtalk_refactor_support:current_class(Self),
    ok = beamtalk_refactor_support:refuse_in_own_class_process(ClassPid, reload),
    ok = beamtalk_refactor_support:require_class_capability(reload, ClassName, <<"reload">>),
    ModuleName = protocol_or_class_module(ClassName, ClassPid),
    SourceFile = beamtalk_reflection:source_file_from_module(ModuleName),
    case SourceFile of
        nil ->
            Error0 = beamtalk_error:new(no_source_file, ClassName),
            Msg = iolist_to_binary([
                atom_to_binary(ClassName, utf8),
                <<" has no source file; stdlib classes cannot be reloaded">>
            ]),
            beamtalk_error:raise(beamtalk_error:with_message(Error0, Msg));
        SourcePath ->
            %% Checked after the source-file lookup so a class with no source
            %% file keeps reporting `no_source_file` on a bare runtime.
            ok = beamtalk_capability:require_workspace(reload, ClassName),
            SourcePathStr = beamtalk_native_text:to_native(SourcePath),
            %% Demand-driven native .erl compilation before reload.
            %% Uses dynamic dispatch to avoid compile-time dep on beamtalk_workspace.
            try
                ProjectRoot = erlang:apply(
                    beamtalk_workspace_native_build, find_project_root, [SourcePathStr]
                ),
                _ = erlang:apply(
                    beamtalk_workspace_native_build,
                    maybe_recompile_native_deps,
                    [SourcePathStr, ProjectRoot]
                )
            catch
                error:undef -> ok
            end,
            case beamtalk_workspace_callback:reload_class_file(SourcePathStr, ClassName) of
                {ok, _Classes} ->
                    Self;
                {error, no_workspace} ->
                    beamtalk_capability:raise_no_workspace(reload, ClassName);
                {error, {class_not_found, _, Path, Defined}} ->
                    Error0 = beamtalk_error:new(reload_failed, ClassName),
                    DefinedStr = lists:join(<<", ">>, [list_to_binary(D) || D <- Defined]),
                    Msg = iolist_to_binary([
                        atom_to_binary(ClassName, utf8),
                        <<" is no longer defined in ">>,
                        beamtalk_native_text:from_native(Path),
                        <<" (found: ">>,
                        DefinedStr,
                        <<")">>
                    ]),
                    beamtalk_error:raise(
                        beamtalk_error:with_message(Error0, Msg)
                    );
                %% ADR 0127 §11 / BT-3593: the protocol-reload fan-out
                %% already raises an already-structured `#beamtalk_error{}`
                %% (stdlib refusal, or "rejected — names every failing
                %% user") — re-raise it with its message intact (plus receiver
                %% and selector context, BT-5882) rather than re-wrapping it
                %% inside a generic "Reload failed: ~p" message, which would
                %% bury that carefully-composed text behind a raw `~p` dump
                %% of the record.
                {error, #beamtalk_error{} = StructuredError} ->
                    beamtalk_refactor_support:raise_in_context(
                        StructuredError, ClassName, reload, undefined
                    );
                {error, Reason} ->
                    Error0 = beamtalk_error:new(reload_failed, ClassName),
                    Msg = beamtalk_error:format_text("Reload failed: ~tp", [
                        Reason
                    ]),
                    beamtalk_error:raise(beamtalk_error:with_message(Error0, Msg))
            end
    end.

%%====================================================================
%% ADR 0123 §1/§3: Shape versioning
%%====================================================================

-doc """
Return the class's declared shape version — the compiled `shapeVersion: N`
header clause or the `ClassBuilder shapeVersion:` builder keyword, default
`1` (ADR 0123 §1). Reads the `shape_version` flag of the row the class publishes
(`beamtalk_object_class:shape_version/1`), not `__beamtalk_meta/0`
directly — same as `classDoc`/`classIsSealed`-shaped reflection above: the
registrar publishes it from meta-then-ClassInfo (see `beamtalk_class_facts:new/2`), so this
answers correctly for a compiled class *and* a `ClassBuilder`-registered dynamic one
with no `__beamtalk_meta/0` at all. The class is the one the object's name holds now
(`beamtalk_refactor_support:current_class_pid/1`), so a stale object reads the class that
took over its name and `class_not_found` is raised when none holds it. A rename racing the
read is followed: the read answers for the class under its new name (`held_read/2`, BT-6519).
""".
-spec classShapeVersion(beamtalk_class_object:t()) -> pos_integer().
classShapeVersion(Self) ->
    held_read(Self, fun(ClassName) ->
        case beamtalk_class_registry:ensure_class(ClassName) of
            undefined -> gone;
            ClassPid -> {ok, beamtalk_object_class:shape_version(ClassPid)}
        end
    end).

-doc """
The registered name of the class behind a class or metaclass object, or `nil`
once that class has been removed (`Behaviour liveName`, BT-6291, ADR of
SystemNavigation native wrappers D8).

Never sends a message to the class process: it reads the pid's reverse-index
row (`beamtalk_object_class_read:class_name_or_undefined/1`, pure ETS), which
`terminate/2` deletes on a deliberate removal. Like `className/1` (which
reads the object's current name, BT-6479) it cannot exit; unlike it, it answers `nil`
for a removed class, from the moment the removal drops the class's row. A crashed class keeps its row until it is removed, so it still
answers its name (BT-4552). Called directly, a class object whose pid is on
another node answers `nil` (the row table is node-local; BT-5192). A message
send never gets there: dispatch resolves a foreign class object by name on
this node first (ADR 0126 §5). A metaclass answers its class's name, without
` class`.
""".
-spec classLiveName(beamtalk_class_object:t()) -> atom() | 'nil'.
classLiveName(Self) ->
    %% Not through `held_read/3`: this asks the process the object holds, by pid, for the
    %% name it runs under now (ADR 0126 §5), so no name is resolved that a rename could move.
    beamtalk_object_class_read:live_name(beamtalk_class_object:pid(Self)).

-doc """
Run the whole `migrateFromVN:` chain from `FromVersion` to this class's
current `shapeVersion`, then reconcile against its declared fields — the
Beamtalk surface (`Behaviour >> migrateShape:from:`, ADR 0123 §3) of
`beamtalk_shape_migration:migrate/3`, the exact call `code_change/3` makes
on hot reload, so a chain is testable at the REPL before any live instance
depends on it. Raises the underlying `#beamtalk_error{}` (`class_not_found`
or `shape_migration_failed`) on failure.
""".
-spec classMigrateShapeFrom(beamtalk_class_object:t(), map(), pos_integer()) -> map().
classMigrateShapeFrom(Self, Fields, FromVersion) when
    is_map(Fields), is_integer(FromVersion), FromVersion > 0
->
    %% Not through `held_read/3`: the migration runs the class's own `migrateFromVN:` methods,
    %% and a read that follows a rename runs again on the new name, which would run them twice.
    %% A rename racing it answers `class_not_found`, as before (BT-6519).
    ClassName = beamtalk_class_object:current_name(Self),
    case beamtalk_shape_migration:migrate(ClassName, FromVersion, Fields) of
        {ok, NewFields, _ToVersion} -> NewFields;
        {error, Err} -> beamtalk_error:raise(Err)
    end.

%%% ============================================================================
%%% Protocol Query Primitives (ADR 0068 Phase 2c)
%%% ============================================================================

-doc """
Check if the receiver class conforms to a protocol.

ADR 0068 Phase 2c: Backs `@primitive "classConformsTo"` in behaviour.bt.
Structural conformance — the class conforms if it responds to all required
selectors of the protocol.

The protocol argument is expected to be a Symbol (atom) naming the protocol.

A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).
""".
-spec classConformsTo(beamtalk_class_object:t(), atom()) -> boolean().
classConformsTo(Self, ProtocolName) ->
    held_by_name(Self, fun(ClassName) ->
        beamtalk_protocol_registry:conforms_to(ClassName, ProtocolName)
    end).

-doc """
Return the list of protocols the receiver class conforms to.

ADR 0068 Phase 2c: Backs `@primitive "classProtocols"` in behaviour.bt.
Returns a list of protocol name atoms, sorted alphabetically.

A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).
""".
-spec classProtocols(beamtalk_class_object:t()) -> [atom()].
classProtocols(Self) ->
    held_by_name(Self, fun beamtalk_protocol_registry:protocols_for_class/1).

-doc """
Return the protocols the receiver class directly `uses:`, in declaration
order.

ADR 0127 §12: Backs `@primitive "classUsedProtocols"` in behaviour.bt.
Distinct from `classProtocols/1` above, which answers *structural*
conformance (ADR 0068) — this answers only the trait composition this class
itself declared. `allUsedProtocols` (transitive, including superclasses') is
pure Beamtalk composed on top of this primitive plus `allSuperclasses`.

A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).
""".
-spec classUsedProtocols(beamtalk_class_object:t()) -> [atom()].
classUsedProtocols(Self) ->
    held_by_name(Self, fun beamtalk_protocol_registry:used_protocols/1).

%%% ============================================================================
%%% Metaclass Primitives (ADR 0036 Phase 1)
%%% ============================================================================

-doc """
Return the class this metaclass describes.

ADR 0036: Backs `@primitive "metaclassThisClass"` in metaclass.bt.
A metaclass object carries the class pid; we retrieve its name and return
the class object. Example: `Counter class class thisClass == Counter`.
""".
-spec metaclassThisClass(beamtalk_class_object:t()) -> beamtalk_class_object:t() | 'nil'.
metaclassThisClass(Self) ->
    %% Not through `held_read/3`, as `className/1`: the answer is the class of the name,
    %% resolved through every rename (`current_name/1`); no row is read.
    atom_to_class_object(beamtalk_class_object:current_name(Self)).

-doc """
Return the superclass of the metaclass parallel hierarchy.

ADR 0036: Backs `@primitive "metaclassSuperclass"` in metaclass.bt.
The superclass of Counter's metaclass is the metaclass of Counter's superclass.
Example: `Counter class superclass == Actor class`.

Uses `beamtalk_object_class_read:superclass_safe/1` — the same
unified-metadata ETS source `beamtalk_class_dispatch` reads — instead of a
separate `gen_server:call`, so this and dispatch can never disagree mid-reload.

Grounds the parallel chain at `ProtoObject class superclass == Class`
(ADR 0036). When the lookup reports no superclass, return the instance-side
`Class` class object. From there, subsequent `superclass` sends route through
the regular instance-side dispatch (`classSuperclass`), unfolding
`Class → Behaviour → Object → ProtoObject` via the standard walker. `Class`
may be absent during early bootstrap; `atom_to_class_object/1` returns `nil`
in that case, preserving the pre-grounding behaviour.

A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).
""".
-spec metaclassSuperclass(beamtalk_class_object:t()) -> beamtalk_class_object:t() | 'nil'.
metaclassSuperclass(Self) ->
    %% By name (BT-6468): a class that is gone has no row, so its metaclass answers the
    %% grounding `Class`, as for a root class, and never exits `noproc`.
    case held_by_name(Self, fun named_superclass/1) of
        none ->
            atom_to_class_object('Class');
        SuperName ->
            case atom_to_class_object(SuperName) of
                nil -> nil;
                SuperClassObj -> classClass(SuperClassObj)
            end
    end.

-doc """
Return all selectors callable on the described class object (class-side + Behaviour protocol).

Backs `@primitive "metaclassAllMethods"` in metaclass.bt.
Combines class-side selectors of the described class (via metaclassClassMethods/1)
with all instance methods of the 'Class' hierarchy (Behaviour protocol: reload,
superclass, etc.). Result is deduplicated and sorted.

We walk the instance method chain of 'Class' directly in Erlang to avoid
dispatching through the Metaclass chain (which would recurse into this method).

Now uses walk_hierarchy/3 directly, since a redefinition takes the
superclass from __beamtalk_meta/0, so walk_hierarchy/3
correctly traverses Class → Behaviour → Object.
""".
-spec metaclassAllMethods(beamtalk_class_object:t()) -> [atom()].
metaclassAllMethods(Self) ->
    ClassMethods = metaclassClassMethods(Self),
    BehaviourMethodsOrdset = walk_hierarchy(
        'Class',
        fun(_CN, CPid, A) ->
            {cont, ordsets:union(A, ordsets:from_list(row_fact(instance_selectors, CPid)))}
        end,
        ordsets:new()
    ),
    ordsets:to_list(
        ordsets:union(BehaviourMethodsOrdset, ordsets:from_list(ClassMethods))
    ).

-doc """
Return all class-side method selectors (full inheritance chain).

ADR 0036: Backs `@primitive "metaclassClassMethods"` in metaclass.bt.
Walks the superclass chain collecting all class-side selectors.

A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).
""".
-spec metaclassClassMethods(beamtalk_class_object:t()) -> [atom()].
metaclassClassMethods(Self) ->
    held_by_name(Self, fun(ClassName) ->
        %% The receiver's own level is read by name, as `all_named_field_names/1` explains;
        %% the walk starts at its superclass.
        Own = ordsets:from_list(named_fact_or_empty(class_selectors, ClassName)),
        Acc = walk_superclasses(
            ClassName,
            fun(_CN, CPid, A) ->
                Selectors = beamtalk_object_class_read:local_class_method_selectors_safe(CPid),
                {cont, ordsets:union(A, ordsets:from_list(Selectors))}
            end,
            Own
        ),
        ordsets:to_list(Acc)
    end).

-doc """
Return local class-side method selectors (non-inherited).

ADR 0036: Backs `@primitive "metaclassLocalClassMethods"` in metaclass.bt.
Returns only class methods defined directly on this class.

A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).
""".
-spec metaclassLocalClassMethods(beamtalk_class_object:t()) -> [atom()].
metaclassLocalClassMethods(Self) ->
    held_fact(class_selectors, Self).

-doc """
Test whether the selector is defined as a class-side method.

ADR 0036: Backs `@primitive "metaclassIncludesSelector"` in metaclass.bt.
Does NOT check superclasses — local containment only.

A rename racing the read is followed: the read answers for the class under its new name
(`held_read/3`, BT-6519).
""".
-spec metaclassIncludesSelector(beamtalk_class_object:t(), atom()) -> boolean().
metaclassIncludesSelector(Self, Selector) ->
    lists:member(
        Selector, held_fact(class_selectors, Self)
    ).

-doc """
Guard for direct Metaclass instantiation — backs `class sealed new`.

ADR 0036: Backs `@primitive "metaclassNew"` in metaclass.bt.
Called from the generated `new/0` constructor of Metaclass.
Always raises an instantiation_error (the stdlib's form for a class that
refuses `new`); metaclasses must be obtained via `x class class`.
""".
-spec metaclassNew() -> no_return().
metaclassNew() ->
    Error = beamtalk_error:new(
        instantiation_error, 'Metaclass', 'new', <<"Use x class class to obtain a metaclass">>
    ),
    beamtalk_error:raise(Error).

%%% ============================================================================
%%% Internal Helpers
%%% ============================================================================

-doc """
The one read of a class's own reflection facts for the hierarchy intrinsics
(BT-6234).

The class row is the source of truth (ADR 0158): `publish_reflection/1` rewrites
it on every install, removal and reload, while the compiled module's
`__beamtalk_meta/0` is frozen at compile time and so omits a method put on a
live class, or still lists one taken off. `methods`, `allMethods`,
`includesSelector:` and `canUnderstand:`/`respondsTo:` therefore all read through
here rather than each choosing between the two sources. A class with no row yet
falls back to the class process, as the `beamtalk_object_class_read` readers do.
`__beamtalk_meta/0` stays the source only for what the row does not carry
(`field_types`, `field_kinds`, the override flags).
""".
-spec row_fact(instance_selectors | fields, pid()) ->
    [atom()] | atom().
row_fact(instance_selectors, ClassPid) ->
    beamtalk_object_class_read:instance_methods_safe(ClassPid);
row_fact(fields, ClassPid) ->
    beamtalk_object_class_read:instance_variables_safe(ClassPid).

%% The selectors of the class the class object `Self` stands for (BT-6432), read by name
%% through `held_read/2`: the name is resolved now (`beamtalk_class_object:current_name/1`),
%% then the row is read by it (`named_selectors_or_gone/2`), never by pid, so a dead pid cannot
%% make it exit `noproc` or `{normal, ...}`. Raises `class_not_found` when the class is gone.
-spec held_fact(instance_selectors | class_selectors, beamtalk_class_object:t()) -> [atom()].
held_fact(Kind, Self) ->
    held_read(Self, fun(ClassName) -> named_selectors_or_gone(Kind, ClassName) end).

%% How many names one held read reads, at most (`held_read/4`).
-define(HELD_READ_ATTEMPTS, 8).

%% The one shape of a read through a class object (BT-6503, BT-6519): resolve the name the
%% object stands for, run `Read` on it, and answer its `{ok, Answer}`, or raise
%% `class_not_found` when it answers `gone`. `held_read/3` answers `IfGone(ClassName)` instead
%% of raising, for a read whose answer for a gone class is not an error (`held_by_name/2`).
%% Every read through a class object goes through here; the few that do not say why where
%% they are defined.
%%
%% Resolving and reading are two steps, and a rename can finish between them. A rename moves
%% the class's row from the old name to the new one, so a read that resolved the old name
%% then finds no row: the read raced the rename, and `class_not_found` (or an empty answer:
%% no fields, no superclass) is the answer of neither before the rename nor after it. (A held
%% `D` renamed to `E` and back is the same race: the object stands for `E`, and the rename
%% back moves the class off it.) So a read that answers `gone` resolves again. When the object
%% now stands for another name, the class moved under the read, and the read runs again on
%% the new name, as a read that began after the rename. When it resolves to the same name,
%% nothing moved, the class is gone from the name, and the read answers for a gone class.
%%
%% The read never runs again on the same name. A removal's `gone` (`present_or_gone/3`) is
%% final: running the read again could answer the class after another read has answered it
%% gone (BT-6513). A removal of a renamed class also drops the rename records that lead to it
%% (`beamtalk_class_registry:forget_renames_to/1`), so the object resolves to its held name
%% again, and the read of that name answers for whichever class holds it now (none, or a class
%% defined since), as a read that began after the removal would.
%%
%% Renames that keep moving the class could keep the read running, so it reads at most
%% `?HELD_READ_ATTEMPTS` names and then answers for a gone class at the last one. Not handled:
%% two renames that move the class off the resolved name and back onto it between the row
%% read and the second resolve (the name looks unchanged, so the read answers gone).
-spec held_read(beamtalk_class_object:t(), fun((atom()) -> {ok, T} | gone)) -> T.
held_read(Self, Read) ->
    held_read(Self, Read, fun beamtalk_refactor_support:raise_class_not_found/1).

-spec held_read(beamtalk_class_object:t(), fun((atom()) -> {ok, T} | gone), fun((atom()) -> T)) ->
    T.
held_read(Self, Read, IfGone) ->
    held_read(Self, Read, IfGone, ?HELD_READ_ATTEMPTS).

held_read(Self, Read, IfGone, Left) ->
    ClassName = beamtalk_class_object:current_name(Self),
    case Read(ClassName) of
        {ok, Answer} ->
            Answer;
        gone when Left > 1 ->
            case beamtalk_class_object:current_name(Self) of
                ClassName -> IfGone(ClassName);
                _Moved -> held_read(Self, Read, IfGone, Left - 1)
            end;
        gone ->
            IfGone(ClassName)
    end.

%% A read through the class object `Self` that answers from its class's name, `ByName`, and
%% has an answer for a gone class (BT-6519): no fields, no superclass, `false`, `nil`. The
%% name is resolved and followed through a racing rename by `held_read/3`; `ByName` makes the
%% name available itself, as each read did before. After `ByName` has run, the row is judged
%% by `present_or_gone/3`, the same check as every selector read: a row in place is the class
%% (`ByName`'s answer stands), and a missing row says the class moved or is gone. When it is
%% gone, the answer is `ByName`'s for that name, so a gone class answers what it always did.
-spec held_by_name(beamtalk_class_object:t(), fun((atom()) -> T)) -> T.
held_by_name(Self, ByName) ->
    held_read(Self, fun(ClassName) -> by_name_or_gone(ClassName, ByName) end, ByName).

-spec by_name_or_gone(atom(), fun((atom()) -> T)) -> {ok, T} | gone.
by_name_or_gone(ClassName, ByName) ->
    Gen = beamtalk_class_removal:generation(ClassName),
    Answer = ByName(ClassName),
    case
        present_or_gone(
            ClassName, Gen, beamtalk_object_class_read:lookup_named_superclass(ClassName)
        )
    of
        {ok, _} -> {ok, Answer};
        gone -> gone
    end.

%% The selectors of the class named `ClassName`, read by name, or `gone` (`present_or_gone/3`).
%% The name is made available first (`ensure_available_for_row/1`), which recovers a crashed
%% class (so a reflection read may restart one). The answer is the row's, whether or not that
%% reached the class (it answers `undefined` inside the class's own process and during an
%% in-flight rename, with a row in place; BT-6468). A class at the restart limit is down: the
%% read raises the restart-limit error (BT-6490). A kill, which restarts the class, is not a
%% removal and answers as before.
-spec named_selectors_or_gone(instance_selectors | class_selectors, atom()) ->
    {ok, [atom()]} | gone.
named_selectors_or_gone(Kind, ClassName) ->
    Gen = beamtalk_class_removal:generation(ClassName),
    _ = beamtalk_class_registry:ensure_available_for_row(ClassName),
    row_selectors_or_gone(Kind, ClassName, Gen).

%% The receiver's row, read now, as `present_or_gone/3` judges it for a read that began at
%% removal generation `Gen`.
-spec row_selectors_or_gone(instance_selectors | class_selectors, atom(), non_neg_integer()) ->
    {ok, [atom()]} | gone.
row_selectors_or_gone(Kind, ClassName, Gen) ->
    present_or_gone(
        ClassName, Gen, beamtalk_object_class_read:lookup_named_selectors(Kind, ClassName)
    ).

%% The one removal check of every read through a class object (BT-6513, BT-6519): whether the
%% row read for `ClassName`, by a read that read the removal generation `Gen` when it began,
%% is the class or says it is gone.
%%
%% The rule: a removal takes effect when it drops the row (BT-6499). A removal that is still
%% running, with the row in place, is not gone, so every read that overlaps it answers from
%% the row until the row goes, and none answers the class after one has answered it gone. A
%% removal that raised after its mark, without dropping the row, removed nothing (BT-6518).
%%
%% Gone: no row (no class holds the name, BT-6466, or a removal has dropped it), or a removal
%% that has dropped the row since (`beamtalk_class_removal:removed_since/2`), whose row may be
%% a class defined after it. An empty row is judged like any other (BT-6517): a removal's
%% teardown drops the whole row in one step (`beamtalk_class_metadata:delete_if_owner/2`) and
%% never leaves an emptied one, so an empty row is a class with no selectors on that side
%% (often the class side), and the class side and the instance side of one class object agree.
-spec present_or_gone(atom(), non_neg_integer(), {ok, T} | not_found) -> {ok, T} | gone.
present_or_gone(_ClassName, _Gen, not_found) ->
    gone;
present_or_gone(ClassName, Gen, {ok, _} = Row) ->
    case beamtalk_class_removal:removed_since(ClassName, Gen) of
        true -> gone;
        false -> Row
    end.

%% `held_fact/2` by name, for a caller that answers for a gone class itself: `[]` when there is no
%% row (`compiled_includes_selector/2`, BT-6468). A class that is down raises the restart-limit
%% error (BT-6490), deliberately: an edit of a selector of a down class must refuse, not
%% see `[]`. The held class-object readers raise for a missing row too.
-spec named_fact_or_empty(instance_selectors | class_selectors, atom()) -> [atom()].
named_fact_or_empty(Kind, ClassName) ->
    _ = beamtalk_class_registry:ensure_available_for_row(ClassName),
    beamtalk_object_class_read:named_selectors(Kind, ClassName).

%% The own fields of the class named `ClassName`, read by name like `held_fact/2` (BT-6479);
%% `[]` when no class holds the name.
-spec named_fields(atom()) -> [atom()].
named_fields(ClassName) ->
    _ = beamtalk_class_registry:ensure_available_for_row(ClassName),
    beamtalk_object_class_read:named_instance_variables(ClassName).

%% The superclass of the class named `ClassName`, read by name like `held_fact/2`;
%% `none` when no class holds the name (an empty chain).
-spec named_superclass(atom()) -> atom().
named_superclass(ClassName) ->
    _ = beamtalk_class_registry:ensure_available_for_row(ClassName),
    beamtalk_object_class_read:named_superclass(ClassName).

%% Every selector of the class `Self` stands for and its ancestors, read by name at each
%% level (BT-6432), through `held_read/2` like every other read through a class object.
-spec all_selectors(instance_selectors | class_selectors, beamtalk_class_object:t()) -> [atom()].
all_selectors(Kind, Self) ->
    held_read(Self, fun(ClassName) -> all_named_selectors(Kind, ClassName) end).

%% The one hierarchy walk (`walk_hierarchy/3`) tolerates a level that dies mid-walk
%% (`walk_step/5`, BT-6431); the visit reads the row by name, never by pid.
-spec all_named_selectors(instance_selectors | class_selectors, atom()) ->
    {ok, [atom()]} | gone.
all_named_selectors(Kind, ClassName) ->
    Gen = beamtalk_class_removal:generation(ClassName),
    %% The receiver's own level answers `gone` for a class that is gone.
    case named_selectors_or_gone(Kind, ClassName) of
        gone ->
            gone;
        {ok, Own} ->
            %% The receiver's own level is its row, read above by name; the walk starts at its
            %% superclass. A walk from the receiver reads its level by pid, and a rename in
            %% flight has unregistered the name while the row is still under it, so the walk
            %% would find no class and answer `[]` for a live one (BT-6519).
            OwnSet = ordsets:from_list(Own),
            Acc = walk_superclasses(
                ClassName,
                fun(CN, _CPid, A) ->
                    {cont, ordsets:union(A, ordsets:from_list(ancestor_selectors(Kind, CN)))}
                end,
                OwnSet
            ),
            %% A removal or a rename racing the walk can drop the receiver's row and end the
            %% walk early, which would answer a partial set. The receiver's row is judged again
            %% after the walk, by the same check as every other class-object read
            %% (`present_or_gone/3`): a class gone by then answers `gone` (BT-6466, BT-6513),
            %% and `held_read/2` reads again if a rename moved it (BT-6503).
            case row_selectors_or_gone(Kind, ClassName, Gen) of
                {ok, _} -> {ok, ordsets:to_list(Acc)};
                gone -> gone
            end
    end.

%% The selectors of the ancestor the walk visits under `ClassName`, read by name (BT-6533). A
%% rename of the ancestor can finish between the walk's resolve and this read and drop the
%% row under `ClassName`; the read then follows the rename record to the class's new name
%% (`beamtalk_class_registry:current_name/1`), as the walk step does, rather than answer `[]`
%% for a level that is still there. A name no class holds answers `[]`.
-spec ancestor_selectors(instance_selectors | class_selectors, atom()) -> [atom()].
ancestor_selectors(Kind, ClassName) ->
    case beamtalk_object_class_read:lookup_named_selectors(Kind, ClassName) of
        {ok, Selectors} ->
            Selectors;
        not_found ->
            case beamtalk_class_registry:current_name(ClassName) of
                {ok, Renamed} when Renamed =/= ClassName ->
                    beamtalk_object_class_read:named_selectors(Kind, Renamed);
                _ ->
                    []
            end
    end.

-doc """
Try to retrieve reflection metadata from a compiled module's __beamtalk_meta/0.

Returns `{ok, Meta}` if the module exports `__beamtalk_meta/0` and
the call succeeds; returns `not_available` otherwise (dynamic classes from
beamtalk_class_builder, or any module that doesn't export the function).

Note on superclass representation: the meta map uses atom `nil` for root
classes (no superclass), while the gen_server `superclass` message returns
atom `none`. Callers must normalize both to Beamtalk `nil`.
""".
-spec meta_for_module(atom()) -> {ok, map()} | not_available.
meta_for_module(Module) ->
    beamtalk_class_metadata:read_meta(Module).

%% A flattened per-field map of the class named `ClassName` and its ancestors, for the
%% `classAllField*ByName/1` readers (`collect_meta_map/2`, walked by `walk_hierarchy/3`).
%% These answer for printing (`beamtalk_object_printer`), reflective field reads
%% (`beamtalk_reflection`) and shape migration, which degrade for a class they cannot read
%% rather than fail: a class that is down (restart limit spent, BT-6490) answers `#{}`
%% here, where the walk raises the restart-limit error. A class nobody holds
%% answers `#{}` as well. A killed class on the chain
%% is restarted by the walk, as every walk does.
-spec flattened_meta_map(atom(), atom(), fun((pid()) -> map())) -> map().
flattened_meta_map(ClassName, Key, Fallback) ->
    case
        beamtalk_class_restart_limit:catch_down(fun() ->
            walk_hierarchy(ClassName, collect_meta_map(Key, Fallback), #{})
        end)
    of
        {ok, Map} -> Map;
        {down, _Error} -> #{}
    end.

%% One level of a flattened per-field map walk (`field_types`, `field_has_default`,
%% `field_kinds`): the level's own map from its `__beamtalk_meta/0` (`Fallback(ClassPid)` for
%% a level with none), under the more-derived levels' entries, which win a conflict. The walk
%% is `walk_hierarchy/3` (or `walk_superclasses/3`), so each level is the live class that holds
%% its name and a rename of an ancestor is followed (BT-6533).
%% `beamtalk_class_metadata:flatten_ancestor_map/2` walks names only, for the build-time
%% flatteners that read metas from disk: it ends a live walk at a renamed ancestor.
-spec collect_meta_map(atom(), fun((pid()) -> map())) ->
    fun((atom(), pid(), map()) -> {cont, map()}).
collect_meta_map(Key, Fallback) ->
    fun(_CN, ClassPid, Acc) ->
        Own =
            case meta_for_module(beamtalk_object_class:module_name_safe(ClassPid)) of
                {ok, Meta} -> maps:get(Key, Meta, #{});
                not_available -> Fallback(ClassPid)
            end,
        {cont, maps:merge(Own, Acc)}
    end.

%% ClassBuilder has no `late` slots: a level with no meta reports every field eager.
-spec eager_field_kinds(pid()) -> #{atom() => eager}.
eager_field_kinds(ClassPid) ->
    maps:from_list([{F, eager} || F <- row_fact(fields, ClassPid)]).

%% Re-resolve attempts for one `walk_hierarchy/3` step (BT-6431).
-define(WALK_STEP_ATTEMPTS, 3).

-doc """
Generic fold over the superclass chain starting from ClassName.

Fun receives (ClassName, ClassPid, Acc) and returns:
  {cont, NewAcc}   — continue walking to superclass
  {halt, Result}   — stop and return Result immediately

When the chain is exhausted (none or unregistered class), returns the fully
folded accumulator built up through every ancestor visited.

When the walk instead exhausts `?MAX_HIERARCHY_DEPTH` (a hierarchy cycle),
returns the partial accumulator folded up through every ancestor actually
visited before the guard tripped — not the original `Acc` passed
into this call — and logs a `?LOG_WARNING` naming the ancestor where the
cycle was detected. This matches the hand-rolled recursion this function
replaced, which also returned the partial fold on depth exhaustion. Only
reachable via an actual hierarchy cycle or a legitimately
`?MAX_HIERARCHY_DEPTH`-level-deep hierarchy.

A class (the receiver or an ancestor) that is killed or removed during the walk is
re-resolved a bounded number of times (BT-6431); one still gone then ends the walk
with the accumulator folded so far, as an unregistered class does. An ancestor that is
renamed during the walk, or was renamed since a subclass recorded its name, is followed
to its new name (BT-6533), so the walk never ends early at a class that is still there.
`ClassName` itself is a name: a class renamed away from it is not followed.
A `Fun` must read only the class pid it is given: an exit from a call to any other process
is not retried.

The walk itself (depth guard, cycle warning, advance-to-superclass)
is `beamtalk_hierarchy:walk_or_warn/4`; this function supplies only the
per-ancestor registry lookup and threads Acc through the walk. Since
the walker only threads a bare node id between steps (not a
separate accumulator), Acc rides along inside the node as `{ClassName, Acc, Start}`.
This is also why `{cycle, LastNode}` carries `LastNode` back to
the caller — it's the only way to recover the partial `Acc` folded up to
that point, since it rode along inside the node the whole time.
""".
-spec walk_hierarchy(atom() | none, fun((atom(), pid(), Acc) -> {cont, Acc} | {halt, Result}), Acc) ->
    Acc | Result.
walk_hierarchy(ClassName, Fun, Acc) ->
    walk_chain(ClassName, Fun, Acc, named).

%% `walk_hierarchy/3` from the superclass of the class named `ClassName` (read by name;
%% nothing for a root class or a name with no row). Every level is an ancestor, so a rename
%% of the first one is followed too (`walk_step/5`).
-spec walk_superclasses(atom(), fun((atom(), pid(), Acc) -> {cont, Acc} | {halt, Result}), Acc) ->
    Acc | Result.
walk_superclasses(ClassName, Fun, Acc) ->
    walk_chain(named_superclass(ClassName), Fun, Acc, ancestor).

%% `named`: the walk starts at a name its caller gave, which answers for the class that holds
%% that name, as any read by name does; a class renamed away from it is not followed (the
%% name is free). `ancestor`: a superclass named in a subclass's row, which is the class
%% wherever a rename has moved it (BT-6533). Every level after the first is an ancestor.
-type walk_start() :: named | ancestor.

-spec walk_chain(
    atom() | none, fun((atom(), pid(), Acc) -> {cont, Acc} | {halt, Result}), Acc, walk_start()
) ->
    Acc | Result.
walk_chain(none, _Fun, Acc, _Start) ->
    Acc;
walk_chain(ClassName, Fun, Acc, Start) ->
    StepFun = fun({CurrentClassName, CurrentAcc, Kind}, _Depth) ->
        walk_step(CurrentClassName, Fun, CurrentAcc, ?WALK_STEP_ATTEMPTS, rename_hops(Kind))
    end,
    Ctx = #{node_name => fun({Name, _Acc, _Kind}) -> Name end},
    case beamtalk_hierarchy:walk_or_warn({ClassName, Acc, Start}, StepFun, walk_hierarchy, Ctx) of
        {found, {result, Result}} ->
            Result;
        {cycle, {_CycleClassName, PartialAcc, _Kind}} ->
            PartialAcc;
        not_found ->
            %% Unreachable: StepFun above always resolves to {found, _} — a
            %% `none` superclass or an unregistered ancestor is translated to
            %% a terminal {found, {result, _}}, never a bare `none` node.
            erlang:error({unreachable, not_found, ClassName})
    end.

%% How many renames one step of an ancestor follows (BT-6533). `current_name/1` follows a
%% chain of renames to its end at once, so one hop is the normal case; more are renames that
%% keep moving the class while the step reads it, as `?HELD_READ_ATTEMPTS` bounds for a held
%% read. A named start follows none.
-spec rename_hops(walk_start()) -> non_neg_integer().
rename_hops(named) -> 0;
rename_hops(ancestor) -> ?HELD_READ_ATTEMPTS.

%% BT-6431: one step of `walk_hierarchy/3`. The class can be killed or removed
%% between the lookup and the read by pid (`noproc`, `killed`, or a deliberate stop).
%% Re-resolve a bounded number of times (`beamtalk_class_registry:call_resolved/4`), as
%% `update_class/2` does (BT-6419): the lookup restarts a killed class and answers
%% `undefined` for a removed one. An exit of a call to any other process passes through. A
%% class that is down (restart limit spent) is not gone: `ensure_available/1` raises the
%% restart-limit error (BT-6490), for every caller.
%%
%% BT-6533: each level is resolved by name (`walk_class/1`). While a rename of the class is
%% in flight, the class still holds the old name (its row is in place) but no longer has it
%% registered; the walk visits the row's live owner under the old name, as a walk before the
%% rename would. An ancestor (a superclass named in a subclass's row) is the class wherever it
%% has moved. A finished rename has re-pointed the subclass's row (BT-6544), but a walk that
%% read the old name from that row just before can look it up just after the rename dropped
%% the old row, and a subclass's own republish can put the old name back for a moment (see
%% `beamtalk_class_metadata:reparent/3`). So, once the rename has dropped the old row,
%% the step follows the rename record to the new name
%% (`beamtalk_class_registry:current_name/1`, `Hops` times at most) and visits the class
%% there, so the walk answers for the whole chain under the ancestor's old name or its new
%% one, never a partial chain. A level that is still unavailable after that (no class holds
%% the name, or a removal took it) ends the walk with the accumulator.
-spec walk_step(
    atom(),
    fun((atom(), pid(), Acc) -> {cont, Acc} | {halt, Result}),
    Acc,
    non_neg_integer(),
    non_neg_integer()
) ->
    {found, {result, Acc | Result}} | {next, {atom(), Acc, ancestor}}.
walk_step(ClassName, Fun, Acc, Attempts, Hops) ->
    Step = fun(ClassPid) ->
        case Fun(ClassName, ClassPid, Acc) of
            {halt, Result} ->
                {found, {result, Result}};
            {cont, NewAcc} ->
                %% deadlock-safe metadata lookup, same source
                %% dispatch reads, instead of a separate gen_server:call.
                case beamtalk_object_class_read:superclass_safe(ClassPid) of
                    none -> {found, {result, NewAcc}};
                    Super -> {next, {Super, NewAcc, ancestor}}
                end
        end
    end,
    Retryable = fun(Reason, Own) -> Own andalso beamtalk_class_registry:is_gone_reason(Reason) end,
    Resolve = fun() -> walk_class(ClassName) end,
    case beamtalk_class_registry:call_resolved(Resolve, Step, Retryable, Attempts) of
        {ok, Found} ->
            Found;
        {exit, _Reason, Exit, Stack} ->
            erlang:raise(exit, Exit, Stack);
        _UndefinedOrExhausted when Hops > 0 ->
            case beamtalk_class_registry:current_name(ClassName) of
                {ok, Renamed} when Renamed =/= ClassName ->
                    walk_step(Renamed, Fun, Acc, Attempts, Hops - 1);
                _ ->
                    {found, {result, Acc}}
            end;
        _UndefinedOrExhausted ->
            {found, {result, Acc}}
    end.

%% The class a walk visits under `ClassName` (BT-6533): the class's process when the name
%% is available (`ensure_available_for_row/1`, which restarts a killed class and raises for
%% one that is down), else the live owner of the row under the name: a class
%% being renamed away, which has unregistered the name and still holds it for readers until
%% it drops the row (`beamtalk_class_registry:current_name/1`). The class answers by pid for
%% the old name and the new one alike, so the step reads it as before the rename.
-spec walk_class(atom()) -> pid() | undefined.
walk_class(ClassName) ->
    case beamtalk_class_registry:ensure_available_for_row(ClassName) of
        undefined ->
            case beamtalk_class_metadata:lookup_owner(ClassName) of
                {ok, Owner} ->
                    case is_process_alive(Owner) of
                        true -> Owner;
                        false -> undefined
                    end;
                not_found ->
                    undefined
            end;
        Pid ->
            Pid
    end.

-doc """
Convert a class name atom to a class object (#beamtalk_object{}).

Thin wrapper over `beamtalk_class_registry:resolve_class_object/1` (promoted
there per ADR 0126 Phase 0.5 finding (e) — see that function's doc), mapping
its `undefined` to the Beamtalk `nil` sentinel this function has always
returned for an unregistered class (safe during bootstrap window).
""".
-spec atom_to_class_object(atom()) -> beamtalk_class_object:t() | 'nil'.
atom_to_class_object(ClassName) ->
    case beamtalk_class_registry:resolve_class_object(ClassName) of
        undefined ->
            ?LOG_DEBUG("atom_to_class_object: class ~p not registered", [ClassName], #{
                domain => [beamtalk, runtime]
            }),
            nil;
        ClassObj ->
            ClassObj
    end.

-doc """
Notify workspace layer that a class was successfully removed.

Cleans up stale entries in workspace_meta and REPL session trackers.
Uses registered-name tricks to avoid a hard DDD dep from beamtalk_runtime →
beamtalk_workspace (same pattern as stop_class_actors/1 and classReload/1).

  - beamtalk_workspace_meta has a known registered name — cast directly.
  - beamtalk_repl_shells pg group — broadcast to this node's REPL sessions.
    Local members only (BT-5192): the group's default `pg` scope is synced
    across connected nodes, and a class removed here is still loaded on a peer,
    so a peer's shells must not drop it from their trackers.
""".
-spec publish_class_removed(atom(), atom()) -> ok.
publish_class_removed(ClassName, Module) ->
    %% Workspace metadata cleanup.
    gen_server:cast(beamtalk_workspace_meta, {unregister_module, Module}),
    %% REPL session tracker cleanup — broadcast to this node's session shells.
    Shells =
        try
            pg:get_local_members(beamtalk_repl_shells)
        catch
            _:_ -> []
        end,
    lists:foreach(fun(Pid) -> Pid ! {class_removed, ClassName, Module} end, Shells).

-doc "Delete a module's current code if it is loaded; a never-loaded module (ClassBuilder class, BT-3895) is a no-op.".
-spec delete_module_code(atom(), atom()) -> ok.
delete_module_code(ClassName, Module) ->
    case erlang:module_loaded(Module) of
        true ->
            ensure_code_step(
                ClassName, Module, delete, beamtalk_class_derived_cache:delete_module_code(Module)
            );
        false ->
            ok
    end.

-doc """
Assert that a code-server step succeeded; raise a structured error if not.

Both code:soft_purge/1 and code:delete/1 return false on failure (e.g.,
processes still linger in old code, or there is already old code that must
be purged first). Silently ignoring false would leave the BEAM module
resident while the class registry entry is already removed. This helper
converts a false result into a beamtalk_error so the caller is notified.
""".
-spec ensure_code_step(atom(), atom(), atom(), boolean()) -> ok.
ensure_code_step(_ClassName, _Module, _Step, true) ->
    ok;
ensure_code_step(ClassName, Module, Step, false) ->
    Error0 = beamtalk_error:new(runtime_error, ClassName),
    Msg = beamtalk_error:format_text("Failed to ~tp module ~tp during unload", [Step, Module]),
    beamtalk_error:raise(beamtalk_error:with_message(Error0, Msg)).

-doc """
Check if a module name belongs to the Beamtalk stdlib.
Stdlib modules have the prefix `bt@stdlib@`.

delegates to `beamtalk_module_name:is_stdlib_module/1`, the single
authority for this check (was byte-identical to
`beamtalk_class_registry:is_stdlib_module/1`).
""".
-spec is_stdlib_module_name(atom()) -> boolean().
is_stdlib_module_name(Module) ->
    beamtalk_module_name:is_stdlib_module(Module).

-doc """
BT-4936: raise a structured error (nothing killed, nothing removed) when a
supervisor holds a child of the class: a static spec, a dynamic supervisor
child, or a `withClassMethod:` factory child. A supervisor that cannot be
queried (timeout, or removal running inside it) also refuses (fail closed).

Known, accepted window: the check runs once, up front. A dynamic child
started by another process between this check and the module delete is not
caught; closing it would need supervisors to refuse starts of a class under
removal.
""".
-spec refuse_if_supervised(atom(), module(), [pid()]) -> ok.
refuse_if_supervised(ClassName, Module, ActorPids) ->
    case beamtalk_supervisor:supervised_children_of(Module, ActorPids) of
        [] ->
            ok;
        [#{supervisor := Sup, supervisor_pid := SupPid, id := Id} | _] = Found ->
            SupStr = supervisor_label(Sup, SupPid),
            Error0 = beamtalk_error:new(runtime_error, ClassName),
            Error1 = beamtalk_error:with_message(
                Error0,
                beamtalk_error:chars_to_binary(
                    io_lib:format(
                        "Cannot remove class '~ts'; supervisor ~ts holds a child of it (~ts)",
                        [ClassName, SupStr, child_label(Id)]
                    )
                )
            ),
            Error2 = beamtalk_error:with_hint(
                Error1,
                <<"Remove the child from the supervisor first, then remove the class.">>
            ),
            beamtalk_error:raise(
                beamtalk_error:with_details(Error2, #{
                    supervisor => Sup, child_id => Id, supervised_children => length(Found)
                })
            )
    end.

-doc """
Raise a structured error (nothing killed, nothing removed) when the calling
process is itself an instance of the class (`Foo removeFromSystem` run by a
`Foo` actor). Stopping the class's actors would kill the caller part-way, after
the class monitor was unwatched but before the class process, module and
registries were cleaned up.
""".
-spec refuse_if_caller_is_instance(atom(), [pid()]) -> ok.
refuse_if_caller_is_instance(ClassName, ActorPids) ->
    case lists:member(self(), ActorPids) of
        false ->
            ok;
        true ->
            Error0 = beamtalk_error:new(runtime_error, ClassName),
            Error1 = beamtalk_error:with_message(
                Error0,
                beamtalk_error:chars_to_binary(
                    io_lib:format(
                        "Cannot remove class '~ts' from one of its own instances", [ClassName]
                    )
                )
            ),
            beamtalk_error:raise(
                beamtalk_error:with_hint(
                    Error1, <<"Call removeFromSystem from outside an instance of the class.">>
                )
            )
    end.

supervisor_label(nil, Pid) -> io_lib:format("~p", [Pid]);
supervisor_label(Sup, _Pid) -> atom_to_list(Sup).

child_label(unreachable) -> "a supervisor that could not be queried";
child_label(undefined) -> "dynamic child";
child_label(Id) -> io_lib:format("child id ~tp", [beamtalk_value_redaction:redact(Id)]).

-spec class_actor_pids(atom()) -> [pid()].
class_actor_pids(ClassName) ->
    %% Marked actors only: this feeds `removeFromSystem`, which kills what it
    %% finds. The `native:` fallback would also match other classes' processes
    %% and processes Beamtalk never started.
    beamtalk_runtime_api:marked_instances(ClassName).

-doc """
Stop the live actors of a class, given by `class_actor_pids/1`, and wait for
each to die.

The pids come from the process scan (ADR 0150): supervised and named children
included, no actor list involved, marked actors only, so a `native:` backing
module shared with another class or an OTP process is never killed. Unlike the
list-based version, a REPL-spawned `native:` actor is no longer killed, and
marked actors are killed whether or not an actor list is running.
""".
-spec stop_class_actors([pid()]) -> ok.
stop_class_actors(ActorPids) ->
    lists:foreach(fun kill_and_wait/1, ActorPids).

-doc """
Stop the class gen_server, tolerating a class process that is already dead.

The class monitor is unwatched before this runs, so nothing restarts a class
that dies in the window between the unwatch and this stop. A bare
`gen_server:stop/1` would then exit `noproc` (or with the crash reason, if the
process dies mid-stop) into the caller of `removeFromSystem`. The class is gone
either way, so a dead process answers `ok`; an exit from a process that is
still alive is a real failure and is re-raised.

A process that died without a deliberate stop never ran `terminate/2`, so its
registration (metadata row, pid index rows, restart allowance, `ClassRemoved`
announcement) is still in place and would let lazy recovery revive the removed
class. The same teardown is run here for the dead pid (owner-scoped, so a no-op
for rows a replacement owns; `ClassRemoved` may be announced twice if a
`terminate/2` that ran then crashed).
""".
-spec stop_class_gen_server(atom(), pid()) -> ok.
stop_class_gen_server(ClassName, ClassPid) ->
    try
        gen_server:stop(ClassPid)
    catch
        exit:Reason:Stacktrace ->
            case is_process_alive(ClassPid) of
                false ->
                    beamtalk_object_class_teardown:remove_registration_of(ClassName, ClassPid),
                    stop_lazily_recovered_class(ClassName);
                true ->
                    erlang:raise(exit, Reason, Stacktrace)
            end
    end.

-doc """
Lazy recovery does not take the class edit lock, so a send to the class from
another process can restart the dead class (and put it back under the class
monitor) before the dead-pid teardown above ran. That replacement must not
survive the removal, or the module is deleted under a live class. Unwatch and
stop whatever now holds the name, until nothing does. This only sees a
replacement that has already registered its name. A restart still part-way
through (past `recover_class/1`'s metadata check, name not yet registered) is
closed at its source (BT-6427): `removeFromSystem` marks the class
(`beamtalk_class_removal`) before it unwatches it, and `restart_class/1` reads
the mark before and after `start/2`, stopping the class it started when the
mark is set. Whichever of the two runs first, the other sees it. A restart that
read the mark before it was set may still be in `start/2` when the removal gets
here, so the removal first waits for the class's restart lock
(`beamtalk_class_removal:await_restarts/1`, BT-6485): the name is then
registered and this scan stops it, before the removal returns.
""".
-spec stop_lazily_recovered_class(atom()) -> ok.
stop_lazily_recovered_class(ClassName) ->
    case beamtalk_class_registry:whereis_class(ClassName) of
        NewPid when is_pid(NewPid) ->
            beamtalk_class_monitor:unwatch(ClassName),
            stop_class_gen_server(ClassName, NewPid);
        undefined ->
            ok
    end.

-doc "Kill the actor `Pid` of a class that is being removed and wait until it is dead.".
-spec kill_and_wait(pid()) -> ok.
kill_and_wait(Pid) ->
    Ref = erlang:monitor(process, Pid),
    exit(Pid, kill),
    receive
        {'DOWN', Ref, process, Pid, _Reason} -> ok
    after 5000 ->
        erlang:demonitor(Ref, [flush]),
        Class =
            case beamtalk_actor_scan:info(Pid) of
                [{_, C, _} | _] -> C;
                [] -> unknown
            end,
        ?LOG_WARNING(
            "removeFromSystem: actor did not die within 5s of kill",
            #{pid => Pid, class => Class, domain => [beamtalk, runtime]}
        ),
        ok
    end.
