%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_object_class_read).

%%% **DDD Context:** Runtime Context

-moduledoc """
ETS-only reflection readers for a class, split out of `beamtalk_object_class` (BT-5047).

The `*_safe` and `published_*` readers answer from the class registry and the
published class metadata tables, so they need no `gen_server:call` to the class
process and cannot queue behind a long class-side call (BT-3820). On a miss they
ask the process only its name (`await_name/1`); a pid with no row exits `noproc`.

That exit is the contract of the by-pid readers (`read_published/3` and every `*_safe`
built on it). A class object is not read that way: `classMethods/1`,
`classLocalMethods/1` and `classIncludesSelector/2` of `beamtalk_behaviour_intrinsics`
resolve the object's name with `ensure_class/1` and read the row by name
(`named_selectors/2`), so they never reach `read_published/3` (BT-6432). The
readers by name (`named_*`, `lookup_named_selectors/2`) answer for a class once it has a row
(`beamtalk_class_metadata:is_published/1`).

Callers outside the class process call this module directly.
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").
-export([
    await_name/2,
    class_name_or_undefined/1,
    live_name/1,
    class_doc_safe/1,
    class_name_safe/1,
    compiled_method_map/7,
    compiled_method_safe/3,
    field_defaults_safe/1,
    instance_methods_safe/1,
    instance_variables_safe/1,
    local_class_method_selectors_safe/1,
    module_safe/1,
    named_selectors/2,
    lookup_named_selectors/2,
    named_module/1,
    named_instance_variables/1,
    named_class_doc/1,
    named_superclass/1,
    lookup_named_superclass/1,
    local_instance_method_infos_safe/1,
    published_compiled_method/3,
    read_or_moved/2,
    read_published/3,
    own_class_name/0,
    reflection_class_name/1,
    superclass_safe/1
]).

-export_type([class_ref/0]).

%% What a reader takes: the class's name, or (until BT-6714 removes the class process) its pid.
-type class_ref() :: beamtalk_object_class:class_name() | pid().

-doc """
Get the class name, preferring a message-free metadata lookup.

`beamtalk_object_class:class_name/1`'s `gen_server:call(ClassPid, class_name)` uses the default 5s
timeout and queues behind whatever `ClassPid` is currently running, so it
fails with `{timeout, {gen_server, call, [ClassPid, class_name]}}` when the
class process is busy serving a long class-side call (BT-3820). This resolves
the name via `beamtalk_class_registry:class_name_for_pid/1` (a pure ETS reverse
lookup, no message send), falling back to `beamtalk_object_class:class_name/1` only on a miss. The
same caveat as `beamtalk_object_class:module_name_safe/1` applies to an untrappable `kill`.

Stale-name behaviour: the reverse index is kept for a class process that
crashed without running `terminate/2` (auto-restart recovery), so for such a
pid this returns the old name instead of exiting `noproc` — but only until the
restart, which deletes the dead pid's row (after which this exits `noproc`).
Callers acting by *name* in that window (`classRemoveFromSystem`,
`classRenameTo`, `classReload`, ...) may find no class registered under it.
Callers needing a liveness guarantee must check `is_process_alive/1`.
""".
-spec class_name_safe(class_ref()) -> beamtalk_object_class:class_name().
class_name_safe(ClassName) when is_atom(ClassName) ->
    ClassName;
class_name_safe(ClassPid) ->
    case beamtalk_class_registry:class_name_for_pid(ClassPid) of
        {ok, ClassName} -> ClassName;
        not_found -> beamtalk_object_class:class_name(ClassPid)
    end.

-doc """
Registered class name from the pure ETS reverse index only, or `undefined`.

Never sends a message, so unlike `class_name_safe/1` it cannot exit `noproc`
when the class stops mid-probe. Used as the class-name thunk of
`beamtalk_primitive:ensure_class_module_loaded/2`: `undefined` never equals a
module, so a miss falls back to the plain `code:ensure_loaded/1` probe
(BT-4627).
""".
-spec class_name_or_undefined(pid()) -> beamtalk_object_class:class_name() | undefined.
class_name_or_undefined(ClassPid) ->
    case beamtalk_class_registry:class_name_for_pid(ClassPid) of
        {ok, ClassName} -> ClassName;
        not_found -> undefined
    end.

-doc """
The registered name of the class behind `ClassPid`, or `nil` once it has been
removed (`Behaviour liveName`, BT-6291). The one place that decides what
"live" means: `class_name_or_undefined/1` with `nil` for a miss, so it never
sends a message and cannot exit `noproc`. The `liveName` primitive and the
class and metaclass send intercepts in `beamtalk_class_dispatch` all call it.

A removal takes effect when it drops the class's metadata row (BT-6499), and it
drops the reverse-index row only after that. In between, reads of the class
answer `class_not_found`, so it is `nil` here too (BT-6776). With no removal
running, a missing metadata row is read again: a removal that finished since the
first read has dropped the reverse-index row, and a class without a metadata row
that was not removed still answers its name.
""".
-spec live_name(pid()) -> beamtalk_object_class:class_name() | nil.
live_name(ClassPid) ->
    case class_name_or_undefined(ClassPid) of
        undefined -> nil;
        ClassName -> name_unless_removed(ClassName, ClassPid)
    end.

-spec name_unless_removed(beamtalk_object_class:class_name(), pid()) ->
    beamtalk_object_class:class_name() | nil.
name_unless_removed(ClassName, ClassPid) ->
    case lookup_named_superclass(ClassName) of
        {ok, _} ->
            ClassName;
        not_found ->
            case beamtalk_class_removal:in_progress(ClassName) of
                true ->
                    nil;
                false ->
                    case class_name_or_undefined(ClassPid) of
                        undefined -> nil;
                        Still -> Still
                    end
            end
    end.

-doc """
The registered name of the class whose process the caller is, or `undefined`
for a process that is not a class process. Read from the pid reverse index (no
message, so it is safe inside the class's own process, where a call to itself
would exit `calling_self`).
""".
-spec own_class_name() -> beamtalk_object_class:class_name() | undefined.
own_class_name() -> class_name_or_undefined(self()).

-doc """
Get the superclass, preferring a deadlock-safe metadata lookup.

Mirrors `beamtalk_object_class:module_name_safe/1`: resolves via
`beamtalk_class_registry:class_name_for_pid/1` (a pure ETS reverse lookup, no
message send) followed by `beamtalk_class_metadata:lookup_superclass/1` — the
same ETS row `beamtalk_class_dispatch` reads on the dispatch hot path, kept in
published by `beamtalk_class_registrar` at
every start and redefinition. The row is the
only source: a pid with no row exits `noproc` (`row_missing/2`).

A class process serves no `superclass` call (BT-6240), so there is no second
source for the superclass that could disagree with the one dispatch uses
mid-reload (ADR 0057).
""".
-spec superclass_safe(class_ref()) -> beamtalk_object_class:class_name() | none.
superclass_safe(Class) ->
    read_published(
        Class,
        fun beamtalk_class_metadata:lookup_superclass/1,
        superclass
    ).

-doc """
Local (non-inherited) instance-method selectors, preferring a message-free read.

A call into the class process would queue behind whatever `ClassPid` is running,
so calling it from inside another class's handler (`Foo methods`,
`allInstVarNames`, the protocol-conformance walk, ...) would deadlock two busy
classes against each other until the 5s call timeout (BT-3826; the invariant is
"a class process never makes a blocking call into another class process while
handling a call"). This reads the selectors the owning class published with
`beamtalk_class_publish:publish_reflection/1`; the process serves no such call
(BT-6240).

A pid with no row to read -- a removed class, or another node's pid, which this
node's tables cannot name -- exits `noproc` (`row_missing/2`).
""".
-spec instance_methods_safe(class_ref()) -> [beamtalk_object_class:selector()].
instance_methods_safe(Class) ->
    read_published(
        Class,
        fun beamtalk_class_metadata:lookup_instance_methods/1,
        methods
    ).

-doc """
The class's module, from its row; `undefined` for a class that has none (a
ClassBuilder class), which the row stores as an unset module.

A pid with no row exits `noproc`, as for `instance_methods_safe/1`.
""".
-spec module_safe(class_ref()) -> atom().
module_safe(Class) ->
    read_published(
        Class,
        fun(ClassName) ->
            case beamtalk_class_metadata:lookup_module(ClassName) of
                {ok, Module} ->
                    {ok, Module};
                not_found ->
                    case row_published(ClassName) of
                        true -> {ok, undefined};
                        false -> not_found
                    end
            end
        end,
        module_name
    ).

-doc """
Own declared instance variables (not inherited), preferring a message-free read.

Same contract as `instance_methods_safe/1`.
""".
-spec instance_variables_safe(class_ref()) -> [atom()].
instance_variables_safe(Class) ->
    read_published(
        Class,
        fun beamtalk_class_metadata:lookup_instance_variables/1,
        instance_variables
    ).

-doc """
Local (non-inherited) class-side method selectors, preferring a message-free read.

The selectors are the `selectors` field of the unified metadata row that
`publish_class/5` keeps current (and `publish_reflection/1` refreshes), the same
source `beamtalk_class_dispatch` reads -- so unlike `beamtalk_object_class:local_class_methods/1` this
never queues behind the owning class. A pid with no row exits `noproc`, as for
`instance_methods_safe/1`.
""".
-spec local_class_method_selectors_safe(class_ref()) -> [beamtalk_object_class:selector()].
local_class_method_selectors_safe(Class) ->
    read_published(Class, fun lookup_class_selectors/1, get_local_class_methods).

-spec lookup_class_selectors(beamtalk_object_class:class_name()) ->
    {ok, [beamtalk_object_class:selector()]} | not_found.
lookup_class_selectors(ClassName) ->
    case beamtalk_class_metadata:lookup_methods(ClassName) of
        {ok, _Module, Selectors} -> {ok, Selectors};
        not_found -> not_found
    end.

-doc """
The own instance (`instance_selectors`) or class-side (`class_selectors`) selectors of
the class named `ClassName`, from its row, read by name: no pid is involved, so it
never exits `noproc`. `[]` when the row is missing or does not hold the fact. The
reader behind `classMethods/1`, `classLocalMethods/1` and `classIncludesSelector/2`
(BT-6432), which resolve the name with `ensure_class/1` first.
""".
-spec named_selectors(instance_selectors | class_selectors, beamtalk_object_class:class_name()) ->
    [beamtalk_object_class:selector()].
named_selectors(Kind, ClassName) ->
    case lookup_named_selectors(Kind, ClassName) of
        {ok, Selectors} -> Selectors;
        not_found -> []
    end.

-doc """
`named_selectors/2` that tells a missing row (`not_found`) from a row with no selectors
(`{ok, []}`), for a caller that must not answer empty for a class whose row exists (BT-6468).
""".
-spec lookup_named_selectors(
    instance_selectors | class_selectors, beamtalk_object_class:class_name()
) -> {ok, [beamtalk_object_class:selector()]} | not_found.
lookup_named_selectors(instance_selectors, ClassName) ->
    named_row(ClassName, fun beamtalk_class_metadata:lookup_instance_methods/1);
lookup_named_selectors(class_selectors, ClassName) ->
    named_row(ClassName, fun lookup_class_selectors/1).

%% BT-6484: every read by name goes through here. A class exists for a reader once it
%% has a row (`beamtalk_class_metadata:is_published/1`), as for
%% `beamtalk_class_registry:ensure_class/1`.
-spec named_row(beamtalk_object_class:class_name(), fun((atom()) -> {ok, T} | not_found)) ->
    {ok, T} | not_found.
named_row(ClassName, Lookup) ->
    case beamtalk_class_metadata:is_published(ClassName) of
        true -> Lookup(ClassName);
        false -> not_found
    end.

%% `named_row/2`'s value, or `Default` for a missing row.
-spec named_row(beamtalk_object_class:class_name(), fun((atom()) -> {ok, T} | not_found), T) -> T.
named_row(ClassName, Lookup, Default) ->
    case named_row(ClassName, Lookup) of
        {ok, Value} -> Value;
        not_found -> Default
    end.

-doc """
The module of the class named `ClassName`, from its row, read by name (BT-6468): no pid
is involved, so it never exits `noproc`. `undefined` for a class with no module (a
ClassBuilder class) and for a name with no row.
""".
-spec named_module(beamtalk_object_class:class_name()) -> atom().
named_module(ClassName) ->
    named_row(ClassName, fun beamtalk_class_metadata:lookup_module/1, undefined).

-doc """
The own declared instance variables of the class named `ClassName`, from its row, read
by name (BT-6479): never exits `noproc`; `[]` for a name with no row.
""".
-spec named_instance_variables(beamtalk_object_class:class_name()) -> [atom()].
named_instance_variables(ClassName) ->
    named_row(ClassName, fun beamtalk_class_metadata:lookup_instance_variables/1, []).

-doc """
The doc of the class named `ClassName`, from its row, read by name (BT-6479): never exits
`noproc`; `none` (unset) for a name with no row.
""".
-spec named_class_doc(beamtalk_object_class:class_name()) -> term().
named_class_doc(ClassName) ->
    named_row(ClassName, fun beamtalk_class_metadata:lookup_class_doc/1, none).

-doc """
The superclass of the class named `ClassName`, from its row, read by name (BT-6468):
never exits `noproc`. `none` for a root class and for a name with no row.
""".
-spec named_superclass(beamtalk_object_class:class_name()) ->
    beamtalk_object_class:class_name() | none.
named_superclass(ClassName) ->
    named_row(ClassName, fun beamtalk_class_metadata:lookup_superclass/1, none).

-doc """
`named_superclass/1` that tells a missing row (`not_found`) from a root class (`{ok, none}`).
Every row has a superclass (`none` for a root), so this is also the row-presence check of a
read through a class object (`beamtalk_behaviour_intrinsics`, BT-6519).
""".
-spec lookup_named_superclass(beamtalk_object_class:class_name()) ->
    {ok, beamtalk_object_class:class_name() | none} | not_found.
lookup_named_superclass(ClassName) ->
    named_row(ClassName, fun beamtalk_class_metadata:lookup_superclass/1).

-doc """
Local instance methods as `selector => MethodInfo`, preferring a message-free read.

Reads the per-method records the owning class published with
`beamtalk_class_publish:publish_reflection/1`. A pid with no row exits `noproc`, as
for `instance_methods_safe/1`.
""".
-spec local_instance_method_infos_safe(class_ref()) -> #{beamtalk_object_class:selector() => map()}.
local_instance_method_infos_safe(Class) ->
    read_published(
        Class,
        fun(ClassName) ->
            case row_published(ClassName) of
                true ->
                    {ok,
                        maps:map(
                            fun(_Sel, #{info := Info}) -> Info end,
                            beamtalk_class_metadata:lookup_method_records(ClassName, instance)
                        )};
                false ->
                    not_found
            end
        end,
        get_instance_methods
    ).

-doc """
Resolve `Selector` to a `CompiledMethod` map on `ClassPid`'s own method table
(`Side = instance`) or, for `Side = class`, on its class-side table and then the
superclass chain's (the walk `{class_method, Sel}` has always done). Returns
`nil` when not found.

Message-free for a published local class: reads the per-method records
`beamtalk_class_publish:publish_reflection/1` keeps current, so it never queues behind a busy class
process (BT-3832 -- `beamtalk_method_resolver` runs inside class handlers via
`Behaviour >>`). A pid with no row exits `noproc` (`row_missing/2`).
""".
-spec compiled_method_safe(class_ref(), instance | class, beamtalk_object_class:selector()) ->
    map() | 'nil'.
compiled_method_safe(ClassName, Side, Selector) when is_atom(ClassName) ->
    case beamtalk_class_metadata:is_published(ClassName) of
        true -> published_compiled_method(ClassName, Side, Selector);
        false -> class_not_found(ClassName)
    end;
compiled_method_safe(ClassPid, Side, Selector) ->
    case published_class_name(ClassPid) of
        {ok, ClassName} ->
            published_compiled_method(ClassName, Side, Selector);
        not_found ->
            %% No row found by pid (see `read_published/3`): ask the process who it is.
            case await_name(ClassPid) of
                {ok, ClassName} ->
                    case row_published(ClassName) of
                        true -> published_compiled_method(ClassName, Side, Selector);
                        false -> row_missing(ClassPid, {compiled_method, Side, Selector}, ClassName)
                    end;
                none ->
                    row_missing(ClassPid, {compiled_method, Side, Selector}, none)
            end
    end.

-doc """
The class doc from its published metadata row (BT-4262), preferring a message-free read.

No message goes to the class, so it answers from inside the class's own process and
while the class waits on another one. A pid with no row exits `noproc`
(`row_missing/2`).
""".
-spec class_doc_safe(class_ref()) -> term().
class_doc_safe(Class) ->
    read_published(Class, fun beamtalk_class_metadata:lookup_class_doc/1, get_doc).

-doc """
Own field defaults (`field => default expression`), preferring a message-free read.

The row publishes the whole map with the class (`publish_class/5`), so a class with a
row answers without a call; a pid with no row exits `noproc` (`row_missing/2`).
""".
-spec field_defaults_safe(class_ref()) -> map().
field_defaults_safe(Class) ->
    read_published(
        Class,
        fun(ClassName) ->
            case row_published(ClassName) of
                true -> {ok, beamtalk_class_metadata:lookup_field_defaults(ClassName)};
                false -> not_found
            end
        end,
        field_defaults
    ).

%% The one shape shared by the `*_safe` accessors: resolve `ClassPid` to its class
%% name through the node-local reverse index (no message; `self()` reads the
%% process dictionary), then `Lookup(ClassName)` in the class row. The row is the
%% only store for the fact (ADR 0158), so a hit never asks the process.
%%
%% A miss has causes that are not errors: a pid found through its registered name
%% before `beamtalk_class_registrar` has published the
%% row; a live class whose pid the reverse index does not hold (a table lost
%% with its heir, as in a test that stops the runtime application); and a pid on
%% another node (a metaclass object still carries its pid on the wire, BT-5275).
%% `await_name/1` asks the process who it is, with the one call it still serves
%% for that (`class_name`; the name is identity, not a fact kept in the state),
%% and waits for a class that is being published; the row is then read by that name, so a remote
%% class is answered from this node's class of the same name, as a class
%% reference from another node resolves by name (ADR 0126). Every other miss is
%% `row_missing/2`.
%%
%% **Contract (BT-6432).** This is the low-level read by pid, and it may exit `noproc`
%% for a pid with no row: a class removed on purpose, a crashed one whose entry the
%% monitor has purged, or a pid that never published. A class object is not read this
%% way (it stands for its name; see `named_selectors/2`), so a caller that holds a
%% class object must resolve its name before it reaches here.
%%
%% **By name (BT-6714).** A class name is read from the row at once, with no process
%% involved; a name with no row raises `class_not_found`. A caller that holds a name passes
%% the name. The pid form goes with the class process.
-spec read_published(
    class_ref(),
    fun((beamtalk_object_class:class_name()) -> {ok, Value} | not_found),
    term()
) -> Value when
    Value :: term().
read_published(ClassName, Lookup, _Tag) when is_atom(ClassName) ->
    case named_row(ClassName, Lookup) of
        {ok, Value} -> Value;
        not_found -> class_not_found(ClassName)
    end;
read_published(ClassPid, Lookup, Tag) ->
    case read_row(ClassPid, Lookup) of
        {ok, Value} ->
            Value;
        not_found ->
            case await_name(ClassPid) of
                {ok, ClassName} ->
                    case Lookup(ClassName) of
                        {ok, Value} -> Value;
                        not_found -> row_missing(ClassPid, Tag, ClassName)
                    end;
                none ->
                    row_missing(ClassPid, Tag, none)
            end
    end.

-doc """
`Read(ClassName)`, for a walk that found the class `ClassName` just before and must not fail
when its row goes in between. `{moved, Name}`: the row went, and the class is under `Name` now
(a rename that finished meanwhile, or the same name when it holds a class again), so the walk
goes on there. `gone`: no class holds the name, nor one it was renamed to.

Only the `class_not_found` that a read of `ClassName` itself raises is answered this way.
""".
-spec read_or_moved(
    beamtalk_object_class:class_name(), fun((beamtalk_object_class:class_name()) -> T)
) -> {ok, T} | {moved, beamtalk_object_class:class_name()} | gone.
read_or_moved(ClassName, Read) ->
    try
        {ok, Read(ClassName)}
    catch
        error:#{error := #beamtalk_error{kind = class_not_found, class = ClassName}} ->
            case beamtalk_class_registry:current_name(ClassName) of
                {ok, Now} -> {moved, Now};
                not_found -> gone
            end
    end.

-spec class_not_found(beamtalk_object_class:class_name()) -> no_return().
class_not_found(ClassName) ->
    beamtalk_error:raise(beamtalk_error:new(class_not_found, ClassName)).

-spec read_row(pid(), fun((beamtalk_object_class:class_name()) -> {ok, Value} | not_found)) ->
    {ok, Value} | not_found
when
    Value :: term().
read_row(ClassPid, Lookup) ->
    case reflection_class_name(ClassPid) of
        {ok, ClassName} -> Lookup(ClassName);
        not_found -> not_found
    end.

%% The class's own name, asked of its process, once the class is published. A removed class
%% exits `noproc` here, the contract the dead-class guards
%% in `beamtalk_interface` and `beamtalk_repl_ops_browse` catch. The calling process
%% is never asked: it would call itself.
-spec await_name(pid()) -> {ok, beamtalk_object_class:class_name()} | none.
await_name(ClassPid) ->
    await_name(ClassPid, 5000).

-spec await_name(pid(), timeout()) -> {ok, beamtalk_object_class:class_name()} | none.
await_name(ClassPid, _Timeout) when ClassPid =:= self() ->
    none;
await_name(ClassPid, Timeout) ->
    case gen_server:call(ClassPid, class_name, Timeout) of
        undefined ->
            none;
        ClassName ->
            _ = node(ClassPid) =:= node() andalso beamtalk_class_registrar:sync(Timeout),
            {ok, ClassName}
    end.

%% `ClassPid` has no row to read even once it is published: it never was. Exits the
%% way a `gen_server:call` to a gone process does, which the dead-class guards
%% catch. A live class on another node is not gone: this node has no class of its
%% name, so the read raises `class_not_found` naming the node.
-spec row_missing(pid(), term(), beamtalk_object_class:class_name() | none) -> no_return().
row_missing(ClassPid, Tag, Name) when node(ClassPid) =/= node(), Name =/= none ->
    Selector =
        case Tag of
            {compiled_method, _Side, Sel} -> Sel;
            _ -> Tag
        end,
    beamtalk_error:raise(
        beamtalk_error:with_details(
            beamtalk_error:with_hint(
                beamtalk_error:new(class_not_found, Name, Selector),
                beamtalk_error:format_text(
                    "the class process ~p is on node ~p and this node has no class ~p to "
                    "answer for it",
                    [ClassPid, node(ClassPid), Name]
                )
            ),
            #{node => node(ClassPid)}
        )
    );
row_missing(ClassPid, Tag, _Name) ->
    exit({noproc, {gen_server, call, [ClassPid, Tag]}}).

%% A class name for a pid whose reflection state is in ETS, else `not_found`.
-spec published_class_name(pid()) -> {ok, beamtalk_object_class:class_name()} | not_found.
published_class_name(ClassPid) ->
    case reflection_class_name(ClassPid) of
        {ok, ClassName} ->
            case row_published(ClassName) of
                true -> {ok, ClassName};
                false -> not_found
            end;
        not_found ->
            not_found
    end.

%% Has `ClassName` published its reflection row? The one rule behind every reader
%% that needs a row to exist before it trusts an empty answer (a class with no
%% fields or defaults is indistinguishable from an unpublished one otherwise).
-spec row_published(beamtalk_object_class:class_name()) -> boolean().
row_published(ClassName) ->
    case beamtalk_class_metadata:lookup_instance_methods(ClassName) of
        {ok, _} -> true;
        not_found -> false
    end.

-spec published_compiled_method(
    beamtalk_object_class:class_name(), instance | class, beamtalk_object_class:selector()
) ->
    map() | 'nil'.
published_compiled_method(ClassName, instance, Selector) ->
    local_compiled_method(ClassName, instance, Selector);
published_compiled_method(ClassName, class, Selector) ->
    StepFun = fun(Name, _Depth) ->
        case local_compiled_method(Name, class, Selector) of
            nil ->
                case beamtalk_class_metadata:lookup_superclass(Name) of
                    {ok, none} -> not_found;
                    {ok, Super} -> {next, Super};
                    not_found -> not_found
                end;
            Method ->
                {found, Method}
        end
    end,
    Ctx = #{start => ClassName, selector => Selector},
    case beamtalk_hierarchy:walk_or_warn(ClassName, StepFun, published_compiled_method, Ctx) of
        {found, Method} -> Method;
        not_found -> nil;
        {cycle, _} -> nil
    end.

%% `ClassName`'s own `CompiledMethod` for `Selector` (no chain walk), or `nil`.
-spec local_compiled_method(
    beamtalk_object_class:class_name(), instance | class, beamtalk_object_class:selector()
) ->
    map() | 'nil'.
local_compiled_method(ClassName, Side, Selector) ->
    case beamtalk_class_metadata:lookup_method_record(ClassName, Side, Selector) of
        {ok, #{info := Info, source := Source, signature := Sig, doc := Doc}} ->
            compiled_method_map(ClassName, Side, Selector, Info, Source, Sig, Doc);
        not_found ->
            nil
    end.

%% The one constructor for a `CompiledMethod` map, shared by the
%% `{method, _}` / `{class_method, _}` handlers and the ETS read path.
-spec compiled_method_map(
    beamtalk_object_class:class_name(),
    instance | class,
    beamtalk_object_class:selector(),
    map(),
    binary(),
    term(),
    term()
) -> map().
compiled_method_map(ClassName, Side, Selector, Info, Source, Sig, Doc) ->
    #{
        ?BT_CLASS_TAG_KEY => 'CompiledMethod',
        '__selector__' => Selector,
        '__source__' => Source,
        '__signature__' => Sig,
        '__method_info__' => Info,
        '__doc__' => Doc,
        %% ADR 0127 §12: `CompiledMethod origin` is looked up lazily from these
        %% two keys by `beamtalk_compiled_method_ops` when reflection asks for
        %% it. It is never computed here: this constructor also serves method
        %% resolution, and an xref read per resolution cost ~20 us (BT-4071).
        '__defining_class__' => ClassName,
        '__side__' => Side
    }.

%% The class name for a pid, from the node-local reverse index (no message).
-spec reflection_class_name(pid()) -> {ok, beamtalk_object_class:class_name()} | not_found.
reflection_class_name(ClassPid) ->
    beamtalk_class_registry:class_name_for_pid(ClassPid).
