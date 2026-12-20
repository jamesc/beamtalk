%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_class_row).

%%% **DDD Context:** Runtime Context (test support)

-moduledoc """
Shared EUnit fixture: change part of an existing class-metadata row through the
whole-row writer (BT-5941, ADR 0158 D1).

Tests used to seed a row fact by fact with per-field `ets:update_element/3`
setters on `beamtalk_class_metadata`. Those setters are gone: the class process
publishes every post-registration change with
`beamtalk_class_metadata:publish_update/2` (one `ets:insert/2` of the whole
row), so a test that needs a row in a given state does the same. Each function
here reads the row's current facts, replaces the ones it is named for and
publishes the result with `publish_update/2`.

A missing row (or table) is a no-op, as it is for `publish_update/2`.

The runtime-fun gate is derived by `publish_update/2` from the funs table, so
the funs a test wants gated must be installed first
(`beamtalk_class_metadata:put_class_method_fun/3`); the gate then opens exactly
when the class has at least one.

BT-6239: `beamtalk_object_class:put_method/3,4` and `put_class_method/3,4` are
gone; a method change goes through the edit path (`compile:source:`). A test
that needs a *runtime fun* as a method, which source cannot express (a fun
closing over test state, or a fun shadowing a compiled method to exercise the
runtime-fun gate), installs it with `install_instance_fun/3`,
`install_class_fun/3` or `shadow_class_method/3` (any class, compiled or not,
through the whole-row writer the old `put_class_method` ended in).
""".

-export([
    insert/5,
    as_class_process/1,
    forget_class_process/1,
    merge_identity/5,
    delete/1,
    put_facts/2,
    put_backing_module/2,
    put_reflection/2,
    put_flags/2,
    put_class_doc/2,
    set_runtime_class_methods/2,
    install_instance_fun/3,
    install_instance_fun/4,
    install_class_fun/3,
    install_class_fun/4,
    reload_class_fun/3,
    shadow_class_method/3,
    snapshot_tables/0,
    restore_tables/1,
    save_metadata_rows/0,
    restore_metadata_rows/1,
    save_class_pids/0,
    restore_class_pids/1,
    awaits_rename/1
]).

-define(FUN_TABLE, beamtalk_class_method_funs).

%% `insert/5` leaves facts unset (`undefined`) on purpose, which the production
%% `publish_facts()` type does not allow: a class process always publishes them all.
-dialyzer({nowarn_function, insert/5}).

-doc """
Create the metadata row of `Name` through `beamtalk_class_metadata:publish/3`
(mode `create`), owned by the calling process, as a class process's `init/1`
does. `module`, `selectors`, `superclass` and `is_abstract` are the four
identity facts a test names; every other published fact is left unset
(`undefined`, or the empty default), so a test that exercises one fact in
isolation sees no other. `undefined` for an identity fact leaves it unset.
""".
-spec insert(
    atom(), module() | undefined, [atom()] | undefined, atom() | undefined, boolean() | undefined
) ->
    ok.
insert(Name, Module, Selectors, Superclass, IsAbstract) ->
    beamtalk_class_metadata:publish(Name, create, #{
        module => Module,
        selectors => Selectors,
        superclass => Superclass,
        is_abstract => IsAbstract,
        instance_methods => undefined,
        instance_variables => undefined,
        method_return_types => undefined,
        class_method_return_types => undefined,
        is_sealed => undefined,
        is_typed => undefined,
        is_internal => undefined,
        shape_version => undefined,
        direct_constructors => [],
        defines_user_class_new1 => undefined,
        defines_user_class_new0 => undefined,
        process_bound_selectors => undefined,
        constant_class_methods => #{},
        caller_safe_primitives => #{},
        doc => undefined,
        field_defaults => #{},
        is_constructible => undefined,
        backing_module => none,
        method_records => #{instance => #{}, class => #{}},
        runtime_funs => #{}
    }).

-doc """
Replace the four identity facts of an **existing** row (a reload that moves a
class to another module or superclass), keeping every other fact and the
installed runtime funs. A missing row is created with `insert/5`.
""".
-spec merge_identity(
    atom(), module() | undefined, [atom()] | undefined, atom() | undefined, boolean() | undefined
) ->
    ok.
merge_identity(Name, Module, Selectors, Superclass, IsAbstract) ->
    case beamtalk_class_metadata:snapshot(Name) of
        not_found ->
            insert(Name, Module, Selectors, Superclass, IsAbstract);
        {ok, _} ->
            put_facts(Name, #{
                module => Module,
                selectors => Selectors,
                superclass => Superclass,
                is_abstract => IsAbstract
            })
    end.

-doc """
Republish `Name`'s row (`beamtalk_class_metadata:publish/3`, mode `reload`)
with `Changes` over its current facts. `Changes` may name any key of
`beamtalk_class_metadata:publish_facts()`; `method_records` and `runtime_funs`
default to what the tables hold now, so `runtime_funs => #{}` drops every fun of
the class and closes the gate. A missing row is a no-op.
""".
-spec put_facts(atom(), map()) -> ok.
put_facts(Name, Changes) ->
    beamtalk_class_metadata:new(),
    case beamtalk_class_metadata:snapshot(Name) of
        not_found ->
            ok;
        {ok, Row} ->
            Current = maps:with(
                [
                    module,
                    selectors,
                    superclass,
                    is_abstract,
                    instance_methods,
                    instance_variables,
                    method_return_types,
                    class_method_return_types,
                    is_sealed,
                    is_typed,
                    is_internal,
                    shape_version,
                    direct_constructors,
                    defines_user_class_new1,
                    defines_user_class_new0,
                    process_bound_selectors,
                    constant_class_methods,
                    caller_safe_primitives,
                    doc,
                    field_defaults,
                    is_constructible
                ],
                Row
            ),
            Backing =
                case ets:match(beamtalk_backing_module_index, {'$1', Name, '_'}) of
                    [[Module] | _] -> Module;
                    _ -> none
                end,
            beamtalk_class_metadata:publish(
                Name,
                reload,
                maps:merge(
                    Current#{
                        backing_module => Backing,
                        method_records => #{
                            instance => beamtalk_class_metadata:lookup_method_records(
                                Name, instance
                            ),
                            class => beamtalk_class_metadata:lookup_method_records(Name, class)
                        },
                        runtime_funs => funs(Name)
                    },
                    Changes
                )
            )
    end.

-doc """
Index `Name` as delegating to the native `BackingModule` (ADR 0056), through the
whole-row writer. The row is created first when `Name` has none, so a test can
name a class that has no process.
""".
-spec put_backing_module(atom(), atom() | none) -> ok.
put_backing_module(Name, BackingModule) ->
    case beamtalk_class_metadata:snapshot(Name) of
        not_found -> ok = insert(Name, undefined, [], 'Object', false);
        {ok, _} -> ok
    end,
    put_facts(Name, #{backing_module => BackingModule}).

-doc """
Make the calling process the class process of `Name` as far as a reader can tell:
record its pid in the reverse index, the way `init/1` does. A class process's
self-view (`beamtalk_object_class_read:own_class_name/0`) is read from there.
Undo with `forget_class_process/1`.
""".
-spec as_class_process(atom()) -> ok.
as_class_process(Name) ->
    beamtalk_class_registry:record_class_pid(self(), Name).

-doc "Undo `as_class_process/1` for the calling process.".
-spec forget_class_process(atom()) -> ok.
forget_class_process(Name) ->
    beamtalk_class_registry:forget_class_pids(self(), Name).

-doc """
Remove `Name`'s row and everything hung off it, whoever wrote it: the row by its
owner, then the funs, method records and subclass edge each other writer stamped
(`beamtalk_class_metadata:delete_if_owner/2`, once per owner). Safe if the row,
or the table, does not exist.
""".
-spec delete(atom()) -> ok.
delete(Name) ->
    beamtalk_class_metadata:new(),
    RowOwners =
        case beamtalk_class_metadata:lookup_owner(Name) of
            {ok, Owner} -> [Owner];
            not_found -> []
        end,
    %% The row's owner first: a row naming another owner is left alone.
    Others =
        lists:usort(
            [
                self()
                | stamped_owners(?FUN_TABLE, {{Name, '_'}, '_', '$1'}) ++
                    stamped_owners(beamtalk_class_method_records, {{Name, '_', '_'}, '_', '$1'}) ++
                    stamped_owners(beamtalk_class_subclass_index, {{'_', Name}, '$1'})
            ]
        ),
    lists:foreach(
        fun(Owner) -> beamtalk_class_metadata:delete_if_owner(Name, Owner) end,
        RowOwners ++ (Others -- RowOwners)
    ).

stamped_owners(Table, Pattern) ->
    try
        [Owner || [Owner] <- ets:match(Table, Pattern), is_pid(Owner)]
    catch
        error:badarg -> []
    end.

-doc """
Save the class-metadata tables (rows, class-method funs, subclass index) so a
test that rewrites them can put them back with `restore_tables/1`.

White-box: reads the tables directly. For tests of the tables themselves and
of registry code that reads them; a test that only needs a class row should use
the public `beamtalk_class_metadata` / `beamtalk_class_registry` API.
""".
-spec snapshot_tables() -> {list(), list(), list()}.
snapshot_tables() ->
    beamtalk_class_metadata:new(),
    {
        ets:tab2list(beamtalk_class_metadata),
        ets:tab2list(?FUN_TABLE),
        ets:tab2list(beamtalk_class_subclass_index)
    }.

-doc """
Put the tables back as `snapshot_tables/0` saw them (recreating any a test
dropped) and drop derived facts cached against the test's rows, which a raw
restore bypasses (BT-4064).
""".
-spec restore_tables({list(), list(), list()}) -> ok.
%% White-box: restore plumbing: puts back the class tables a test rewrote (allowlisted under BT-6141).
restore_tables({Meta, Funs, Index}) ->
    beamtalk_class_metadata:new(),
    ets:delete_all_objects(beamtalk_class_metadata),
    ets:delete_all_objects(?FUN_TABLE),
    ets:delete_all_objects(beamtalk_class_subclass_index),
    ets:insert(beamtalk_class_metadata, Meta),
    ets:insert(?FUN_TABLE, Funs),
    ets:insert(beamtalk_class_subclass_index, Index),
    beamtalk_class_derived_cache:invalidate(),
    ok.

-doc """
Save the class-metadata rows without creating the table, for a test of
`beamtalk_class_metadata:new/0` itself: `{missing, []}` if the table does not
exist yet, else `{exists, Rows}`. Put back with `restore_metadata_rows/1`.
""".
-spec save_metadata_rows() -> {missing | exists, list()}.
save_metadata_rows() ->
    case ets:info(beamtalk_class_metadata) of
        undefined -> {missing, []};
        _ -> {exists, ets:tab2list(beamtalk_class_metadata)}
    end.

-doc """
Undo a test of `beamtalk_class_metadata:new/0`. A table the test created is
dropped, but only if the calling process owns it (a runtime-owned table is
left alone); a table that existed has its rows put back, and derived facts
cached against the test's rows are dropped (BT-4064).
""".
-spec restore_metadata_rows({missing | exists, list()}) -> ok.
%% White-box: restore plumbing: puts back the metadata rows a test rewrote (allowlisted under BT-6141).
restore_metadata_rows({missing, _}) ->
    case ets:info(beamtalk_class_metadata, owner) =:= self() of
        true -> ets:delete(beamtalk_class_metadata);
        false -> ok
    end,
    ok;
%% White-box: restore plumbing: puts back the metadata rows a test rewrote (allowlisted under BT-6141).
restore_metadata_rows({exists, Saved}) ->
    ets:delete_all_objects(beamtalk_class_metadata),
    ets:insert(beamtalk_class_metadata, Saved),
    beamtalk_class_derived_cache:invalidate(),
    ok.

-doc """
Save the class-pid rows, for a test that drops and recreates
`beamtalk_class_pids`: `{missing, []}` if there is no table, `{owned, Rows}`
if the calling process owns it (so it may drop it), `{foreign, Rows}` if a
persistent process owns it (leave it alone).
""".
-spec save_class_pids() -> {missing | owned | foreign, list()}.
save_class_pids() ->
    case ets:info(beamtalk_class_pids) of
        undefined ->
            {missing, []};
        _ ->
            Saved = ets:tab2list(beamtalk_class_pids),
            case ets:info(beamtalk_class_pids, owner) =:= self() of
                true -> {owned, Saved};
                false -> {foreign, Saved}
            end
    end.

-doc """
Put the class-pid rows back as `save_class_pids/0` saw them, recreating the
table through the registry if the test dropped it.
""".
-spec restore_class_pids({missing | owned | foreign, list()}) -> ok.
restore_class_pids({missing, _}) ->
    beamtalk_class_registry:ensure_pid_table();
%% White-box: restore plumbing: puts back the class pid rows a test rewrote (allowlisted under BT-6141).
restore_class_pids({owned, Saved}) ->
    ok = beamtalk_class_registry:ensure_pid_table(),
    ets:insert(beamtalk_class_pids, Saved),
    ok;
restore_class_pids({foreign, _}) ->
    ok.

-doc "Replace the reflection facts (instance methods, ivars, return-type maps).".
-spec put_reflection(atom(), #{
    instance_methods := [atom()],
    instance_variables := [atom()],
    method_return_types := map(),
    class_method_return_types := map()
}) -> ok.
put_reflection(Name, Refl) ->
    update(Name, Refl).

-doc "Replace the flags (`is_sealed`, `is_typed`, `is_internal`, `shape_version`).".
-spec put_flags(atom(), #{
    is_sealed := boolean(),
    is_typed := boolean(),
    is_internal := boolean(),
    shape_version := pos_integer()
}) -> ok.
put_flags(Name, Flags) ->
    update(Name, Flags).

-doc "Replace the class doc.".
-spec put_class_doc(atom(), term()) -> ok.
put_class_doc(Name, Doc) ->
    update(Name, #{doc => Doc}).

-doc "Replace the class-side selector set; the gate follows the installed funs.".
-spec set_runtime_class_methods(atom(), [atom()]) -> ok.
set_runtime_class_methods(Name, Selectors) ->
    update(Name, #{selectors => Selectors}).

-doc """
Install `Fun` as an instance-side runtime method `Selector` on the module-less
class `ClassPid`, keeping every other method, with an empty source.

The class is reloaded with its current method map plus the new entry, the path a
`ClassBuilder` re-registration takes (`beamtalk_object_class:update_class/2`),
so the class process owns the fun and publishes the whole row. `Fun` takes the
receiver then the arguments: `fun(Self, A1, ..., An)`.
""".
-spec install_instance_fun(pid(), atom(), fun()) -> ok.
install_instance_fun(ClassPid, Selector, Fun) ->
    install_instance_fun(ClassPid, Selector, Fun, <<"">>).

-doc "As `install_instance_fun/3`, recording `Source` as the method's source text.".
-spec install_instance_fun(pid(), atom(), fun(), binary()) -> ok.
install_instance_fun(ClassPid, Selector, Fun, Source) ->
    Name = beamtalk_object_class:class_name(ClassPid),
    Methods = beamtalk_object_class_read:local_instance_method_infos_safe(ClassPid),
    reload_with(ClassPid, #{
        instance_methods => Methods#{Selector => fun_info(Fun)},
        method_source => sources(Name, instance, Selector, Source),
        method_signatures => signatures(Name, instance, Selector),
        method_return_types => return_types(Name, method_return_types, Selector)
    }).

-doc """
Install `Fun` as a class-side runtime method `Selector` on the class `ClassPid`,
through the whole-row writer (`shadow_class_method/3`). `Fun` takes the class
object then the arguments: `fun(ClassSelf, A1, ..., An)`. Works on any class.
""".
-spec install_class_fun(pid(), atom(), fun()) -> ok.
install_class_fun(ClassPid, Selector, Fun) ->
    shadow_class_method(beamtalk_object_class:class_name(ClassPid), Selector, Fun).

-doc "As `install_class_fun/3`; `Source` is accepted for call-site parity and not recorded.".
-spec install_class_fun(pid(), atom(), fun(), binary()) -> ok.
install_class_fun(ClassPid, Selector, Fun, _Source) ->
    install_class_fun(ClassPid, Selector, Fun).

-doc """
Give the module-less class `ClassPid` a class-side runtime fun `Selector` the way
a `ClassBuilder` re-registration does: the class is reloaded
(`beamtalk_object_class:update_class/2`) with its class-method map plus the fun,
so the class process owns the fun and runs it. A reload resets the class's
process-bound facts, so a send runs in the class process. Not for a class with
a module, whose meta wins on reload; use `install_class_fun/3` there.
""".
-spec reload_class_fun(pid(), atom(), fun()) -> ok.
reload_class_fun(ClassPid, Selector, Fun) ->
    Name = beamtalk_object_class:class_name(ClassPid),
    Methods = maps:map(
        fun(_Sel, #{info := Info}) -> Info end,
        beamtalk_class_metadata:lookup_method_records(Name, class)
    ),
    reload_with(ClassPid, #{
        class_methods => Methods#{Selector => fun_info(Fun)},
        class_method_source => sources(Name, class, Selector, <<"">>),
        class_method_signatures => signatures(Name, class, Selector),
        class_method_return_types => return_types(Name, class_method_return_types, Selector)
    }).

-doc """
Put a class-side runtime fun for `Selector` on the class named `Name` into the
class-method funs table and republish the row, so the fun shadows whatever the
class (or its module) holds for that selector. The class process does not own the fun: a later
publish by the class process drops it, as `remove_class_method/2` does.
""".
-spec shadow_class_method(atom(), atom(), fun()) -> ok.
shadow_class_method(Name, Selector, Fun) ->
    beamtalk_class_shadow_flags:invalidate(Name),
    ok = beamtalk_class_metadata:put_class_method_fun(Name, Selector, fun_info(Fun)),
    Selectors =
        case beamtalk_class_metadata:snapshot(Name) of
            {ok, #{selectors := Current}} -> Current;
            _ -> []
        end,
    ok = set_runtime_class_methods(Name, lists:usort([Selector | Selectors])),
    beamtalk_protocol_registry:invalidate_conforms_cache().

%% The source text of every method on `Side`, with `Selector`'s replaced.
sources(Name, Side, Selector, Source) ->
    Records = beamtalk_class_metadata:lookup_method_records(Name, Side),
    Current = maps:from_list([
        {Sel, Src}
     || {Sel, #{source := Src}} <- maps:to_list(Records), is_binary(Src)
    ]),
    Current#{Selector => Source}.

%% The signature of every method on `Side` except `Selector` (a fun has none).
signatures(Name, Side, Selector) ->
    Records = beamtalk_class_metadata:lookup_method_records(Name, Side),
    maps:remove(
        Selector,
        maps:from_list([
            {Sel, Sig}
         || {Sel, #{signature := Sig}} <- maps:to_list(Records), is_binary(Sig)
        ])
    ).

%% The published return types except `Selector`'s (a fun has none declared).
return_types(Name, Key, Selector) ->
    case beamtalk_class_metadata:snapshot(Name) of
        {ok, Row} -> maps:remove(Selector, maps:get(Key, Row, #{}));
        not_found -> #{}
    end.

fun_info(Fun) ->
    {arity, Arity} = erlang:fun_info(Fun, arity),
    #{block => Fun, arity => Arity}.

%% Reload the class with `Changes` over its current field defaults, keeping the
%% rest of its state: a reload clears `field_defaults` unless the info names them.
reload_with(ClassPid, Changes) ->
    Name = beamtalk_object_class:class_name(ClassPid),
    Info = Changes#{field_defaults => beamtalk_object_class_read:field_defaults_safe(ClassPid)},
    {ok, _} = beamtalk_object_class:update_class(Name, Info),
    ok.

%% Publish `Changes` over the row's current facts.
update(Name, Changes) ->
    beamtalk_class_metadata:new(),
    case beamtalk_class_metadata:snapshot(Name) of
        not_found ->
            ok;
        {ok, Row} ->
            Current = maps:with(
                [
                    selectors,
                    instance_methods,
                    instance_variables,
                    method_return_types,
                    class_method_return_types,
                    is_sealed,
                    is_typed,
                    is_internal,
                    shape_version,
                    doc
                ],
                Row
            ),
            beamtalk_class_metadata:publish_update(
                Name,
                maps:merge(Current, Changes#{
                    method_records => #{
                        instance => beamtalk_class_metadata:lookup_method_records(Name, instance),
                        class => beamtalk_class_metadata:lookup_method_records(Name, class)
                    },
                    runtime_funs => funs(Name)
                })
            )
    end.

funs(Name) ->
    maps:from_list([
        {Sel, Info}
     || [Sel, Info] <- ets:match(?FUN_TABLE, {{Name, '$1'}, '$2', '_'})
    ]).

-doc """
Whether some process waits for a rename of `Name` to finish
(`beamtalk_class_registry:await_rename/1`): a reader, or the starter of a first start of
the old name (BT-6520).
""".
-spec awaits_rename(atom()) -> boolean().
awaits_rename(Name) ->
    %% White-box: the runtime-owned waiters table of `beamtalk_class_removal:await_mark/3`.
    ets:whereis(beamtalk_class_removal_waiters) =/= undefined andalso
        ets:lookup(beamtalk_class_removal_waiters, {rename, Name}) =/= [].
