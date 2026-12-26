%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_class_row).

%%% **DDD Context:** Runtime Context (test support)

-moduledoc """
Shared EUnit fixture: change part of an existing class-metadata row through the
whole-row writer (BT-5941, ADR 0158 D1).

Tests used to seed a row fact by fact with per-field `ets:update_element/3`
setters on `beamtalk_class_metadata`. Those setters are gone: `beamtalk_class_registrar`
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
    drop_rows/0,
    drop_row/1,
    class_tables/0,
    snapshot_tables/0,
    restore_tables/1,
    save_metadata_rows/0,
    restore_metadata_rows/1,
    awaits_registrar/1
]).

-define(FUN_TABLE, beamtalk_class_method_funs).

%% `insert/5` leaves facts unset (`undefined`) on purpose, which the production
%% `publish_facts()` type does not allow: a definition always publishes them all.
%% Not so the selectors, which the writer reads: see `selectors/1`.
-dialyzer({nowarn_function, insert/5}).

-doc """
Create the metadata row of `Name` through `beamtalk_class_metadata:publish/3`
(mode `create`), owned by the calling process. `module`, `selectors`, `superclass` and `is_abstract` are the four
identity facts a test names; every other published fact is left unset
(`undefined`, or the empty default), so a test that exercises one fact in
isolation sees no other. `undefined` for an identity fact leaves it unset, except that a
class without selectors has none (`[]`).
""".
-spec insert(
    atom(), module() | undefined, [atom()] | undefined, atom() | undefined, boolean() | undefined
) ->
    ok.
insert(Name, Module, Selectors, Superclass, IsAbstract) ->
    beamtalk_class_metadata:publish(Name, create, #{
        module => Module,
        selectors => selectors(Selectors),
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
        slot_getters => [],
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
                selectors => selectors(Selectors),
                superclass => Superclass,
                is_abstract => IsAbstract
            })
    end.

%% Always a list, as in production. Publishing a class compares its selectors with what loaded code
%% relies on (`beamtalk_class_assumptions`). So `undefined` passed only while no loaded module
%% mentioned a class of that name, which depended on the tests that had run on the node.
-spec selectors([atom()] | undefined) -> [atom()].
selectors(undefined) -> [];
selectors(Selectors) -> Selectors.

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
                    slot_getters,
                    doc,
                    field_defaults,
                    is_constructible
                ],
                Row
            ),
            Backing =
                case ets:match(beamtalk_backing_module_index, {'$1', Name}) of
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
name a class that was never defined.
""".
-spec put_backing_module(atom(), atom() | none) -> ok.
put_backing_module(Name, BackingModule) ->
    case beamtalk_class_metadata:snapshot(Name) of
        not_found -> ok = insert(Name, undefined, [], 'Object', false);
        {ok, _} -> ok
    end,
    put_facts(Name, #{backing_module => BackingModule}).

-doc """
Remove `Name`'s row and everything hung off it (`beamtalk_class_metadata:delete/1`). Safe if
the row, or the table, does not exist.
""".
-spec delete(atom()) -> ok.
delete(Name) ->
    beamtalk_class_metadata:new(),
    _ = beamtalk_class_metadata:delete(Name),
    ok.

-doc """
Drop every class row and nothing that hangs off it, for a test of the tables themselves. The flags
`beamtalk_class_metadata:is_published/1` reads go with the rows.
""".
-spec drop_rows() -> ok.
%% White-box: a raw wipe, which the metadata API does not offer.
drop_rows() ->
    ets:delete_all_objects(beamtalk_class_metadata),
    beamtalk_class_metadata:sync_exists_flags().

-doc "`drop_rows/0` for the row of `Name` alone: what hangs off it stays.".
-spec drop_row(atom()) -> ok.
%% White-box: a raw delete, which the metadata API does not offer.
drop_row(Name) ->
    ets:delete(beamtalk_class_metadata, Name),
    beamtalk_class_metadata:sync_exists_flags().

-doc """
Save the class tables so a test that rewrites them can put them back with
`restore_tables/1`. All of them, because they belong together: a stdlib class that is left
with its row and without its method records can't be loaded again, since every method seems
changed (`beamtalk_inlined_method:check_load/2`).

White-box: reads the tables directly. For tests of the tables themselves and
of registry code that reads them; a test that only needs a class row should use
the public `beamtalk_class_metadata` / `beamtalk_class_registry` API.
""".
-spec snapshot_tables() -> #{atom() => list()}.
snapshot_tables() ->
    beamtalk_class_metadata:new(),
    #{Table => ets:tab2list(Table) || Table <- class_tables()}.

-doc """
The tables that hold the classes: what `beamtalk_class_metadata:new/0` makes, without the
derived cache. The one list for every helper that saves, restores or drops them.
""".
-spec class_tables() -> [atom()].
class_tables() ->
    [
        beamtalk_class_metadata,
        ?FUN_TABLE,
        beamtalk_class_subclass_index,
        beamtalk_backing_module_index,
        beamtalk_class_method_records,
        beamtalk_class_xref_inputs
    ].

-doc """
Put the tables back as `snapshot_tables/0` saw them (recreating any a test
dropped) and drop derived facts cached against the test's rows, which a raw
restore bypasses (BT-4064).
""".
-spec restore_tables(#{atom() => list()}) -> ok.
%% White-box: restore plumbing: puts back the class tables a test rewrote (allowlisted under BT-6141).
restore_tables(Saved) ->
    beamtalk_class_metadata:new(),
    lists:foreach(
        fun(Table) ->
            ets:delete_all_objects(Table),
            ets:insert(Table, maps:get(Table, Saved))
        end,
        class_tables() -- [beamtalk_class_metadata]
    ),
    restore_metadata_rows({exists, maps:get(beamtalk_class_metadata, Saved)}).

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
    beamtalk_class_metadata:sync_exists_flags();
%% White-box: restore plumbing: puts back the metadata rows a test rewrote (allowlisted under BT-6141).
restore_metadata_rows({exists, Saved}) ->
    ets:delete_all_objects(beamtalk_class_metadata),
    ets:insert(beamtalk_class_metadata, Saved),
    beamtalk_class_metadata:sync_exists_flags(),
    beamtalk_class_derived_cache:invalidate(),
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
class `Class`, keeping every other method, with an empty source.

The class is reloaded with its current method map plus the new entry, the path a
`ClassBuilder` re-registration takes (`beamtalk_object_class:update_class/2`),
so the whole row is published again. `Fun` takes the
receiver then the arguments: `fun(Self, A1, ..., An)`.
""".
-spec install_instance_fun(atom(), atom(), fun()) -> ok.
install_instance_fun(Class, Selector, Fun) ->
    install_instance_fun(Class, Selector, Fun, <<"">>).

-doc "As `install_instance_fun/3`, recording `Source` as the method's source text.".
-spec install_instance_fun(atom(), atom(), fun(), binary()) -> ok.
install_instance_fun(Name, Selector, Fun, Source) ->
    Methods = beamtalk_object_class_read:local_instance_method_infos_safe(Name),
    reload_with(Name, #{
        instance_methods => Methods#{Selector => fun_info(Fun)},
        method_source => sources(Name, instance, Selector, Source),
        method_signatures => signatures(Name, instance, Selector),
        method_return_types => return_types(Name, method_return_types, Selector)
    }).

-doc """
Install `Fun` as a class-side runtime method `Selector` on the class `Class`,
through the whole-row writer (`shadow_class_method/3`). `Fun` takes the class
object then the arguments: `fun(ClassSelf, A1, ..., An)`. Works on any class.
""".
-spec install_class_fun(atom(), atom(), fun()) -> ok.
install_class_fun(Class, Selector, Fun) ->
    shadow_class_method(Class, Selector, Fun).

-doc "As `install_class_fun/3`; `Source` is accepted for call-site parity and not recorded.".
-spec install_class_fun(atom(), atom(), fun(), binary()) -> ok.
install_class_fun(Class, Selector, Fun, _Source) ->
    install_class_fun(Class, Selector, Fun).

-doc """
Give the module-less class `Class` a class-side runtime fun `Selector` the way
a `ClassBuilder` re-registration does: the class is reloaded
(`beamtalk_object_class:update_class/2`) with its class-method map plus the fun,
so a send runs the fun. Not for a class with
a module, whose meta wins on reload; use `install_class_fun/3` there.
""".
-spec reload_class_fun(atom(), atom(), fun()) -> ok.
reload_class_fun(Name, Selector, Fun) ->
    Methods = maps:map(
        fun(_Sel, #{info := Info}) -> Info end,
        beamtalk_class_metadata:lookup_method_records(Name, class)
    ),
    reload_with(Name, #{
        class_methods => Methods#{Selector => fun_info(Fun)},
        class_method_source => sources(Name, class, Selector, <<"">>),
        class_method_signatures => signatures(Name, class, Selector),
        class_method_return_types => return_types(Name, class_method_return_types, Selector)
    }).

-doc """
Put a class-side runtime fun for `Selector` on the class named `Name` into the
class-method funs table and republish the row, so the fun shadows whatever the
class (or its module) holds for that selector. A later redefinition drops it, as `remove_class_method/2` does.
""".
-spec shadow_class_method(atom(), atom(), fun()) -> ok.
shadow_class_method(Name, Selector, Fun) ->
    beamtalk_class_shadow_flags:invalidate(Name),
    Selectors =
        case beamtalk_class_metadata:snapshot(Name) of
            {ok, #{selectors := Current}} -> Current;
            _ -> []
        end,
    ok = update(Name, #{
        selectors => lists:usort([Selector | Selectors]),
        runtime_funs => (funs(Name))#{Selector => fun_info(Fun)}
    }),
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
reload_with(Name, Changes) ->
    Info = Changes#{field_defaults => beamtalk_object_class_read:field_defaults_safe(Name)},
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
                maps:merge(
                    Current#{
                        method_records => #{
                            instance =>
                                beamtalk_class_metadata:lookup_method_records(Name, instance),
                            class => beamtalk_class_metadata:lookup_method_records(Name, class)
                        },
                        runtime_funs => funs(Name)
                    },
                    Changes
                )
            )
    end.

funs(Name) ->
    maps:from_list([
        {Sel, Info}
     || [Sel, Info] <- ets:match(?FUN_TABLE, {{Name, '$1'}, '$2'})
    ]).

-doc """
Whether a request of the process `Caller` waits behind the one that `beamtalk_class_registrar`
is handling (a test holds the registrar inside that request).
""".
-spec awaits_registrar(pid()) -> boolean().
awaits_registrar(Caller) ->
    {messages, Queue} = erlang:process_info(whereis(beamtalk_class_registrar), messages),
    lists:any(
        fun
            ({'$gen_call', {From, _Tag}, _Request}) -> From =:= Caller;
            (_) -> false
        end,
        Queue
    ).
