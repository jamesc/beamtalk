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
""".

-export([
    put_reflection/2,
    put_flags/2,
    put_class_doc/2,
    set_runtime_class_methods/2,
    snapshot_tables/0,
    restore_tables/1,
    save_metadata_rows/0,
    restore_metadata_rows/1,
    save_class_pids/0,
    restore_class_pids/1
]).

-define(FUN_TABLE, beamtalk_class_method_funs).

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
