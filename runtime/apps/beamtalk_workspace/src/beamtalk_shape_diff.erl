%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_shape_diff).

%%% **DDD Context:** Workspace Context

-moduledoc """
Pure shape-diff classification (ADR 0105 Phase 2).

The `state:`/`field:` counterpart to `beamtalk_signature_diff`:
given a class's previous-generation `state:`/`field:` slot set (name ->
declared type) and its newly-installed one, classifies the change as
`shape_change` (at least one slot was added, removed, or retyped) or
`no_op` (nothing comparable changed, including "no previous generation to
compare against"). Unlike `beamtalk_signature_diff:diff/2`, which only
needs to *say* what happened, this also reports exactly *which* slots
changed and how: `beamtalk_recheck:trigger_shape/2` needs the
per-field detail to pick the right dependent selectors to re-check
(`spawnWith:` for every change; a removed/retyped slot's own compiler-
generated accessor selectors only for `removed`/`retyped`, never `added` —
nothing referenced an added slot before it existed) and to attribute each
finding to the slot responsible.

Deliberately side-effect-free, mirroring `beamtalk_signature_diff` — no
class registry, no compiler port, no store. Callers pass in already-resolved
shape values; `beamtalk_workspace_shape_store:capture/1` is the usual
caller.
""".

-export([
    diff/2,
    field_name/1,
    reload_findings/4,
    instance_findings/3,
    not_an_actor_text/2,
    waiting_text/2
]).

-export_type([
    shape/0,
    maybe_shape/0,
    field_change/0,
    classification/0,
    diff_result/0,
    generation/0,
    maybe_generation/0,
    migration_outcome/0,
    reload_finding_kind/0,
    reload_finding_severity/0,
    reload_finding/0
]).

%% A class's declared shape: `state:`/`field:` slot name -> `{DeclaredType,
%% Kind}`, rendered the same way the class hierarchy and `__beamtalk_meta/0`
%% do (`TypeAnnotation:type_name/0` for `DeclaredType` on the compiler side;
%% `Kind` is `<<"eager">>` or `<<"late">>`, ADR 0124 §9/B5b). An untyped slot's
%% `DeclaredType` is the `<<"Dynamic">>` sentinel, never omitted, and `Kind`
%% is never omitted either (a class predating `field_kinds` meta, or a
%% dynamic/ClassBuilder-built level, normalises to `<<"eager">>` for every
%% field it reports — `beamtalk_workspace_shape_store:normalize_shape/2`) —
%% so two shapes are always directly comparable field-by-field, on both type
%% and kind (ADR 0124 §9/B9: an eager<->late flip must classify as a
%% `shape_change` the same way a retype does).
-type shape() :: #{binary() => {DeclaredType :: binary(), Kind :: binary()}}.

%% `undefined` marks "no generation recorded yet" — the seed state before any
%% class-body reload this session, or an unresolvable original (nothing to
%% compare against, so classification degrades to `no_op` rather than risk a
%% false `shape_change`).
-type maybe_shape() :: shape() | undefined.

-type field_change() ::
    {added, binary()}
    | {removed, binary()}
    | {retyped, binary(), binary(), binary()}
    | {kind_changed, binary(), binary(), binary()}.

-type classification() :: shape_change | no_op.

-type diff_result() :: {classification(), [field_change()]}.

%% A captured generation (ADR 0123 Phase 4, BT-3538): the flattened `shape()`
%% plus the two `__beamtalk_meta/0` keys BT-3537's language surface
%% populates — `'shape_version'` (default `1` when a class declares no
%% `shapeVersion:`) and `'shape_migrations'` (the compiler-emitted `N ->
%% migrateFromVN:` table, `#{}` when the class declares none).
%% `beamtalk_workspace_shape_store` captures one of these per class per
%% generation; `reload_findings/4` joins two of them (the previous and the
%% just-installed generation) with `diff/2`'s field-level result to produce
%% the ADR 0123 §4 findings table. `own_shape` is the *un-flattened* subset —
%% just this class's own `field_types`, no ancestors — kept alongside `shape`
%% so a pre-save precheck (`beamtalk_repl_loader_methods:precheck_class_shape/2`,
%% ADR 0105 Phase 3) can recompute a *pending* edit's flattened shape without
%% re-walking the ancestor chain. `ancestor_shape` is the ancestor-only
%% counterpart, captured directly by `beamtalk_workspace_shape_store`'s own
%% ancestor walk (BT-3560) rather than derived as `shape` minus `own_shape`'s
%% keys: that subtraction is lossy whenever a class's own field *shadows* a
%% same-named ancestor field, since `shape` (a flat map) only keeps one value
%% per field name and the shadowed ancestor value is already gone from it by
%% the time `own_shape` is in hand. A precheck that derived it that way would
%% report a false `dropped_without_bump` for a pending edit that merely
%% removes such a shadowing override — the field is still covered by the
%% (now-visible-again) ancestor, but the subtraction can't tell.
-type generation() :: #{
    shape := shape(),
    own_shape := shape(),
    ancestor_shape := shape(),
    version := pos_integer(),
    migrations := #{pos_integer() => atom()}
}.

%% `undefined` marks "no generation recorded yet" — mirrors `maybe_shape()`.
-type maybe_generation() :: generation() | undefined.

%% `beamtalk_hot_reload:trigger_code_changes/2`'s outcome for one class's live
%% instances (ADR 0123 §3): how many were successfully migrated onto the new code,
%% which were left suspended (state intact) by a failing migration hook, which had
%% not finished at the reload's deadline (BT-6766), and which the reload did not touch
%% because the node had no room for its workers (BT-6961), each with its reason.
%% And which wait for a message they sent themselves later (ADR 0172) whose method the
%% class no longer has, each with those selectors.
-type migration_outcome() :: #{
    migrated := non_neg_integer(),
    suspended := [{pid(), term()}],
    busy := [{pid(), term()}],
    not_upgraded := [{pid(), term()}],
    waiting := [{pid(), [atom(), ...]}]
}.

%% The five ADR 0123 §4 "Tooling" table rows, plus `instances_busy` (BT-6766),
%% `instances_not_upgraded` (BT-6961) and `instances_waiting` (BT-7317),
%% one atom each — never a free-text
%% classification, so a consuming surface can switch on `kind` without string
%% matching `message`.
-type reload_finding_kind() ::
    dropped_without_bump
    | added_only
    | bumped_without_migration
    | version_decreased
    | instances_suspended
    | instances_busy
    | instances_not_upgraded
    | instances_waiting.

-type reload_finding_severity() :: hint | warning | error.

%% ADR 0123 §4's "structured payload (class, kind, fields, counts, pids)" —
%% distinct from `beamtalk_recheck:finding()` (the ADR 0105 xref-dependent-
%% caller finding, which this is not: every field below is about the
%% *reloaded class itself* and its own live instances, not a caller class
%% broken by the change). `fields`/`from_version`/`to_version`/`migrated`/
%% `suspended`/`pids` are `undefined` (or `[]`) when a given kind has nothing
%% to say for that slot — e.g. `instances_suspended` carries no `fields`, and
%% `version_decreased` carries no `pids`.
-type reload_finding() :: #{
    class := binary(),
    kind := reload_finding_kind(),
    severity := reload_finding_severity(),
    fields := [binary()],
    from_version := pos_integer() | undefined,
    to_version := pos_integer() | undefined,
    migrated := non_neg_integer() | undefined,
    suspended := non_neg_integer() | undefined,
    pids := [pid()],
    message := binary()
}.

-doc """
Classify the change from `Old` (generation N-1) to `New` (generation N).

- `Old =:= undefined` or `New =:= undefined` — nothing to compare against
  (first-ever capture this session, or a resolution failure on either side)
  — `{no_op, []}`. Advisory-never-blocking (ADR 0105) means we do not
  manufacture a finding from nothing.
- `Old =:= New` (structural equality — including both empty maps, a class
  with no state at all) — `{no_op, []}`.
- Anything else — `{shape_change, FieldChanges}`, where `FieldChanges` lists
  every slot present in one shape but not the other (`added`/`removed`), or
  present in both with a different declared type (`retyped`), or present in
  both with a different `Kind` — eager <-> late (`kind_changed`, ADR 0124
  §9/B9) — in no particular order. A slot retyped **and** kind-flipped in
  the same reload produces both a `retyped` and a `kind_changed` entry for
  it.
""".
-spec diff(maybe_shape(), maybe_shape()) -> diff_result().
diff(undefined, _New) ->
    {no_op, []};
diff(_Old, undefined) ->
    {no_op, []};
diff(Old, New) when Old =:= New ->
    {no_op, []};
diff(Old, New) ->
    Added = [{added, K} || K <- maps:keys(New), not maps:is_key(K, Old)],
    Removed = [{removed, K} || K <- maps:keys(Old), not maps:is_key(K, New)],
    Common = [K || K <- maps:keys(Old), maps:is_key(K, New)],
    {Retyped, KindChanged} = changed_fields(Old, New, Common),
    {shape_change, Added ++ Removed ++ Retyped ++ KindChanged}.

-doc """
For every slot name in `Common` (present in both `Old` and `New`), compare
its `{DeclaredType, Kind}` pair on each side and bucket the difference:
a changed `DeclaredType` produces a `retyped` entry, a changed `Kind`
produces a `kind_changed` entry, independently — a slot can produce both,
one, or neither. Folded once over `Common` rather than two separate list
comprehensions so each slot's pair is only looked up once per side.
""".
-spec changed_fields(shape(), shape(), [binary()]) -> {[field_change()], [field_change()]}.
changed_fields(Old, New, Common) ->
    lists:foldr(
        fun(K, {RetypedAcc, KindAcc}) ->
            {OldType, OldKind} = maps:get(K, Old),
            {NewType, NewKind} = maps:get(K, New),
            RetypedAcc1 =
                case OldType =/= NewType of
                    true -> [{retyped, K, OldType, NewType} | RetypedAcc];
                    false -> RetypedAcc
                end,
            KindAcc1 =
                case OldKind =/= NewKind of
                    true -> [{kind_changed, K, OldKind, NewKind} | KindAcc];
                    false -> KindAcc
                end,
            {RetypedAcc1, KindAcc1}
        end,
        {[], []},
        Common
    ).

-doc "The slot name a `field_change()` is about, regardless of its kind.".
-spec field_name(field_change()) -> binary().
field_name({added, Name}) -> Name;
field_name({removed, Name}) -> Name;
field_name({retyped, Name, _OldType, _NewType}) -> Name;
field_name({kind_changed, Name, _OldKind, _NewKind}) -> Name.

%%====================================================================
%% reload_findings/4, instance_findings/3 (ADR 0123 §4, BT-3538)
%%====================================================================

-doc """
Classify a class-body reload's field/version-shape drift into the first four
rows of ADR 0123 §4's findings table, joining `diff/2`'s field-level result
with the previous and just-installed generation's `'shape_version'`/
`'shape_migrations'`.

`PrevGen` is `undefined` for a class's first-ever captured generation this
session — nothing to compare a version against, so every row degrades to
`[]` (mirrors `diff/2`'s own "nothing to compare against" `no_op` rule); a
version-independent `instances_suspended` finding can still apply even then,
via `instance_findings/3`, called separately.

At most one of `dropped_without_bump`/`added_only` ever fires for a given
`DiffResult` — the first needs at least one `removed`/`retyped` entry, the
second needs every entry to be `added`, which are mutually exclusive field
sets. `bumped_without_migration` and `version_decreased` are independent of
`DiffResult` entirely (a version can be bumped or lowered with no field
change at all, e.g. bumped defensively ahead of a later edit), so they are
evaluated unconditionally against the two versions. The returned list is
never longer than 3 findings (dropped-or-added-only, plus bump-or-decrease —
`bumped_without_migration` and `version_decreased` are themselves mutually
exclusive, since one needs `ToVersion > FromVersion` and the other
`ToVersion < FromVersion`).
""".
-spec reload_findings(binary(), maybe_generation(), generation(), diff_result()) ->
    [reload_finding()].
reload_findings(_ClassNameBin, undefined, _NewGen, _DiffResult) ->
    [];
reload_findings(ClassNameBin, #{version := FromVersion}, NewGen, DiffResult) ->
    #{version := ToVersion, migrations := Migrations} = NewGen,
    {Classification, FieldChanges} = DiffResult,
    lists:append([
        dropped_or_retyped_finding(
            ClassNameBin, FromVersion, ToVersion, Classification, FieldChanges
        ),
        added_only_finding(ClassNameBin, FromVersion, ToVersion, Classification, FieldChanges),
        bumped_without_migration_finding(ClassNameBin, FromVersion, ToVersion, Migrations),
        version_decreased_finding(ClassNameBin, FromVersion, ToVersion)
    ]).

-doc """
The findings about a reloaded class's own live instances: what already happened
to them, not a prediction like the four rows of `reload_findings/4`. Independent
of any shape/version diff — a migration hook can raise, and an actor can be busy,
even when the reload's own field/version change looks innocuous (or absent) — so
this is always evaluated, never gated on `reload_findings/4`'s
`PrevGen =/= undefined` precondition.

- `instances_suspended` (ADR 0123 §4 row 5), an **error**: a migration failed.
- `instances_busy` (BT-6766), a **warning**: the reload stopped waiting for these;
  each is upgraded once it is free.
- `instances_not_upgraded` (BT-6961), an **error**: the node had no room for the
  reload's processes. The instances are left as they were, with their old state.
- `instances_waiting` (BT-7317), a **warning**: a message that these wait for,
  by `(self after: ms) look` or `self watch: job then: #ended:reason:`, has no
  method any more.
""".
-spec instance_findings(binary(), pos_integer(), migration_outcome()) -> [reload_finding()].
instance_findings(ClassNameBin, ToVersion, Outcome) ->
    suspended_finding(ClassNameBin, ToVersion, Outcome) ++
        busy_finding(ClassNameBin, ToVersion, Outcome) ++
        not_upgraded_finding(ClassNameBin, ToVersion, Outcome) ++
        waiting_finding(ClassNameBin, ToVersion, Outcome).

-spec busy_finding(binary(), pos_integer(), migration_outcome()) -> [reload_finding()].
busy_finding(_ClassNameBin, _ToVersion, #{busy := []}) ->
    [];
busy_finding(ClassNameBin, ToVersion, #{migrated := Migrated, busy := Busy}) ->
    Message = unicode:characters_to_binary(
        io_lib:format(
            "~p instance(s) of ~ts too busy to upgrade during the reload (~p upgraded) — "
            "each is upgraded as soon as it is free",
            [length(Busy), ClassNameBin, Migrated]
        )
    ),
    [
        #{
            class => ClassNameBin,
            kind => instances_busy,
            severity => warning,
            fields => [],
            from_version => undefined,
            to_version => ToVersion,
            migrated => Migrated,
            suspended => undefined,
            pids => [Pid || {Pid, _Reason} <- Busy],
            message => Message
        }
    ].

-spec not_upgraded_finding(binary(), pos_integer(), migration_outcome()) -> [reload_finding()].
not_upgraded_finding(_ClassNameBin, _ToVersion, #{not_upgraded := []}) ->
    [];
not_upgraded_finding(ClassNameBin, ToVersion, #{migrated := Migrated, not_upgraded := Left}) ->
    Message = unicode:characters_to_binary(
        io_lib:format(
            "~p instance(s) of ~ts not upgraded: the node is at its process limit — they run "
            "the new code with their old state (any that were suspended still are). To upgrade "
            "them, end some processes, flush unsaved edits of the class (a reload takes the "
            "file's version), and send `~ts reload`; a class without a file is defined again. A "
            "sync skips a file that has not changed",
            [length(Left), ClassNameBin, ClassNameBin]
        )
    ),
    [
        #{
            class => ClassNameBin,
            kind => instances_not_upgraded,
            severity => error,
            fields => [],
            from_version => undefined,
            to_version => ToVersion,
            migrated => Migrated,
            suspended => undefined,
            pids => [Pid || {Pid, _Reason} <- Left],
            message => Message
        }
    ].

-doc """
What to tell the user about instances that wait for a message whose method `Class` no longer has;
`none` when there are none.
""".
-spec waiting_text(binary(), [{pid(), [atom(), ...]}]) -> binary() | none.
waiting_text(_Class, []) ->
    none;
waiting_text(Class, Waiting) ->
    Selectors = lists:usort(lists:append([Missing || {_Pid, Missing} <- Waiting])),
    beamtalk_error:format_text(
        "~B instance(s) of ~ts wait for a message that the class has no method for any more: "
        "~ts. When it comes, it is logged as an error and does nothing",
        [
            length(Waiting),
            Class,
            lists:join(", ", [["`", atom_to_binary(Selector), "`"] || Selector <- Selectors])
        ]
    ).

-spec waiting_finding(binary(), pos_integer(), migration_outcome()) -> [reload_finding()].
waiting_finding(_ClassNameBin, _ToVersion, #{waiting := []}) ->
    [];
waiting_finding(ClassNameBin, ToVersion, #{migrated := Migrated, waiting := Waiting}) ->
    [
        #{
            class => ClassNameBin,
            kind => instances_waiting,
            severity => warning,
            fields => [],
            from_version => undefined,
            to_version => ToVersion,
            migrated => Migrated,
            suspended => undefined,
            pids => [Pid || {Pid, _Missing} <- Waiting],
            message => waiting_text(ClassNameBin, Waiting)
        }
    ].

-spec suspended_finding(binary(), pos_integer(), migration_outcome()) -> [reload_finding()].
suspended_finding(_ClassNameBin, _ToVersion, #{suspended := []}) ->
    [];
suspended_finding(ClassNameBin, ToVersion, #{migrated := Migrated, suspended := Suspended}) ->
    Pids = [Pid || {Pid, _Reason} <- Suspended],
    Message =
        case not_an_actor_text(ClassNameBin, Suspended) of
            none -> failed_text(ClassNameBin, Suspended);
            Text -> Text
        end,
    [
        #{
            class => ClassNameBin,
            kind => instances_suspended,
            severity => error,
            fields => [],
            from_version => undefined,
            to_version => ToVersion,
            migrated => Migrated,
            suspended => length(Suspended),
            pids => Pids,
            message => Message
        }
    ].

-doc """
What to tell the user about instances that a reload left suspended because `Class` is no actor
any more; `none` when that is not why (BT-7179).
""".
-spec not_an_actor_text(binary(), [{pid(), term()}]) -> binary() | none.
not_an_actor_text(Class, Suspended) ->
    %% They all have the same module, so what one failed for holds for all.
    case lists:any(fun({_, Why}) -> beamtalk_runtime_api:is_not_an_actor(Why) end, Suspended) of
        false ->
            none;
        true ->
            {Are, Them, They} =
                case length(Suspended) of
                    1 -> {"1 live instance of ~ts is", "it", "It resumes"};
                    N -> {integer_to_list(N) ++ " live instances of ~ts are", "them", "They resume"}
                end,
            unicode:characters_to_binary(
                io_lib:format(
                    Are ++
                        " suspended, because ~ts is no longer an actor class. ~ts once ~ts is "
                        "one again. To end ~ts, use 'kill'",
                    [Class, Class, They, Class, Them]
                )
            )
    end.

-spec failed_text(binary(), [{pid(), term()}, ...]) -> binary().
failed_text(ClassNameBin, Suspended) ->
    Count = length(Suspended),
    [Text | OtherTexts] = lists:usort([
        beamtalk_runtime_api:migration_failure_text(Reason)
     || {_Pid, Reason} <- Suspended
    ]),
    More =
        case OtherTexts of
            [] -> "";
            _ -> io_lib:format(" (and ~p other reason(s), in the log)", [length(OtherTexts)])
        end,
    unicode:characters_to_binary(
        io_lib:format(
            "~p instance(s) of ~ts suspended: ~ts~ts — fix the hook and reload "
            "again, or stop them via Node current actors",
            [Count, ClassNameBin, Text, More]
        )
    ).

%%====================================================================
%% reload_findings/4 helpers
%%====================================================================

-spec dropped_or_retyped_finding(
    binary(), pos_integer(), pos_integer(), classification(), [field_change()]
) -> [reload_finding()].
dropped_or_retyped_finding(ClassNameBin, Version, Version, shape_change, FieldChanges) ->
    case [FC || FC <- FieldChanges, is_removed_or_retyped(FC)] of
        [] ->
            [];
        Dropped ->
            Fields = lists:usort([field_name(FC) || FC <- Dropped]),
            Message = unicode:characters_to_binary(
                io_lib:format(
                    "shape of ~ts changed (~ts) but shapeVersion is still ~p; bump "
                    "shapeVersion: and add class migrateFromV~p:",
                    [ClassNameBin, join_fields(Fields), Version, Version]
                )
            ),
            [
                #{
                    class => ClassNameBin,
                    kind => dropped_without_bump,
                    severity => warning,
                    fields => Fields,
                    from_version => Version,
                    to_version => Version,
                    migrated => undefined,
                    suspended => undefined,
                    pids => [],
                    message => Message
                }
            ]
    end;
dropped_or_retyped_finding(_ClassNameBin, _FromVersion, _ToVersion, _Classification, _FieldChanges) ->
    [].

-spec added_only_finding(
    binary(), pos_integer(), pos_integer(), classification(), [field_change()]
) -> [reload_finding()].
added_only_finding(ClassNameBin, Version, Version, shape_change, FieldChanges) ->
    case FieldChanges =/= [] andalso lists:all(fun is_added/1, FieldChanges) of
        true ->
            Fields = lists:usort([field_name(FC) || FC <- FieldChanges]),
            Message = unicode:characters_to_binary(
                io_lib:format(
                    "~ts shape gained ~ts; shapeVersion unchanged — structural fallback "
                    "applies, nothing to do",
                    [ClassNameBin, join_fields(Fields)]
                )
            ),
            [
                #{
                    class => ClassNameBin,
                    kind => added_only,
                    severity => hint,
                    fields => Fields,
                    from_version => Version,
                    to_version => Version,
                    migrated => undefined,
                    suspended => undefined,
                    pids => [],
                    message => Message
                }
            ];
        false ->
            []
    end;
added_only_finding(_ClassNameBin, _FromVersion, _ToVersion, _Classification, _FieldChanges) ->
    [].

-spec bumped_without_migration_finding(binary(), pos_integer(), pos_integer(), #{
    pos_integer() => atom()
}) -> [reload_finding()].
bumped_without_migration_finding(ClassNameBin, FromVersion, ToVersion, Migrations) when
    ToVersion > FromVersion
->
    case maps:is_key(FromVersion, Migrations) of
        true ->
            [];
        false ->
            Message = unicode:characters_to_binary(
                io_lib:format(
                    "~ts shapeVersion ~p -> ~p has no migrateFromV~p:; structural fallback applies",
                    [ClassNameBin, FromVersion, ToVersion, FromVersion]
                )
            ),
            [
                #{
                    class => ClassNameBin,
                    kind => bumped_without_migration,
                    severity => hint,
                    fields => [],
                    from_version => FromVersion,
                    to_version => ToVersion,
                    migrated => undefined,
                    suspended => undefined,
                    pids => [],
                    message => Message
                }
            ]
    end;
bumped_without_migration_finding(_ClassNameBin, _FromVersion, _ToVersion, _Migrations) ->
    [].

-spec version_decreased_finding(binary(), pos_integer(), pos_integer()) -> [reload_finding()].
version_decreased_finding(ClassNameBin, FromVersion, ToVersion) when ToVersion < FromVersion ->
    Message = unicode:characters_to_binary(
        io_lib:format(
            "~ts shapeVersion decreased from ~p to ~p",
            [ClassNameBin, FromVersion, ToVersion]
        )
    ),
    [
        #{
            class => ClassNameBin,
            kind => version_decreased,
            severity => warning,
            fields => [],
            from_version => FromVersion,
            to_version => ToVersion,
            migrated => undefined,
            suspended => undefined,
            pids => [],
            message => Message
        }
    ];
version_decreased_finding(_ClassNameBin, _FromVersion, _ToVersion) ->
    [].

%% `kind_changed` counts as a `dropped_without_bump`-eligible change too
%% (ADR 0124 §9/B9): an eager<->late flip changes what reconcile does with
%% an absent key on the *next* reload exactly as a retype changes what a
%% present value means, so it deserves the same "shape changed but
%% shapeVersion is still N" warning when the version wasn't bumped.
-spec is_removed_or_retyped(field_change()) -> boolean().
is_removed_or_retyped({removed, _}) -> true;
is_removed_or_retyped({retyped, _, _, _}) -> true;
is_removed_or_retyped({kind_changed, _, _, _}) -> true;
is_removed_or_retyped({added, _}) -> false.

-spec is_added(field_change()) -> boolean().
is_added({added, _}) -> true;
is_added(_) -> false.

-spec join_fields([binary()]) -> binary().
join_fields(Fields) ->
    iolist_to_binary(lists:join(<<", ">>, [<<"#", F/binary>> || F <- Fields])).
