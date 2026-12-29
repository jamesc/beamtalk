%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_loader_recheck).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Reload-induced re-check triggers and publishing for the Beamtalk REPL
(ADR 0105, 0107, 0108, 0123).

Owns the glue between a hot reload and `beamtalk_recheck`: capturing the
pre-install signature/shape generation (`capture_signature_generation/1`,
`prime_shape_capture/1`), deciding whether a re-check is warranted
(`maybe_trigger_*`, `spawn_*_recheck`), and publishing the outcome into
`beamtalk_workspace_findings_store` and the `reload_check` stream
(`publish_*`).

`beamtalk_recheck` stays the pure re-check engine — it computes findings and
never touches the findings store or announcements; this module does the
store/stream plumbing around it, which is why these functions live here and
not in `beamtalk_recheck`.

Extracted from `beamtalk_repl_loader` (BT-4702). The loader calls into this
module from its install/hot-reload paths; this module calls back into the
loader only for `normalize_class_source_key/1`.
""".

-export([
    %% ADR 0105 Phase 1: capture/rollback around a method install, and the
    %% post-install re-check trigger.
    capture_signature_generation/1,
    rollback_signature_generation/4,
    maybe_trigger_recheck/4,
    recheck_restored/3,
    signatures_before/1,
    record_signatures/1,
    recheck_recorded/1,
    %% ADR 0105 Phase 2: shape capture before load, shape re-check after.
    prime_shape_capture/1,
    spawn_shape_recheck/1,
    %% Same cross-module reason: called from beamtalk_workspace_shape_recheck_worker.
    maybe_trigger_shape_recheck/1,
    %% Reload-time reflection finding publishing (called from hot_reload_instances/1).
    publish_reload_findings/2,
    %% ADR 0107 Phase A: leaf-change detection and re-check.
    superclasses_losing_leaf_status/1,
    spawn_leaf_change_recheck/1,
    maybe_trigger_leaf_change_recheck/2,
    %% ADR 0108: alias-change re-check (enqueue half is called from
    %% beamtalk_repl_eval:handle_type_alias_definition/3).
    spawn_alias_change_recheck/1,
    maybe_trigger_alias_change_recheck/1
]).

%% Exported for testing (only in test builds)
-ifdef(TEST).
-export([
    %% ADR 0107 Phase A: leaf-change detection/publish helpers.
    was_leaf_class/1,
    %% The one outcome publisher (all four re-check kinds).
    publish/3
]).
-endif.

-export_type([capture_outcome/0]).

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include("beamtalk_repl_loader.hrl").

%% The outcome of a best-effort signature-store capture (ADR 0105 Phase 1):
%% `{captured, Prev, Classification}` when the store call succeeded
%% (`Prev` is whatever it reported as the pre-capture generation — feed this
%% straight back to rollback_signature_generation/4 on a subsequent install
%% failure; `Classification` is `beamtalk_signature_diff:classification/0`,
%% consumed by the re-check trigger below), or `not_captured` when the
%% capture itself failed (nothing to roll back, nothing to re-check).
-type capture_outcome() ::
    {captured, beamtalk_workspace_signature_store:maybe_signature(),
        beamtalk_signature_diff:classification()}
    | not_captured.

-type previous_signature() ::
    {ok, beamtalk_workspace_signature_store:maybe_signature()} | unknown.
-type signature_before() ::
    {
        binary(),
        binary(),
        instance | class,
        previous_signature(),
        beamtalk_workspace_signature_store:signature() | live
    }.
-type recorded_signature() :: {binary(), binary(), instance | class, capture_outcome()}.

%% Capture the freshly-compiled signature into the signature-generation store
%% (ADR 0105 Phase 1). Called from load_recompiled_method/8 *before*
%% the patch installs — see the call site for why ordering matters. Best-effort
%% and self-swallowing, mirroring emit_change_entry/1: the store is diagnostic
%% plumbing for a later re-check, never a gate on the install itself.
%% Returns the capture_outcome() so the caller can roll back on install failure.
-spec capture_signature_generation(map()) -> capture_outcome().
capture_signature_generation(MethodInfo) ->
    beamtalk_workspace_best_effort:run(
        fun() -> do_capture_signature_generation(MethodInfo) end,
        not_captured,
        "Failed to capture method signature generation (install proceeding)",
        #{method_info => maps:with([class_name, selector], MethodInfo)}
    ).

-spec do_capture_signature_generation(map()) -> capture_outcome().
do_capture_signature_generation(MethodInfo) ->
    ClassNameBin = maps:get(class_name, MethodInfo),
    SelectorBin = maps:get(selector, MethodInfo),
    IsClassMethod = maps:get(is_class_method, MethodInfo, false),
    Side = ?ENTRIES:patch_side(IsClassMethod),
    NewSignature = #{
        return_type => maps:get(return_type, MethodInfo, <<"Dynamic">>),
        param_types => maps:get(param_types, MethodInfo, [])
    },
    {Prev, Classification} = beamtalk_workspace_signature_store:capture(
        ClassNameBin, SelectorBin, Side, NewSignature
    ),
    {captured, Prev, Classification}.

%% Undo a capture_signature_generation/1 call
%% whose install subsequently failed (ADR 0105 Phase 1).
%% `not_captured` is a no-op (the capture itself never wrote anything). Best-
%% effort and self-swallowing — a rollback failure must never surface as the
%% install/removal error the caller is already propagating.
-spec rollback_signature_generation(binary(), binary(), instance | class, capture_outcome()) -> ok.
rollback_signature_generation(_ClassNameBin, _SelectorBin, _Side, not_captured) ->
    ok;
rollback_signature_generation(ClassNameBin, SelectorBin, Side, {captured, Prev, _Classification}) ->
    beamtalk_workspace_best_effort:run(
        fun() ->
            _ = beamtalk_workspace_signature_store:rollback(ClassNameBin, SelectorBin, Side, Prev),
            ok
        end,
        ok,
        "Failed to roll back method signature generation (install/removal failure proceeding)",
        #{class => ClassNameBin, selector => SelectorBin}
    ).

%% Fire the re-check orchestration (ADR 0105 Phase 1) for a
%% successfully-installed patch/removal, then publish the outcome (ADR 0105
%% Phase 1): update `beamtalk_workspace_findings_store` and, when
%% there is something for a live surface (LSP / REPL / workspace UI) to act
%% on, broadcast a `'ReloadCheckCompleted'` system announcement.
%%
%% `ClassNameBin`'s source just changed (install or removal — a
%% `Workspace changes revert:` re-install routes through this exact same
%% path, `do_revert/2` -> `install_revert_patch/4` / `revert_removal/3` ->
%% `load_recompiled_method/8` / `remove_method/4`), so any reload-induced
%% findings previously recorded with `ClassNameBin` as the *caller* reference
%% byte offsets into source that no longer exists — they are cleared
%% unconditionally, before deciding whether a dependent re-check is even
%% warranted (`beamtalk_workspace_findings_store`'s moduledoc "Clearing-by-
%% replacement" section explains why this single hook covers the ADR's
%% explicit revert bullet with no bespoke revert-specific code, and also
%% closes the same gap for a plain hand-edit that fixes what a reload broke).
%%
%% Accepted tradeoff:
%% `Classification` is only as correct as the signature-generation store's
%% chain. Two concurrent sessions patching the same `{Class, Selector, Side}`
%% key can race `capture/4`/`rollback/4` such that a losing session's
%% rollback overwrites the store with a generation that is no longer the
%% actually-live one (`beamtalk_workspace_signature_store:rollback/4` does an
%% unconditional put, not a conditional "restore only if I'm still current"
%% write) — the *next* capture then diffs against the wrong baseline and this
%% function can fire on a false `signature_change`/`no_op`. Not fixed here:
%% the store is a merged surface, and a full fix (per-key conditional
%% rollback) is out of scope here. Advisory-only mitigates the
%% blast radius (a wrong finding is noise, not a build/runtime failure).
-spec maybe_trigger_recheck(binary(), binary(), instance | class, capture_outcome()) -> ok.
maybe_trigger_recheck(ClassNameBin, SelectorBin, Side, CaptureOutcome) ->
    PrevOwnFindings = findings_store_clear_owner(ClassNameBin),
    {Classification, DependentResult} = maybe_run_recheck(
        ClassNameBin, SelectorBin, Side, CaptureOutcome
    ),
    publish(method, DependentResult, #{
        class => ClassNameBin,
        selector => SelectorBin,
        classification => Classification,
        prev_own_findings => PrevOwnFindings
    }).

-doc """
Run `Load`, which loads a class from an earlier source, and then do for each of the
`Methods` that this put back what an edit of the method does: record its signature,
and re-check the dependents if that changed. Best-effort, like the rest of it.
""".
-spec recheck_restored(binary(), [{binary(), instance | class}], fun(() -> Loaded)) ->
    Loaded
when
    Loaded :: {ok, term()} | {error, term()}.
recheck_restored(ClassNameBin, Methods, Load) ->
    Before = signatures_before([
        {ClassNameBin, SelectorBin, Side, live}
     || {SelectorBin, Side} <- Methods
    ]),
    Loaded = Load(),
    case Loaded of
        {ok, _} -> recheck_recorded(record_signatures(Before));
        {error, _} -> ok
    end,
    Loaded.

-doc """
The signatures of these methods before an edit loads their classes, for `record_signatures/1`.
Each method comes with the signature that the edit gives it, or `live` for what the loaded class
says then.
""".
-spec signatures_before([
    {binary(), binary(), instance | class, beamtalk_workspace_signature_store:signature() | live}
]) -> [signature_before()].
signatures_before(Methods) ->
    [
        {ClassNameBin, SelectorBin, Side, signature_before(ClassNameBin, SelectorBin, Side), New}
     || {ClassNameBin, SelectorBin, Side, New} <- Methods
    ].

-doc "The edit has loaded the classes: record the signatures that the methods have now.".
-spec record_signatures([signature_before()]) -> [recorded_signature()].
record_signatures(Before) ->
    [
        {ClassNameBin, SelectorBin, Side,
            record_signature(ClassNameBin, SelectorBin, Side, Prev, New)}
     || {ClassNameBin, SelectorBin, Side, Prev, New} <- Before
    ].

-doc "Re-check the dependents of what `record_signatures/1` recorded.".
-spec recheck_recorded([recorded_signature()]) -> ok.
recheck_recorded(Recorded) ->
    lists:foreach(
        fun({ClassNameBin, SelectorBin, Side, Outcome}) ->
            %% Through the export: the loader tests stop an edit here with `meck`.
            ?MODULE:maybe_trigger_recheck(ClassNameBin, SelectorBin, Side, Outcome)
        end,
        Recorded
    ).

-spec signature_before(binary(), binary(), instance | class) -> previous_signature().
signature_before(ClassNameBin, SelectorBin, Side) ->
    beamtalk_workspace_best_effort:run(
        fun() ->
            {ok, beamtalk_workspace_signature_store:previous(ClassNameBin, SelectorBin, Side)}
        end,
        unknown,
        "Failed to read a method signature before an edit (edit proceeding)",
        #{class => ClassNameBin, selector => SelectorBin}
    ).

-spec record_signature(
    binary(),
    binary(),
    instance | class,
    previous_signature(),
    beamtalk_workspace_signature_store:signature() | live
) -> capture_outcome().
record_signature(_ClassNameBin, _SelectorBin, _Side, unknown, _New) ->
    not_captured;
record_signature(ClassNameBin, SelectorBin, Side, {ok, Prev}, New) ->
    beamtalk_workspace_best_effort:run(
        fun() ->
            Classification = beamtalk_workspace_signature_store:record(
                ClassNameBin, SelectorBin, Side, Prev, New
            ),
            {captured, Prev, Classification}
        end,
        not_captured,
        "Failed to record a method signature (the edit is done)",
        #{class => ClassNameBin, selector => SelectorBin}
    ).

%% Best-effort wrapper around `beamtalk_workspace_findings_store:clear_owner/1`
%% (ADR 0105 Phase 1) — the store is REPL-mode-only (see
%% `beamtalk_workspace_sup`'s `repl_child_specs/6`), so it is legitimately
%% absent under `beamtalk_repl_loader_methods:install_method/9`'s non-REPL callers
%% (e.g. `beamtalk_repl_loader_tests.erl`'s unit fixtures, and — per the same
%% reasoning `capture_signature_generation/1` already documents — a run-mode
%% precompiled artifact never reaches this hook at all). Degrades to "nothing
%% was cleared" on any failure rather than crashing the install/removal that
%% called `maybe_trigger_recheck/4` — the ADR's "advisory, never blocking"
%% guarantee applies to publishing exactly as it does to the re-check itself.
-spec findings_store_clear_owner(binary()) -> [beamtalk_recheck:finding()].
findings_store_clear_owner(OwnerBin) ->
    beamtalk_workspace_best_effort:run(
        fun() -> beamtalk_workspace_findings_store:clear_owner(OwnerBin) end,
        [],
        "Reload-findings store unavailable (clear skipped)",
        #{owner => OwnerBin}
    ).

%% Best-effort wrapper around
%% `beamtalk_workspace_findings_store:put_owner_origin/3` — see
%% `findings_store_clear_owner/1`'s doc for why the store may legitimately be
%% absent, and why a failure here must degrade rather than crash.
%%
%% `ChangedClassBin` scopes the replacement to *this* changed class's
%% contribution to `OwnerBin`'s findings (ADR 0105 §Mechanism step 4,
%% `beamtalk_workspace_findings_store`'s moduledoc) — a caller broken by two
%% independently-reloading classes keeps both findings; only the one that
%% actually just got re-checked is replaced.
%%
%% Returns the store's *previous* bucket for this exact
%% `{OwnerBin, ChangedClassBin}` origin (`[]` when there was nothing stored,
%% and `[]` on any store failure) — `put_owner_origin/3` hands this back
%% precisely so a caller can tell "this write actually cleared something a
%% surface may still be displaying" from "this write was a no-op", with no
%% extra store round trip. the `leaf` and `alias` kinds of `publish/3` use it to decide whether a
%% findings-free re-check is still worth announcing.
-spec findings_store_put_owner_origin(binary(), binary(), [beamtalk_recheck:finding()]) ->
    [beamtalk_recheck:finding()].
findings_store_put_owner_origin(OwnerBin, ChangedClassBin, Findings) ->
    beamtalk_workspace_best_effort:run(
        fun() ->
            beamtalk_workspace_findings_store:put_owner_origin(OwnerBin, ChangedClassBin, Findings)
        end,
        [],
        "Reload-findings store unavailable (publish skipped)",
        #{owner => OwnerBin, changed_class => ChangedClassBin}
    ).

%% Runs `beamtalk_recheck:trigger/4` only when `CaptureOutcome` warrants it
%% (`{captured, _, signature_change | removal}`) — `no_op`/`not_captured`
%% skip it, since there is nothing to diff dependents against. When it does
%% run, replaces every checked owner's stored findings **for this changed
%% class** via `beamtalk_workspace_findings_store:put_owner_origin/3` — this
%% is the clearing-by-replacement rule applied per `{caller, changed class}`
%% origin (not per caller alone — see the store's moduledoc for why a caller
%% broken by two independently-reloading classes needs both origins kept
%% separate), including a clean re-check (`put_owner_origin(Owner,
%% ClassNameBin, [])`) and a self-referential caller (already cleared in full
%% by `clear_owner/1` above, since that call is un-scoped; a fresh
%% empty-or-not set here re-adds only this origin's contribution).
%%
%% Returns `{Classification, Result}` when a re-check ran, or `{self_edit,
%% undefined}` when it did not — `self_edit` stands in for "this install had
%% no dependents worth diffing", so `publish/3` always has a
%% classification to log/announce with even when the only newsworthy thing
%% that happened is `ClassNameBin`'s own stale findings being cleared.
-spec maybe_run_recheck(binary(), binary(), instance | class, capture_outcome()) ->
    {self_edit | beamtalk_recheck:classification(), beamtalk_recheck:result() | undefined}.
maybe_run_recheck(_ClassNameBin, _SelectorBin, _Side, not_captured) ->
    {self_edit, undefined};
maybe_run_recheck(_ClassNameBin, _SelectorBin, _Side, {captured, _Prev, no_op}) ->
    {self_edit, undefined};
maybe_run_recheck(ClassNameBin, SelectorBin, Side, {captured, _Prev, Classification}) ->
    Result = beamtalk_recheck:trigger(ClassNameBin, SelectorBin, Side, Classification),
    #{
        checked_owners := CheckedOwners,
        findings := Findings,
        not_verified_owners := NotVerifiedOwners
    } = Result,
    lists:foreach(
        fun(OwnerBin) ->
            OwnerFindings = [F || F <- Findings, maps:get(owner, F) =:= OwnerBin],
            findings_store_put_owner_origin(OwnerBin, ClassNameBin, OwnerFindings)
        end,
        CheckedOwners
    ),
    mark_unverified_findings_stale(ClassNameBin, NotVerifiedOwners),
    {Classification, Result}.

%% A candidate whose diagnostics round-trip never completed
%% this reload (`NotVerifiedOwners` — `beamtalk_recheck:result()`'s
%% `not_verified_owners`, covering the caller-cap-dropped candidates AND any
%% `Kept` candidate that came back `skipped` (no live source recorded) or
%% `failed` (compile/compiler-port error)) never went through
%% `put_owner_origin/3` above, so any finding it already carries *for this
%% changed class* is left exactly as a previous, possibly-now-stale reload
%% wrote it — nothing here re-verified whether the caller's problem still
%% holds. Rather than let that finding keep asserting itself as current
%% forever or silently drop it (could hide a real, still-live problem), overwrite its
%% `note` in place, still through `put_owner_origin/3`'s ordinary replace
%% semantics, to say so. A candidate with no existing finding for this origin
%% has nothing to mark — most unverified candidates, every reload — so this
%% is a no-op for them (`findings_store_get_origin/2` returns `[]`).
-spec mark_unverified_findings_stale(binary(), [binary()]) -> ok.
mark_unverified_findings_stale(ClassNameBin, NotVerifiedOwners) ->
    lists:foreach(
        fun(OwnerBin) ->
            case findings_store_get_origin(OwnerBin, ClassNameBin) of
                [] ->
                    ok;
                Existing ->
                    Stale = [mark_stale_finding(ClassNameBin, F) || F <- Existing],
                    findings_store_put_owner_origin(OwnerBin, ClassNameBin, Stale)
            end
        end,
        NotVerifiedOwners
    ),
    ok.

%% Best-effort wrapper around `beamtalk_workspace_findings_store:get_origin/2`
%% — mirrors `findings_store_clear_owner/1`'s "store may legitimately be
%% absent, degrade rather than crash" reasoning.
-spec findings_store_get_origin(binary(), binary()) -> [beamtalk_recheck:finding()].
findings_store_get_origin(OwnerBin, ChangedClassBin) ->
    beamtalk_workspace_best_effort:run(
        fun() -> beamtalk_workspace_findings_store:get_origin(OwnerBin, ChangedClassBin) end,
        [],
        "Reload-findings store unavailable (staleness check skipped)",
        #{owner => OwnerBin, changed_class => ChangedClassBin}
    ).

%% The marker substring `stale_note/2` looks for to avoid re-wrapping a note
%% that is already marked — a candidate parked outside the cap (or
%% repeatedly skipped/failed) for many consecutive reloads must not
%% accumulate one "not re-checked" suffix per reload.
-define(RECHECK_STALE_MARKER, <<"not re-checked against the latest reload">>).

%% Overwrite `Finding`'s `note` to flag it as not re-verified this reload,
%% unless it is already so marked (idempotent across consecutive
%% not-verified reloads — see `?RECHECK_STALE_MARKER`).
-spec mark_stale_finding(binary(), beamtalk_recheck:finding()) -> beamtalk_recheck:finding().
mark_stale_finding(ClassNameBin, Finding = #{note := Note}) when is_binary(Note) ->
    case binary:match(Note, ?RECHECK_STALE_MARKER) of
        nomatch -> Finding#{note => stale_note(ClassNameBin, Note)};
        _ -> Finding
    end;
mark_stale_finding(ClassNameBin, Finding) ->
    Finding#{note => stale_note(ClassNameBin, undefined)}.

%% The reason a candidate went unverified is deliberately not named
%% here (caller-cap limit vs. no live source vs. a compiler-port failure) —
%% `mark_unverified_findings_stale/2` is fed one merged
%% `not_verified_owners` set with no per-owner reason attached, and inventing
%% one back out would either guess or need threading three more outcome
%% tags through `beamtalk_recheck:result()` for a note string alone. "May be
%% stale" is accurate and reason-agnostic for all three causes.
-spec stale_note(binary(), binary() | undefined) -> binary().
stale_note(ClassNameBin, undefined) ->
    <<"not re-checked against the latest reload of ", ClassNameBin/binary, "; may be stale">>;
stale_note(ClassNameBin, PrevNote) ->
    <<PrevNote/binary, "; not re-checked against the latest reload of ", ClassNameBin/binary,
        "; may be stale">>.

-doc """
Publish one re-check outcome: write the findings store, then log and broadcast
a `'ReloadCheckCompleted'` system announcement when a live surface has
something to act on. `Kind` names the trigger, `Result` is its
`beamtalk_recheck:result()` (`undefined` for a method edit with no dependents),
`Extra` what only that kind knows. One announcement schema for all four, so
every surface (LSP / REPL / workspace UI) renders each without new wiring.

The kinds differ only in these four things, and `outcome/3` is where each says
which:

* **method** (a method install or removal): `Extra` is `class`, `selector`,
  `classification` and `prev_own_findings` (what clearing the edited class's
  own findings removed). The store was written by `maybe_run_recheck/4`.
  Announces when an owner was touched: a dependent was checked, or the edited
  class's own findings were cleared.
* **shape** (a field-shape change; `Extra`: `class`, `field_changes`): writes
  each checked owner's slice and marks unverified ones stale. Announces
  whenever an owner was checked, findings or not: an empty `Findings` with a
  checked owner is the "reload fixes reload" signal, and every surface needs
  the announcement itself to drop what it was showing.
* **leaf** (a superclass gained its first subclass; `Extra`: `origin`, the
  superclass): the result may be shared by several superclasses, so findings
  are filtered to those attributed to `origin` first. **alias** (a type alias
  redefined; `Extra`: `origin`, the alias): `changedSelector` is the alias
  itself. Both write the owners, mark unverified ones stale, and announce when
  they produced findings **or** displaced a non-empty bucket (a redefinition
  that fixes what the last one broke must tell the surfaces).

In every kind the `?LOG_INFO` is gated on `Findings` alone: nothing is worth
logging about a re-check that only cleared. Callers that must not fail their
edit wrap this in `beamtalk_workspace_best_effort:run/4`.
""".
-spec publish(method | shape | leaf | alias, beamtalk_recheck:result() | undefined, map()) -> ok.
publish(Kind, Result, Extra) ->
    announce(outcome(Kind, Result, Extra)).

%% The store writes of `Kind` and the announcement it calls for, as one record.
-spec outcome(method | shape | leaf | alias, beamtalk_recheck:result() | undefined, map()) -> map().
outcome(method, DependentResult, #{
    class := ClassNameBin,
    selector := SelectorBin,
    classification := Classification,
    prev_own_findings := PrevOwnFindings
}) ->
    {DependentCheckedOwners, Findings, Checked, NotChecked, CapNote} =
        case DependentResult of
            undefined ->
                {[], [], 0, 0, undefined};
            #{
                checked_owners := CO,
                findings := F,
                checked := C,
                not_checked := NC,
                cap_note := CN
            } ->
                {CO, F, C, NC, CN}
        end,
    TouchedOwners = lists:usort(
        DependentCheckedOwners ++
            case PrevOwnFindings of
                [] -> [];
                _ -> [ClassNameBin]
            end
    ),
    #{
        announce => TouchedOwners =/= [],
        log =>
            {"Reload re-check produced findings", #{
                class => ClassNameBin,
                selector => SelectorBin,
                classification => Classification
            }},
        changed_class => ClassNameBin,
        changed_selector => SelectorBin,
        classification => Classification,
        checked => Checked,
        not_checked => NotChecked,
        cap_note => CapNote,
        owners => TouchedOwners,
        findings => Findings
    };
outcome(shape, Result, #{class := ClassNameBin, field_changes := FieldChanges}) ->
    #{
        checked_owners := CheckedOwners,
        findings := Findings,
        not_verified_owners := NotVerifiedOwners
    } = Result,
    lists:foreach(
        fun(OwnerBin) ->
            OwnerFindings = [F || F <- Findings, maps:get(owner, F) =:= OwnerBin],
            findings_store_put_owner_origin(OwnerBin, ClassNameBin, OwnerFindings)
        end,
        CheckedOwners
    ),
    %% Same not-verified staleness marking as `maybe_run_recheck/4` (see
    %% `mark_unverified_findings_stale/2`'s doc): a shape change's candidates go
    %% through the same `apply_cap/2` limit and the same skipped/failed outcomes.
    mark_unverified_findings_stale(ClassNameBin, NotVerifiedOwners),
    (result_outcome(Result, shape_change, ClassNameBin, shape_change_summary(FieldChanges)))#{
        announce => CheckedOwners =/= [],
        log =>
            {"Shape reload re-check produced findings", #{
                class => ClassNameBin, field_changes => FieldChanges
            }}
    };
outcome(leaf, Result, #{origin := SuperclassBin}) ->
    Findings = [F || F <- maps:get(findings, Result), maps:get(changed_class, F) =:= SuperclassBin],
    origin_outcome(
        Result#{findings := Findings},
        SuperclassBin,
        leaf_change,
        "Leaf-change reload re-check produced findings",
        #{superclass => SuperclassBin}
    );
outcome(alias, Result, #{origin := AliasNameBin}) ->
    origin_outcome(
        Result,
        AliasNameBin,
        alias_change,
        "Alias-change reload re-check produced findings",
        #{alias => AliasNameBin}
    ).

%% The leaf and alias kinds: `OriginBin` is both the changed class and the
%% changed selector of the announcement.
-spec origin_outcome(beamtalk_recheck:result(), binary(), atom(), string(), map()) -> map().
origin_outcome(Result, OriginBin, Classification, LogMessage, LogMeta) ->
    #{
        checked_owners := CheckedOwners,
        findings := Findings,
        not_verified_owners := NotVerifiedOwners
    } = Result,
    ReplacedNonEmpty = put_owner_origins_replacing_any(CheckedOwners, OriginBin, Findings),
    mark_unverified_findings_stale(OriginBin, NotVerifiedOwners),
    (result_outcome(Result, Classification, OriginBin, OriginBin))#{
        announce => Findings =/= [] orelse ReplacedNonEmpty,
        log => {LogMessage, LogMeta}
    }.

%% The announcement fields every kind takes from the trigger's result.
-spec result_outcome(beamtalk_recheck:result(), atom(), binary(), binary()) -> map().
result_outcome(Result, Classification, ChangedClass, ChangedSelector) ->
    #{
        checked_owners := CheckedOwners,
        findings := Findings,
        checked := Checked,
        not_checked := NotChecked,
        cap_note := CapNote
    } = Result,
    #{
        changed_class => ChangedClass,
        changed_selector => ChangedSelector,
        classification => Classification,
        checked => Checked,
        not_checked => NotChecked,
        cap_note => CapNote,
        owners => CheckedOwners,
        findings => Findings
    }.

-spec announce(map()) -> ok.
announce(#{announce := false}) ->
    ok;
announce(#{
    announce := true,
    log := {LogMessage, LogMeta},
    changed_class := ChangedClass,
    changed_selector := ChangedSelector,
    classification := Classification,
    checked := Checked,
    not_checked := NotChecked,
    cap_note := CapNote,
    owners := Owners,
    findings := Findings
}) ->
    case Findings of
        [] ->
            ok;
        _ ->
            ?LOG_INFO(
                LogMessage,
                LogMeta#{
                    callers_checked => Checked,
                    callers_not_checked => NotChecked,
                    finding_count => length(Findings),
                    domain => [beamtalk, runtime]
                }
            )
    end,
    beamtalk_announcements:system_announce('ReloadCheckCompleted', #{
        changedClass => ChangedClass,
        changedSelector => ChangedSelector,
        classification => Classification,
        checked => Checked,
        notChecked => NotChecked,
        capNote => CapNote,
        checkedOwners => Owners,
        findings => Findings
    }),
    ok.
%%====================================================================
%% Shape-change re-check (ADR 0105 Phase 2)
%%====================================================================

-doc """
Seed the shape-generation store from each class's *currently-loaded* module
(before this class-body reload's `code:load_binary` replaces it) — the
`prime/1` half of `beamtalk_workspace_shape_store`'s two-phase capture. Call
sites: `load_class_module/3`, `load_compiled_module/6`,
`reload_compile_and_load/5` — every path that installs a full class body
(as opposed to a single-method patch or removal, neither of which can
change `state:`/`field:` slots). Best-effort and self-swallowing, mirroring
`capture_signature_generation/1`: priming is diagnostic plumbing for a later
re-check, never a gate on the install itself.
""".
-spec prime_shape_capture([map()]) -> ok.
prime_shape_capture(Classes) ->
    lists:foreach(
        fun(#{name := Name}) ->
            beamtalk_workspace_best_effort:run(
                fun() ->
                    ok = beamtalk_workspace_shape_store:prime(
                        beamtalk_repl_loader_support:normalize_class_source_key(Name)
                    )
                end,
                ok,
                "Failed to prime shape-generation store (install proceeding)",
                #{class => Name}
            )
        end,
        Classes
    ),
    ok.

-doc """
Hand `Classes` off to `beamtalk_workspace_shape_recheck_worker` and return
immediately — see `activate_module/3`'s doc ("Asynchronous *and
serialised*...") for why this must neither run on the install's response
path nor run unbounded-concurrently. The worker's mailbox is the queue: a
`cast` here never blocks the caller, and the worker processes one reload's
recheck at a time, so this call site never needs to know about ordering or
backpressure.
""".
-spec spawn_shape_recheck([map()]) -> ok.
spawn_shape_recheck(Classes) ->
    beamtalk_workspace_shape_recheck_worker:enqueue(Classes).

-doc """
Capture each class's post-install shape and, on a genuine `shape_change`,
run the shape re-check orchestration (`beamtalk_recheck:trigger_shape/2`)
and publish its findings. Reached in production only via
`beamtalk_workspace_shape_recheck_worker`'s single-worker queue (`enqueue/1`
-> `spawn_shape_recheck/1`, off the install's response path and serialised
against every other pending shape re-check — see `activate_module/3`'s doc,
"Asynchronous *and serialised*"), which is also why this is exported outside
the `-ifdef(TEST)` block: the worker lives in a different module. See
`activate_module/3`'s doc for why an un-primed class (a method patch, a new
class, a protocol) is a harmless `no_op` here.
""".
-spec maybe_trigger_shape_recheck([map()]) -> ok.
maybe_trigger_shape_recheck(Classes) ->
    lists:foreach(fun maybe_trigger_shape_recheck_for_class/1, Classes),
    ok.

-spec maybe_trigger_shape_recheck_for_class(map()) -> ok.
maybe_trigger_shape_recheck_for_class(#{name := Name}) ->
    ClassNameBin = beamtalk_repl_loader_support:normalize_class_source_key(Name),
    beamtalk_workspace_best_effort:run(
        fun() ->
            {Prev, NewGen, DiffResult} = beamtalk_workspace_shape_store:capture(ClassNameBin),
            {Classification, FieldChanges} = DiffResult,
            %% ADR 0123 §4 rows 1-4 (BT-3538): joins the field-level diff with
            %% the previous/new generation's 'shape_version'/'shape_migrations'
            %% — independent of `Classification`, since a version-only finding
            %% (bumped-without-migration, version-decreased) can fire with no
            %% field change at all. Row 5 (instances_suspended) is published
            %% separately and synchronously from `hot_reload_instances/1`, which
            %% runs before this worker call and needs no shape/version diff.
            ReloadFindings = beamtalk_shape_diff:reload_findings(
                ClassNameBin, Prev, NewGen, DiffResult
            ),
            publish_reload_findings(ClassNameBin, ReloadFindings),
            case Classification of
                no_op ->
                    ok;
                shape_change ->
                    Result = beamtalk_recheck:trigger_shape(ClassNameBin, FieldChanges),
                    publish(shape, Result, #{class => ClassNameBin, field_changes => FieldChanges})
            end
        end,
        ok,
        "Shape re-check trigger failed (reload unaffected)",
        #{class => ClassNameBin}
    ).

-doc """
Publish `Findings` (ADR 0123 §4, BT-3538: `beamtalk_shape_diff:reload_finding()`)
through the `reload_check` channel's `'ShapeReloadFindingsCompleted'`
announcement — a genuinely distinct event from `'ReloadCheckCompleted'`
(`publish/3`'s ADR 0105 xref-dependent-caller
findings), not a repurposing of it: the two finding types have different
schemas (`class`/`kind`/`fields`/`migrated`/`suspended`/`pids` vs.
`owner`/`selector`/`classification`/`sites`) and different subjects (this
reload's *own class and its live instances*, not a caller class broken by
the change) — see `beamtalk_ws_handler`'s `'ShapeReloadFindingsCompleted'`
clause for the wire encoding, and `beamtalk_repl_subscriptions:
announcement_classes/1` for why it rides the same `reload_check` stream
without a new subscription. A no-op when `Findings` is empty — unlike
`publish/3`, there is no store-clearing signal to
carry on an empty list (findings here are one-shot advisory notices, not a
per-owner replaceable snapshot).
""".
-spec publish_reload_findings(binary(), [beamtalk_shape_diff:reload_finding()]) -> ok.
publish_reload_findings(_ClassNameBin, []) ->
    ok;
publish_reload_findings(ClassNameBin, Findings) ->
    ?LOG_INFO(
        "Shape reload findings",
        #{
            class => ClassNameBin,
            finding_count => length(Findings),
            kinds => lists:usort([maps:get(kind, F) || F <- Findings]),
            domain => [beamtalk, runtime]
        }
    ),
    beamtalk_announcements:system_announce('ShapeReloadFindingsCompleted', #{
        class => ClassNameBin,
        findings => Findings
    }),
    ok.

%% ── ADR 0107 Phase A: leaf-change re-check ────────────────────

-doc """
Which superclass names declared by `Classes` are, at this exact moment,
leaf classes with zero direct subclasses, and are therefore about to lose
that status once `Classes` installs.

**Must be called before the caller's own `code:load_binary/3`** — see
`activate_module/4`'s doc for why a call inside `activate_module` is too late
(`code:load_binary/3`'s
synchronous `on_load` hook already registers the new subclass link before
`activate_module/*` is ever reached).

A `matchExhaustive:`/`Type`-pattern site elsewhere in the image may have a
compile-time proof that depended on exactly this class being leaf (ADR 0107
Phase A's "has subclasses" compile-error restriction,
`match_validators:validate_type_pattern_class` on the Rust side) — once
this registration completes, that proof is stale.
`beamtalk_recheck:trigger_leaf_change/2` (run via
`maybe_trigger_leaf_change_recheck/2`, below) is the re-check half that
re-surfaces it instead of leaving it to crash at runtime with an opaque
`case_clause` error.

A re-registration of an *already-existing* subclass (a method-only reload,
unchanged superclass) is correctly excluded by this function's own
ordering requirement: that superclass was already non-leaf the first time
this same class registered, so `direct_subclasses/1` already finds it
non-empty on every later reload and this never re-fires for it.

`Classes` entries' `superclass` value is a `string()` on the
`compile_file_core/5` path but already a `binary()` on others (e.g. the
`load_class_module/3` path this same function is called from) —
`unicode:characters_to_binary/1` (not `list_to_binary/1`, which badargs on
an already-binary input) normalises either shape.

**Never raises: any internal failure degrades to `[]` (advisory, never
blocking — ADR 0105's own rule).** This is called on every single
new-class-defining load, immediately before `code:load_binary/3`
(`activate_module/4`'s doc) — unlike every other call site in this
mechanism (`recheck_owner_for_leaf_change/3`, `was_leaf_class/1`'s own
`binary_to_existing_atom/2` guard), a failure here sits directly in the
class-install hot path with no surrounding `try/catch` at any of its
call sites, so this function must be defensive on its own, the same way
`prime_shape_capture/1` wraps each class's store-priming individually
rather than trusting its own caller to catch anything.
""".
-spec superclasses_losing_leaf_status([map()]) -> [binary()].
superclasses_losing_leaf_status(Classes) ->
    beamtalk_workspace_best_effort:run(
        fun() ->
            SuperclassNames = lists:usort([
                unicode:characters_to_binary(Super)
             || #{superclass := Super} <- Classes, Super =/= undefined
            ]),
            lists:filter(fun was_leaf_class/1, SuperclassNames)
        end,
        [],
        "Leaf-change detection failed (install proceeding)",
        #{}
    ).

-doc """
Was `SuperclassBin` a leaf class (zero direct subclasses) at the moment
this is called? A superclass name that is not even an interned atom yet was
never loaded as a class this session, so nothing could depend on it being
leaf either — `false`, not a crash, matching every other
`binary_to_existing_atom/2` safety check in this module (this adds no
new atom-table-exhaustion surface: superclass names here are always
already-loaded class names or the `badarg` catch below fires instead of
minting a fresh atom from reload-derived text).
""".
-spec was_leaf_class(binary()) -> boolean().
was_leaf_class(SuperclassBin) ->
    case beamtalk_text:to_existing_atom(SuperclassBin) of
        {ok, SuperclassAtom} ->
            beamtalk_class_registry:direct_subclasses(SuperclassAtom) =:= [];
        error ->
            false
    end.

-doc """
Hand `NewlyNonLeafSuperclasses` off to the shape-recheck worker's queue and
return immediately — reuses `beamtalk_workspace_shape_recheck_worker`'s
existing single-worker serialisation (see `spawn_shape_recheck/1`'s doc for
why an unbounded-concurrent or response-path-synchronous trigger is unsafe
here too: `trigger_leaf_change/2` is a whole-image compiler-port sweep, at
least as expensive as a shape re-check). A no-op when the list is empty —
the overwhelmingly common case, since most reloads add no new class at all,
and most that do target an already-non-leaf superclass.
""".
-spec spawn_leaf_change_recheck([binary()]) -> ok.
spawn_leaf_change_recheck([]) ->
    ok;
spawn_leaf_change_recheck(NewlyNonLeafSuperclasses) ->
    beamtalk_workspace_shape_recheck_worker:enqueue_leaf_change(NewlyNonLeafSuperclasses).

-doc """
Run the leaf-change re-check for `Superclasses` — those of every reload that
waited for it — on all classes but `Except`, and publish each superclass's own findings.
Reached in production only via `beamtalk_workspace_shape_recheck_worker`'s
queue (mirrors `maybe_trigger_shape_recheck/1` exactly — see its doc — which
is also why this is exported outside the `-ifdef(TEST)` block, same reason:
the worker lives in a different module).

`beamtalk_recheck:trigger_leaf_change/2` runs **one** shared
whole-image sweep covering every superclass in `Superclasses` (never raises
— see its own doc), instead of one independent sweep per superclass
(`spawn_leaf_change_recheck/1`'s doc explains why paying for N sweeps when
N superclasses transition in the same reload was wasteful: every sweep
would recompile the identical candidate set against the identical,
already-updated hierarchy). Publishing still happens once per superclass
(`publish/3` filters the shared result's
findings down to just the ones attributed to its own superclass), preserving
the existing one-`'ReloadCheckCompleted'`-announcement-per-superclass
contract every consumer already relies on — each publish call is
independently try/catch-wrapped so a failure publishing one superclass's
outcome cannot prevent another's from being published.
""".
-spec maybe_trigger_leaf_change_recheck([binary()], [binary()]) -> ok.
maybe_trigger_leaf_change_recheck([], _Except) ->
    ok;
maybe_trigger_leaf_change_recheck(Superclasses, Except) ->
    Result = beamtalk_recheck:trigger_leaf_change(Superclasses, Except),
    lists:foreach(
        fun(SuperclassBin) ->
            beamtalk_workspace_best_effort:run(
                fun() -> publish(leaf, Result, #{origin => SuperclassBin}) end,
                ok,
                "Leaf-change re-check publish failed (reload unaffected)",
                #{superclass => SuperclassBin}
            )
        end,
        Superclasses
    ),
    ok.

%% Write each checked owner's slice of `Findings` to its
%% `{OwnerBin, OriginBin}` origin bucket, returning `true` when at least one
%% of those writes replaced a *previously non-empty* bucket — i.e. when this
%% re-check actually cleared or superseded something a surface may still be
%% displaying. Shared by the `leaf` and `alias` kinds of
%% `publish/3`, whose announce gates both need
%% that signal (see their docs for why "did we displace anything" is the
%% right gate for them, where `publish/3`'s "were any
%% owners checked" is right for its own capped, xref-derived candidate set).
%%
%% Deliberately *not* narrowed to "cleared to empty" (PR #3116 review): the
%% flag covers a supersession (non-empty replaced by different non-empty)
%% too. That case is redundant with the callers' own `Findings =/= []` half
%% and so never changes an outcome — but narrowing it would mean reading
%% each new bucket back to classify the write, for no behavioural gain.
%%
%% Every owner is written unconditionally — the fold never short-circuits,
%% so the ADR 0105 "replacement, not just agreement" rule still applies to
%% every checked owner regardless of what earlier owners returned.
-spec put_owner_origins_replacing_any(
    [binary()], binary(), [beamtalk_recheck:finding()]
) -> boolean().
put_owner_origins_replacing_any(CheckedOwners, OriginBin, Findings) ->
    lists:foldl(
        fun(OwnerBin, ReplacedAny) ->
            OwnerFindings = [F || F <- Findings, maps:get(owner, F) =:= OwnerBin],
            Prev = findings_store_put_owner_origin(OwnerBin, OriginBin, OwnerFindings),
            ReplacedAny orelse Prev =/= []
        end,
        false,
        CheckedOwners
    ).

%% ── ADR 0108 hot-reload re-check trigger: alias-change re-check ──

-doc """
Hand `AliasNameBins` off to the shape-recheck worker's queue and return
immediately — reuses `beamtalk_workspace_shape_recheck_worker`'s existing
single-worker serialisation, exactly like `spawn_leaf_change_recheck/1`
(see its doc): `beamtalk_recheck:trigger_alias_change/1` is a batch of
`diagnostics/3` round trips, same contention profile as a shape/leaf-change
re-check.

`AliasNameBins` is expected to be the redefined alias name — as a
single-element list for the ordinary case — with the *primary* (actually
redefined) name first if a caller ever has more than one (this trigger's
one production caller, `beamtalk_repl_eval:handle_type_alias_definition/3`,
always passes exactly one).

A no-op when the list is empty.
""".
-spec spawn_alias_change_recheck([binary()]) -> ok.
spawn_alias_change_recheck([]) ->
    ok;
spawn_alias_change_recheck(AliasNameBins) ->
    beamtalk_workspace_shape_recheck_worker:enqueue_alias_change(AliasNameBins).

-doc """
Run the alias-change re-check for `AliasNameBins` and publish the outcome.
Reached in production only via `beamtalk_workspace_shape_recheck_worker`'s
queue (mirrors `maybe_trigger_leaf_change_recheck/2` exactly — see its doc —
which is also why this is exported outside the `-ifdef(TEST)` block, same
reason: the worker lives in a different module).

Unlike the leaf-change trigger's batch-of-superclasses shape, this always
publishes against the *first* (primary) name in `AliasNameBins` — see
`recheck_owner_for_alias_change/2`'s doc for why a finding is always
attributed to the redefined alias itself, not a transitively-affected one.
""".
-spec maybe_trigger_alias_change_recheck([binary()]) -> ok.
maybe_trigger_alias_change_recheck([]) ->
    ok;
maybe_trigger_alias_change_recheck([PrimaryAliasBin | _] = AliasNameBins) ->
    Result = beamtalk_recheck:trigger_alias_change(AliasNameBins),
    beamtalk_workspace_best_effort:run(
        fun() -> publish(alias, Result, #{origin => PrimaryAliasBin}) end,
        ok,
        "Alias-change re-check publish failed (redefinition unaffected)",
        #{alias => PrimaryAliasBin}
    ).

-doc """
A comma-joined, de-duplicated list of every changed slot's name, e.g.
`<<"count, name">>` for a reload that both retyped `count` and removed
`name` — the closest a shape change has to `signature_change`/`removal`'s
single changed selector, for surfaces that render `changedSelector` as
free text.
""".
-spec shape_change_summary([beamtalk_shape_diff:field_change()]) -> binary().
shape_change_summary(FieldChanges) ->
    Names = lists:usort([beamtalk_shape_diff:field_name(FC) || FC <- FieldChanges]),
    iolist_to_binary(lists:join(<<", ">>, Names)).
