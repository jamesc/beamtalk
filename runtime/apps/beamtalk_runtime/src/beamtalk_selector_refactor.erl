%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_selector_refactor).

%%% **DDD Context:** Object System Context

-moduledoc """
Method-rename live-refactoring primitives (ADR 0114 Phase 3).

| Erlang function                | Primitive                                  |
|--------------------------------|--------------------------------------------|
| classRenameSelector/3          | `renameSelector:to:`                       |
| classRenameSelectorIfAbsent/4  | `renameSelector:to:ifAbsent:`              |

Split out of `beamtalk_behaviour_intrinsics` (BT-4703); the code moved
verbatim. Called by name from `beamtalk-codegen`'s
`primitives/behaviour.rs` and reached from `stdlib/src/behaviour.bt`
through `@primitive`.

## Dependencies

Method rename reuses the class-rename site-rewrite pipeline and the removal
target/refusal helpers exported by `beamtalk_class_refactor`, and the
guards in `beamtalk_refactor_support`. The cross-file rewrite itself goes
through `beamtalk_class_refactor:rewrite_class_sites/5`, which reaches the
workspace layer dynamically (see that module's moduledoc).
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-define(SELECTOR_HINT, <<"Pass a unary (name), keyword (at:put:) or binary (+) selector.">>).

-export([
    classRenameSelector/3,
    classRenameSelectorIfAbsent/4,
    %% Shared with the workspace `rename-method` op (BT-5728).
    ensure_valid_new_selector/2,
    %% Pinned to the compiler's rule by a conformance test (BT-5803).
    is_valid_rename_selector/1
]).

-ifdef(TEST).
-export([definition_selector_sites/4]).
-endif.

-doc """
Rename `OldSelector` to `NewSelector` on the receiver's side, auto-rewriting
only the self/super sends the xref index can prove are structurally safe,
raising if `OldSelector` is not defined locally.

Backs `@primitive "classRenameSelector"` (`Behaviour>>renameSelector:to:`),
modelled on `classRemoveSelector/2`'s shape immediately above and
`classRenameTo/2`'s ordering: resolve the target, validate, discover sites,
mutate, best-effort log, return the receiver. Side follows
`classIncludesSelector/2`'s own convention (a `Self` tagged `class =
'Metaclass'` is class-side; any other class object is instance-side).

## Local-method-table scope only

`OldSelector`/`NewSelector` resolution goes straight to
`classIncludesSelector/2` — the local method table only. A selector that
resolves nowhere locally is reported `absent`.

## Ordering

1. Resolve `OldSelector` locally via `classIncludesSelector/2` — `absent` if
   not found (raises `selector_not_found`, reusing ADR 0112's kind, or runs
   `AbsentBlock` for the `...ifAbsent:` form).
1a. New-selector refusal: `NewSelector` that is not one selector raises
   `invalid_argument` (`ensure_valid_new_selector/2`, BT-5803), checked
   without the compiler so it holds for a class with no source too.
2. Collision refusal: `NewSelector` already locally defined on the same side
   raises `selector_already_exists` — exact hint text from the ADR's own
   worked example.
3. Flushability classification (`capture_class_removal_snapshot/1`, reused
   verbatim) — `renameSelector:to:` never refuses BASED ON THIS
   CLASSIFICATION per the ADR's "Refusal vs flushability" table (stdlib/
   dependency proceed with `flushable: false`); this classification exists
   only to drive `rewrite_class_sites/4`'s existing dynamic-class
   trivial-success gate below, not to block anything by itself. A genuinely
   dynamic (ClassBuilder) class — no tracked `.bt` source at all — IS still
   refused, but earlier, by site discovery itself (step 4): see
   `definition_selector_sites/4`'s own doc for why this is a real,
   documented divergence from the ADR's literal "Allowed" table entry
   (there is no existing mechanism to rewrite a dynamic class's own method
   table without source, mirroring `removeSelector:`'s identical existing
   gap for the same shape).
4. Site discovery (`discover_rename_selector_sites/6`) — read-only: the
   definition's own selector-token span(s), confirmed self/super reference
   sites (owner-in-hierarchy AND override-free), and candidate sites
   (everything else `senders_of/1` finds for this selector) — see that
   function's own doc for the full override-freedom mechanics (ADR 0114 §
   "`renameSelector:to:` auto-rewrites only `self`/`super` sends").
5. Mutate: `rewrite_class_sites/4` (the SAME shared multi-site rewrite
   mechanism `classRenameTo/2` already uses) installs the
   definition + confirmed reference sites transactionally. Unlike class
   rename, there is no separate registry-identity move — a method rename
   never changes what a class is registered under — so there is no
   validate-then-install-identity-then-rewrite ordering concern here; a
   single `rewrite_class_sites/4` call is both validation and installation.
6. Best-effort ChangeLog append (`log_selector_rename/6`), mirroring
   `log_class_rename/4`'s placement — the rename is already live in memory
   by this point, so a logging failure must never surface to the caller.

Raises a structured `#beamtalk_error{}` for the absent-selector (bare form
only)/invalid-new-selector/collision/shape-mismatch refusals and for a `rewrite_class_sites/4`
failure; returns the receiver unchanged on success (unlike `classRenameTo/2`,
a method rename never changes the class's own identity/pid).
""".
-spec classRenameSelector(#beamtalk_object{}, atom(), atom()) -> #beamtalk_object{}.
classRenameSelector(Self, OldSelector, NewSelector) when
    is_atom(OldSelector), is_atom(NewSelector)
->
    case rename_selector(Self, OldSelector, NewSelector, 'renameSelector:to:') of
        renamed ->
            Self;
        absent ->
            beamtalk_error:raise(
                beamtalk_class_refactor:selector_not_found_error(Self, OldSelector)
            )
    end.

-doc """
Rename `OldSelector` to `NewSelector` like `classRenameSelector/3`, but
evaluate `AbsentBlock` instead of raising when `OldSelector` resolves
nowhere locally.

Backs `@primitive "classRenameSelectorIfAbsent"`
(`Behaviour>>renameSelector:to:ifAbsent:`). `AbsentBlock` runs in the
sender's process, exactly like `classRemoveSelectorIfAbsent/3`'s own block
argument (see that function's doc for the full "why the sender's process,
not the receiver's" rationale — the same chain-walk-fallthrough call shape
applies here unchanged).

The collision refusal (`NewSelector` already locally defined) always
raises regardless of this escape hatch — `AbsentBlock` only substitutes for
"`OldSelector` not found", the same scoping `removeSelector:ifAbsent:`
gives its own fallback block.

Returns the receiver on success, or `AbsentBlock`'s value on absence.
""".
-spec classRenameSelectorIfAbsent(#beamtalk_object{}, atom(), atom(), fun(() -> term())) ->
    #beamtalk_object{} | term().
classRenameSelectorIfAbsent(Self, OldSelector, NewSelector, AbsentBlock) when
    is_atom(OldSelector), is_atom(NewSelector)
->
    case rename_selector(Self, OldSelector, NewSelector, 'renameSelector:to:ifAbsent:') of
        renamed -> Self;
        absent -> AbsentBlock()
    end.

%% Shared resolution + rename for classRenameSelector/3 and
%% classRenameSelectorIfAbsent/4. Local-method-table only (see this
%% section's own moduledoc-style comment above). A collision or a shape-mismatch is a hard raise even from
%% this shared helper — only "OldSelector not found" is reported as `absent`
%% for the two public functions above to handle differently.
%% `Sent` is the selector that reached here, for a refusal's error.
-spec rename_selector(#beamtalk_object{}, atom(), atom(), atom()) -> renamed | absent.
rename_selector(Self, OldSelector, NewSelector, Sent) ->
    ok = beamtalk_refactor_support:refuse_in_own_class_process(erlang:element(4, Self), Sent),
    ok = beamtalk_refactor_support:require_method_capability(
        'renameSelector:to:',
        beamtalk_object_class_read:class_name_safe(erlang:element(4, Self)),
        OldSelector
    ),
    %% A runtime class-method fun has no source to rewrite, so rename sees
    %% only the compiled table (BT-4438).
    case beamtalk_behaviour_intrinsics:compiled_includes_selector(Self, OldSelector) of
        false ->
            absent;
        true ->
            {Side, ClassPid} = beamtalk_class_refactor:removal_target(Self),
            ClassName = beamtalk_object_class_read:class_name_safe(ClassPid),
            ok = ensure_valid_new_selector(ClassName, NewSelector, Sent),
            ok = ensure_rename_selector_collision_free(Self, NewSelector),
            ok = beamtalk_class_refactor:refuse_if_protocol_provided(
                ClassName, Side, OldSelector, rename
            ),
            ClassNameBin = atom_to_binary(ClassName, utf8),
            OldSelectorBin = atom_to_binary(OldSelector, utf8),
            NewSelectorBin = atom_to_binary(NewSelector, utf8),
            %% classification feeds `rewrite_class_sites/4`'s
            %% existing dynamic-class trivial-success gate for the rare edge
            %% case where a class WITH real tracked source still classifies
            %% "dynamic" (see that function's own doc on why the two can
            %% diverge) — `renameSelector:to:` never refuses based on
            %% classification alone (ADR 0114 § "Refusal vs flushability").
            %% The COMMON dynamic-class case (no tracked source at all) is
            %% refused earlier, by `discover_rename_selector_sites/6` itself
            %% — see `definition_selector_sites/4`'s own doc for why.
            Classification = beamtalk_refactor_support:capture_class_removal_snapshot(ClassNameBin),
            %% The sites are found under their classes' locks (BT-5824): the
            %% spans then match the source `rewrite_sites/2` snapshots under
            %% the same locks, so an edit that landed while the rename waited
            %% is not spliced over at stale offsets, and a method that came to
            %% send `OldSelector` meanwhile is locked and rewritten too.
            beamtalk_workspace_callback:with_discovered_classes_edit_lock(
                fun() ->
                    Found = discover_rename_selector_sites(
                        ClassName,
                        ClassNameBin,
                        Side,
                        OldSelector,
                        OldSelectorBin,
                        NewSelector,
                        NewSelectorBin
                    ),
                    {found_site_classes(Found), Found}
                end,
                fun
                    ({error, selector_shape_mismatch}) ->
                        beamtalk_error:raise(
                            rename_selector_shape_mismatch_error(
                                ClassName, OldSelectorBin, NewSelectorBin
                            )
                        );
                    ({error, dynamic_class_no_source}) ->
                        beamtalk_error:raise(
                            rename_selector_dynamic_no_source_error(ClassName, OldSelectorBin)
                        );
                    ({error, {target_selector_collision, Collisions}}) ->
                        beamtalk_error:raise(
                            rename_selector_target_collision_error(
                                ClassName, NewSelectorBin, Collisions
                            )
                        );
                    ({ok, DefinitionSite, ReferenceSites, CandidateSites}) ->
                        case
                            beamtalk_class_refactor:rewrite_class_sites(
                                ClassName,
                                DefinitionSite,
                                ReferenceSites,
                                Classification,
                                'renameSelector:to:'
                            )
                        of
                            {ok, RewriteResult} ->
                                log_selector_rename(
                                    ClassNameBin,
                                    Side,
                                    OldSelectorBin,
                                    NewSelectorBin,
                                    CandidateSites,
                                    RewriteResult
                                ),
                                renamed;
                            {error, Reason} ->
                                beamtalk_error:raise(
                                    rename_selector_rewrite_failed_error(
                                        ClassName, OldSelectorBin, Reason
                                    )
                                )
                        end
                end
            )
    end.

%% The classes whose locks a selector rename holds: its sites' classes. A
%% refused discovery rewrites nothing and locks nothing.
-spec found_site_classes(term()) -> [binary()].
found_site_classes({ok, DefinitionSite, ReferenceSites, _CandidateSites}) ->
    beamtalk_refactor_support:site_classes(DefinitionSite, ReferenceSites);
found_site_classes({error, _}) ->
    [].

%% Collision refusal (ADR 0114 § Decision): `renameSelector: #a to: #b` when
%% `#b` is already locally defined on the same side raises rather than
%% silently overwriting — exact hint text from the ADR's own worked example.
%% `selector_already_exists` is a NEW error kind (not a reuse of
%% `class_already_exists`, which is a class-identity collision, a
%% different concept) — mirrors `selector_not_found`'s own existing
%% selector-level-vs-class-level kind split (ADR 0112).
-spec ensure_rename_selector_collision_free(#beamtalk_object{}, atom()) -> ok.
ensure_rename_selector_collision_free(Self, NewSelector) ->
    beamtalk_refactor_support:raise_if_colliding(
        beamtalk_behaviour_intrinsics:classIncludesSelector(Self, NewSelector),
        fun() ->
            ClassPid = erlang:element(4, Self),
            ClassName = beamtalk_object_class_read:class_name_safe(ClassPid),
            beamtalk_refactor_support:rename_collision_error(selector, ClassName, NewSelector)
        end
    ).

%% Review finding on PR #3529: refuses BEFORE any mutation when a confirmed
%% rewrite site's OWNER already independently defines `NewSelectorBin` on
%% the same side — see `confirmed_owners_already_defining/3`'s own doc for
%% the exact silent-dispatch-redirection failure mode this prevents.
-spec rename_selector_target_collision_error(atom(), binary(), [atom()]) -> #beamtalk_error{}.
rename_selector_target_collision_error(ClassName, NewSelectorBin, Collisions) ->
    CollisionBins = [atom_to_binary(Cls, utf8) || Cls <- Collisions],
    CollisionList = iolist_to_binary(lists:join(<<", ">>, CollisionBins)),
    Error0 = beamtalk_error:new(selector_already_exists, ClassName),
    Error1 = beamtalk_error:with_message(
        Error0,
        iolist_to_binary([
            <<"Cannot rename to #">>,
            NewSelectorBin,
            <<" — "/utf8>>,
            CollisionList,
            <<" (in the confirmed-rewrite hierarchy) already defines #">>,
            NewSelectorBin,
            <<"; rewriting would silently redirect dispatch there">>
        ])
    ),
    beamtalk_error:with_hint(
        Error1,
        <<
            "Choose a different target name, or removeSelector: it from "
            "the colliding class(es) first"
        >>
    ).

-spec rename_selector_shape_mismatch_error(atom(), binary(), binary()) -> #beamtalk_error{}.
rename_selector_shape_mismatch_error(ClassName, OldSelectorBin, NewSelectorBin) ->
    Error0 = beamtalk_error:new(runtime_error, ClassName),
    Msg = iolist_to_binary([
        <<"Cannot rename #">>,
        OldSelectorBin,
        <<" to #">>,
        NewSelectorBin,
        <<" — "/utf8>>,
        <<
            "the new selector must have the same shape and arity "
            "(unary/binary/keyword, same number of keyword parts) as the "
            "original"
        >>
    ]),
    beamtalk_error:with_message(Error0, Msg).

%% A dynamic (ClassBuilder) class has no tracked `.bt` source to splice a
%% definition rewrite against — see `definition_selector_sites/4`'s own doc
%% for why this is a hard refusal rather than a silent no-op, mirroring
%% `beamtalk_repl_loader_methods:remove_method/3`'s existing "class source not
%% available" behavior for the identical shape.
-spec rename_selector_dynamic_no_source_error(atom(), binary()) -> #beamtalk_error{}.
rename_selector_dynamic_no_source_error(ClassName, OldSelectorBin) ->
    Error0 = beamtalk_error:new(runtime_error, ClassName),
    Msg = iolist_to_binary([
        <<"Class source not available for ">>,
        atom_to_binary(ClassName, utf8),
        <<" (cannot rename #">>,
        OldSelectorBin,
        <<")">>
    ]),
    beamtalk_error:with_message(Error0, Msg).

%% `no_sites` is a defensive backstop (mirrors
%% `beamtalk_class_refactor`'s own `no_sites` case): reachable only if a
%% class's own classification and its `beamtalk_workspace_meta`
%% tracked-source state have diverged (see `rewrite_class_sites/4`'s own doc
%% for the analogous class-rename case) — not expected in practice since
%% `OldSelector` was just confirmed to resolve locally.
-spec rename_selector_rewrite_failed_error(atom(), binary(), term()) -> #beamtalk_error{}.
rename_selector_rewrite_failed_error(ClassName, OldSelectorBin, Reason) ->
    beamtalk_refactor_support:rename_rewrite_failed_error(
        ClassName,
        <<"renameSelector:to:">>,
        <<"selector">>,
        iolist_to_binary([
            <<"renameSelector: #">>,
            OldSelectorBin,
            <<" found no definition or reference site to rewrite">>
        ]),
        Reason
    ).

-doc """
Full site list for a `(ClassName, Side, OldSelector)` rename: the
definition's own selector-token span(s), every CONFIRMED self/super
reference site, and every CANDIDATE site (reported, never rewritten) —
see ADR 0114 § Decision for the full override-freedom rule this
implements.

## The override-freedom check — the crux of this ADR

`recv_kind: self_recv`/`super_recv` plus `owner`-in-`ClassName`'s-subclass-
tree narrowing is NECESSARY but not SUFFICIENT: an override anywhere in
that subclass tree can intercept a same-hierarchy `self`/`super` send
before it ever reaches `ClassName`'s own implementation (late-bound
dispatch starts at the runtime receiver's actual class, not at
`ClassName`). The only structurally sound closure: `beamtalk_xref:
implementors_of/1` (already shipped, ADR 0087) filtered to this
rename's own `Side`, intersected with `ClassName`'s subclass closure
(`beamtalk_class_registry:all_subclasses/1` — the TRANSITIVE closure, unlike
`classRenameTo/2`'s one-level-only `direct_subclasses/1` use for its
superclass-header case, a different reference kind entirely), MINUS
`ClassName` itself. A non-empty intersection means override-freedom FAILS
for the WHOLE selector: every self/super site — including ones owned by
`ClassName` itself — becomes a candidate, never just the sites downstream
of the specific override (a single shared call-site text is executed
polymorphically across every possible receiver class, so safety must hold
for ALL of them, not just the common case).

## Judgment call: keyword selectors and `sites[0]`

The ChangeLog schema's `sites[0]` slot is a SINGLE `rewrite_site()`. A
keyword selector's own definition needs one splice PER keyword part (each
`KeywordPart` has its own independent span,
`beamtalk_core::method_source_walker::find_definition_selector_spans`'s own
doc). This function designates the FIRST keyword part's definition-token
span as `DefinitionSite` (`sites[0]`) and folds every OTHER keyword part's
definition-token span into the `ReferenceSites` list (`sites[1..]`) — the
`rewrite_site()`/splice mechanism itself has no opinion on "why" a site is
being rewritten, so this costs nothing mechanically; it only means a
keyword-selector rename's ChangeLog `sites[1..]` mixes "other keyword
parts of the same definition" with "confirmed reference sites", which the
schema's own comment does not explicitly anticipate. Flagged here as a
real interpretation call the ADR text does not spell out byte-for-byte.

## Judgment call: candidate-site spans

`senders_of/1`'s `other`/`erlang_ffi` rows (and any self/super row demoted
to candidate) carry no byte span — only a `line`. Since `candidate_sites`
are NEVER spliced by flush (`beamtalk_workspace_changelog.erl`'s
own doc comment), the OWNING METHOD's own whole span
(`resolve_method_span`, via `method_token_span/4`) is used as the
candidate's `span` — a "somewhere in this method" pointer for human/agent
review, not a precise token. This does not affect correctness since nothing
ever splices against it.

## Judgment call: definition resolution failure vs. a genuine shape mismatch

`find_definition_selector_spans` returning `{ok, []}` when `OldSelector`
was just confirmed to exist locally is a reliable, cheap signal that
`NewSelector` has a different shape/arity than `OldSelector` (see that
function's own "skip, don't panic" contract) — this is surfaced as a hard
`selector_shape_mismatch` refusal rather than silently proceeding with a
half-renamed definition. A resolution FAILURE (`class_not_found` /
`selector_not_found` / `ambiguous` against the tracked source — e.g. stale
source after an unsynced live patch) or a compiler that cannot answer is
refused with a `runtime_error` ("Cannot rename: the method definition could
not be resolved"), and no compiler at all (no module, or no compiler server
running) with `no_workspace` (BT-5728, BT-5819):
continuing without the definition site would rewrite the self/super sends to
`NewSelector` while the definition keeps `OldSelector`, so every rewritten
send would raise `does_not_understand`. Nothing has changed when it refuses.

The send side refuses the same way (BT-5819): a confirmed self/super send
whose method or spans cannot be resolved refuses the rename before anything
is rewritten, since renaming the definition without it would leave that send
on `OldSelector`.
""".
-spec discover_rename_selector_sites(
    atom(), binary(), instance | class, atom(), binary(), atom(), binary()
) ->
    {ok, map() | undefined, [map()], [map()]}
    | {error,
        selector_shape_mismatch | dynamic_class_no_source | {target_selector_collision, [atom()]}}.
discover_rename_selector_sites(
    ClassName, ClassNameBin, Side, OldSelector, OldSelectorBin, NewSelector, NewSelectorBin
) ->
    case definition_selector_sites(ClassNameBin, Side, OldSelectorBin, NewSelectorBin) of
        {error, _Reason} = Err ->
            Err;
        {ok, DefinitionSites} ->
            {DefinitionSite, ExtraDefinitionSites} =
                case DefinitionSites of
                    [] -> {undefined, []};
                    [First | Rest] -> {First, Rest}
                end,
            IsClassSide = (Side =:= class),
            RawSites = beamtalk_xref:senders_of(OldSelector),
            {SelfSuperSites, OtherSites} = lists:partition(fun is_self_or_super_site/1, RawSites),
            HierarchySet = sets:from_list([
                ClassName | beamtalk_class_registry:all_subclasses(ClassName)
            ]),
            {InHierarchySelfSuper, OutOfHierarchySelfSuper} = lists:partition(
                fun(#{owner := Owner, class_side := CS} = Site) ->
                    CS =:= IsClassSide andalso sets:is_element(Owner, HierarchySet) andalso
                        not is_unreachable_super_send(Site, ClassName)
                end,
                SelfSuperSites
            ),
            OverrideFree = selector_override_free(
                OldSelector, IsClassSide, ClassName, HierarchySet
            ),
            {ConfirmedSelfSuper, CandidateSelfSuper} =
                case OverrideFree of
                    true -> {InHierarchySelfSuper, OutOfHierarchySelfSuper};
                    false -> {[], SelfSuperSites}
                end,
            case
                confirmed_owners_already_defining(
                    ConfirmedSelfSuper, HierarchySet, ClassName, NewSelector, IsClassSide
                )
            of
                [] ->
                    ReferenceSites =
                        ExtraDefinitionSites ++
                            confirmed_reference_rewrite_sites(
                                ClassNameBin, ConfirmedSelfSuper, OldSelectorBin, NewSelectorBin
                            ),
                    CandidateSites = candidate_site_maps(OtherSites ++ CandidateSelfSuper),
                    {ok, DefinitionSite, ReferenceSites, CandidateSites};
                Collisions ->
                    {error, {target_selector_collision, Collisions}}
            end
    end.

%% Review finding on PR #3529 (round 2): a confirmed self/super site is
%% about to be rewritten to send `NewSelector` instead of `OldSelector` —
%% but `self`/`super` dispatch is LATE-BOUND to the runtime receiver's
%% actual class, which can be ANY class in `HierarchySet`, not just the
%% confirmed site's own textual owner (this is the identical late-binding
%% fact `selector_override_free/4`'s own doc already relies on for
%% `OldSelector`). A subclass that merely INHERITS a confirmed self-send
%% without declaring one of its own — and independently already defines
%% `NewSelector` — would slip through an owner-scoped check entirely: round
%% 1's fix (checking only `ConfirmedSelfSuper`'s owners) missed exactly
%% this case. Fixed by scanning the SAME `HierarchySet` `selector_override_
%% free/4` scans, not just the sites' owners — mirroring that function
%% arm-for-arm, applied to `NewSelector` instead of `OldSelector`.
%%
%% Gated on `ConfirmedSelfSuper =/= []`: when override-freedom already
%% failed for `OldSelector` (`ConfirmedSelfSuper = []`), no reference site
%% will be rewritten at all — only the definition, which `ensure_rename_
%% selector_collision_free/2` (step 2 of `rename_selector/3`) already
%% guards against `ClassName` itself — so scanning the whole hierarchy in
%% that branch would only produce spurious refusals for renames that touch
%% nothing outside the definition.
%%
%% `ClassName` itself is excluded (`Cls =/= ClassName`) for the same reason
%% `selector_override_free/4` excludes it from its own override scan:
%% already covered by step 2's check, not this one's job to repeat.
-spec confirmed_owners_already_defining([map()], sets:set(atom()), atom(), atom(), boolean()) ->
    [atom()].
confirmed_owners_already_defining([], _HierarchySet, _ClassName, _NewSelector, _IsClassSide) ->
    [];
confirmed_owners_already_defining(
    _ConfirmedSelfSuper, HierarchySet, ClassName, NewSelector, IsClassSide
) ->
    Implementors = beamtalk_xref:implementors_of(NewSelector),
    lists:usort([
        Cls
     || {Cls, CS} <- Implementors,
        CS =:= IsClassSide,
        Cls =/= ClassName,
        sets:is_element(Cls, HierarchySet)
    ]).

-spec is_self_or_super_site(map()) -> boolean().
is_self_or_super_site(#{recv_kind := RecvKind}) ->
    RecvKind =:= self_recv orelse RecvKind =:= super_recv;
is_self_or_super_site(_) ->
    false.

%% Review finding on PR #3529 (round 3): a `super OldSelector` send sited
%% INSIDE the class being renamed itself can never dispatch to that
%% class's own implementation — `beamtalk_dispatch:super/5`'s own doc says
%% it "does NOT check the CurrentClass's method table", always starting
%% the lookup at `CurrentClass`'s superclass instead (`CurrentClass` here
%% being the class where the SENDING method is lexically defined, i.e.
%% this site's `owner` — a compile-time-fixed reference point, unlike
%% `self`'s late-bound receiver class). So when `Owner =:= ClassName`, a
%% `super OldSelector` site is necessarily calling some ANCESTOR's
%% same-named method (the classic override-then-call-`super` idiom) — not
%% `ClassName`'s own, just-renamed one — and rewriting it would silently
%% target a selector the ancestor never defined. Every OTHER owner in
%% `HierarchySet` (any subclass at any depth) is unaffected: `super`
%% there starts its walk at that subclass's OWN immediate superclass,
%% which the override-freedom check already guarantees resolves up to
%% `ClassName`'s implementation with nothing intervening.
%%
%% Excluding this shape entirely (regardless of override-freedom) folds it
%% into `candidate_sites` — human/agent review, never auto-rewritten —
%% exactly like every other structurally-unprovable site this ADR reports.
-spec is_unreachable_super_send(map(), atom()) -> boolean().
is_unreachable_super_send(#{owner := Owner, recv_kind := super_recv}, ClassName) ->
    Owner =:= ClassName;
is_unreachable_super_send(_Site, _ClassName) ->
    false.

%% The override-freedom check (ADR 0114 § Decision): sound iff no class in
%% `HierarchySet`, other than `ClassName` itself, implements `OldSelector`
%% on the same side.
-spec selector_override_free(atom(), boolean(), atom(), sets:set(atom())) -> boolean().
selector_override_free(OldSelector, IsClassSide, ClassName, HierarchySet) ->
    Implementors = beamtalk_xref:implementors_of(OldSelector),
    Overrides = [
        Cls
     || {Cls, CS} <- Implementors,
        CS =:= IsClassSide,
        Cls =/= ClassName,
        sets:is_element(Cls, HierarchySet)
    ],
    Overrides =:= [].

%% Definition-site rewrite target(s) for `(ClassNameBin, Side, OldSelectorBin)`
%% — see `discover_rename_selector_sites/6`'s own doc for the keyword-selector
%% multi-span / resolution-failure-vs-shape-mismatch judgment calls this
%% implements.
%%
%% A dynamic (ClassBuilder) class has NO tracked source at all — unlike
%% `classRenameTo/2`, which has a genuinely source-free path for a
%% freestanding dynamic class (its identity move is a separate,
%% non-source-based `beamtalk_object_class:rename/2` call), there is no
%% equivalent "rename this selector in place" mechanism for a dynamic
%% class's own method table today: `rewrite_sites/2` only knows how to
%% splice `.bt` SOURCE TEXT and recompile, which a sourceless class has
%% none of. This is surfaced as `{error, dynamic_class_no_source}` — a hard
%% refusal, not a silent no-op-success — deliberately mirroring
%% `beamtalk_repl_loader_methods:remove_method/3`'s OWN existing behavior for this
%% exact shape (`removeSelector:` on a dynamic class already fails today
%% with "Class source not available ... (cannot remove method)"; nothing
%% in this codebase currently mutates a dynamic class's method table
%% by selector name). This is a real, documented divergence from ADR
%% 0114's "Refusal vs flushability" table, which lists dynamic classes as
%% simply "Allowed" for `renameSelector:to:` without engineering how a
%% dynamic class's OWN definition gets mutated without source — building
%% that mechanism (a `beamtalk_object_class`-level method-rename primitive,
%% analogous to `rename/2` for class identity) is out of scope for this
%% issue and flagged here rather than silently worked around.
-spec definition_selector_sites(binary(), instance | class, binary(), binary()) ->
    {ok, [map()]} | {error, selector_shape_mismatch | dynamic_class_no_source}.
definition_selector_sites(ClassNameBin, Side, OldSelectorBin, NewSelectorBin) ->
    case beamtalk_class_refactor:current_class_source(ClassNameBin) of
        undefined ->
            {error, dynamic_class_no_source};
        Source ->
            case
                definition_selector_span_call(
                    Source, ClassNameBin, OldSelectorBin, NewSelectorBin, Side
                )
            of
                {ok, []} ->
                    {error, selector_shape_mismatch};
                {error, invalid_selector, Message} ->
                    %% BT-5728: the new selector is spliced into source as the
                    %% replacement text, so one that is not a selector (by the
                    %% compiler's one rule) is refused, never degraded to "no
                    %% definition site". Nothing has changed yet.
                    beamtalk_error:raise(
                        invalid_selector_error(
                            binary_to_existing_atom(ClassNameBin, utf8),
                            'renameSelector:to:',
                            Message
                        )
                    );
                {ok, Spans} ->
                    SourceFile = beamtalk_class_refactor:class_source_file_for(ClassNameBin),
                    {ok, [
                        #{
                            class => ClassNameBin,
                            source_file => SourceFile,
                            span => #{start => S, 'end' => E},
                            new_text => NewText
                        }
                     || #{start := S, 'end' := E, new_text := NewText} <- Spans
                    ]};
                {error, workspace_unavailable} ->
                    %% No compiler at all: the definition cannot be resolved,
                    %% so refuse as the no-workspace case. Degrading would
                    %% rename the sends but not the definition.
                    raise_no_compiler(ClassNameBin);
                {error, Reason, Message} ->
                    %% The resolver missed the definition (`class_not_found`,
                    %% `selector_not_found`, `ambiguous`) or the compiler could
                    %% not answer (timeout, port down, a bad argument).
                    %% Degrading would rename the self/super sends but not the
                    %% definition, so every rewritten send would raise
                    %% `does_not_understand`: refuse; nothing has changed.
                    raise_unresolved(
                        ClassNameBin,
                        <<"the method definition">>,
                        [atom_to_binary(Reason, utf8), <<": ">>, Message]
                    )
            end
    end.

-doc """
Refuse `NewSelector` with `invalid_argument` unless it is one selector
(`is_valid_rename_selector/1`). The workspace `rename-method` op calls it
with the selector as a binary, before making its atom, so a selector that
fails this check creates no atom (BT-5728).
""".
-spec ensure_valid_new_selector(atom(), atom() | binary()) -> ok.
ensure_valid_new_selector(ClassName, NewSelector) ->
    ensure_valid_new_selector(ClassName, NewSelector, 'renameSelector:to:').

%% `rename_selector/4` runs this once the old selector is known to be defined
%% (after the own-process and capability guards), before the collision,
%% protocol and source checks and before anything changes (BT-5803), so a
%% class with no source still names the bad selector. `Sent` is the message
%% the refusal names.
-spec ensure_valid_new_selector(atom(), atom() | binary(), atom()) -> ok.
ensure_valid_new_selector(ClassName, NewSelector, Sent) ->
    case is_valid_rename_selector(NewSelector) of
        true ->
            ok;
        false ->
            Text =
                case is_atom(NewSelector) of
                    true -> atom_to_binary(NewSelector, utf8);
                    false -> NewSelector
                end,
            beamtalk_error:raise(
                invalid_selector_error(
                    ClassName, Sent, iolist_to_binary([<<"'">>, Text, <<"' is not a selector">>])
                )
            )
    end.

-doc """
Whether `Selector` is a rename's new selector: the compiler's
`beamtalk_core::method_source_walker::validate_rename_selector`, the rule
the selector resolvers refuse a replacement by (a valid selector that lexes
as exactly one selector). It is checked here rather than through the
compiler port so the refusal is the same where no compiler server runs
(`beamtalk test`, a release node). `rename_selector_conformance.json` pins
the two rules together; `beamtalk_selector_refactor_tests` and the Rust
function's tests both read it (BT-5803).

The shapes, as the lexer reads them:
- unary: an identifier, `[A-Za-z_][A-Za-z0-9_]*`;
- keyword: one or more `identifier:` parts with nothing between them;
- binary: one token of binary-selector characters
  (`beamtalk_class_builder:is_binary_selector_char/1`), or `=:=`.
""".
-spec is_valid_rename_selector(atom() | binary()) -> boolean().
is_valid_rename_selector(Selector) when is_atom(Selector) ->
    is_valid_rename_selector(atom_to_binary(Selector, utf8));
is_valid_rename_selector(<<"=:=">>) ->
    true;
is_valid_rename_selector(<<First, _/binary>> = Selector) ->
    case beamtalk_class_builder:is_binary_selector_char(First) of
        true ->
            lists:all(
                fun beamtalk_class_builder:is_binary_selector_char/1, binary_to_list(Selector)
            ) andalso lexes_as_one_binary_selector(Selector);
        false ->
            re:run(
                Selector,
                <<"^(?:[A-Za-z_][A-Za-z0-9_]*|(?:[A-Za-z_][A-Za-z0-9_]*:)+)\\z">>,
                [{capture, none}]
            ) =:= match
    end;
is_valid_rename_selector(_) ->
    false.

%% A run of binary-selector characters lexes as one binary selector unless it
%% starts with a token the lexer reads first: a comment (`//`, `/*`), `<<`,
%% `=>`, or one of `=/=`, `->`, `>>`, which are a selector only on their own.
-spec lexes_as_one_binary_selector(binary()) -> boolean().
lexes_as_one_binary_selector(<<"//", _/binary>>) -> false;
lexes_as_one_binary_selector(<<"/*", _/binary>>) -> false;
lexes_as_one_binary_selector(<<"<<", _/binary>>) -> false;
lexes_as_one_binary_selector(<<"=>", _/binary>>) -> false;
lexes_as_one_binary_selector(<<"=/=", Rest/binary>>) -> Rest =:= <<>>;
lexes_as_one_binary_selector(<<"->", Rest/binary>>) -> Rest =:= <<>>;
lexes_as_one_binary_selector(<<">>", Rest/binary>>) -> Rest =:= <<>>;
lexes_as_one_binary_selector(_) -> true.

-spec invalid_selector_error(atom(), atom(), binary()) -> #beamtalk_error{}.
invalid_selector_error(ClassName, Sent, Message) ->
    beamtalk_refactor_support:invalid_new_name_error(ClassName, Sent, Message, ?SELECTOR_HINT).

-spec definition_selector_span_call(binary(), binary(), binary(), binary(), instance | class) ->
    {ok, [map()]} | {error, workspace_unavailable} | {error, atom(), binary()}.
definition_selector_span_call(Source, ClassNameBin, OldSelectorBin, NewSelectorBin, Side) ->
    compiler_call(find_definition_selector_spans, [
        Source, ClassNameBin, OldSelectorBin, NewSelectorBin, Side
    ]).

%% Call the compiler for a rename's span resolution. No compiler on this node
%% (`undef`: the module is not loaded) and no compiler server running
%% (`noproc`) are one case, `workspace_unavailable`, refused the same way on
%% both the definition and the send side (BT-5819).
-spec compiler_call(atom(), [term()]) ->
    term() | {error, workspace_unavailable} | {error, atom(), binary()}.
compiler_call(Function, Args) ->
    try erlang:apply(beamtalk_compiler, Function, Args) of
        {error, noproc, _Message} -> {error, workspace_unavailable};
        Result -> Result
    catch
        error:undef -> {error, workspace_unavailable}
    end.

%% The refusal when the compiler cannot resolve a rename's spans at all: the
%% `no_workspace` capability error, whichever side asked (BT-5819).
-spec raise_no_compiler(binary()) -> no_return().
raise_no_compiler(ClassNameBin) ->
    beamtalk_capability:raise_no_workspace(
        'renameSelector:to:', binary_to_existing_atom(ClassNameBin, utf8)
    ).

%% Refuse a rename whose definition or confirmed self/super send cannot be
%% resolved to its rewrite spans. Renaming one without the other would leave
%% a send on `OldSelector`, which then raises `does_not_understand`, so the
%% rename is refused before anything is rewritten (BT-5728, BT-5819).
-spec raise_unresolved(binary(), iodata(), iodata()) -> no_return().
raise_unresolved(ClassNameBin, What, Why) ->
    beamtalk_error:raise(
        beamtalk_error:with_message(
            beamtalk_error:new(
                runtime_error,
                binary_to_existing_atom(ClassNameBin, utf8),
                'renameSelector:to:'
            ),
            iolist_to_binary([
                <<"Cannot rename: ">>, What, <<" could not be resolved (">>, Why, <<")">>
            ])
        )
    ).

%% `raise_unresolved/3` for the confirmed send in `Owner>>Method` (or
%% `Owner class>>Method` on the class side).
-spec raise_unresolved_send(binary(), binary(), instance | class, binary(), iodata()) ->
    no_return().
raise_unresolved_send(ClassNameBin, OwnerBin, Side, MethodBin, Why) ->
    SideText =
        case Side of
            instance -> <<>>;
            class -> <<" class">>
        end,
    raise_unresolved(
        ClassNameBin,
        [<<"the self/super send in ">>, OwnerBin, SideText, <<">>">>, MethodBin],
        Why
    ).

%% Every CONFIRMED self/super site, resolved to exact `rewrite_site()` maps
%% by (a) deduping to distinct `{Owner, ClassSide, Method}` sending-method
%% triples (`senders_of/1` returns one row PER OCCURRENCE, so two sends of
%% `OldSelector` in the same method are two rows that must collapse to one
%% owning-method resolution), then (b) resolving that owning method's own
%% span once and running `find_selector_send_spans` against its sliced text
%% to recover EVERY occurrence within it in one AST walk — this is what
%% makes per-occurrence `line` correlation unnecessary entirely.
-spec confirmed_reference_rewrite_sites(binary(), [map()], binary(), binary()) -> [map()].
confirmed_reference_rewrite_sites(
    ClassNameBin, ConfirmedSelfSuperSites, OldSelectorBin, NewSelectorBin
) ->
    Triples = lists:usort([
        {Owner, ClassSide, Method}
     || #{owner := Owner, class_side := ClassSide, method := Method} <- ConfirmedSelfSuperSites
    ]),
    lists:flatmap(
        fun({Owner, IsClassSide, Method}) ->
            owner_method_rewrite_sites(
                ClassNameBin, Owner, IsClassSide, Method, OldSelectorBin, NewSelectorBin
            )
        end,
        Triples
    ).

%% A confirmed site's owner with no tracked source has nothing to rewrite
%% (a dynamic class's method has no source text). A confirmed method whose
%% span or sends cannot be resolved refuses the rename (BT-5819).
-spec owner_method_rewrite_sites(binary(), atom(), boolean(), atom(), binary(), binary()) ->
    [map()].
owner_method_rewrite_sites(
    ClassNameBin, Owner, IsClassSide, Method, OldSelectorBin, NewSelectorBin
) ->
    OwnerBin = atom_to_binary(Owner, utf8),
    case beamtalk_class_refactor:current_class_source(OwnerBin) of
        undefined ->
            [];
        Source ->
            OwnerSide = class_side_atom(IsClassSide),
            MethodBin = atom_to_binary(Method, utf8),
            %% The method's span is resolved through `compiler_call/2`, not
            %% `beamtalk_class_refactor:method_token_span/4`, which reads every
            %% compiler failure as "not found": a missing compiler is then the
            %% no-compiler refusal and a transport error names itself (BT-5832).
            case compiler_call(resolve_method_span, [Source, OwnerBin, MethodBin, OwnerSide]) of
                {ok, #{start := MStart, 'end' := MEnd}, _PrevSource} ->
                    MethodText = binary:part(Source, MStart, MEnd - MStart),
                    SourceFile = beamtalk_class_refactor:class_source_file_for(OwnerBin),
                    Occurrences =
                        case
                            compiler_call(find_selector_send_spans, [
                                MethodText, OldSelectorBin, NewSelectorBin
                            ])
                        of
                            {ok, [_ | _] = Found} ->
                                Found;
                            {ok, []} ->
                                %% The index says this method sends
                                %% `OldSelector`, but its tracked source has
                                %% no such send (stale after an unsynced live
                                %% patch, or unparseable): refuse, as the
                                %% definition side does for stale source.
                                raise_unresolved_send(
                                    ClassNameBin,
                                    OwnerBin,
                                    OwnerSide,
                                    MethodBin,
                                    <<"its tracked source has no such send">>
                                );
                            {error, workspace_unavailable} ->
                                raise_no_compiler(ClassNameBin);
                            {error, Reason, Message} ->
                                raise_unresolved_send(
                                    ClassNameBin,
                                    OwnerBin,
                                    OwnerSide,
                                    MethodBin,
                                    [atom_to_binary(Reason, utf8), <<": ">>, Message]
                                )
                        end,
                    [
                        #{
                            class => OwnerBin,
                            source_file => SourceFile,
                            span => #{start => MStart + S, 'end' => MStart + E},
                            new_text => NewText
                        }
                     || SpansForOneOccurrence <- Occurrences,
                        #{start := S, 'end' := E, new_text := NewText} <- SpansForOneOccurrence
                    ];
                {error, workspace_unavailable} ->
                    raise_no_compiler(ClassNameBin);
                {error, Reason, _Message} when
                    Reason =:= class_not_found;
                    Reason =:= selector_not_found;
                    Reason =:= ambiguous
                ->
                    %% The index has the send, but the method is not in the
                    %% class's tracked source: a method a used trait provides
                    %% (its text is in the trait's source), or an unsynced live
                    %% patch.
                    raise_unresolved_send(
                        ClassNameBin,
                        OwnerBin,
                        OwnerSide,
                        MethodBin,
                        <<
                            "the send is in source this rename cannot rewrite, such as a trait "
                            "or an unsynced live patch; update that send to the new selector "
                            "first, or rename it there"
                        >>
                    );
                {error, Reason, Message} ->
                    raise_unresolved_send(
                        ClassNameBin,
                        OwnerBin,
                        OwnerSide,
                        MethodBin,
                        [atom_to_binary(Reason, utf8), <<": ">>, Message]
                    )
            end
    end.

%% Every CANDIDATE site (`other`/`erlang_ffi` sends, plus any self/super
%% site demoted to candidate) reduced to a `candidate_site()`-shaped map —
%% see `discover_rename_selector_sites/6`'s own doc for why the OWNING
%% METHOD's whole span is used rather than a precise token span. Deduped to
%% distinct `{Owner, ClassSide, Method}` triples first, same rationale as
%% `confirmed_reference_rewrite_sites/3` (multiple occurrences in one
%% method need only one candidate entry — nothing here is ever spliced
%% per-occurrence anyway). A triple whose owner has no tracked source or no
%% resolvable `source_file` is dropped: `candidate_site()`'s `source_file`
%% field is non-optional, and there is nothing meaningful to point at.
-spec candidate_site_maps([map()]) -> [map()].
candidate_site_maps(Sites) ->
    Triples = lists:usort([
        {Owner, ClassSide, Method}
     || #{owner := Owner, class_side := ClassSide, method := Method} <- Sites
    ]),
    lists:filtermap(fun candidate_site_map/1, Triples).

-spec candidate_site_map({atom(), boolean(), atom()}) -> {true, map()} | false.
candidate_site_map({Owner, IsClassSide, Method}) ->
    OwnerBin = atom_to_binary(Owner, utf8),
    case beamtalk_class_refactor:current_class_source(OwnerBin) of
        undefined ->
            false;
        Source ->
            OwnerSide = class_side_atom(IsClassSide),
            MethodBin = atom_to_binary(Method, utf8),
            case
                beamtalk_class_refactor:method_token_span(Source, OwnerBin, MethodBin, OwnerSide)
            of
                {ok, {MStart, MEnd}} ->
                    case beamtalk_class_refactor:class_source_file_for(OwnerBin) of
                        undefined ->
                            false;
                        SourceFile ->
                            {true, #{
                                source_file => SourceFile,
                                span => #{start => MStart, 'end' => MEnd}
                            }}
                    end;
                not_found ->
                    false
            end
    end.

%% `beamtalk_xref:site()`'s `class_side` field is a boolean (`true` =
%% class-side, `false` = instance-side) — translate to the `instance |
%% class` atom `resolve_method_span/4`/`find_selector_send_spans`'s wire
%% shape expects. Mirrors `method_body_rewrite_sites/5`'s own inline
%% translation for the class-rename case.
-spec class_side_atom(boolean()) -> instance | class.
class_side_atom(true) -> class;
class_side_atom(false) -> instance.

%% Best-effort ChangeLog append after a successful `renameSelector:to:` (ADR
%% 0114 § ChangeLog schema, `kind: "rename-method"`) — mirrors
%% `log_class_rename/4`'s placement and self-swallowing failure handling:
%% the rename is already live in memory by this point, so a logging failure
%% must never surface to the caller. `candidate_sites` passes through
%% verbatim, exactly like `log_class_rename/4`'s own `Spec` (there are none
%% for `'rename-class'`, this is `'rename-method'`'s own tier).
-spec log_selector_rename(binary(), instance | class, binary(), binary(), [map()], map()) -> ok.
log_selector_rename(
    ClassNameBin, Side, OldSelectorBin, NewSelectorBin, CandidateSites, RewriteResult
) ->
    beamtalk_refactor_support:log_rename_change(
        #{
            kind => 'rename-method',
            class => ClassNameBin,
            selector => NewSelectorBin,
            old_selector => OldSelectorBin,
            side => Side,
            candidate_sites => CandidateSites
        },
        RewriteResult
    ).
