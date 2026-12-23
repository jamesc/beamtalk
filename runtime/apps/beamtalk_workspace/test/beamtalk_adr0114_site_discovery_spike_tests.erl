%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_adr0114_site_discovery_spike_tests).

%%% **DDD Context:** Runtime Context (spike / validation harness)

-moduledoc """
ADR 0114 Phase 1 validation spike.

`renameTo:`'s planned site-discovery mechanism (not yet implemented — see ADR
0114 § Decision) is the union of `SystemNavigation referencesTo:
aClass` (ADR 0087) and `beamtalk_class_registry:direct_subclasses/1`. This
module is the spike the ADR's Phase 1 row calls for: confirm that union is
exhaustive against real, compiled stdlib code before any rename primitive is
built on top of it, and measure the one known, accepted gap (Constraint 4 —
`beamtalk_xref:build_method_entry/5` hard-codes `references => []` for every
live-patched method).

Two concerns, two groups of tests:

1. **Corpus accuracy** (`corpus_accuracy_test_/0`) — boots the real, compiled
   stdlib (`beamtalk_test_boot:boot_real_stdlib/1`, the same helper
   `beamtalk_repl_ops_browse_tests` and `beamtalk_repl_docs_tests` use for a
   genuinely-compiled-not-hand-written corpus) and runs
   `beamtalk_class_registry:direct_subclasses/1` against a representative sample of real
   `stdlib/src/*.bt` classes, diffing each result against a reference list
   computed by hand-reading the actual source (recorded inline in each test's
   comment, with the exact source lines cited so the audit is independently
   checkable — not just against a second regex).

2. **Live-patch gap reproduction** (`live_patch_gap_test_/0`) — indexes a
   method of a throwaway dynamic class from source through
   `beamtalk_xref:build_method_entry/5`, the call `beamtalk_class_builder.erl`'s
   `methodSource:` install makes (BT-6239: this used to patch the class through
   `beamtalk_object_class:put_method/4`, the function's other call site, which
   is gone). Confirms
   `references => []` reproduces exactly as Constraint 4 describes and
   measures the blast radius on a method carrying two syntactically distinct
   reference forms (a type annotation and a constructor send) to the same
   class.

**Spike finding, correcting the ADR's own text:** Constraint 4 states this
gap is reachable via "every `>>`/`compile:source:` live patch". A live E2E
check (`tests/repl-protocol/cases/adr_0114_live_patch_gap.btscript`) found
this is NOT true of the current implementation — both `>>` and
`compile:source:` route through `beamtalk_repl_loader_methods:install_method/9` /
`reload_method_definition/4`, which recompile the **whole class** via
`beamtalk_repl_compiler:compile_method_reload/3` and `code:load_binary/3`,
producing a complete compiler-computed `method_xref` (references included).
Neither surface called `beamtalk_object_class:put_method/3,4` — a repo-wide
grep confirmed zero non-test call sites (BT-6239 then deleted it). The gap IS
reachable via `ClassBuilder`'s `methodSource:` install (see
`stdlib/test/adr_0114_class_builder_live_patch_gap_test.bt`). See the findings
doc for the full account.

Findings are written up in `docs/development/adr-0114-site-discovery-spike-findings.md`.

No production code changes — this module is test-only, per this spike's scope.
""".

-include_lib("eunit/include/eunit.hrl").

%%====================================================================
%% Group 1 — corpus accuracy: referencesTo: / direct_subclasses/1 against
%% the real, compiled stdlib corpus.
%%====================================================================

%% Boots the real stdlib once for every test in this generator. Idempotent
%% and safe alongside other test modules doing the same in this EUnit VM
%% (`beamtalk_test_boot`'s own moduledoc) — no global process-group wipe here,
%% unlike `beamtalk_object_class_tests`'s heavier setup/teardown, since this
%% module must not disturb real stdlib class processes booted for its own or
%% sibling suites.
corpus_setup() ->
    beamtalk_test_boot:boot_real_stdlib('Duration').

corpus_accuracy_test_() ->
    {setup, fun corpus_setup/0, fun(_) -> ok end, [
        {
            "direct_subclasses/1 matches a hand audit of every `Announcement subclass:` "
            "declaration in stdlib/src/*.bt",
            fun direct_subclasses_announcement/0
        },
        {
            "direct_subclasses/1 matches a hand audit of every `Error subclass:` "
            "declaration in stdlib/src/*.bt",
            fun direct_subclasses_error/0
        }
    ]}.

%% Hand audit (`grep -n "Announcement subclass:" stdlib/src/*.bt`, 2026-08-25):
%% actor_spawned.bt:18, actor_stopped.bt:17, binding_changed.bt:26,
%% class_loaded.bt:17, class_removed.bt:17, flush_completed.bt:19,
%% object_state_changed.bt:26, supervision_child_added.bt:18,
%% supervision_child_crashed.bt:17 — nine direct subclasses, no more, no fewer.
%% Asserted as a subset, not exact equality: this module runs in ordinary
%% CI, and an unrelated future PR adding another `Announcement subclass:`
%% declaration must not fail a spike test whose validation purpose (this
%% hand audit, dated 2026-08-25) is already served — see the Claude review
%% bot's finding on PR #3519. The hand-audited set must still be present
%% (that's the actual accuracy check); growth beyond it is expected and
%% fine.
direct_subclasses_announcement() ->
    Expected = lists:sort([
        'ActorSpawned',
        'ActorStopped',
        'BindingChanged',
        'ClassLoaded',
        'ClassRemoved',
        'FlushCompleted',
        'ObjectStateChanged',
        'SupervisionChildAdded',
        'SupervisionChildCrashed'
    ]),
    Actual = lists:sort(beamtalk_class_registry:direct_subclasses('Announcement')),
    ?assert(ordsets:is_subset(ordsets:from_list(Expected), ordsets:from_list(Actual))).

%% Hand audit (`grep -n "Error subclass:" stdlib/src/*.bt`, 2026-08-25):
%% beamerror.bt:20, instantiation_error.bt:13, runtime_error.bt:14,
%% type_error.bt:12 — four direct subclasses. `ExitError`/`ThrowError`
%% subclass `BEAMError`, not `Error` directly, so they are correctly excluded
%% here (direct_subclasses/1 is not transitive).
%% Subset, not exact equality — see direct_subclasses_announcement/0's note.
direct_subclasses_error() ->
    Expected = lists:sort(['BEAMError', 'InstantiationError', 'RuntimeError', 'TypeError']),
    Actual = lists:sort(beamtalk_class_registry:direct_subclasses('Error')),
    ?assert(ordsets:is_subset(ordsets:from_list(Expected), ordsets:from_list(Actual))).

%%====================================================================
%% Group 2 — live-patch gap reproduction (ADR 0114 Constraint 4).
%%
%% `AtomicCounter` is a real, always-loaded stdlib class (native-backed,
%% `stdlib/src/atomic_counter.bt`) used purely as "some other real class name"
%% for the patched method to reference — any loaded class name would do.
%%====================================================================

live_patch_gap_test_() ->
    {setup, fun live_patch_setup/0, fun live_patch_teardown/1, fun live_patch_gap/1}.

live_patch_setup() ->
    %% Boots the real runtime (idempotent alongside corpus_setup/0 within the
    %% same EUnit VM) so `AtomicCounter` is a real, indexed class to reference,
    %% then spawns one throwaway dynamic class of our own — never touching any
    %% real stdlib class process, so no global pg/class-registry cleanup is
    %% needed beyond stopping our own class and purging its own xref rows.
    ok = beamtalk_test_boot:boot_real_stdlib('AtomicCounter'),
    %% `beamtalk_xref:build_method_entry/5`'s `sends` channel (used by the
    %% "send channel does NOT have the same gap" assertion below) walks the
    %% patched source via `beamtalk_compiler:find_all_sends_in_source/1`,
    %% which round-trips through `beamtalk_compiler_server` — not started by
    %% `beamtalk_runtime` alone (`beamtalk_runtime.app.src` does not list
    %% `beamtalk_compiler` as a dependency). Started explicitly here so this
    %% test is deterministic in isolation, rather than relying on some other
    %% suite in the same EUnit VM having started it first.
    ok = beamtalk_test_boot:compiler(),
    ClassInfo = #{
        name => 'BT3268LiveFixture',
        module => bt3268_live_fixture,
        instance_methods => #{}
    },
    Class = beamtalk_test_class:start('BT3268LiveFixture', ClassInfo),
    Class.

live_patch_teardown(Class) ->
    beamtalk_test_class:stop_graceful(Class),
    beamtalk_xref:purge_class('BT3268LiveFixture'),
    ok.

live_patch_gap(Class) ->
    %% One method, two syntactically distinct reference forms to the same
    %% class — a type annotation (return type) and a constructor send —
    %% mirroring the ADR's own examples of what `referencesTo:` normally
    %% catches (Decision § "renameTo: rewrites cross-file references").
    Source =
        <<
            "makeCounter -> AtomicCounter =>\n"
            "  AtomicCounter new: #bt3268LiveFixture"
        >>,
    NewFun = fun() -> ok end,
    ok = beamtalk_test_class_row:install_instance_fun(Class, makeCounter, NewFun, Source),
    %% Index the method the way `ClassBuilder`'s `methodSource:` install does.
    ok = beamtalk_xref:register_class('BT3268LiveFixture', [
        beamtalk_xref:build_method_entry(false, makeCounter, Source, indexed, class_builder)
    ]),

    [
        {
            "build_method_entry/5 (the function Constraint 4 names) hard-codes "
            "references => [] for a live-patched method, even though this "
            "method's source carries two real references to AtomicCounter",
            fun() ->
                Entry = beamtalk_xref:build_method_entry(
                    false, makeCounter, Source, indexed, class_builder
                ),
                %% Independent count of the real references in the fixture source
                %% (not derived from the compiler's own walker): the literal
                %% "AtomicCounter" substring appears exactly twice.
                ActualReferenceCount = count_occurrences(<<"AtomicCounter">>, Source),
                ?assertEqual(2, ActualReferenceCount),
                ?assertEqual([], maps:get(references, Entry))
            end
        },

        {
            "the gap reproduces end-to-end: references_to/1 never surfaces the "
            "live-patched class as a referencing site for AtomicCounter, "
            "confirmed against the real runtime index (not just the entry "
            "builder in isolation)",
            fun() ->
                Sites = beamtalk_xref:references_to('AtomicCounter'),
                OwnedByFixture = [S || S <- Sites, maps:get(owner, S) =:= 'BT3268LiveFixture'],
                ?assertEqual([], OwnedByFixture)
            end
        },

        {
            "the send channel does NOT have the same gap (ADR 0087's documented "
            "asymmetry, Constraint 4's contrast with sendersOf:): the "
            "constructor send's selector IS indexed for the live-patched method",
            fun() ->
                Sites = beamtalk_xref:senders_of('new:'),
                OwnedByFixture = [S || S <- Sites, maps:get(owner, S) =:= 'BT3268LiveFixture'],
                ?assertEqual(1, length(OwnedByFixture)),
                [Site] = OwnedByFixture,
                ?assertEqual(makeCounter, maps:get(method, Site))
            end
        }
    ].

%% Count non-overlapping occurrences of `Pattern` in `Bin` — a plain
%% substring tally, independent of any compiler/xref machinery, used as the
%% "actual blast radius" ground truth for the live-patch gap test above.
-spec count_occurrences(binary(), binary()) -> non_neg_integer().
count_occurrences(Pattern, Bin) ->
    case binary:matches(Bin, Pattern) of
        Matches when is_list(Matches) -> length(Matches)
    end.
