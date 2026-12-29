%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_recheck_tests).

-moduledoc """
Tests for beamtalk_recheck (ADR 0105 Phase 1).

Two tiers:

  * Pure unit tests for the deterministic helpers (`group_by_owner/1`,
    `apply_cap/2`, `relevant_diagnostic/4`, `cap_note/1`) — no port, no xref,
    no workspace processes.
  * Integration tests exercising `trigger/4` end-to-end against the real
    compiler port + a real `beamtalk_xref` + `beamtalk_workspace_meta`,
    mirroring the ADR 0105 Phase 0 spike
    (`docs/internal/adr-0105-phase0-spike-findings.md`) and
    `beamtalk_repl_loader_tests.erl`'s integration-fixture pattern. The
    walking-skeleton case: `ReCheckCounter>>size` changes `Integer -> String`;
    `ReCheckDashboard>>refresh:` (a real dependent, `(c size) + 1`) goes
    stale; `ReCheckListView>>render:` sends the same selector `size` but on a
    `List` receiver — selector-keyed xref returns both candidates, and only
    the receiver-type filter (which happens naturally at re-check, not as a
    pre-filter — see the moduledoc of beamtalk_recheck) tells them apart.
""".

-include_lib("eunit/include/eunit.hrl").

-define(PREFIX, <<"ReCheck">>).

recheck_setup() ->
    beamtalk_test_recheck_fixtures:setup(fixture_opts()).

recheck_teardown(_) ->
    beamtalk_test_recheck_fixtures:teardown(fixture_opts()).

fixture_opts() ->
    #{
        workspace_id => <<"recheck_test_ws">>
    }.

%%====================================================================
%% Pure helpers — group_by_owner/1, apply_cap/2, cap_note/1
%%====================================================================

group_by_owner_dedupes_and_sorts_test() ->
    Sites = [
        #{owner => 'Zeta', method => m1, line => 1},
        #{owner => 'Alpha', method => m2, line => 2},
        #{owner => 'Zeta', method => m3, line => 3}
    ],
    Grouped = beamtalk_recheck:group_by_owner(Sites),
    ?assertEqual(['Alpha', 'Zeta'], [Owner || {Owner, _} <- Grouped]),
    {'Zeta', ZetaSites} = lists:keyfind('Zeta', 1, Grouped),
    ?assertEqual(2, length(ZetaSites)).

group_by_owner_empty_test() ->
    ?assertEqual([], beamtalk_recheck:group_by_owner([])).

apply_cap_under_limit_test() ->
    ?assertEqual({[a, b], 0}, beamtalk_recheck:apply_cap([a, b], 5)).

apply_cap_at_limit_test() ->
    ?assertEqual({[a, b], 0}, beamtalk_recheck:apply_cap([a, b], 2)).

apply_cap_over_limit_test() ->
    ?assertEqual({[a, b], 3}, beamtalk_recheck:apply_cap([a, b, c, d, e], 2)).

cap_note_zero_is_undefined_test() ->
    ?assertEqual(undefined, beamtalk_recheck:cap_note(0)).

cap_note_nonzero_test() ->
    ?assertEqual(<<"3 more not checked">>, beamtalk_recheck:cap_note(3)).

%%====================================================================
%% Pure helper — not_verified_owners/2
%%
%% `not_checked_owners/2` (cap-dropped candidates) already has coverage via
%% `trigger/4`'s integration tests. `not_verified_owners/2` merges on top of
%% it: cap-dropped owners unioned with any `Kept`
%% candidate whose outcome status was not `ok` — `skipped` (no live source)
%% or `failed` (compile/compiler-port error). Both statuses collapse to the
%% same "never actually re-verified" bucket, so one pure test covers both
%% without needing an integration fixture that can force a genuine
%% compiler-port failure (not reachable via source content alone — see
%% `beamtalk-compiler-port/src/main.rs`'s `handle_diagnostics/1`, which
%% always returns a `status => ok` response with parse errors folded into
%% the diagnostics list, never a port-level `{error, _}`).
%%====================================================================

not_verified_owners_is_cap_dropped_when_all_outcomes_ok_test() ->
    Outcomes = [{'Alpha', {ok, []}}, {'Beta', {ok, []}}],
    ?assertEqual(
        [<<"Zeta">>],
        beamtalk_recheck:not_verified_owners([<<"Zeta">>], Outcomes)
    ).

not_verified_owners_includes_skipped_and_failed_outcomes_test() ->
    Outcomes = [
        {'Alpha', {ok, []}},
        {'Beta', {skipped, []}},
        {'Gamma', {failed, []}}
    ],
    ?assertEqual(
        [<<"Beta">>, <<"Gamma">>, <<"Zeta">>],
        beamtalk_recheck:not_verified_owners([<<"Zeta">>], Outcomes)
    ).

not_verified_owners_empty_when_nothing_dropped_or_unverified_test() ->
    Outcomes = [{'Alpha', {ok, []}}],
    ?assertEqual([], beamtalk_recheck:not_verified_owners([], Outcomes)).

%%====================================================================
%% Pure helper — relevant_diagnostic/4 (attribution filter)
%%====================================================================

relevant_diagnostic_removal_matches_quoted_selector_test() ->
    Diag = #{
        category => <<"Dnu">>,
        message => <<"'ReCheckCounter' does not understand 'reset'">>,
        subject => #{kind => unknown_selector, selector => <<"reset">>},
        severity => <<"hint">>,
        start => 0,
        'end' => 1
    },
    ?assert(beamtalk_recheck:relevant_diagnostic(Diag, <<"ReCheckCounter">>, <<"reset">>, removal)).

relevant_diagnostic_removal_ignores_other_selector_test() ->
    Diag = #{
        category => <<"Dnu">>,
        message => <<"'ReCheckCounter' does not understand 'unrelatedSelector'">>,
        subject => #{kind => unknown_selector, selector => <<"unrelatedSelector">>},
        severity => <<"hint">>,
        start => 0,
        'end' => 1
    },
    ?assertNot(
        beamtalk_recheck:relevant_diagnostic(Diag, <<"ReCheckCounter">>, <<"reset">>, removal)
    ).

relevant_diagnostic_signature_change_keeps_type_category_test() ->
    Diag = #{
        category => <<"Type">>,
        message => <<"no member of 'String' understands '+'">>,
        severity => <<"warning">>,
        start => 0,
        'end' => 1
    },
    ?assert(
        beamtalk_recheck:relevant_diagnostic(
            Diag, <<"ReCheckCounter">>, <<"size">>, signature_change
        )
    ).

%% A signature_change also surfaces as a Dnu-category diagnostic in practice
%% — e.g. `getCount -> String` breaks a caller's `+`, and the checker reports
%% that as "`String` does not understand `'+'`" (Dnu), not a `Type` mismatch.
%% Unlike `removal`, this deliberately does NOT require the message to name
%% the changed selector (`size`) — see the moduledoc's documented precision
%% limit.
relevant_diagnostic_signature_change_keeps_dnu_category_test() ->
    Diag = #{
        category => <<"Dnu">>,
        message => <<"String does not understand '+'">>,
        subject => #{kind => unknown_selector, selector => <<"+">>},
        severity => <<"hint">>,
        start => 0,
        'end' => 1
    },
    ?assert(
        beamtalk_recheck:relevant_diagnostic(
            Diag, <<"ReCheckCounter">>, <<"size">>, signature_change
        )
    ).

relevant_diagnostic_signature_change_ignores_unused_category_test() ->
    Diag = #{
        category => <<"Unused">>,
        message => <<"variable 'x' is never used">>,
        severity => <<"lint">>,
        start => 0,
        'end' => 1
    },
    ?assertNot(
        beamtalk_recheck:relevant_diagnostic(
            Diag, <<"ReCheckCounter">>, <<"size">>, signature_change
        )
    ).

relevant_diagnostic_never_keeps_error_severity_test() ->
    Diag = #{
        category => <<"Dnu">>,
        message => <<"'ReCheckCounter' does not understand 'reset'">>,
        subject => #{kind => unknown_selector, selector => <<"reset">>},
        severity => <<"error">>,
        start => 0,
        'end' => 1
    },
    ?assertNot(
        beamtalk_recheck:relevant_diagnostic(Diag, <<"ReCheckCounter">>, <<"reset">>, removal)
    ).

relevant_diagnostic_ignores_undefined_category_test() ->
    Diag = #{
        category => undefined,
        message => <<"some parse-level note">>,
        severity => <<"warning">>,
        start => 0,
        'end' => 1
    },
    ?assertNot(
        beamtalk_recheck:relevant_diagnostic(
            Diag, <<"ReCheckCounter">>, <<"size">>, signature_change
        )
    ).

%%====================================================================
%% Pure helper — override_method_signature/4 (ADR 0105 Phase 3)
%%====================================================================

override_method_signature_splices_pending_type_test() ->
    AmbientMeta = #{
        superclass => 'Object',
        method_info => #{
            size => #{arity => 0, param_types => [], return_type => 'Integer'}
        }
    },
    NewMeta = beamtalk_recheck:override_method_signature(
        AmbientMeta, instance, size, #{return_type => <<"String">>, param_types => []}
    ),
    #{method_info := #{size := Entry}} = NewMeta,
    ?assertEqual(<<"String">>, maps:get(return_type, Entry)),
    %% arity is preserved from the existing entry, not clobbered.
    ?assertEqual(0, maps:get(arity, Entry)),
    %% Every other field of the ambient meta is untouched.
    ?assertEqual('Object', maps:get(superclass, NewMeta)).

override_method_signature_dynamic_becomes_none_test() ->
    AmbientMeta = #{
        method_info => #{foo => #{arity => 0, param_types => [], return_type => 'Integer'}}
    },
    NewMeta = beamtalk_recheck:override_method_signature(
        AmbientMeta, instance, foo, #{return_type => <<"Dynamic">>, param_types => [<<"Dynamic">>]}
    ),
    #{method_info := #{foo := Entry}} = NewMeta,
    ?assertEqual(none, maps:get(return_type, Entry)),
    ?assertEqual([none], maps:get(param_types, Entry)).

override_method_signature_keeps_a_type_with_no_atom_as_text_test() ->
    %% A type with no existing atom (never loaded this session) must not mint
    %% one, and must not be dropped to `none` (Dynamic) either.
    AmbientMeta = #{
        method_info => #{foo => #{arity => 0, param_types => [], return_type => 'Integer'}}
    },
    NewMeta = beamtalk_recheck:override_method_signature(
        AmbientMeta,
        instance,
        foo,
        #{return_type => <<"ThisAtomSurelyDoesNotExistYet12345">>, param_types => [<<"Self(R)">>]}
    ),
    #{method_info := #{foo := Entry}} = NewMeta,
    ?assertEqual(<<"ThisAtomSurelyDoesNotExistYet12345">>, maps:get(return_type, Entry)),
    ?assertEqual([<<"Self(R)">>], maps:get(param_types, Entry)),
    ?assertEqual(error, beamtalk_text:to_existing_atom(maps:get(return_type, Entry))).

override_method_signature_class_side_uses_class_method_info_test() ->
    AmbientMeta = #{
        class_method_info => #{new => #{arity => 0, param_types => [], return_type => 'Counter'}}
    },
    NewMeta = beamtalk_recheck:override_method_signature(
        AmbientMeta, class, new, #{return_type => <<"String">>, param_types => []}
    ),
    #{class_method_info := #{new := Entry}} = NewMeta,
    ?assertEqual(<<"String">>, maps:get(return_type, Entry)),
    %% instance-side method_info is untouched (absent, in this fixture).
    ?assertEqual(error, maps:find(method_info, NewMeta)).

override_method_signature_brand_new_selector_gets_bare_entry_test() ->
    %% A selector with no existing ambient entry (never installed) gets a
    %% bare entry with just the overridden type fields — no arity. Harmless:
    %% a brand-new method has no dependents for xref to find anyway.
    AmbientMeta = #{method_info => #{}},
    NewMeta = beamtalk_recheck:override_method_signature(
        AmbientMeta, instance, brandNew, #{return_type => <<"Integer">>, param_types => []}
    ),
    #{method_info := #{brandNew := Entry}} = NewMeta,
    ?assertEqual(<<"Integer">>, maps:get(return_type, Entry)),
    ?assertEqual(error, maps:find(arity, Entry)).

%%====================================================================
%% Pure helper — relevant_image_diagnostic/1 (ADR 0105 Phase 3)
%%====================================================================

relevant_image_diagnostic_keeps_dnu_test() ->
    ?assert(
        beamtalk_recheck:relevant_image_diagnostic(#{
            category => <<"Dnu">>, severity => <<"hint">>
        })
    ).

relevant_image_diagnostic_keeps_type_test() ->
    ?assert(
        beamtalk_recheck:relevant_image_diagnostic(#{
            category => <<"Type">>, severity => <<"warning">>
        })
    ).

relevant_image_diagnostic_drops_error_severity_test() ->
    ?assertNot(
        beamtalk_recheck:relevant_image_diagnostic(#{
            category => <<"Dnu">>, severity => <<"error">>
        })
    ).

relevant_image_diagnostic_drops_unrelated_category_test() ->
    ?assertNot(
        beamtalk_recheck:relevant_image_diagnostic(#{
            category => <<"Unused">>, severity => <<"lint">>
        })
    ).

%% BT-4377: shared Rust/Erlang conformance corpus for the REPL load verdict.
%% `crates/beamtalk-core/src/compilation/diagnostics_policy.rs`'s
%% `live_recheck_verdict_matches_shared_corpus` asserts the same rows against
%% `live_recheck_verdict`, the rule `beamtalk lint --warnings-as-errors` and
%% MCP `lint` share. A row is a
%% recheck finding here exactly when its verdict is `finding`; `compile_error`
%% rows fail the compile before the recheck runs, so this filter drops them.
%% A `null` category is sent without the key, as the compiler port does.
relevant_image_diagnostic_matches_shared_corpus_test() ->
    Rows = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_workspace",
        "test",
        "fixtures",
        "live_recheck_verdict_conformance.json"
    ]),
    ?assert(length(Rows) > 0),
    lists:foreach(
        fun(
            #{<<"severity">> := Severity, <<"category">> := Category, <<"verdict">> := Verdict} =
                Row
        ) ->
            Diagnostic =
                case Category of
                    null -> #{severity => Severity};
                    _ -> #{severity => Severity, category => Category}
                end,
            ?assertEqual(
                Verdict =:= <<"finding">>,
                beamtalk_recheck:relevant_image_diagnostic(Diagnostic),
                Row
            )
        end,
        Rows
    ).

%%====================================================================
%% Pure helper — relevant_diagnostic_leaf_change/2 (ADR 0107 Phase A)
%%====================================================================

%% The typed subject of an exhaustiveness diagnostic over `Classes`
%% (`DiagnosticSubject::MatchScrutinee`, BT-6062).
scrutinee_subject(Classes) ->
    #{kind => match_scrutinee, classes => Classes}.

%% A `Type`-category diagnostic about a match whose scrutinee names the class
%% is kept — regardless of severity (the one deliberate exception to every
%% other relevance filter in this module dropping `error` outright; see
%% `trigger_leaf_change/2`'s doc for why).
relevant_diagnostic_leaf_change_keeps_error_severity_test() ->
    ?assert(
        beamtalk_recheck:relevant_diagnostic_leaf_change(
            #{
                category => <<"Type">>,
                severity => <<"error">>,
                message => <<"`Shape` has subclasses; type patterns are not yet supported">>,
                subject => scrutinee_subject([<<"Shape">>])
            },
            <<"Shape">>
        )
    ).

relevant_diagnostic_leaf_change_keeps_warning_severity_test() ->
    ?assert(
        beamtalk_recheck:relevant_diagnostic_leaf_change(
            #{
                category => <<"Type">>,
                severity => <<"warning">>,
                message => <<"non-exhaustive match: `Shape` residual">>,
                subject => scrutinee_subject([<<"Shape">>])
            },
            <<"Shape">>
        )
    ).

relevant_diagnostic_leaf_change_drops_unrelated_category_test() ->
    ?assertNot(
        beamtalk_recheck:relevant_diagnostic_leaf_change(
            #{
                category => <<"Dnu">>,
                severity => <<"hint">>,
                message => <<"`Shape` does not understand `foo`">>,
                subject => scrutinee_subject([<<"Shape">>])
            },
            <<"Shape">>
        )
    ).

%% A `Type`-category diagnostic that does NOT name the changed class at
%% all is unrelated noise (e.g. a pre-existing, unrelated type mismatch
%% elsewhere in the same file) — dropped even though the category matches.
relevant_diagnostic_leaf_change_drops_unrelated_class_name_test() ->
    ?assertNot(
        beamtalk_recheck:relevant_diagnostic_leaf_change(
            #{
                category => <<"Type">>,
                severity => <<"error">>,
                message => <<"`OtherClass` has subclasses">>,
                subject => scrutinee_subject([<<"OtherClass">>])
            },
            <<"Shape">>
        )
    ).

%% Regression pin (adversarial review finding): a bare substring match would
%% wrongly attribute a `ShapeGroup` diagnostic to a `Shape` leaf change. The
%% subject lists whole class names, so a longer name never matches.
relevant_diagnostic_leaf_change_does_not_match_longer_identifier_suffix_test() ->
    ?assertNot(
        beamtalk_recheck:relevant_diagnostic_leaf_change(
            #{
                category => <<"Type">>,
                severity => <<"error">>,
                message => <<"`ShapeGroup` has subclasses">>,
                subject => scrutinee_subject([<<"ShapeGroup">>])
            },
            <<"Shape">>
        )
    ).

relevant_diagnostic_leaf_change_does_not_match_longer_identifier_prefix_test() ->
    ?assertNot(
        beamtalk_recheck:relevant_diagnostic_leaf_change(
            #{
                category => <<"Type">>,
                severity => <<"error">>,
                message => <<"`MyShape` has subclasses">>,
                subject => scrutinee_subject([<<"MyShape">>])
            },
            <<"Shape">>
        )
    ).

%% A compound union scrutinee (`matchExhaustive:`'s "cannot verify" message
%% names the whole scrutinee type, e.g. `Shape | Nil`, not the bare class
%% name alone) must still match — the subject lists every member class.
relevant_diagnostic_leaf_change_matches_inside_union_scrutinee_test() ->
    ?assert(
        beamtalk_recheck:relevant_diagnostic_leaf_change(
            #{
                category => <<"Type">>,
                severity => <<"error">>,
                message => <<"scrutinee type `Shape | Nil` is not a closed union">>,
                subject => scrutinee_subject([<<"Nil">>, <<"Shape">>])
            },
            <<"Shape">>
        )
    ).

%%====================================================================
%% BT-6062: attribution reads the typed subject, never the message text
%%====================================================================

%% Rewording a diagnostic's message — here to text that quotes none of the
%% selector/class/key the old text match looked for — leaves every
%% attribution verdict unchanged, because recheck reads the subject.
reworded_message_does_not_change_removal_verdict_test() ->
    Diag = fun(Message) ->
        #{
            category => <<"Dnu">>,
            message => Message,
            subject => #{kind => unknown_selector, selector => <<"reset">>},
            severity => <<"hint">>,
            start => 0,
            'end' => 1
        }
    end,
    Verdict = fun(Message) ->
        beamtalk_recheck:relevant_diagnostic(
            Diag(Message), <<"ReCheckCounter">>, <<"reset">>, removal
        )
    end,
    ?assert(Verdict(<<"'ReCheckCounter' does not understand 'reset'">>)),
    ?assertEqual(
        Verdict(<<"'ReCheckCounter' does not understand 'reset'">>),
        Verdict(<<"message reworded: nothing quoted here">>)
    ).

reworded_message_does_not_change_shape_verdict_test() ->
    StateKey = #{kind => state_key, class => <<"ReCheckCounter">>, key => <<"name">>},
    Removed = #{kind => unknown_selector, selector => <<"name">>},
    Verdict = fun(Category, Subject, Message) ->
        beamtalk_recheck:relevant_diagnostic_shape(
            #{
                category => Category,
                message => Message,
                subject => Subject,
                severity => <<"warning">>,
                start => 0,
                'end' => 1
            },
            <<"ReCheckCounter">>,
            [{removed, <<"name">>}]
        )
    end,
    Expected = {true, {removed, <<"name">>}, []},
    ?assertEqual(
        Expected, Verdict(<<"Type">>, StateKey, <<"unknown state key `name` for `ReCheckCounter`">>)
    ),
    ?assertEqual(Expected, Verdict(<<"Type">>, StateKey, <<"reworded without the old markers">>)),
    ?assertEqual(Expected, Verdict(<<"Dnu">>, Removed, <<"reworded without the old markers">>)).

reworded_message_does_not_change_leaf_change_verdict_test() ->
    Verdict = fun(Message) ->
        beamtalk_recheck:relevant_diagnostic_leaf_change(
            #{
                category => <<"Type">>,
                severity => <<"error">>,
                message => Message,
                subject => scrutinee_subject([<<"Shape">>])
            },
            <<"Shape">>
        )
    end,
    ?assert(Verdict(<<"`Shape` has subclasses">>)),
    ?assertEqual(Verdict(<<"`Shape` has subclasses">>), Verdict(<<"reworded, class not named">>)).

%% A message that still quotes the old markers but whose subject names
%% something else is not attributed: the subject decides, not the text.
message_text_alone_is_not_attributed_test() ->
    Dnu = #{
        category => <<"Dnu">>,
        message => <<"'ReCheckCounter' does not understand 'reset'">>,
        severity => <<"hint">>,
        start => 0,
        'end' => 1
    },
    ?assertNot(
        beamtalk_recheck:relevant_diagnostic(Dnu, <<"ReCheckCounter">>, <<"reset">>, removal)
    ),
    ?assertNot(
        beamtalk_recheck:relevant_diagnostic(
            Dnu#{subject => #{kind => unknown_selector, selector => <<"other">>}},
            <<"ReCheckCounter">>,
            <<"reset">>,
            removal
        )
    ),
    StateKeyDiag = #{
        category => <<"Type">>,
        message => <<"unknown state key `name` for `ReCheckCounter`">>,
        severity => <<"warning">>,
        start => 0,
        'end' => 1
    },
    ?assertEqual(
        false,
        beamtalk_recheck:relevant_diagnostic_shape(
            StateKeyDiag, <<"ReCheckCounter">>, [{removed, <<"name">>}]
        )
    ),
    ?assertEqual(
        false,
        beamtalk_recheck:relevant_diagnostic_shape(
            StateKeyDiag#{
                subject => #{
                    kind => state_key, class => <<"ReCheckCounterExtra">>, key => <<"name">>
                }
            },
            <<"ReCheckCounter">>,
            [{removed, <<"name">>}]
        )
    ).

%%====================================================================
%% Integration fixture: real compiler port + xref + workspace_meta
%%====================================================================

%% xref payload: `ReCheckDashboard>>cleanup:` sends the removed selector
%% `reset` to a `ReCheckCounter`-typed parameter.
dashboard_reset_xref() ->
    [
        #{
            class_side => false,
            selector => 'cleanup:',
            line => 2,
            sends => [#{selector => reset, line => 2, recv_kind => other}],
            references => [#{class => 'ReCheckCounter', line => 2}],
            source_status => indexed,
            provenance => class_body
        }
    ].

dashboard_reset_source() ->
    <<
        "Object subclass: ReCheckDashboard\n"
        "  cleanup: c :: ReCheckCounter => c reset\n"
    >>.

%% `class_hierarchy` entry for `ReCheckCounter`, the channel that carries the
%% changed class's *current* signature to the checker (ADR 0105 §Mechanism
%% step 1 — populated in production by beamtalk_compiler_server's
%% register_class cache, ADR 0050 Phase 4).
counter_hierarchy(MethodInfo) ->
    #{superclass => 'Object', method_info => MethodInfo}.

signature_change_finding_and_receiver_filter_test_() ->
    {timeout, 30,
        {foreach, fun recheck_setup/0, fun recheck_teardown/1, [
            ?_test(begin
                %% ReCheckCounter>>size now returns String (was Integer) —
                %% the ambient class cache already reflects the just-installed
                %% new generation, exactly as it would post-reload in production.
                beamtalk_compiler_server:register_class(
                    'ReCheckCounter',
                    counter_hierarchy(#{
                        size => #{arity => 0, param_types => [], return_type => 'String'}
                    })
                ),
                ok = beamtalk_xref:register_class(
                    'ReCheckDashboard', beamtalk_test_recheck_fixtures:dashboard_xref(?PREFIX)
                ),
                ok = beamtalk_xref:register_class(
                    'ReCheckListView', beamtalk_test_recheck_fixtures:listview_xref([])
                ),
                ok = beamtalk_workspace_meta:set_class_source(
                    <<"ReCheckDashboard">>,
                    beamtalk_test_recheck_fixtures:dashboard_source(?PREFIX)
                ),
                ok = beamtalk_workspace_meta:set_class_source(
                    <<"ReCheckListView">>,
                    beamtalk_test_recheck_fixtures:listview_list_source(?PREFIX)
                ),

                Result = beamtalk_recheck:trigger(
                    <<"ReCheckCounter">>, <<"size">>, instance, signature_change
                ),
                #{findings := Findings, checked := Checked, not_checked := NotChecked} = Result,

                %% Both candidates were re-checked (xref is selector-keyed and
                %% cannot tell them apart on its own) ...
                ?assertEqual(2, Checked),
                ?assertEqual(0, NotChecked),

                %% ... but only the real dependent produced a finding — the
                %% unrelated ListView site re-checks clean because `xs` is
                %% statically `List`, not `ReCheckCounter`.
                ?assertEqual(1, length(Findings)),
                [Finding] = Findings,
                ?assertEqual(<<"ReCheckDashboard">>, maps:get(owner, Finding)),
                ?assertEqual(signature_change, maps:get(classification, Finding)),
                %% The checker reports "String does not understand '+'"
                %% as a Dnu-category diagnostic (an unresolved selector on
                %% the new return type), not a Type mismatch — see
                %% beamtalk_recheck's moduledoc.
                ?assertEqual(<<"Dnu">>, maps:get(category, Finding)),
                ?assert(lists:member(maps:get(severity, Finding), [<<"warning">>, <<"hint">>]))
            end)
        ]}}.

removed_selector_hint_test_() ->
    {timeout, 30,
        {foreach, fun recheck_setup/0, fun recheck_teardown/1, [
            ?_test(begin
                %% ReCheckCounter no longer has `reset` at all — the ambient
                %% class cache reflects the post-removal generation.
                beamtalk_compiler_server:register_class(
                    'ReCheckCounter', counter_hierarchy(#{})
                ),
                ok = beamtalk_xref:register_class('ReCheckDashboard', dashboard_reset_xref()),
                ok = beamtalk_workspace_meta:set_class_source(
                    <<"ReCheckDashboard">>, dashboard_reset_source()
                ),

                Result = beamtalk_recheck:trigger(
                    <<"ReCheckCounter">>, <<"reset">>, instance, removal
                ),
                #{findings := Findings, checked := Checked} = Result,

                ?assertEqual(1, Checked),
                ?assertEqual(1, length(Findings)),
                [Finding] = Findings,
                ?assertEqual(<<"ReCheckDashboard">>, maps:get(owner, Finding)),
                ?assertEqual(removal, maps:get(classification, Finding)),
                ?assertEqual(<<"Dnu">>, maps:get(category, Finding)),
                %% ADR 0100 Rule 1: an unresolved selector on a single
                %% closed-complete receiver is a Hint, never escalated.
                ?assertEqual(<<"hint">>, maps:get(severity, Finding)),
                ?assertEqual(
                    <<"removed by the reload of ReCheckCounter">>, maps:get(note, Finding)
                )
            end)
        ]}}.

caller_cap_note_test_() ->
    {timeout, 30,
        {foreach, fun recheck_setup/0, fun recheck_teardown/1, [
            ?_test(begin
                PrevCap = application:get_env(beamtalk_workspace, recheck_caller_cap, 20),
                application:set_env(beamtalk_workspace, recheck_caller_cap, 1),
                try
                    beamtalk_compiler_server:register_class(
                        'ReCheckCounter',
                        counter_hierarchy(#{
                            size => #{arity => 0, param_types => [], return_type => 'String'}
                        })
                    ),
                    ok = beamtalk_xref:register_class(
                        'ReCheckDashboard',
                        beamtalk_test_recheck_fixtures:dashboard_xref(?PREFIX)
                    ),
                    ok = beamtalk_xref:register_class(
                        'ReCheckListView', beamtalk_test_recheck_fixtures:listview_xref([])
                    ),
                    ok = beamtalk_workspace_meta:set_class_source(
                        <<"ReCheckDashboard">>,
                        beamtalk_test_recheck_fixtures:dashboard_source(?PREFIX)
                    ),
                    ok = beamtalk_workspace_meta:set_class_source(
                        <<"ReCheckListView">>,
                        beamtalk_test_recheck_fixtures:listview_list_source(?PREFIX)
                    ),

                    Result = beamtalk_recheck:trigger(
                        <<"ReCheckCounter">>, <<"size">>, instance, signature_change
                    ),
                    #{
                        checked := Checked,
                        total_candidates := Total,
                        not_checked := NotChecked,
                        cap_note := CapNote
                    } = Result,

                    ?assertEqual(1, Checked),
                    ?assertEqual(2, Total),
                    ?assertEqual(1, NotChecked),
                    ?assertEqual(<<"1 more not checked">>, CapNote)
                after
                    application:set_env(beamtalk_workspace, recheck_caller_cap, PrevCap)
                end
            end)
        ]}}.

%% xref payload: `ReCheckDashboard` sends `size` from TWO different methods —
%% multiple sites in one caller class must collapse into one re-check
%% candidate, not two (Mechanism step 3: "batched", one port round-trip per
%% distinct caller class, not per call site).
dashboard_two_sites_xref() ->
    [
        #{
            class_side => false,
            selector => 'refresh:',
            line => 2,
            sends => [#{selector => size, line => 2, recv_kind => other}],
            references => [#{class => 'ReCheckCounter', line => 2}],
            source_status => indexed,
            provenance => class_body
        },
        #{
            class_side => false,
            selector => 'refreshTwice:',
            line => 3,
            sends => [#{selector => size, line => 3, recv_kind => other}],
            references => [#{class => 'ReCheckCounter', line => 3}],
            source_status => indexed,
            provenance => class_body
        }
    ].

dashboard_two_sites_source() ->
    <<
        "Object subclass: ReCheckDashboard\n"
        "  refresh: c :: ReCheckCounter -> Integer => (c size) + 1\n"
        "  refreshTwice: c :: ReCheckCounter -> Integer => (c size) + (c size)\n"
    >>.

multi_site_same_owner_collapses_to_one_check_test_() ->
    {timeout, 30,
        {foreach, fun recheck_setup/0, fun recheck_teardown/1, [
            ?_test(begin
                beamtalk_compiler_server:register_class(
                    'ReCheckCounter',
                    counter_hierarchy(#{
                        size => #{arity => 0, param_types => [], return_type => 'String'}
                    })
                ),
                ok = beamtalk_xref:register_class(
                    'ReCheckDashboard', dashboard_two_sites_xref()
                ),
                ok = beamtalk_workspace_meta:set_class_source(
                    <<"ReCheckDashboard">>, dashboard_two_sites_source()
                ),

                Result = beamtalk_recheck:trigger(
                    <<"ReCheckCounter">>, <<"size">>, instance, signature_change
                ),
                #{
                    findings := Findings,
                    checked := Checked,
                    total_candidates := Total
                } = Result,

                %% ONE candidate (ReCheckDashboard), not two, even though
                %% it has two distinct call sites of the changed selector.
                ?assertEqual(1, Total),
                ?assertEqual(1, Checked),
                %% Both stale sends surface as separate diagnostics from
                %% the single re-check, and both are attributed to the
                %% one owner with all of its known trigger sites listed.
                ?assert(length(Findings) >= 1),
                [FirstFinding | _] = Findings,
                ?assertEqual(<<"ReCheckDashboard">>, maps:get(owner, FirstFinding)),
                SiteMethods = [
                    maps:get(method, S)
                 || F <- Findings, S <- maps:get(sites, F)
                ],
                ?assertEqual(
                    [<<"refresh:">>, <<"refreshTwice:">>],
                    lists:usort(SiteMethods)
                ),
                ?assertEqual(
                    [false],
                    lists:usort([
                        maps:get(class_side, S)
                     || F <- Findings, S <- maps:get(sites, F)
                    ])
                )
            end)
        ]}}.

no_live_source_is_skipped_not_checked_test_() ->
    {timeout, 30,
        {foreach, fun recheck_setup/0, fun recheck_teardown/1, [
            ?_test(begin
                beamtalk_compiler_server:register_class(
                    'ReCheckCounter',
                    counter_hierarchy(#{
                        size => #{arity => 0, param_types => [], return_type => 'String'}
                    })
                ),
                %% xref knows about a sender, but no `set_class_source/2`
                %% was ever recorded for it (e.g. a stdlib/dependency
                %% class, never installed through beamtalk_repl_loader).
                ok = beamtalk_xref:register_class(
                    'ReCheckDashboard', beamtalk_test_recheck_fixtures:dashboard_xref(?PREFIX)
                ),

                Result = beamtalk_recheck:trigger(
                    <<"ReCheckCounter">>, <<"size">>, instance, signature_change
                ),
                #{
                    findings := Findings,
                    checked := Checked,
                    total_candidates := Total,
                    not_checked := NotChecked,
                    checked_owners := CheckedOwners,
                    not_checked_owners := NotCheckedOwners,
                    not_verified_owners := NotVerifiedOwners
                } = Result,

                %% The candidate was a total candidate and NOT cap-dropped
                %% (not_checked counts only cap overflow) — it was simply
                %% never successfully checked, so `checked` must not count
                %% it either.
                ?assertEqual(1, Total),
                ?assertEqual(0, Checked),
                ?assertEqual(0, NotChecked),
                ?assertEqual([], Findings),

                %% A `skipped` outcome (no live source) is not
                %% cap-dropped, so `not_checked_owners` stays empty — but
                %% it must still show up in `not_verified_owners`, or
                %% `beamtalk_repl_loader` would neither replace nor mark
                %% stale any pre-existing finding for it.
                ?assertEqual([], CheckedOwners),
                ?assertEqual([], NotCheckedOwners),
                ?assertEqual([<<"ReCheckDashboard">>], NotVerifiedOwners)
            end)
        ]}}.

%% `trigger/4`'s headline safety guarantee (see its moduledoc: "Never
%% raises") — a selector atom that was never compiled into any live class
%% (so `binary_to_existing_atom/2` inside `do_trigger/3` raises `badarg`)
%% must degrade to an empty result, not crash the caller (the install path
%% in beamtalk_repl_loader that calls this must never fail the reload
%% because the advisory re-check blew up).
trigger_never_raises_on_unknown_selector_test_() ->
    {timeout, 30,
        {foreach, fun recheck_setup/0, fun recheck_teardown/1, [
            ?_test(begin
                NeverCompiledSelector = <<"reCheckNeverCompiledSelectorXyz">>,
                Result = beamtalk_recheck:trigger(
                    <<"ReCheckCounter">>, NeverCompiledSelector, instance, signature_change
                ),
                ?assertEqual(
                    #{
                        findings => [],
                        checked => 0,
                        total_candidates => 0,
                        not_checked => 0,
                        cap_note => undefined,
                        checked_owners => [],
                        not_checked_owners => [],
                        not_verified_owners => []
                    },
                    Result
                )
            end)
        ]}}.

%%====================================================================
%% Receiver-type-aware dependent lookup (ADR 0115 Phase 4)
%%====================================================================

%% Pure helpers — changed_class_tag/2, selector_side/1.

changed_class_tag_instance_side_is_bare_class_test() ->
    ?assertEqual(
        'ReCheckCounter', beamtalk_recheck:changed_class_tag('ReCheckCounter', instance)
    ).

changed_class_tag_class_side_uses_class_object_tag_test() ->
    ?assertEqual(
        'ReCheckCounter class', beamtalk_recheck:changed_class_tag('ReCheckCounter', class)
    ).

selector_side_spawn_with_is_class_side_test() ->
    ?assertEqual(class, beamtalk_recheck:selector_side('spawnWith:')).

selector_side_new_is_class_side_test() ->
    ?assertEqual(class, beamtalk_recheck:selector_side('new:')).

selector_side_accessor_is_instance_side_test() ->
    ?assertEqual(instance, beamtalk_recheck:selector_side(count)),
    ?assertEqual(instance, beamtalk_recheck:selector_side('withCount:')).

%% xref payload for the fan-out fixture below: one send of `Selector`, typed
%% (`recv_type`) at `RecvType` — mirrors the shape the compile-time write path
%% populates for real code (unlike `dashboard_xref/0`/`listview_xref/0`
%% above, which deliberately omit `recv_type` to exercise the pre-Phase-2
%% legacy-row default elsewhere in this file).
fanout_candidate_xref(Selector, RecvType) ->
    [
        #{
            class_side => false,
            selector => 'go:',
            line => 2,
            sends => [
                #{selector => Selector, line => 2, recv_kind => other, recv_type => RecvType}
            ],
            references => [#{class => RecvType, line => 2}],
            source_status => indexed,
            provenance => class_body
        }
    ].

fanout_candidate_source(NameBin, ReceiverBin, SelectorBin) ->
    <<
        "Object subclass: ",
        NameBin/binary,
        "\n  go: c :: ",
        ReceiverBin/binary,
        " -> Integer => (c ",
        SelectorBin/binary,
        ") + 1\n"
    >>.

-spec register_fanout_candidate(atom(), atom(), atom()) -> ok.
register_fanout_candidate(Name, Selector, RecvType) ->
    NameBin = atom_to_binary(Name, utf8),
    ReceiverBin = atom_to_binary(RecvType, utf8),
    SelectorBin = atom_to_binary(Selector, utf8),
    ok = beamtalk_xref:register_class(Name, fanout_candidate_xref(Selector, RecvType)),
    ok = beamtalk_workspace_meta:set_class_source(
        NameBin, fanout_candidate_source(NameBin, ReceiverBin, SelectorBin)
    ).

%% A synthetic fan-out fixture mirroring the benchmark
%% shape (real dependents interleaved with same-selector, unrelated-type
%% false positives) for one selector, all comfortably under the default
%% caller cap (20) so the cap plays no part in this result — proving the
%% unrelated-type candidates are dropped from the pool by `senders_of/2`
%% itself, *before* `apply_cap/2` ever runs, rather than merely re-checked
%% and discarded afterward the way `signature_change_finding_and_receiver_
%% filter_test_` above demonstrates for legacy (`recv_type`-less) rows.
receiver_type_filter_narrows_pool_before_cap_test_() ->
    {timeout, 30,
        {foreach, fun recheck_setup/0, fun recheck_teardown/1, [
            ?_test(begin
                ChangedClass = 'ReCheckFanoutCounter',
                UnrelatedClass = 'ReCheckFanoutUnrelated',
                Selector = fanoutSel,
                SelectorBin = <<"fanoutSel">>,
                %% A small synthetic hierarchy, written directly into
                %% `beamtalk_class_metadata` (mirrors
                %% `beamtalk_xref_tests.erl`'s
                %% `bt3218_hierarchy_setup/0` pattern) — both classes must
                %% be *known* to `beamtalk_class_metadata` for
                %% `senders_of/2`'s relatedness check to actually run the
                %% hierarchy-membership test rather than fall through to
                %% Amendment 2's "unresolvable name, default relevant"
                %% branch, which would defeat this test's whole point.
                ok = beamtalk_test_class_row:insert(
                    ChangedClass, undefined, undefined, none, undefined
                ),
                ok = beamtalk_test_class_row:insert(
                    UnrelatedClass, undefined, undefined, none, undefined
                ),
                try
                    beamtalk_compiler_server:register_class(
                        ChangedClass,
                        counter_hierarchy(#{
                            Selector => #{
                                arity => 0, param_types => [], return_type => 'String'
                            }
                        })
                    ),

                    RealNames = ['ReCheckFanoutReal1', 'ReCheckFanoutReal2'],
                    UnrelatedNames = [
                        'ReCheckFanoutFalse1',
                        'ReCheckFanoutFalse2',
                        'ReCheckFanoutFalse3'
                    ],
                    lists:foreach(
                        fun(Name) ->
                            register_fanout_candidate(Name, Selector, ChangedClass)
                        end,
                        RealNames
                    ),
                    lists:foreach(
                        fun(Name) ->
                            register_fanout_candidate(Name, Selector, UnrelatedClass)
                        end,
                        UnrelatedNames
                    ),

                    Result = beamtalk_recheck:trigger(
                        atom_to_binary(ChangedClass, utf8),
                        SelectorBin,
                        instance,
                        signature_change
                    ),
                    #{
                        checked := Checked,
                        total_candidates := Total,
                        not_checked := NotChecked,
                        checked_owners := CheckedOwners
                    } = Result,

                    %% `total_candidates` is `length(group_by_owner(Sites))`
                    %% computed straight from `senders_of/2`'s
                    %% already-filtered result, before `apply_cap/2` runs
                    %% — if the unrelated-type candidates had merely been
                    %% re-checked and discarded (the pre-Phase-4 behaviour),
                    %% `Total` would be 5 (2 real + 3 unrelated), not 2.
                    ?assertEqual(length(RealNames), Total),
                    ?assertEqual(length(RealNames), Checked),
                    ?assertEqual(0, NotChecked),
                    ?assertEqual(
                        lists:sort([atom_to_binary(N, utf8) || N <- RealNames]),
                        lists:sort(CheckedOwners)
                    )
                after
                    beamtalk_test_class_row:delete(ChangedClass),
                    beamtalk_test_class_row:delete(UnrelatedClass)
                end
            end)
        ]}}.

%%====================================================================
%% Shape-change re-check (ADR 0105 Phase 2)
%%====================================================================

%% Pure helper — shape_dependent_selectors/1.

shape_dependent_selectors_always_includes_constructors_test() ->
    Selectors = beamtalk_recheck:shape_dependent_selectors([{added, <<"count">>}]),
    ?assertEqual(['new:', 'spawnWith:'], Selectors).

%% Referencing 'count' and 'withCount:' literally interns them as atoms for
%% this test run, satisfying the `binary_to_existing_atom/2` inside
%% `field_accessor_atoms/1` — see that function's doc for why an
%% un-interned selector is skipped rather than minted fresh.
shape_dependent_selectors_removed_field_includes_accessor_test() ->
    _ = 'withCount:',
    Selectors = beamtalk_recheck:shape_dependent_selectors([{removed, <<"count">>}]),
    ?assert(lists:member('spawnWith:', Selectors)),
    ?assert(lists:member(count, Selectors)),
    ?assert(lists:member('withCount:', Selectors)).

shape_dependent_selectors_retyped_field_includes_accessor_test() ->
    _ = 'withTimeout:',
    Selectors = beamtalk_recheck:shape_dependent_selectors(
        [{retyped, <<"timeout">>, <<"Integer">>, <<"String">>}]
    ),
    ?assert(lists:member(timeout, Selectors)),
    ?assert(lists:member('withTimeout:', Selectors)).

shape_dependent_selectors_dedupes_test() ->
    _ = 'withCount:',
    Selectors = beamtalk_recheck:shape_dependent_selectors([
        {removed, <<"count">>}, {retyped, <<"count">>, <<"Integer">>, <<"String">>}
    ]),
    ?assertEqual(lists:usort(Selectors), Selectors).

%% ADR 0124 §9/B9: a kind_changed entry contributes nothing beyond the
%% unconditional constructors — an eager<->late flip alone changes no
%% accessor's declared type, so there is no getter/`with*:` setter selector
%% to add.
shape_dependent_selectors_kind_changed_field_adds_no_accessor_test() ->
    Selectors = beamtalk_recheck:shape_dependent_selectors([
        {kind_changed, <<"proc">>, <<"eager">>, <<"late">>}
    ]),
    ?assertEqual(['new:', 'spawnWith:'], Selectors).

%% Pure helper — with_star_selector/1 (mirrors the Rust naming authority).

with_star_selector_test_() ->
    [
        ?_assertEqual(<<"withCount:">>, beamtalk_recheck:with_star_selector(<<"count">>)),
        ?_assertEqual(
            <<"withFirstName:">>, beamtalk_recheck:with_star_selector(<<"firstName">>)
        ),
        ?_assertEqual(<<"with:">>, beamtalk_recheck:with_star_selector(<<>>))
    ].

%%====================================================================
%% with_star_selector/1 — shared Rust<->Erlang conformance corpus
%%====================================================================

%% Conformance: `with_star_selector/1` must capitalise a field name's
%% first character identically to the Rust naming authority
%% (`crate::synthetic_selectors::with_star_selector`,
%% `crates/beamtalk-core/src/synthetic_selectors.rs`) — including non-ASCII
%% first letters, which the Erlang side's previous ASCII-only byte-arithmetic
%% implementation got wrong. The corpus is the single source of truth both
%% implementations are pinned to; the Rust side asserts the identical cases
%% in `synthetic_selectors::tests::with_star_selector_matches_shared_corpus`.
with_star_selector_matches_shared_corpus_test() ->
    Cases = load_with_star_selector_corpus(),
    ?assert(length(Cases) > 0),
    lists:foreach(
        fun(Case) ->
            FieldName = maps:get(<<"field_name">>, Case),
            Expected = maps:get(<<"expected_selector">>, Case),
            Why = maps:get(<<"why">>, Case, <<>>),
            ?assertEqual(
                Expected,
                beamtalk_recheck:with_star_selector(FieldName),
                {corpus_mismatch, FieldName, Why}
            )
        end,
        Cases
    ).

%% Load the shared with-star-selector conformance corpus from the repo tree.
%% `beamtalk_test_corpus` walks up from the test CWD to the
%% project root (the dir holding `Cargo.toml`), then reads the fixture both
%% surfaces share.
load_with_star_selector_corpus() ->
    beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_workspace",
        "test",
        "fixtures",
        "with_star_selector_corpus.json"
    ]).

%% Pure helper — relevant_diagnostic_shape/3.

relevant_diagnostic_shape_matches_spawn_with_unknown_key_test() ->
    Diag = #{
        category => <<"Type">>,
        message => <<"unknown state key `name` for `ReCheckCounter`">>,
        subject => #{kind => state_key, class => <<"ReCheckCounter">>, key => <<"name">>},
        severity => <<"warning">>,
        start => 0,
        'end' => 1
    },
    ?assertEqual(
        {true, {removed, <<"name">>}, []},
        beamtalk_recheck:relevant_diagnostic_shape(
            Diag, <<"ReCheckCounter">>, [{removed, <<"name">>}]
        )
    ).

relevant_diagnostic_shape_ignores_unrelated_state_key_test() ->
    %% Names a real "state key" diagnostic, but for a field that is not part
    %% of this shape change — must not be misattributed.
    Diag = #{
        category => <<"Type">>,
        message => <<"unknown state key `other` for `ReCheckCounter`">>,
        subject => #{kind => state_key, class => <<"ReCheckCounter">>, key => <<"other">>},
        severity => <<"warning">>,
        start => 0,
        'end' => 1
    },
    ?assertEqual(
        false,
        beamtalk_recheck:relevant_diagnostic_shape(
            Diag, <<"ReCheckCounter">>, [{removed, <<"name">>}]
        )
    ).

relevant_diagnostic_shape_matches_removed_accessor_dnu_test() ->
    Diag = #{
        category => <<"Dnu">>,
        message => <<"'ReCheckCounter' does not understand 'name'">>,
        subject => #{kind => unknown_selector, selector => <<"name">>},
        severity => <<"hint">>,
        start => 0,
        'end' => 1
    },
    ?assertEqual(
        {true, {removed, <<"name">>}, []},
        beamtalk_recheck:relevant_diagnostic_shape(
            Diag, <<"ReCheckCounter">>, [{removed, <<"name">>}]
        )
    ).

%% A retyped slot's accessor propagates its new return type downstream as an
%% ordinary Dnu the checker cannot pin to a quoted selector (see
%% relevant_diagnostic_shape/3's doc) — falls back to the first retyped
%% change when no removed-accessor selector matched.
relevant_diagnostic_shape_retyped_fallback_matches_unrelated_dnu_test() ->
    Diag = #{
        category => <<"Dnu">>,
        message => <<"String does not understand '+'">>,
        subject => #{kind => unknown_selector, selector => <<"+">>},
        severity => <<"hint">>,
        start => 0,
        'end' => 1
    },
    ?assertEqual(
        {true, {retyped, <<"count">>, <<"Integer">>, <<"String">>}, []},
        beamtalk_recheck:relevant_diagnostic_shape(
            Diag, <<"ReCheckCounter">>, [{retyped, <<"count">>, <<"Integer">>, <<"String">>}]
        )
    ).

%% Two retyped slots in the same reload — the Dnu carries no field-name
%% signal (see relevant_diagnostic_shape/3's doc), so retyped_fallback/1
%% cannot tell which slot actually caused it. Rather than silently blaming
%% the first by list order, the other candidate(s) come back as the
%% triple's third element so the caller can render the attribution as
%% ambiguous. See
%% field_change_note_retyped_with_ambiguous_candidates_renders_all_names_test/0
%% for how the finding's `note` surfaces this.
relevant_diagnostic_shape_retyped_fallback_notes_ambiguity_when_multiple_test() ->
    Diag = #{
        category => <<"Dnu">>,
        message => <<"String does not understand '+'">>,
        subject => #{kind => unknown_selector, selector => <<"+">>},
        severity => <<"hint">>,
        start => 0,
        'end' => 1
    },
    ?assertEqual(
        {true, {retyped, <<"count">>, <<"Integer">>, <<"String">>}, [
            {retyped, <<"label">>, <<"String">>, <<"Symbol">>}
        ]},
        beamtalk_recheck:relevant_diagnostic_shape(
            Diag, <<"ReCheckCounter">>, [
                {retyped, <<"count">>, <<"Integer">>, <<"String">>},
                {retyped, <<"label">>, <<"String">>, <<"Symbol">>}
            ]
        )
    ),
    %% Order in FieldChanges still decides which slot is `selector`'s
    %% primary attribution, but the other slot is now surfaced too instead
    %% of silently dropped.
    ?assertEqual(
        {true, {retyped, <<"label">>, <<"String">>, <<"Symbol">>}, [
            {retyped, <<"count">>, <<"Integer">>, <<"String">>}
        ]},
        beamtalk_recheck:relevant_diagnostic_shape(
            Diag, <<"ReCheckCounter">>, [
                {retyped, <<"label">>, <<"String">>, <<"Symbol">>},
                {retyped, <<"count">>, <<"Integer">>, <<"String">>}
            ]
        )
    ).

%% Pure helper — field_change_note/3.

field_change_note_retyped_unambiguous_names_the_field_test() ->
    ?assertEqual(
        <<"state field `count` retyped by the reload of ReCheckCounter (Integer -> String)">>,
        beamtalk_recheck:field_change_note(
            <<"ReCheckCounter">>, {retyped, <<"count">>, <<"Integer">>, <<"String">>}, []
        )
    ).

field_change_note_retyped_with_ambiguous_candidates_renders_all_names_test() ->
    ?assertEqual(
        <<"state field `count` retyped by the reload of ReCheckCounter (Integer -> String)",
            "; ambiguous: could also be caused by the retyping of `label`, `flag`">>,
        beamtalk_recheck:field_change_note(
            <<"ReCheckCounter">>,
            {retyped, <<"count">>, <<"Integer">>, <<"String">>},
            [
                {retyped, <<"label">>, <<"String">>, <<"Symbol">>},
                {retyped, <<"flag">>, <<"Boolean">>, <<"Symbol">>}
            ]
        )
    ).

%% ADR 0124 §9/B9.
field_change_note_kind_changed_names_the_field_and_both_kinds_test() ->
    ?assertEqual(
        <<"state field `proc` changed from eager to late by the reload of ReCheckCounter">>,
        beamtalk_recheck:field_change_note(
            <<"ReCheckCounter">>, {kind_changed, <<"proc">>, <<"eager">>, <<"late">>}, []
        )
    ).

%% No retyped change in flight — an unrelated Dnu is not attributed at all.
relevant_diagnostic_shape_no_retyped_fallback_when_only_added_test() ->
    Diag = #{
        category => <<"Dnu">>,
        message => <<"String does not understand '+'">>,
        subject => #{kind => unknown_selector, selector => <<"+">>},
        severity => <<"hint">>,
        start => 0,
        'end' => 1
    },
    ?assertEqual(
        false,
        beamtalk_recheck:relevant_diagnostic_shape(
            Diag, <<"ReCheckCounter">>, [{added, <<"count">>}]
        )
    ).

relevant_diagnostic_shape_never_keeps_error_severity_test() ->
    Diag = #{
        category => <<"Dnu">>,
        message => <<"'ReCheckCounter' does not understand 'name'">>,
        subject => #{kind => unknown_selector, selector => <<"name">>},
        severity => <<"error">>,
        start => 0,
        'end' => 1
    },
    ?assertEqual(
        false,
        beamtalk_recheck:relevant_diagnostic_shape(
            Diag, <<"ReCheckCounter">>, [{removed, <<"name">>}]
        )
    ).

%%====================================================================
%% Integration: trigger_shape/2
%%====================================================================

%% `class_hierarchy` entry for an Actor subclass with the given field types
%% (ADR 0105 §Mechanism step 1 equivalent for shape — the ambient cache
%% carries the class's *current* fields/field_types, exactly as
%% `counter_hierarchy/1` carries `method_info` for the signature path).
counter_actor_hierarchy(FieldTypes) ->
    #{
        superclass => 'Actor',
        fields => maps:keys(FieldTypes),
        field_types => FieldTypes
    }.

removed_field_accessor_is_flagged_test_() ->
    {timeout, 30,
        {foreach, fun recheck_setup/0, fun recheck_teardown/1, [
            ?_test(begin
                %% ReCheckCounter's `name` field was removed — only `count`
                %% remains in the ambient (post-reload) hierarchy.
                beamtalk_compiler_server:register_class(
                    'ReCheckCounter', counter_actor_hierarchy(#{count => 'Integer'})
                ),
                ok = beamtalk_xref:register_class(
                    'ReCheckDashboard',
                    beamtalk_test_recheck_fixtures:dashboard_name_accessor_xref(?PREFIX)
                ),
                ok = beamtalk_workspace_meta:set_class_source(
                    <<"ReCheckDashboard">>,
                    beamtalk_test_recheck_fixtures:dashboard_name_accessor_source(?PREFIX)
                ),

                Result = beamtalk_recheck:trigger_shape(
                    <<"ReCheckCounter">>, [{removed, <<"name">>}]
                ),
                #{findings := Findings, checked := Checked} = Result,

                ?assertEqual(1, Checked),
                ?assertEqual(1, length(Findings)),
                [Finding] = Findings,
                ?assertEqual(<<"ReCheckDashboard">>, maps:get(owner, Finding)),
                ?assertEqual(shape_change, maps:get(classification, Finding)),
                ?assertEqual(<<"name">>, maps:get(selector, Finding)),
                ?assertEqual(<<"Dnu">>, maps:get(category, Finding)),
                ?assertEqual(
                    <<"state field `name` removed by the reload of ReCheckCounter">>,
                    maps:get(note, Finding)
                )
            end)
        ]}}.

%% xref payload: `ReCheckDashboard>>build` sends `spawnWith:` to the class
%% literal `ReCheckCounter`.
dashboard_spawn_with_xref() ->
    [
        #{
            class_side => false,
            selector => build,
            line => 2,
            sends => [#{selector => 'spawnWith:', line => 2, recv_kind => other}],
            references => [#{class => 'ReCheckCounter', line => 2}],
            source_status => indexed,
            provenance => class_body
        }
    ].

dashboard_spawn_with_source() ->
    <<
        "Object subclass: ReCheckDashboard\n"
        "  build => ReCheckCounter spawnWith: #{#count => 1, #name => 'x'}\n"
    >>.

removed_field_flags_spawn_with_site_test_() ->
    {timeout, 30,
        {foreach, fun recheck_setup/0, fun recheck_teardown/1, [
            ?_test(begin
                beamtalk_compiler_server:register_class(
                    'ReCheckCounter', counter_actor_hierarchy(#{count => 'Integer'})
                ),
                ok = beamtalk_xref:register_class(
                    'ReCheckDashboard', dashboard_spawn_with_xref()
                ),
                ok = beamtalk_workspace_meta:set_class_source(
                    <<"ReCheckDashboard">>, dashboard_spawn_with_source()
                ),

                Result = beamtalk_recheck:trigger_shape(
                    <<"ReCheckCounter">>, [{removed, <<"name">>}]
                ),
                #{findings := Findings, checked := Checked} = Result,

                ?assertEqual(1, Checked),
                ?assertEqual(1, length(Findings)),
                [Finding] = Findings,
                ?assertEqual(<<"ReCheckDashboard">>, maps:get(owner, Finding)),
                ?assertEqual(shape_change, maps:get(classification, Finding)),
                ?assertEqual(<<"name">>, maps:get(selector, Finding)),
                ?assertEqual(<<"Type">>, maps:get(category, Finding)),
                ?assert(
                    binary:match(maps:get(message, Finding), <<"unknown state key">>) =/=
                        nomatch
                )
            end)
        ]}}.

%% BT-7306: a caller that only sends `new:` is a candidate too: a wrong value in
%% its map is a finding of the retyped field, a key of its map one of the
%% removed field.
changed_field_flags_new_map_site_test_() ->
    Trigger = fun(FieldTypes, Change) ->
        beamtalk_compiler_server:register_class(
            'ReCheckCounter', #{
                superclass => 'Value',
                fields => maps:keys(FieldTypes),
                field_types => FieldTypes
            }
        ),
        [BuildXref] = dashboard_spawn_with_xref(),
        ok = beamtalk_xref:register_class('ReCheckDashboard', [
            BuildXref#{sends := [#{selector => 'new:', line => 2, recv_kind => other}]}
        ]),
        ok = beamtalk_workspace_meta:set_class_source(
            <<"ReCheckDashboard">>,
            <<
                "Object subclass: ReCheckDashboard\n"
                "  build => ReCheckCounter new: #{#name => \"x\"}\n"
            >>
        ),
        #{findings := Findings, checked := Checked} =
            beamtalk_recheck:trigger_shape(<<"ReCheckCounter">>, [Change]),
        ?assertEqual(1, Checked),
        ?assertMatch(
            [
                #{
                    owner := <<"ReCheckDashboard">>,
                    classification := shape_change,
                    selector := <<"name">>,
                    category := <<"Type">>
                }
            ],
            Findings
        )
    end,
    {foreach, fun recheck_setup/0, fun recheck_teardown/1, [
        ?_test(
            Trigger(
                #{name => 'Integer'}, {retyped, <<"name">>, <<"String">>, <<"Integer">>}
            )
        ),
        ?_test(Trigger(#{count => 'Integer'}, {removed, <<"name">>}))
    ]}.

%% Added field clears a previously-invalid spawnWith: key — the same class
%% hierarchy as above but with `name` back in the ambient shape, exercising
%% the "reload-fixes-reload" clearing story: a clean re-check produces no
%% findings for this origin, which is what the findings-store consumer
%% needs to replace a stale entry with an empty one.
added_field_clears_previously_invalid_spawn_with_key_test_() ->
    {timeout, 30,
        {foreach, fun recheck_setup/0, fun recheck_teardown/1, [
            ?_test(begin
                beamtalk_compiler_server:register_class(
                    'ReCheckCounter',
                    counter_actor_hierarchy(#{count => 'Integer', name => 'Dynamic'})
                ),
                ok = beamtalk_xref:register_class(
                    'ReCheckDashboard', dashboard_spawn_with_xref()
                ),
                ok = beamtalk_workspace_meta:set_class_source(
                    <<"ReCheckDashboard">>, dashboard_spawn_with_source()
                ),

                Result = beamtalk_recheck:trigger_shape(
                    <<"ReCheckCounter">>, [{added, <<"name">>}]
                ),
                #{findings := Findings, checked := Checked} = Result,

                ?assertEqual(1, Checked),
                ?assertEqual([], Findings)
            end)
        ]}}.

%%====================================================================
%% Integration — trigger_pending/5 (ADR 0105 Phase 3, pre-save advisory)
%%====================================================================

trigger_pending_finds_stale_dependent_without_installing_test_() ->
    {timeout, 30,
        {foreach, fun recheck_setup/0, fun recheck_teardown/1, [
            ?_test(begin
                %% Currently-live (installed) signature: size -> Integer.
                beamtalk_compiler_server:register_class(
                    'ReCheckCounter',
                    counter_hierarchy(#{
                        size => #{arity => 0, param_types => [], return_type => 'Integer'}
                    })
                ),
                ok = beamtalk_xref:register_class(
                    'ReCheckDashboard', beamtalk_test_recheck_fixtures:dashboard_xref(?PREFIX)
                ),
                ok = beamtalk_workspace_meta:set_class_source(
                    <<"ReCheckDashboard">>,
                    beamtalk_test_recheck_fixtures:dashboard_source(?PREFIX)
                ),

                %% Pending, NOT YET installed edit: size -> String.
                PendingSignature = #{return_type => <<"String">>, param_types => []},
                Result = beamtalk_recheck:trigger_pending(
                    <<"ReCheckCounter">>,
                    <<"size">>,
                    instance,
                    signature_change,
                    PendingSignature
                ),
                #{findings := Findings, checked := Checked} = Result,
                ?assertEqual(1, Checked),
                ?assertEqual(1, length(Findings)),
                [Finding] = Findings,
                ?assertEqual(<<"ReCheckDashboard">>, maps:get(owner, Finding)),
                ?assertEqual(signature_change, maps:get(classification, Finding)),

                %% Never installed: the pending signature travels only as
                %% a per-request overlay — the ambient class
                %% cache in `beamtalk_compiler_server` is never written to
                %% by a pre-save advisory, so it still holds exactly the
                %% real, still-live signature untouched.
                #{'ReCheckCounter' := RestoredMeta} = beamtalk_compiler_server:get_classes(),
                #{method_info := #{size := RestoredEntry}} = RestoredMeta,
                ?assertEqual('Integer', maps:get(return_type, RestoredEntry))
            end),
            ?_test(trigger_pending_checks_type_that_has_no_atom(<<"Self(R)">>)),
            ?_test(
                trigger_pending_checks_type_that_has_no_atom(<<"List(ReCheckNeverLoadedClass)">>)
            )
        ]}}.

%% BT-6772: a pending type whose text is no existing atom, `Self(R)` or a
%% generic over a class that is not loaded, used to be checked as untyped, so
%% `(c size) + 1` in the dependent was reported for neither.
trigger_pending_checks_type_that_has_no_atom(Type) ->
    Hierarchy = counter_hierarchy(#{
        size => #{arity => 0, param_types => [], return_type => 'Integer'}
    }),
    beamtalk_compiler_server:register_class('ReCheckCounter', Hierarchy#{type_params => ['E']}),
    ok = beamtalk_xref:register_class(
        'ReCheckDashboard', beamtalk_test_recheck_fixtures:dashboard_xref(?PREFIX)
    ),
    ok = beamtalk_workspace_meta:set_class_source(
        <<"ReCheckDashboard">>, beamtalk_test_recheck_fixtures:dashboard_source(?PREFIX)
    ),
    ?assertEqual(error, beamtalk_text:to_existing_atom(Type)),
    #{findings := Findings} = beamtalk_recheck:trigger_pending(
        <<"ReCheckCounter">>,
        <<"size">>,
        instance,
        signature_change,
        #{return_type => Type, param_types => []}
    ),
    ?assertMatch([#{owner := <<"ReCheckDashboard">>}], Findings),
    ?assertEqual(error, beamtalk_text:to_existing_atom(Type)).

trigger_pending_no_ambient_meta_is_empty_result_test_() ->
    {timeout, 30,
        {foreach, fun recheck_setup/0, fun recheck_teardown/1, [
            ?_test(begin
                %% ReCheckCounter was never registered this session at
                %% all — no baseline to splice a pending signature into.
                Result = beamtalk_recheck:trigger_pending(
                    <<"ReCheckCounter">>,
                    <<"size">>,
                    instance,
                    signature_change,
                    #{return_type => <<"String">>, param_types => []}
                ),
                ?assertEqual(
                    #{
                        findings => [],
                        checked => 0,
                        total_candidates => 0,
                        not_checked => 0,
                        cap_note => undefined,
                        checked_owners => [],
                        not_checked_owners => [],
                        not_verified_owners => []
                    },
                    Result
                )
            end)
        ]}}.

%% A pre-save advisory must never clobber a genuinely concurrent
%% `register_class/2` commit (e.g. a real save from another session) that
%% lands while the advisory is in flight. `do_trigger_pending/5` uses a
%% per-request `class_hierarchy` overlay that is never written to
%% `beamtalk_compiler_server` state: there is no snapshot and no restore, so
%% a concurrent commit is never at risk regardless of exactly when it lands
%% relative to the advisory's diagnostics calls.
trigger_pending_does_not_clobber_concurrent_register_class_test_() ->
    {timeout, 30,
        {foreach, fun recheck_setup/0, fun recheck_teardown/1, [
            ?_test(begin
                %% Pre-advisory (installed) generation: size -> Integer.
                beamtalk_compiler_server:register_class(
                    'ReCheckCounter',
                    counter_hierarchy(#{
                        size => #{arity => 0, param_types => [], return_type => 'Integer'}
                    })
                ),
                ok = beamtalk_xref:register_class(
                    'ReCheckDashboard', beamtalk_test_recheck_fixtures:dashboard_xref(?PREFIX)
                ),
                ok = beamtalk_workspace_meta:set_class_source(
                    <<"ReCheckDashboard">>,
                    beamtalk_test_recheck_fixtures:dashboard_source(?PREFIX)
                ),

                %% A distinct, independently-installed generation — models
                %% a real `compile:source:`/reload commit from a different
                %% session, landing shortly after the advisory below has
                %% already read the pre-advisory generation.
                ConcurrentGeneration = counter_hierarchy(#{
                    size => #{arity => 0, param_types => [], return_type => 'Boolean'}
                }),
                _ = spawn(fun() ->
                    %% sleep: simulates the concurrent session committing
                    %% shortly after the advisory read its generation
                    timer:sleep(1),
                    ok = beamtalk_compiler_server:register_class(
                        'ReCheckCounter', ConcurrentGeneration
                    )
                end),

                PendingSignature = #{return_type => <<"String">>, param_types => []},
                _ = beamtalk_recheck:trigger_pending(
                    <<"ReCheckCounter">>,
                    <<"size">>,
                    instance,
                    signature_change,
                    PendingSignature
                ),

                %% Let the concurrent cast land if it somehow has not yet,
                %% then assert ambient state shows the concurrent commit —
                %% never reverted to the pre-advisory snapshot.
                ok = beamtalk_test_wait:until(
                    fun() ->
                        case beamtalk_compiler_server:get_classes() of
                            #{
                                'ReCheckCounter' := #{
                                    method_info := #{size := #{return_type := 'Boolean'}}
                                }
                            } ->
                                true;
                            _ ->
                                false
                        end
                    end
                ),
                ok = beamtalk_test_wait:sync(beamtalk_compiler_server),
                #{'ReCheckCounter' := FinalMeta} = beamtalk_compiler_server:get_classes(),
                #{method_info := #{size := FinalEntry}} = FinalMeta,
                ?assertEqual('Boolean', maps:get(return_type, FinalEntry))
            end)
        ]}}.

%%====================================================================
%% Integration — trigger_image/0 (ADR 0105 Phase 3, :recheck image)
%%====================================================================

recheck_image_clean_source() ->
    <<"Object subclass: ReCheckImageClean\n  ok -> Integer => 42\n">>.

recheck_image_broken_source() ->
    <<"Object subclass: ReCheckImageBroken\n  boom -> Integer => 42 totallyNotARealSelector\n">>.

trigger_image_reports_checked_and_stale_across_the_image_test_() ->
    {timeout, 30,
        {foreach, fun recheck_setup/0, fun recheck_teardown/1, [
            ?_test(begin
                ok = beamtalk_workspace_meta:set_class_source(
                    <<"ReCheckImageClean">>, recheck_image_clean_source()
                ),
                ok = beamtalk_workspace_meta:set_class_source(
                    <<"ReCheckImageBroken">>, recheck_image_broken_source()
                ),

                Result = beamtalk_recheck:trigger_image(),
                #{findings := Findings, checked := Checked, stale := Stale} = Result,

                %% Both live classes' diagnostics round-trips completed...
                ?assertEqual(2, Checked),
                %% ...but only the genuinely-broken one is stale.
                ?assertEqual(1, Stale),
                ?assert(length(Findings) >= 1),
                ?assert(
                    lists:all(
                        fun(F) ->
                            maps:get(owner, F) =:= {beamtalk_string, <<"ReCheckImageBroken">>}
                        end,
                        Findings
                    )
                )
            end)
        ]}}.

trigger_image_empty_when_no_classes_test_() ->
    {timeout, 30,
        {foreach, fun recheck_setup/0, fun recheck_teardown/1, [
            ?_test(
                ?assertEqual(
                    #{findings => [], checked => 0, stale => 0},
                    beamtalk_recheck:trigger_image()
                )
            )
        ]}}.

%%====================================================================
%% Compiler-port exit-catch coverage (trigger_image/0 and
%% trigger_leaf_change/2)
%%
%% Both `recheck_image_class/2` and `recheck_owner_for_leaf_change/3` wrap
%% their `diagnostics/3` round trip in `try ... catch Class:Reason:Stack ->
%% {failed, []} end` — not just the `{error, Reason}` case every other
%% `recheck_owner*` function already handles, but the compiler port's
%% `gen_server:call` itself exiting (`noproc`/`timeout` in production).
%% `inject_diagnostics_failure/1` only forces an ordinary `{error, _}`
%% *return* from a live call, never an actual exit.
%%
%% `beamtalk_compiler_server:inject_diagnostics_exit/0` instead
%% stops the compiler server without replying, so the pending
%% `gen_server:call` raises — deterministically exercising the `catch`
%% clause. Each test below is split into two sequential top-level calls
%% (fault, then a later recovered call) rather than one sweep over two
%% classes: `beamtalk_compiler_sup` (one_for_one/permanent) restarts the
%% server asynchronously, so a *second class in the same synchronous sweep*
%% would race the restart. Waiting for the restart between two separate
%% calls sidesteps that race while still proving both halves of the
%% guarantee: the sweep degrades gracefully (does not crash/abort) on the
%% exit, and it is not left permanently broken afterward.
%%====================================================================

recheck_exit_fault_source() ->
    <<"Object subclass: ReCheckExitFaultClass\n  ok -> Integer => 42\n">>.

trigger_image_degrades_on_compiler_port_exit_without_aborting_test_() ->
    {timeout, 30,
        {foreach, fun recheck_setup/0, fun recheck_teardown/1, [
            ?_test(begin
                ok = beamtalk_workspace_meta:set_class_source(
                    <<"ReCheckExitFaultClass">>, recheck_exit_fault_source()
                ),
                ok = beamtalk_compiler_server:inject_diagnostics_exit(),

                %% The injected exit degrades this class to `failed`
                %% (recheck_image_class/2's catch clause) — trigger_image/0
                %% itself must not crash or propagate the exit.
                ?assertEqual(
                    #{findings => [], checked => 0, stale => 0},
                    beamtalk_recheck:trigger_image()
                ),

                %% Not left permanently broken: after the supervisor
                %% restarts the server, the same class checks clean.
                ok = beamtalk_compiler_test_helper:wait_for_compiler_server_restart(),
                Recovered = beamtalk_recheck:trigger_image(),
                ?assertEqual(1, maps:get(checked, Recovered)),
                ?assertEqual([], maps:get(findings, Recovered))
            end)
        ]}}.

trigger_leaf_change_degrades_on_compiler_port_exit_without_aborting_test_() ->
    {timeout, 30,
        {foreach, fun recheck_setup/0, fun recheck_teardown/1, [
            ?_test(begin
                ok = beamtalk_workspace_meta:set_class_source(
                    <<"ReCheckExitFaultClass">>, recheck_exit_fault_source()
                ),
                ok = beamtalk_compiler_server:inject_diagnostics_exit(),

                %% The injected exit degrades this class to `failed`
                %% (recheck_owner_for_leaf_change/3's catch clause) —
                %% trigger_leaf_change/2 itself must not crash or
                %% propagate the exit. Never checked, so it lands in
                %% not_verified_owners rather
                %% than being silently dropped.
                Result = beamtalk_recheck:trigger_leaf_change([<<"SomeSuperclass">>], []),
                ?assertEqual([], maps:get(findings, Result)),
                ?assertEqual(0, maps:get(checked, Result)),
                ?assertEqual([], maps:get(checked_owners, Result)),
                ?assertEqual(
                    [<<"ReCheckExitFaultClass">>], maps:get(not_verified_owners, Result)
                ),

                %% Not left permanently broken: after the supervisor
                %% restarts the server, the same class checks clean.
                ok = beamtalk_compiler_test_helper:wait_for_compiler_server_restart(),
                Recovered = beamtalk_recheck:trigger_leaf_change([<<"SomeSuperclass">>], []),
                ?assertEqual(1, maps:get(checked, Recovered)),
                ?assertEqual([<<"ReCheckExitFaultClass">>], maps:get(checked_owners, Recovered))
            end)
        ]}}.
