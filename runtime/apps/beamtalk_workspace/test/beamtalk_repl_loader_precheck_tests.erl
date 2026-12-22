%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_loader_precheck_tests).

-moduledoc """
Tests for the pre-save advisory precheck (ADR 0105 Phase 3):
`beamtalk_repl_loader_methods:precheck_method/4`, the read-only sibling of
`install_method_with_source/10` that backs `Behaviour>>precheckCompile:
source:`.

Integration tests against the real compiler port + a real `beamtalk_xref` +
`beamtalk_workspace_meta`, mirroring `beamtalk_recheck_tests.erl`'s fixture
pattern — but building the fixture classes through `beamtalk_repl_eval:
do_eval/2` (a real class-definition compile + install) rather than manually
registering ambient class-hierarchy metadata, because `previous/3` (the
signature-diff baseline) reads the REAL loaded module's `__beamtalk_meta/0` —
a hand-rolled `register_class/2` double, as `beamtalk_recheck_tests.erl`
uses, has no such module to seed from.
""".

-include_lib("eunit/include/eunit.hrl").

%%====================================================================
%% Integration fixture: real compiler port + xref + workspace_meta
%%====================================================================

precheck_setup() ->
    ok = beamtalk_test_class:snapshot_instances(?MODULE),
    beamtalk_test_boot:compiler(),
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    %% `mode => run` for the same test-isolation reason
    %% `beamtalk_recheck_tests:recheck_setup/0` uses it — see that module's
    %% comment for the disk-persistence gotcha this avoids.
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => <<"precheck_test_ws">>,
        project_path => undefined,
        created_at => erlang:system_time(second),
        mode => run
    }),
    %% ADR 0105 Phase 1: `previous/3` (the precheck's signature-diff
    %% baseline) needs a live store — without it every diff degrades to
    %% `noproc`, matching `beamtalk_repl_loader_tests.erl`'s same fixture note.
    beamtalk_test_boot:ensure_server(beamtalk_workspace_signature_store),
    beamtalk_test_repl:clear_xref(),
    beamtalk_compiler_server:clear_classes(),
    ok.

precheck_teardown(_) ->
    ok = beamtalk_test_class:stop_instances_since(?MODULE),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_signature_store),
    beamtalk_test_repl:clear_xref(),
    _ = application:stop(beamtalk_compiler),
    ok.

state0() ->
    beamtalk_repl_state:new().

%% Real class-definition compile + install (not a hand-rolled ambient-meta
%% double) — the changed class, with a real `size -> Integer => 42` method.
%% `Actor subclass:` (not `Object subclass:`) because the test instantiates
%% it (`PrecheckCounter spawn size`) — a plain `Object`-kind class is not
%% instantiable (mirrors `beamtalk_repl_eval_tests:do_eval_class_definition/0`'s
%% fixture choice).
counter_source() ->
    "Actor subclass: PrecheckCounter\n"
    "  size -> Integer => 42".

%% Real dependent — the compiler's own xref population (ADR 0087) records
%% this class's `(c size) + 1` send as a real site, no manual
%% `beamtalk_xref:register_class/2` needed.
dashboard_source() ->
    "Object subclass: PrecheckDashboard\n"
    "  refresh: c :: PrecheckCounter -> Integer => (c size) + 1".

install_fixture() ->
    {ok, <<"PrecheckCounter">>, _, _, _} = beamtalk_repl_eval:do_eval(counter_source(), state0()),
    {ok, <<"PrecheckDashboard">>, _, _, _} = beamtalk_repl_eval:do_eval(
        dashboard_source(), state0()
    ),
    ok.

%%====================================================================
%% Pre-save advisory flags a would-be-stale caller without installing
%%====================================================================

precheck_flags_stale_caller_without_installing_test_() ->
    {timeout, 30,
        {setup, fun precheck_setup/0, fun precheck_teardown/1, fun(_) ->
            [
                ?_test(begin
                    ok = install_fixture(),

                    %% Sanity: the real, currently-live behaviour before any
                    %% precheck — size returns 42 (an Integer).
                    {ok, 42, _, _, _} = beamtalk_repl_eval:do_eval(
                        "PrecheckCounter spawn size", state0()
                    ),

                    %% Pending edit: size -> String. Not yet saved.
                    {ok, Result} = beamtalk_repl_loader_methods:precheck_method(
                        <<"PrecheckCounter">>,
                        <<"size">>,
                        <<"size -> String => \"forty-two\"">>,
                        false
                    ),
                    #{findings := Findings, checked := Checked} = Result,
                    ?assertEqual(1, Checked),
                    ?assertEqual(1, length(Findings)),
                    [Finding] = Findings,
                    ?assertEqual(<<"PrecheckDashboard">>, maps:get(owner, Finding)),
                    ?assertEqual(signature_change, maps:get(classification, Finding)),

                    %% Never installed: the class source on record is
                    %% byte-for-byte the original — precheck never called
                    %% `beamtalk_workspace_meta:set_class_source/2`.
                    ?assertEqual(
                        counter_source(),
                        beamtalk_workspace_meta:get_class_source(<<"PrecheckCounter">>)
                    ),

                    %% Never installed: sending the real message still runs
                    %% the ORIGINAL method — the strongest proof nothing
                    %% patched the live image.
                    {ok, 42, _, _, _} = beamtalk_repl_eval:do_eval(
                        "PrecheckCounter spawn size", state0()
                    )
                end)
            ]
        end}}.

%%====================================================================
%% BT-6772: `-> Self(R)` and a type over a class that is not loaded
%%====================================================================

%% The dependent does not type check against either new type. The advisory
%% before the save and the re-check after it must both say so.
new_type_source() ->
    "Object subclass: PrecheckBox(E)\n"
    "  size -> Integer => 42".

new_type_dashboard_source() ->
    "Object subclass: PrecheckBoxDashboard\n"
    "  refresh: c :: PrecheckBox(String) -> Integer => (c size) + 1".

patch_to_a_type_without_an_atom_is_rechecked_test_() ->
    {timeout, 30,
        {foreach, fun precheck_setup/0, fun precheck_teardown/1, [
            ?_test(patch_is_rechecked_with_type(<<"Self(R)">>)),
            ?_test(patch_is_rechecked_with_type(<<"List(PrecheckNeverLoadedClass)">>))
        ]}}.

patch_is_rechecked_with_type(Type) ->
    {ok, <<"PrecheckBox">>, _, _, _} = beamtalk_repl_eval:do_eval(new_type_source(), state0()),
    {ok, <<"PrecheckBoxDashboard">>, _, _, _} = beamtalk_repl_eval:do_eval(
        new_type_dashboard_source(), state0()
    ),
    ?assertEqual(error, beamtalk_text:to_existing_atom(Type)),
    Method = <<"size -> ", Type/binary, " => nil">>,
    {ok, #{findings := Before}} = beamtalk_repl_loader_methods:precheck_method(
        <<"PrecheckBox">>, <<"size">>, Method, false
    ),
    ?assertMatch([#{owner := <<"PrecheckBoxDashboard">>}], Before),
    {ok, _, _, _, _} = beamtalk_repl_eval:do_eval(
        binary_to_list(<<"PrecheckBox >> ", Method/binary>>), state0()
    ),
    #{findings := After} = beamtalk_recheck:trigger(
        <<"PrecheckBox">>, <<"size">>, instance, signature_change
    ),
    ?assertMatch([#{owner := <<"PrecheckBoxDashboard">>}], After),
    ?assertEqual(error, beamtalk_text:to_existing_atom(Type)).

%%====================================================================
%% Pre-save advisory flags a would-be-stale caller — class side (only the
%% instance side above was exercised until now: `IsClassMethod = true`
%% threads a different meta key (`class_method_info`, `method_info_key/1`)
%% through `override_method_signature/4` — worth its own coverage).
%%====================================================================

class_counter_source() ->
    "Object subclass: PrecheckClassCounter\n"
    "  class size -> Integer => 42".

%% Real dependent of the CLASS-side `size` — sends to the class object
%% itself (`PrecheckClassCounter size`), not an instance.
class_dashboard_source() ->
    "Object subclass: PrecheckClassDashboard\n"
    "  refresh -> Integer => (PrecheckClassCounter size) + 1".

install_class_side_fixture() ->
    {ok, <<"PrecheckClassCounter">>, _, _, _} = beamtalk_repl_eval:do_eval(
        class_counter_source(), state0()
    ),
    {ok, <<"PrecheckClassDashboard">>, _, _, _} = beamtalk_repl_eval:do_eval(
        class_dashboard_source(), state0()
    ),
    ok.

precheck_flags_stale_caller_class_side_test_() ->
    {timeout, 30,
        {setup, fun precheck_setup/0, fun precheck_teardown/1, fun(_) ->
            [
                ?_test(begin
                    ok = install_class_side_fixture(),

                    %% Sanity: the real, currently-live behaviour before any
                    %% precheck — class-side size returns 42 (an Integer).
                    {ok, 42, _, _, _} = beamtalk_repl_eval:do_eval(
                        "PrecheckClassCounter size", state0()
                    ),

                    %% Pending edit: class size -> String. Not yet saved.
                    %% `IsClassMethod = true` — the class-side sibling of
                    %% `precheck_flags_stale_caller_without_installing_test_`.
                    {ok, Result} = beamtalk_repl_loader_methods:precheck_method(
                        <<"PrecheckClassCounter">>,
                        <<"size">>,
                        <<"class size -> String => \"forty-two\"">>,
                        true
                    ),
                    #{findings := Findings, checked := Checked} = Result,
                    ?assertEqual(1, Checked),
                    ?assertEqual(1, length(Findings)),
                    [Finding] = Findings,
                    ?assertEqual(<<"PrecheckClassDashboard">>, maps:get(owner, Finding)),
                    ?assertEqual(signature_change, maps:get(classification, Finding)),

                    %% Never installed: sending the real message still runs
                    %% the ORIGINAL class-side method.
                    {ok, 42, _, _, _} = beamtalk_repl_eval:do_eval(
                        "PrecheckClassCounter size", state0()
                    )
                end)
            ]
        end}}.

%%====================================================================
%% A pending edit with no type-relevant signature change reports empty
%%====================================================================

precheck_no_op_signature_reports_empty_test_() ->
    {timeout, 30,
        {setup, fun precheck_setup/0, fun precheck_teardown/1, fun(_) ->
            [
                ?_test(begin
                    ok = install_fixture(),

                    %% Same declared signature (still -> Integer), only the
                    %% body's literal changes — beamtalk_signature_diff:diff/2
                    %% classifies this `no_op`.
                    {ok, Result} = beamtalk_repl_loader_methods:precheck_method(
                        <<"PrecheckCounter">>,
                        <<"size">>,
                        <<"size -> Integer => 43">>,
                        false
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
            ]
        end}}.

%%====================================================================
%% A stdlib-read-only-style class-source-missing error surfaces cleanly
%%====================================================================

precheck_unknown_class_is_compile_error_test_() ->
    {timeout, 30,
        {setup, fun precheck_setup/0, fun precheck_teardown/1, fun(_) ->
            [
                ?_test(
                    ?assertMatch(
                        {error, {compile_error, _}},
                        beamtalk_repl_loader_methods:precheck_method(
                            <<"PrecheckNeverLoadedClass">>,
                            <<"foo">>,
                            <<"foo => 1">>,
                            false
                        )
                    )
                )
            ]
        end}}.

%%====================================================================
%% BT-5882: failures crossing the workspace callback are structured, not raw terms
%%====================================================================

callback_precheck_failure_is_structured_error_test_() ->
    {timeout, 30,
        {setup, fun precheck_setup/0, fun precheck_teardown/1, fun(_) ->
            [
                ?_test(begin
                    {error, Err} = beamtalk_workspace_callback_impl:precheck_method(
                        <<"PrecheckNeverLoadedClass">>, <<"foo">>, <<"foo => 1">>, instance
                    ),
                    ?assertMatch({beamtalk_error, compile_error, _, _, _, _, _}, Err),
                    {beamtalk_string, Msg} = element(5, Err),
                    ?assert(is_binary(Msg)),
                    ?assertEqual(nomatch, binary:match(Msg, <<"{compile_error">>))
                end)
            ]
        end}}.

callback_reload_missing_file_is_structured_error_test() ->
    {error, Err} = beamtalk_workspace_callback_impl:reload_class_file(
        "definitely/not/here/ghost.bt", 'Ghost'
    ),
    ?assertMatch({beamtalk_error, file_not_found, _, _, _, _, _}, Err),
    {beamtalk_string, Msg} = element(5, Err),
    ?assertNotEqual(nomatch, binary:match(Msg, <<"File not found">>)),
    ?assertEqual(nomatch, binary:match(Msg, <<"{file_not_found">>)).

structured_error_passes_unknown_reason_through_test() ->
    %% Unrecognised reasons stay raw so the runtime fallback adds context.
    ?assertEqual(
        {error, {weird, 1}},
        beamtalk_workspace_callback_impl:structured_error({error, {weird, 1}})
    ),
    ?assertEqual(
        {error, some_atom},
        beamtalk_workspace_callback_impl:structured_error({error, some_atom})
    ),
    ?assertEqual(
        {error, no_workspace},
        beamtalk_workspace_callback_impl:structured_error({error, no_workspace})
    ).

callback_compile_failure_is_structured_error_test_() ->
    {timeout, 30,
        {setup, fun precheck_setup/0, fun precheck_teardown/1, fun(_) ->
            [
                ?_test(begin
                    {error, Err} = beamtalk_workspace_callback_impl:compile_method(
                        <<"PrecheckNeverLoadedClass">>,
                        foo,
                        <<"foo => 1">>,
                        durable,
                        <<"tester">>,
                        human,
                        instance
                    ),
                    ?assertMatch({beamtalk_error, _, _, _, _, _, _}, Err),
                    {beamtalk_string, Msg} = element(5, Err),
                    ?assertEqual(nomatch, binary:match(Msg, <<"{compile_error">>))
                end)
            ]
        end}}.
