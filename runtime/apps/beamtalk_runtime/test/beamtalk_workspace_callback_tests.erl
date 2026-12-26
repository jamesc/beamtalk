%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_callback_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
EUnit tests for `beamtalk_workspace_callback` (BT-4792): every wrapper answers
`{error, no_workspace}` with nothing registered, forwards to the registered
module otherwise, and registration is removable.

This module doubles as the fake workspace: it exports the functions the
wrappers forward to and echoes their arguments, so a wrong argument order in a
wrapper fails the test.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

%% Throwaway crashing workspace, shared with the rename tests.
-export([load_crashing_workspace/0, unload_crashing_workspace/1]).

%% Fake workspace implementation (forwarded to by the wrappers).
-export([
    reload_class_file/2,
    eval_with_self/2,
    compile_method/7,
    precheck_method/4,
    remove_method/5,
    rewrite_sites/2,
    validate_sites/2,
    emit_rewrite_change_entry/2,
    capture_class_removal_snapshot/1,
    emit_remove_class_change_entry/4,
    report_late_hot_reload_failure/3,
    with_class_edit_lock/2,
    commit_class_removal/3,
    claim_commit/0,
    with_free_class_edit_lock/3,
    with_discovered_classes_edit_lock/2
]).

reload_class_file(P, C) -> {echo, reload_class_file, [P, C]}.
eval_with_self(S, Src) -> {echo, eval_with_self, [S, Src]}.
compile_method(A, B, C, D, E, F, G) -> {echo, compile_method, [A, B, C, D, E, F, G]}.
precheck_method(A, B, C, D) -> {echo, precheck_method, [A, B, C, D]}.
remove_method(A, B, C, D, E) -> {echo, remove_method, [A, B, C, D, E]}.
rewrite_sites(A, B) -> {echo, rewrite_sites, [A, B]}.
validate_sites(A, B) -> {echo, validate_sites, [A, B]}.
emit_rewrite_change_entry(A, B) -> {echo, emit_rewrite_change_entry, [A, B]}.
capture_class_removal_snapshot(A) -> {echo, capture_class_removal_snapshot, [A]}.
emit_remove_class_change_entry(A, B, C, D) ->
    {echo, emit_remove_class_change_entry, [A, B, C, D]}.

report_late_hot_reload_failure(A, B, C) -> {echo, report_late_hot_reload_failure, [A, B, C]}.
with_class_edit_lock(C, F) -> {echo, with_class_edit_lock, [C, F()]}.
commit_class_removal(C, D, F) -> {echo, commit_class_removal, [C, D(), F(recorded)]}.
claim_commit() -> {echo, claim_commit, []}.
with_free_class_edit_lock(C, F, S) when is_integer(S) ->
    {echo, with_free_class_edit_lock, [C, F()]}.
with_discovered_classes_edit_lock(D, F) ->
    {Cs, Payload} = D(),
    {echo, with_discovered_classes_edit_lock, [Cs, F(Payload)]}.

%% One entry per wrapper: {Name, Args}.
calls() ->
    [
        {reload_class_file, ["a.bt", 'Foo']},
        {eval_with_self, [self, <<"1">>]},
        {compile_method, [<<"Foo">>, bar, <<"src">>, durable, <<"a">>, human, class]},
        {precheck_method, [<<"Foo">>, bar, <<"src">>, instance]},
        {remove_method, [<<"Foo">>, bar, class, <<"a">>, agent]},
        {rewrite_sites, [undefined, [#{}]]},
        {validate_sites, [undefined, [#{}]]},
        {emit_rewrite_change_entry, [#{k => v}, #{r => s}]},
        {capture_class_removal_snapshot, [<<"Foo">>]},
        {emit_remove_class_change_entry, [<<"Foo">>, #{}, <<"a">>, human]},
        {report_late_hot_reload_failure, [foo, self(), {error, {left_suspended, x}}]}
    ].

with_registration(Fun) ->
    try
        Fun()
    after
        ok = beamtalk_workspace_callback:unregister()
    end.

%%% Without a workspace

nothing_registered_test() ->
    ok = beamtalk_workspace_callback:unregister(),
    ?assertEqual(none, beamtalk_workspace_callback:registered_module()).

every_wrapper_answers_no_workspace_when_unregistered_test_() ->
    ok = beamtalk_workspace_callback:unregister(),
    [
        ?_assertEqual(
            {error, no_workspace}, erlang:apply(beamtalk_workspace_callback, Name, Args)
        )
     || {Name, Args} <- calls()
    ].

%%% With a workspace

every_wrapper_forwards_to_registered_module_test_() ->
    {setup, fun() -> beamtalk_workspace_callback:register(?MODULE) end,
        fun(_) -> beamtalk_workspace_callback:unregister() end, [
            ?_assertEqual(
                {echo, Name, Args}, erlang:apply(beamtalk_workspace_callback, Name, Args)
            )
         || {Name, Args} <- calls()
        ]}.

register_then_unregister_test() ->
    with_registration(fun() ->
        ok = beamtalk_workspace_callback:register(?MODULE),
        ?assertEqual({ok, ?MODULE}, beamtalk_workspace_callback:registered_module()),
        ok = beamtalk_workspace_callback:unregister(),
        ?assertEqual(none, beamtalk_workspace_callback:registered_module()),
        ?assertEqual(
            {error, no_workspace},
            beamtalk_workspace_callback:remove_method(<<"Foo">>, bar, instance, <<"a">>, human)
        )
    end).

%% BT-5743: the lock wrapper runs the fun itself, not `{error, no_workspace}`,
%% when no workspace is registered (there is no lock to take), and forwards
%% the class and the fun otherwise.
with_class_edit_lock_runs_fun_without_workspace_test() ->
    ok = beamtalk_workspace_callback:unregister(),
    ?assertEqual(ran, beamtalk_workspace_callback:with_class_edit_lock('Foo', fun() -> ran end)).

with_class_edit_lock_forwards_to_registered_module_test() ->
    with_registration(fun() ->
        ok = beamtalk_workspace_callback:register(?MODULE),
        ?assertEqual(
            {echo, with_class_edit_lock, ['Foo', ran]},
            beamtalk_workspace_callback:with_class_edit_lock('Foo', fun() -> ran end)
        )
    end).

%% BT-7208: without a workspace there is no edit to interrupt or to finish, so a removal just
%% runs and records itself.
class_removal_runs_without_workspace_test() ->
    ok = beamtalk_workspace_callback:unregister(),
    ?assertEqual(ok, beamtalk_workspace_callback:claim_commit()),
    Self = self(),
    ?assertEqual(
        {finished, record},
        beamtalk_workspace_callback:commit_class_removal(
            'Foo',
            fun() ->
                Self ! dropped,
                ok
            end,
            fun(Log) ->
                receive
                    dropped -> {finished, Log}
                after 0 -> not_dropped
                end
            end
        )
    ).

class_removal_forwards_to_registered_module_test() ->
    with_registration(fun() ->
        ok = beamtalk_workspace_callback:register(?MODULE),
        ?assertEqual({echo, claim_commit, []}, beamtalk_workspace_callback:claim_commit()),
        ?assertEqual(
            {echo, commit_class_removal, ['Foo', ok, {finished, recorded}]},
            beamtalk_workspace_callback:commit_class_removal(
                'Foo', fun() -> ok end, fun(Log) -> {finished, Log} end
            )
        )
    end).

%% BT-5844: the registration variant (a deadline in the queue) behaves the same way at this layer: it
%% runs the fun with no workspace (`beamtalk run`, `beamtalk test`), and
%% forwards otherwise.
with_free_class_edit_lock_runs_fun_without_workspace_test() ->
    ok = beamtalk_workspace_callback:unregister(),
    ?assertEqual(
        ran, beamtalk_workspace_callback:with_free_class_edit_lock(['Foo'], fun() -> ran end)
    ).

with_free_class_edit_lock_forwards_to_registered_module_test() ->
    with_registration(fun() ->
        ok = beamtalk_workspace_callback:register(?MODULE),
        ?assertEqual(
            {echo, with_free_class_edit_lock, [['Foo'], ran]},
            beamtalk_workspace_callback:with_free_class_edit_lock(['Foo'], fun() -> ran end)
        )
    end).

%% BT-5777, BT-5798: as `with_class_edit_lock/2`, for the classes `Discover`
%% finds, running `Fun` on its payload.
with_discovered_classes_edit_lock_runs_fun_without_workspace_test() ->
    ok = beamtalk_workspace_callback:unregister(),
    ?assertEqual(
        {ran, sites},
        beamtalk_workspace_callback:with_discovered_classes_edit_lock(
            fun() -> {['Foo', 'Bar'], sites} end, fun(P) -> {ran, P} end
        )
    ).

with_discovered_classes_edit_lock_forwards_to_registered_module_test() ->
    with_registration(fun() ->
        ok = beamtalk_workspace_callback:register(?MODULE),
        ?assertEqual(
            {echo, with_discovered_classes_edit_lock, [['Foo', 'Bar'], {ran, sites}]},
            beamtalk_workspace_callback:with_discovered_classes_edit_lock(
                fun() -> {['Foo', 'Bar'], sites} end, fun(P) -> {ran, P} end
            )
        )
    end).

unregister_is_idempotent_test() ->
    ok = beamtalk_workspace_callback:unregister(),
    ?assertEqual(ok, beamtalk_workspace_callback:unregister()).

%%% Callers degrade cleanly without a workspace

inspector_evaluate_without_workspace_is_unavailable_test() ->
    ok = beamtalk_workspace_callback:unregister(),
    ?assertMatch(
        {error, #beamtalk_error{kind = eval_unavailable}},
        beamtalk_inspector:evaluate(#{subject => 1}, <<"self + 1">>)
    ).

raise_no_workspace_raises_structured_error_test() ->
    ?assertBtError(
        no_workspace,
        'Foo',
        bar,
        beamtalk_capability:raise_no_workspace(bar, 'Foo')
    ).

%%% register_if_loaded/1 and require/2 (BT-4792 CI follow-up)

register_if_loaded_registers_a_loadable_module_test() ->
    with_registration(fun() ->
        ok = beamtalk_workspace_callback:unregister(),
        ok = beamtalk_workspace_callback:register_if_loaded(?MODULE),
        ?assertEqual({ok, ?MODULE}, beamtalk_workspace_callback:registered_module())
    end).

register_if_loaded_ignores_a_missing_module_test() ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_workspace_callback:register_if_loaded(bt4792_no_such_module),
    ?assertEqual(none, beamtalk_workspace_callback:registered_module()).

classify_class_reports_no_workspace_without_a_callback_test() ->
    ok = beamtalk_workspace_callback:unregister(),
    ?assertEqual(
        {error, no_workspace}, beamtalk_refactor_support:classify_class(<<"Integer">>)
    ),
    %% The removal snapshot keeps its tolerant "dynamic" answer.
    ?assertEqual(
        #{flushable => false, not_flushable_reason => <<"dynamic">>},
        beamtalk_refactor_support:capture_class_removal_snapshot(<<"Integer">>)
    ).

%%% A workspace that stops mid-rename reports the workspace-unavailable error

rename_rewrite_failed_error_maps_no_workspace_like_workspace_unavailable_test() ->
    Unavailable = beamtalk_refactor_support:rename_rewrite_failed_error(
        'Foo', <<"renameTo:">>, <<"class">>, <<"no sites">>, workspace_unavailable
    ),
    NoWorkspace = beamtalk_refactor_support:rename_rewrite_failed_error(
        'Foo', <<"renameTo:">>, <<"class">>, <<"no sites">>, no_workspace
    ),
    ?assertEqual(Unavailable, NoWorkspace).

%%% A structured rewrite failure (a busy class, BT-5749) is kept, not printed

rename_rewrite_failed_error_keeps_structured_reason_test() ->
    Busy = beamtalk_error:with_hint(
        beamtalk_error:with_message(beamtalk_error:new(load_error, 'Workspace'), <<"busy">>),
        <<"Try again">>
    ),
    ?assertEqual(
        Busy,
        beamtalk_refactor_support:rename_rewrite_failed_error(
            'Foo', <<"renameTo:">>, <<"class">>, <<"no sites">>, Busy
        )
    ).

%%% An unexpected classification failure is reported, not read as "dynamic"

%% Load a throwaway callback module whose classification crashes.
load_crashing_workspace() ->
    Forms = [
        {attribute, 1, module, bt4792_crashing_workspace},
        {attribute, 2, export, [{capture_class_removal_snapshot, 1}]},
        {function, 3, capture_class_removal_snapshot, 1, [
            {clause, 3, [{var, 3, '_'}], [], [
                {call, 3, {remote, 3, {atom, 3, erlang}, {atom, 3, error}}, [{atom, 3, boom}]}
            ]}
        ]}
    ],
    Mod = beamtalk_test_module:load(Forms),
    Mod.

unload_crashing_workspace(Mod) ->
    ok = beamtalk_workspace_callback:unregister(),
    beamtalk_test_module:unload(Mod),
    ok.

classify_class_reports_an_unexpected_failure_test() ->
    Mod = load_crashing_workspace(),
    try
        ok = beamtalk_workspace_callback:register(Mod),
        ?assertEqual(
            {error, {classify_failed, {error, boom}}},
            beamtalk_refactor_support:classify_class(<<"Integer">>)
        ),
        %% The removal snapshot must not block teardown, so it still degrades.
        ?assertEqual(
            #{flushable => false, not_flushable_reason => <<"dynamic">>},
            beamtalk_refactor_support:capture_class_removal_snapshot(<<"Integer">>)
        )
    after
        unload_crashing_workspace(Mod)
    end.

%%% install/1 and uninstall/0: a workspace puts back what was there before

install_then_uninstall_restores_the_previous_callback_test() ->
    with_registration(fun() ->
        ok = beamtalk_workspace_callback:register(?MODULE),
        ok = beamtalk_workspace_callback:install(bt4792_workspace),
        ?assertEqual({ok, bt4792_workspace}, beamtalk_workspace_callback:registered_module()),
        ok = beamtalk_workspace_callback:uninstall(),
        ?assertEqual({ok, ?MODULE}, beamtalk_workspace_callback:registered_module())
    end).

install_then_uninstall_removes_the_callback_when_none_preceded_it_test() ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_workspace_callback:install(bt4792_workspace),
    ?assertEqual({ok, bt4792_workspace}, beamtalk_workspace_callback:registered_module()),
    ok = beamtalk_workspace_callback:uninstall(),
    ?assertEqual(none, beamtalk_workspace_callback:registered_module()).

%% A guard killed without running terminate/2 and restarted installs again;
%% its own earlier registration must not be recorded as the original.
reinstall_after_an_unclean_stop_keeps_the_original_test() ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_workspace_callback:install(bt4792_workspace),
    ok = beamtalk_workspace_callback:install(bt4792_workspace),
    ok = beamtalk_workspace_callback:uninstall(),
    ?assertEqual(none, beamtalk_workspace_callback:registered_module()).

uninstall_without_install_removes_the_callback_test() ->
    ok = beamtalk_workspace_callback:register(?MODULE),
    ok = beamtalk_workspace_callback:uninstall(),
    ?assertEqual(none, beamtalk_workspace_callback:registered_module()).
