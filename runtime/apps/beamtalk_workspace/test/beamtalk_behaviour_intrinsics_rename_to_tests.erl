%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_behaviour_intrinsics_rename_to_tests).

-moduledoc """
Integration tests for `beamtalk_class_refactor:classRenameTo/2` (ADR
0114 Phase 2) against a real, in-project fixture graph.

Mirrors `beamtalk_repl_loader_rewrite_sites_tests.erl`'s fixture pattern
exactly (its own test module for the shared rewrite mechanism this
primitive calls): real `.bt` files on disk, loaded through the real
file-compile path (`beamtalk_repl_loader:handle_load/3`), with
`beamtalk_workspace_meta`'s `project_path` set to the fixture directory so
`classify_source_file/1` classifies these files as in-project/flushable
rather than "dependency" — the one classification `stdlib/test/
rename_to_test.bt`'s BUnit tests cannot exercise (BUnit's `beamtalk test`
runs with no project configured at all, so every ordinary compiled `.bt`
class there classifies as "dependency" and is correctly refused; see that
file's own doc for the finding). This module is where `renameTo:`'s
ordinary-project-class success path — declaration-header rewrite,
`referencesTo:`/`direct_subclasses:` site discovery, and the resulting
`'rename-class'` ChangeLog entry's `sites` list — actually gets exercised
end-to-end.

## Fixture graph

`bt3278_widget.bt`:
```
Value subclass: Bt3278Widget
  greet -> String => "hi"
```

`bt3278_widget_sub.bt` (direct subclass — exercises the superclass-
declaration reference `referencesTo:` does NOT cover, per ADR 0114 §
Decision):
```
Bt3278Widget subclass: Bt3278WidgetSub
  extra -> Integer => 1
```

`bt3278_widget_user.bt` (exercises `referencesTo:` itself — two mentions of
`Bt3278Widget` on one line, the site-discovery spike's documented
same-line-collapse case):
```
Value subclass: Bt3278WidgetUser
  makeWidget -> Bt3278Widget => Bt3278Widget new
```

Renaming `Bt3278Widget` to `Bt3278WidgetRenamed` therefore has 4 sites: the
definition (`bt3278_widget.bt`'s own header), the subclass's superclass
reference (`bt3278_widget_sub.bt`'s header), and two reference-site
occurrences within `bt3278_widget_user.bt`'s single `makeWidget` method (the
return-type annotation and the constructor send) — `classRenameTo/2` scans
each referencing method's own resolved span for every whole-word occurrence
of the old name, not just once per `referencesTo:` row, so a same-line
double mention like this one still produces two independently-spliced
sites, not one.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%====================================================================
%% Fixture sources
%%====================================================================

widget_source() ->
    <<
        "Value subclass: Bt3278Widget\n"
        "  greet -> String => \"hi\""
    >>.

widget_sub_source() ->
    <<
        "Bt3278Widget subclass: Bt3278WidgetSub\n"
        "  extra -> Integer => 1"
    >>.

widget_user_source() ->
    <<
        "Value subclass: Bt3278WidgetUser\n"
        "  makeWidget -> Bt3278Widget => Bt3278Widget new"
    >>.

%%====================================================================
%% Integration fixture: real compiler port + workspace_meta, real files
%%====================================================================

setup() ->
    %% ADR 0129: workspace-only operations (rename/remove/revert) refuse with
    %% `no_workspace` unless this node records a workspace capability.
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    %% BT-4792: the runtime reaches the workspace pipeline through this callback.
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    beamtalk_test_boot:compiler(),
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    Unique = beamtalk_test_unique:id(),
    ProjDir = filename:join(beamtalk_test_fs:base_dir(), "bt-rename-to-" ++ Unique),
    ok = filelib:ensure_path(ProjDir),
    WidgetPath = filename:join(ProjDir, "bt3278_widget.bt"),
    WidgetSubPath = filename:join(ProjDir, "bt3278_widget_sub.bt"),
    WidgetUserPath = filename:join(ProjDir, "bt3278_widget_user.bt"),
    ok = file:write_file(WidgetPath, widget_source()),
    ok = file:write_file(WidgetSubPath, widget_sub_source()),
    ok = file:write_file(WidgetUserPath, widget_user_source()),
    %% `project_path` set to the fixture directory so `classify_source_file/1`
    %% classifies these files as in-project/flushable rather than
    %% "dependency" — see this module's own doc for why that matters here.
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => <<"rename_to_test_ws">>,
        project_path => list_to_binary(ProjDir),
        created_at => erlang:system_time(second),
        mode => run
    }),
    beamtalk_compiler_server:clear_classes(),
    State0 = beamtalk_repl_state:new(),
    {ok, _WidgetClasses, _State1} = beamtalk_repl_loader:handle_load(
        WidgetPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    {ok, _WidgetSubClasses, _State2} = beamtalk_repl_loader:handle_load(
        WidgetSubPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    {ok, _WidgetUserClasses, _State3} = beamtalk_repl_loader:handle_load(
        WidgetUserPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    #{
        proj_dir => ProjDir,
        widget_path => WidgetPath,
        widget_sub_path => WidgetSubPath,
        widget_user_path => WidgetUserPath
    }.

teardown(_) ->
    lists:foreach(
        fun(ClassName) ->
            case beamtalk_class_registry:whereis_class(ClassName) of
                undefined ->
                    ok;
                Pid when is_pid(Pid) ->
                    try
                        gen_server:stop(Pid, normal, 5000)
                    catch
                        _:_ -> ok
                    end
            end
        end,
        ['Bt3278Widget', 'Bt3278WidgetRenamed', 'Bt3278WidgetSub', 'Bt3278WidgetUser']
    ),
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear(),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    ok.

widget_class_object() ->
    beamtalk_class_registry:class_object_from_pid(
        beamtalk_class_registry:whereis_class('Bt3278Widget')
    ).

%%====================================================================
%% Full success path: rename + re-registration + reference-site rewrite
%%====================================================================

rename_to_success_test_() ->
    {setup, fun setup/0, fun teardown/1, fun rename_to_success/1}.

%% BT-6714: a class whose process is down still has its row, so a rename takes that row away.
rename_of_a_class_whose_process_is_down_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(#{widget_path := Path}) ->
        Class = widget_class_object(),
        ok = beamtalk_test_class:take_down(
            'Bt3278Widget', beamtalk_class_registry:whereis_class('Bt3278Widget')
        ),
        Result = beamtalk_class_refactor:classRenameTo(Class, 'Bt3278WidgetRenamed'),
        [
            ?_assertMatch({?BT_CLASS_OBJECT_TAG, 'Bt3278WidgetRenamed'}, Result),
            ?_assert(beamtalk_class_registry:class_exists('Bt3278WidgetRenamed')),
            ?_assertNot(beamtalk_class_registry:class_exists('Bt3278Widget')),
            ?_assertEqual(
                list_to_binary(Path),
                beamtalk_repl_loader_changelog_entries:class_source_file(<<"Bt3278WidgetRenamed">>)
            )
        ]
    end}.

rename_to_success(_Fixture) ->
    OldPid = beamtalk_class_registry:whereis_class('Bt3278Widget'),
    Result = beamtalk_class_refactor:classRenameTo(
        widget_class_object(), 'Bt3278WidgetRenamed'
    ),

    NewPid = beamtalk_class_registry:whereis_class('Bt3278WidgetRenamed'),

    [
        %% Re-registered under the new name; old name is gone.
        ?_assertMatch({?BT_CLASS_OBJECT_TAG, 'Bt3278WidgetRenamed'}, Result),
        ?_assertEqual(undefined, beamtalk_class_registry:whereis_class('Bt3278Widget')),
        ?_assertMatch(P when is_pid(P), NewPid),
        %% Ordinary (project) class rename installs a FRESH class-object
        %% process via the normal compile/activate pipeline — not the same
        %% pid the old registration used (see install_class_rename/3's doc).
        ?_assert(OldPid =/= NewPid),
        %% The definition site was rewritten: the class's own tracked source
        %% now declares the new name.
        ?_assertEqual(
            <<"Value subclass: Bt3278WidgetRenamed\n  greet -> String => \"hi\"">>,
            unicode:characters_to_binary(
                beamtalk_workspace_meta:get_class_source(<<"Bt3278WidgetRenamed">>)
            )
        ),
        %% The subclass's superclass-declaration header was rewritten too —
        %% the one reference kind `referencesTo:` doesn't cover.
        ?_assertEqual(
            <<"Bt3278WidgetRenamed subclass: Bt3278WidgetSub\n  extra -> Integer => 1">>,
            unicode:characters_to_binary(
                beamtalk_workspace_meta:get_class_source(<<"Bt3278WidgetSub">>)
            )
        ),
        ?_assertEqual(
            'Bt3278WidgetRenamed',
            beamtalk_object_class_read:superclass_safe(
                beamtalk_class_registry:whereis_class('Bt3278WidgetSub')
            )
        ),
        %% The reference site (both same-line occurrences) was rewritten —
        %% and the rewrite is genuinely live: the recompiled+hot-reloaded
        %% referrer now constructs an instance of the RENAMED class.
        ?_assertEqual(
            <<
                "Value subclass: Bt3278WidgetUser\n"
                "  makeWidget -> Bt3278WidgetRenamed => Bt3278WidgetRenamed new"
            >>,
            unicode:characters_to_binary(
                beamtalk_workspace_meta:get_class_source(<<"Bt3278WidgetUser">>)
            )
        ),
        ?_assertMatch(
            {ok, _, _, _, _},
            beamtalk_repl_eval:do_eval(
                "Bt3278WidgetUser new makeWidget class name",
                beamtalk_repl_state:new()
            )
        )
    ].

%%====================================================================
%% ChangeLog entry: 'rename-class' kind, 4 sites (definition + subclass
%% header + 2 same-line reference occurrences), flushable (real project
%% files).
%%====================================================================

rename_to_changelog_test_() ->
    {setup, fun setup_with_changelog/0, fun teardown_with_changelog/1, fun rename_to_changelog/1}.

setup_with_changelog() ->
    Fixture = setup(),
    Fixture#{changelog_ws => beamtalk_test_fs:start_changelog_workspace()}.

teardown_with_changelog(#{changelog_ws := Ws} = Fixture) ->
    beamtalk_test_fs:stop_changelog_workspace(Ws),
    teardown(Fixture).

rename_to_changelog(_Fixture) ->
    _ = beamtalk_class_refactor:classRenameTo(widget_class_object(), 'Bt3278WidgetRenamed'),
    [Entry] = beamtalk_workspace_changelog:entries(),
    Sites = beamtalk_workspace_changelog:entry_sites(Entry),
    [
        ?_assertEqual('rename-class', beamtalk_workspace_changelog:entry_kind(Entry)),
        ?_assertEqual(<<"Bt3278WidgetRenamed">>, beamtalk_workspace_changelog:entry_class(Entry)),
        ?_assertEqual(<<"Bt3278Widget">>, beamtalk_workspace_changelog:entry_old_class(Entry)),
        ?_assertEqual(true, beamtalk_workspace_changelog:entry_flushable(Entry)),
        %% sites[0] is the definition, sites[1..] are the subclass header +
        %% the two reference-site occurrences.
        ?_assertEqual(4, length(Sites))
    ].

%%====================================================================
%% ADR 0114 Phase 4: `Workspace changes revert:` undoes a pending
%% `'rename-class'` entry — restores the class's original name AND every
%% rewritten site, including the SAME-CLASS multi-site case (`bt3278_widget_
%% user.bt`'s two same-line occurrences, both rewritten within the ONE
%% `Bt3278WidgetUser` class-group), which is exactly the shape `beamtalk_
%% repl_loader:current_spans_for_group/1`'s cumulative-offset math exists to
%% get right — reverting the SECOND occurrence correctly only if it accounts
%% for the length delta the FIRST occurrence's own reverse-splice introduced.
%%====================================================================

rename_to_revert_test_() ->
    {setup, fun setup_with_changelog/0, fun teardown_with_changelog/1, fun rename_to_revert/1}.

rename_to_revert(_Fixture) ->
    _ = beamtalk_class_refactor:classRenameTo(widget_class_object(), 'Bt3278WidgetRenamed'),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(
        <<"Bt3278WidgetRenamed">>, <<"rename-class">>
    ),
    [
        ?_assertMatch({ok, _}, RevertResult),
        %% The old name is live again; the new name is gone.
        ?_assertMatch(P when is_pid(P), beamtalk_class_registry:whereis_class('Bt3278Widget')),
        ?_assertEqual(undefined, beamtalk_class_registry:whereis_class('Bt3278WidgetRenamed')),
        %% Every site restored to its exact pre-rename text.
        ?_assertEqual(
            widget_source(),
            unicode:characters_to_binary(
                beamtalk_workspace_meta:get_class_source(<<"Bt3278Widget">>)
            )
        ),
        ?_assertEqual(
            widget_sub_source(),
            unicode:characters_to_binary(
                beamtalk_workspace_meta:get_class_source(<<"Bt3278WidgetSub">>)
            )
        ),
        ?_assertEqual(
            widget_user_source(),
            unicode:characters_to_binary(
                beamtalk_workspace_meta:get_class_source(<<"Bt3278WidgetUser">>)
            )
        ),
        ?_assertEqual(
            'Bt3278Widget',
            beamtalk_object_class_read:superclass_safe(
                beamtalk_class_registry:whereis_class('Bt3278WidgetSub')
            )
        ),
        %% No active entry remains — revert retired the original one, mirroring
        %% `'remove-class'` revert's own "undo emits no new entry" convention.
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries()),
        %% Genuinely live: dispatch resolves through the reverted class again.
        ?_assertMatch(
            {ok, _, _, _, _},
            beamtalk_repl_eval:do_eval(
                "Bt3278WidgetUser new makeWidget class name",
                beamtalk_repl_state:new()
            )
        )
    ].

%% Post-flush revert is unsupported by design (ADR 0082/0113/0114:
%% "best-effort, pre-flush semantics only") — once `flushIncludingDestructive/0`
%% has actually committed the rename to disk, the entry is flushed and drops
%% out of the active view, same degrade `'remove-class'`/`'remove-method'`
%% revert already have.
rename_to_revert_after_flush_is_unsupported_test_() ->
    {setup, fun setup_with_changelog/0, fun teardown_with_changelog/1,
        fun rename_to_revert_after_flush_is_unsupported/1}.

rename_to_revert_after_flush_is_unsupported(_Fixture) ->
    _ = beamtalk_class_refactor:classRenameTo(widget_class_object(), 'Bt3278WidgetRenamed'),
    {ok, _Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(
        <<"Bt3278WidgetRenamed">>, <<"rename-class">>
    ),
    [
        ?_assertMatch({error, #beamtalk_error{}}, RevertResult)
    ].

%%====================================================================
%% Reordering fix (review rounds 3 and 4, PR #3523): for a DYNAMIC class
%% that IS referenced by an in-project file, `classRenameTo/2` must
%% validate the reference-site rewrite FIRST (`beamtalk_repl_eval:
%% validate_sites/2`, non-mutating), commit the registry-identity move
%% second (`beamtalk_object_class:rename/2`), and only then perform the
%% real rewrite (`beamtalk_repl_loader_rewrite:rewrite_sites/2`) — see
%% `beamtalk_class_refactor:do_rename_and_rewrite/5`'s own doc.
%% Round 3's fix moved the identity move before the rewrite (closing the
%% original gap: committing the rewrite first, then discovering the
%% identity move lost the TOCTOU race `beamtalk_object_class:rename/2`'s
%% own doc describes, would leave a referencing file pointing at a name
%% nothing answers to) but traded it for the mirror-image gap — committing
%% the identity move first, then discovering the rewrite itself fails
%% (a stale span, a concurrent edit, workspace unavailable), leaves the
%% class renamed with its reference sites never rewritten. Validating
%% first closes both: only a rewrite already confirmed to validate can
%% ever be preceded by a committed identity move.
%%
%% Forcing either failure deterministically THROUGH `classRenameTo/2`'s
%% full call chain isn't practical (unlike
%% `object_class_rename_toctou_through_public_api_test_` in
%% `beamtalk_behaviour_intrinsics_tests.erl`, which exercises the TOCTOU
%% race by calling `rename/2` directly): `classRenameTo/2`'s own collision
%% pre-check uses the identical `whereis` primitive `rename/2` re-checks
%% internally, so any state change made visible before the outer check
%% would also trip that outer check first, before any of the three steps
%% below ever run. Instead, this asserts the ORDERING itself, on the happy
%% path, via plain OTP call tracing (no mocking library in this project's
%% deps — same technique as `beamtalk_xref_tests.erl`'s
%% `memoization_call_count_test_`); `validate_sites/2`'s own detection of a
%% genuine validation failure (and that nothing is mutated when it fires)
%% is unit-tested directly, with hand-constructed sites, in
%% `beamtalk_repl_loader_rewrite_sites_tests.erl`.
%%====================================================================

dyn_user_source() ->
    <<
        "Value subclass: Bt3278DynUser\n"
        "  makeThing -> Bt3278DynSource => Bt3278DynSource new"
    >>.

register_dynamic_class(ClassName) ->
    %% Extracted to `beamtalk_test_dynamic_class` once
    %% `beamtalk_repl_compiler_rename_freshness_tests` needed this exact
    %% fixture too — see that module's own helper for the shared source.
    beamtalk_test_dynamic_class:register(ClassName).

setup_dynamic_with_reference() ->
    %% ADR 0129: workspace-only operations (rename/remove/revert) refuse with
    %% `no_workspace` unless this node records a workspace capability.
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    %% BT-4792: the runtime reaches the workspace pipeline through this callback.
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    beamtalk_test_boot:compiler(),
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    Unique = beamtalk_test_unique:id(),
    ProjDir = filename:join(beamtalk_test_fs:base_dir(), "bt-rename-to-dyn-" ++ Unique),
    ok = filelib:ensure_path(ProjDir),
    UserPath = filename:join(ProjDir, "bt3278_dyn_user.bt"),
    ok = file:write_file(UserPath, dyn_user_source()),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => <<"rename_to_dyn_test_ws">>,
        project_path => list_to_binary(ProjDir),
        created_at => erlang:system_time(second),
        mode => run
    }),
    beamtalk_compiler_server:clear_classes(),
    {ClassObj, _Pid} = register_dynamic_class('Bt3278DynSource'),
    State0 = beamtalk_repl_state:new(),
    {ok, _UserClasses, _State1} = beamtalk_repl_loader:handle_load(
        UserPath, State0, beamtalk_repl_compiler:build_class_indexes()
    ),
    #{proj_dir => ProjDir, user_path => UserPath, class_obj => ClassObj}.

teardown_dynamic_with_reference(_Fixture) ->
    lists:foreach(
        fun(ClassName) ->
            case beamtalk_class_registry:whereis_class(ClassName) of
                undefined ->
                    ok;
                Pid when is_pid(Pid) ->
                    try
                        gen_server:stop(Pid, normal, 5000)
                    catch
                        _:_ -> ok
                    end
            end
        end,
        ['Bt3278DynSource', 'Bt3278DynRenamed', 'Bt3278DynUser']
    ),
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear(),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    ok.

dynamic_class_rename_orders_identity_move_before_reference_rewrite_test_() ->
    {setup, fun setup_dynamic_with_reference/0, fun teardown_dynamic_with_reference/1,
        fun dynamic_class_rename_orders_identity_move_before_reference_rewrite/1}.

dynamic_class_rename_orders_identity_move_before_reference_rewrite(#{class_obj := ClassObj}) ->
    Self = self(),
    Worker = spawn(fun() ->
        receive
            go ->
                Result = beamtalk_class_refactor:classRenameTo(ClassObj, 'Bt3278DynRenamed'),
                Self ! {bt3278_reorder_result, Result}
        end
    end),
    1 = erlang:trace(Worker, true, [call, {tracer, Self}]),
    1 = erlang:trace_pattern({beamtalk_repl_loader_rewrite, validate_sites, 2}, true, [global]),
    1 = erlang:trace_pattern({beamtalk_object_class, rename, 2}, true, [global]),
    1 = erlang:trace_pattern({beamtalk_repl_loader_rewrite, rewrite_sites, 2}, true, [global]),
    Worker ! go,
    Result =
        begin
            ?awaitMessage({bt3278_reorder_result, R}),
            R
        end,
    _ = erlang:trace_pattern({beamtalk_repl_loader_rewrite, validate_sites, 2}, false, [global]),
    _ = erlang:trace_pattern({beamtalk_object_class, rename, 2}, false, [global]),
    _ = erlang:trace_pattern({beamtalk_repl_loader_rewrite, rewrite_sites, 2}, false, [global]),
    %% The worker has already sent its result and is about to exit by the
    %% time we get here — disabling a dead pid's trace flags raises
    %% `badarg` and is a no-op anyway (flags die with the process).
    (try
        erlang:trace(Worker, false, [call])
    catch
        error:badarg -> ok
    end),
    CallOrder = bt3278_drain_call_order(),
    [
        ?_assertMatch({?BT_CLASS_OBJECT_TAG, 'Bt3278DynRenamed'}, Result),
        %% Validate (non-mutating) THEN the identity move THEN the real
        %% rewrite — see do_rename_and_rewrite/5's own doc for why a dynamic
        %% class needs a third, earlier step here that an ordinary class
        %% doesn't.
        ?_assertEqual([validate_sites, rename, rewrite_sites], CallOrder)
    ].

bt3278_drain_call_order() ->
    bt3278_drain_call_order([]).

bt3278_drain_call_order(Acc) ->
    receive
        {trace, _Pid, call, {beamtalk_repl_loader_rewrite, validate_sites, _Args}} ->
            bt3278_drain_call_order([validate_sites | Acc]);
        {trace, _Pid, call, {beamtalk_object_class, rename, _Args}} ->
            bt3278_drain_call_order([rename | Acc]);
        {trace, _Pid, call, {beamtalk_repl_loader_rewrite, rewrite_sites, _Args}} ->
            bt3278_drain_call_order([rewrite_sites | Acc])
    after 200 ->
        lists:reverse(Acc)
    end.

%%====================================================================
%% BT-5777: fixtures for the dynamic-class edit races. Rename and revert are
%% edits of the single writer (`beamtalk_workspace_edit_executor`, BT-5955), so
%% the races below run them through it.
%%====================================================================

setup_dynamic_with_reference_and_executor() ->
    Fixture = setup_dynamic_with_reference(),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
    {ok, _} = beamtalk_workspace_edit_executor:start_link(),
    Fixture.

teardown_dynamic_with_reference_and_executor(Fixture) ->
    beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
    teardown_dynamic_with_reference(Fixture).

%% Once the revert has moved the identity back, a failure of the reference
%% splice, here a busy refusal raised from inside it, is the partial-state error
%% the forward rename gives, not the raw raise or the "nothing changed, try
%% again" busy error (BT-5777).
dynamic_class_rename_revert_inner_busy_is_partial_test_() ->
    {setup,
        fun() ->
            Fixture = setup_dynamic_with_reference_and_executor(),
            Fixture#{changelog_ws => beamtalk_test_fs:start_changelog_workspace()}
        end,
        fun(#{changelog_ws := Ws} = Fixture) ->
            beamtalk_test_fs:stop_changelog_workspace(Ws),
            teardown_dynamic_with_reference_and_executor(Fixture)
        end,
        fun dynamic_class_rename_revert_inner_busy_is_partial/1}.

dynamic_class_rename_revert_inner_busy_is_partial(#{class_obj := ClassObj}) ->
    _ = beamtalk_class_refactor:classRenameTo(ClassObj, 'Bt3278DynRenamed'),
    ok = meck:new(beamtalk_repl_loader_support, [passthrough, no_link]),
    Outcome =
        try
            meck:expect(beamtalk_repl_loader_support, store_class_source, fun(_, _) ->
                beamtalk_error:raise(beamtalk_error:new(load_error, 'Workspace'))
            end),
            try
                beamtalk_workspace_interface_primitives:revert_method(
                    <<"Bt3278DynRenamed">>, <<"rename-class">>
                )
            of
                Result -> {returned, Result}
            catch
                error:Raised -> {raised, Raised}
            end
        after
            meck:unload(beamtalk_repl_loader_support)
        end,
    [
        ?_assertMatch({returned, {error, #beamtalk_error{kind = runtime_error}}}, Outcome),
        ?_test(begin
            {returned, {error, #beamtalk_error{message = {beamtalk_string, Message}}}} = Outcome,
            ?assertNotEqual(nomatch, string:find(Message, <<"partial state">>))
        end),
        %% The identity did move back before the splice failed.
        ?_assertNotEqual(undefined, beamtalk_class_registry:whereis_class('Bt3278DynSource'))
    ].

%%====================================================================
%% BT-5798: a dynamic class's rename and its revert work on the sites found
%% under the locks
%%====================================================================

%% A class that gains a reference to the dynamic class while the rename waits
%% for the writer is found by the rename: its sites are discovered inside the
%% edit. The class load is queued before the rename, so it lands first. Before
%% the fix the sites were discovered once, before the rename's turn, so the
%% rename finished with `Bt5798DynLate` still naming `Bt3278DynSource`, a class
%% that no longer exists.
dynamic_class_rename_discovers_sites_under_lock_test_() ->
    {setup, fun setup_dynamic_with_reference_and_executor/0,
        fun(Fixture) ->
            stop_class('Bt5798DynLate'),
            teardown_dynamic_with_reference_and_executor(Fixture)
        end,
        fun dynamic_class_rename_discovers_sites_under_lock/1}.

dynamic_class_rename_discovers_sites_under_lock(#{class_obj := ClassObj, proj_dir := ProjDir}) ->
    Holder = hold_edit(<<"Bt3278DynUser">>),
    LatePath = filename:join(ProjDir, "bt5798_dyn_late.bt"),
    ok = file:write_file(
        LatePath,
        <<
            "Value subclass: Bt5798DynLate\n"
            "  makeLate -> Bt3278DynSource => Bt3278DynSource new"
        >>
    ),
    try
        Loader = spawn_tagged(bt5798_loaded, fun() ->
            beamtalk_repl_loader:handle_load(
                LatePath, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
            )
        end),
        ok = await_queued(Loader),
        Renamer = spawn_tagged(bt5798_renamed, fun() ->
            try beamtalk_class_refactor:classRenameTo(ClassObj, 'Bt3278DynRenamed') of
                Renamed -> {returned, Renamed}
            catch
                error:Raised -> {raised, Raised}
            end
        end),
        ok = await_queued(Renamer)
    after
        Holder ! release
    end,
    {ok, _, _} = receive_tagged(bt5798_loaded),
    Outcome = receive_tagged(bt5798_renamed),
    LateSource = beamtalk_workspace_meta:get_class_source(<<"Bt5798DynLate">>),
    [
        ?_assertMatch({returned, {?BT_CLASS_OBJECT_TAG, 'Bt3278DynRenamed'}}, Outcome),
        ?_assertNotEqual(nomatch, string:find(LateSource, "Bt3278DynRenamed")),
        ?_assertEqual(nomatch, string:find(LateSource, "Bt3278DynSource"))
    ].

%% An edit to a site's class that lands while the revert waits for the writer
%% is seen by the revert's drift check, which runs inside the edit:
%% the revert is refused before the identity moves back, and the edit is kept.
%% Before the fix the revert built and checked its sites before the locks and
%% spliced over the edit.
dynamic_class_rename_revert_checks_sites_under_lock_test_() ->
    {setup,
        fun() ->
            Fixture = setup_dynamic_with_reference_and_executor(),
            Fixture#{changelog_ws => beamtalk_test_fs:start_changelog_workspace()}
        end,
        fun(#{changelog_ws := Ws} = Fixture) ->
            beamtalk_test_fs:stop_changelog_workspace(Ws),
            teardown_dynamic_with_reference_and_executor(Fixture)
        end,
        fun dynamic_class_rename_revert_checks_sites_under_lock/1}.

dynamic_class_rename_revert_checks_sites_under_lock(#{class_obj := ClassObj}) ->
    _ = beamtalk_class_refactor:classRenameTo(ClassObj, 'Bt3278DynRenamed'),
    Renamed = beamtalk_workspace_meta:get_class_source(<<"Bt3278DynUser">>),
    %% Same length, so only the drift check, not the offsets, can tell.
    Edited = iolist_to_binary(
        string:replace(Renamed, <<"Bt3278DynRenamed">>, <<"Bt5798OtherCls01">>, leading)
    ),
    Outcome = revert_while_edited(
        <<"Bt3278DynUser">>,
        Edited,
        fun() ->
            beamtalk_workspace_interface_primitives:revert_method(
                <<"Bt3278DynRenamed">>, <<"rename-class">>
            )
        end
    ),
    [
        %% Refused by the drift check, not for some other reason; the error says what to do.
        ?_assertMatch(
            {error, #beamtalk_error{
                message =
                    <<"revert: could not undo change for Bt3278DynRenamed: the source of ",
                        "Bt3278DynUser was changed or renamed since. Nothing was changed.">>,
                hint =
                    <<"Undo the later changes and renames of Bt3278DynUser first, then this one.">>,
                details = #{reason := {revert_site_drifted, <<"Bt3278DynUser">>, _}}
            }},
            Outcome
        ),
        ?_assertNotEqual(undefined, beamtalk_class_registry:whereis_class('Bt3278DynRenamed')),
        ?_assertEqual(undefined, beamtalk_class_registry:whereis_class('Bt3278DynSource')),
        ?_assertEqual(
            Edited,
            unicode:characters_to_binary(
                beamtalk_workspace_meta:get_class_source(<<"Bt3278DynUser">>)
            )
        )
    ].

%%====================================================================
%% BT-5824: the ordinary-class rename, its revert, and the revert of a
%% `'rename-method'` entry build their sites, and drift-check them, under
%% the sites' class locks, as the dynamic-class shapes do since BT-5798.
%% Before the fix they built them before taking any lock, so an edit that
%% landed while they waited was spliced over, and a class that gained a
%% reference while the rename waited was not rewritten.
%%====================================================================

setup_with_changelog_and_executor() ->
    Fixture = setup_with_changelog(),
    %% BT-5955: rename and `removeFromSystem` are edits of the single writer, so
    %% the BT-5777/5798/5824/5829/5844 race tests run them through it.
    beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
    {ok, _} = beamtalk_workspace_edit_executor:start_link(),
    Fixture.

teardown_with_changelog_and_executor(Fixture) ->
    beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
    stop_class('Bt5824Late'),
    teardown_with_changelog(Fixture).

%% An edit to a site's class that lands while the revert of an ordinary
%% class's rename waits for the writer is refused by the drift check,
%% and kept.
ordinary_class_rename_revert_checks_sites_under_lock_test_() ->
    {setup, fun setup_with_changelog_and_executor/0, fun teardown_with_changelog_and_executor/1,
        fun ordinary_class_rename_revert_checks_sites_under_lock/1}.

ordinary_class_rename_revert_checks_sites_under_lock(_Fixture) ->
    _ = beamtalk_class_refactor:classRenameTo(widget_class_object(), 'Bt3278WidgetRenamed'),
    Renamed = beamtalk_workspace_meta:get_class_source(<<"Bt3278WidgetUser">>),
    %% Same length, so only the drift check, not the offsets, can tell.
    Edited = iolist_to_binary(
        string:replace(Renamed, <<"Bt3278WidgetRenamed">>, <<"Bt5824OtherClass001">>, leading)
    ),
    Outcome = revert_while_edited(
        <<"Bt3278WidgetUser">>,
        Edited,
        fun() ->
            beamtalk_workspace_interface_primitives:revert_method(
                <<"Bt3278WidgetRenamed">>, <<"rename-class">>
            )
        end
    ),
    [
        ?_assertMatch(
            {error, #beamtalk_error{
                details = #{reason := {revert_site_drifted, <<"Bt3278WidgetUser">>, _}}
            }},
            Outcome
        ),
        ?_assertNotEqual(undefined, beamtalk_class_registry:whereis_class('Bt3278WidgetRenamed')),
        ?_assertEqual(undefined, beamtalk_class_registry:whereis_class('Bt3278Widget')),
        ?_assertEqual(
            Edited,
            unicode:characters_to_binary(
                beamtalk_workspace_meta:get_class_source(<<"Bt3278WidgetUser">>)
            )
        ),
        ?_assertEqual(1, length(beamtalk_workspace_changelog:active_entries()))
    ].

%% The same for the revert of a `'rename-method'` entry.
rename_method_revert_checks_sites_under_lock_test_() ->
    {setup, fun setup_with_changelog_and_executor/0, fun teardown_with_changelog_and_executor/1,
        fun rename_method_revert_checks_sites_under_lock/1}.

rename_method_revert_checks_sites_under_lock(_Fixture) ->
    _ = beamtalk_selector_refactor:classRenameSelector(widget_class_object(), greet, hello),
    Renamed = beamtalk_workspace_meta:get_class_source(<<"Bt3278Widget">>),
    Edited = iolist_to_binary(string:replace(Renamed, <<"hello">>, <<"hellp">>, leading)),
    Outcome = revert_while_edited(
        <<"Bt3278Widget">>,
        Edited,
        fun() ->
            beamtalk_workspace_interface_primitives:revert_method(
                <<"Bt3278Widget">>, <<"hello">>, instance
            )
        end
    ),
    [
        ?_assertMatch(
            {error, #beamtalk_error{
                details = #{reason := {revert_site_drifted, <<"Bt3278Widget">>, _}}
            }},
            Outcome
        ),
        ?_assertEqual(
            Edited,
            unicode:characters_to_binary(
                beamtalk_workspace_meta:get_class_source(<<"Bt3278Widget">>)
            )
        ),
        ?_assertEqual(1, length(beamtalk_workspace_changelog:active_entries()))
    ].

%% A class that gains a reference to an ordinary class while that class's
%% rename waits for the writer is found by the rename (its sites are discovered
%% inside the edit, the load having been queued first) and rewritten.
ordinary_class_rename_discovers_sites_under_lock_test_() ->
    {setup, fun setup_with_changelog_and_executor/0, fun teardown_with_changelog_and_executor/1,
        fun ordinary_class_rename_discovers_sites_under_lock/1}.

ordinary_class_rename_discovers_sites_under_lock(#{proj_dir := ProjDir}) ->
    Holder = hold_edit(<<"Bt3278WidgetUser">>),
    ClassObj = widget_class_object(),
    LatePath = filename:join(ProjDir, "bt5824_late.bt"),
    ok = file:write_file(
        LatePath,
        <<
            "Value subclass: Bt5824Late\n"
            "  makeLate -> Bt3278Widget => Bt3278Widget new"
        >>
    ),
    try
        Loader = spawn_tagged(bt5824_loaded, fun() ->
            beamtalk_repl_loader:handle_load(
                LatePath, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
            )
        end),
        ok = await_queued(Loader),
        Renamer = spawn_tagged(bt5824_renamed, fun() ->
            try beamtalk_class_refactor:classRenameTo(ClassObj, 'Bt3278WidgetRenamed') of
                Renamed -> {returned, Renamed}
            catch
                error:Raised -> {raised, Raised}
            end
        end),
        ok = await_queued(Renamer)
    after
        Holder ! release
    end,
    {ok, _, _} = receive_tagged(bt5824_loaded),
    Outcome = receive_tagged(bt5824_renamed),
    LateSource = unicode:characters_to_binary(
        beamtalk_workspace_meta:get_class_source(<<"Bt5824Late">>)
    ),
    [
        ?_assertMatch({returned, {?BT_CLASS_OBJECT_TAG, 'Bt3278WidgetRenamed'}}, Outcome),
        ?_assertEqual(
            <<
                "Value subclass: Bt5824Late\n"
                "  makeLate -> Bt3278WidgetRenamed => Bt3278WidgetRenamed new"
            >>,
            LateSource
        )
    ].

%%====================================================================
%% BT-5829: the collision check runs inside the rename's edit. A class loaded
%% under the new name before the rename's turn is refused, not overwritten.
%% Before the fix the check ran once, before the rename's turn, and the rename
%% installed the renamed class over the one just loaded.
%%====================================================================

rename_refuses_a_class_loaded_under_the_new_name_meanwhile_test_() ->
    {setup, fun setup_with_changelog_and_executor/0,
        fun(Fixture) ->
            stop_class('Bt5829WidgetZed'),
            teardown_with_changelog_and_executor(Fixture)
        end,
        fun rename_refuses_a_class_loaded_under_the_new_name_meanwhile/1}.

rename_refuses_a_class_loaded_under_the_new_name_meanwhile(#{proj_dir := ProjDir}) ->
    %% The load of the new name is queued before the rename, so it lands first.
    Holder = hold_edit(<<"Bt3278WidgetUser">>),
    ClassObj = widget_class_object(),
    ZedPath = filename:join(ProjDir, "bt5829_widget_zed.bt"),
    ok = file:write_file(ZedPath, <<"Value subclass: Bt5829WidgetZed\n  zed => 1">>),
    try
        Loader = spawn_tagged(bt5829_loaded, fun() ->
            beamtalk_repl_loader:handle_load(
                ZedPath, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
            )
        end),
        ok = await_queued(Loader),
        Renamer = spawn_tagged(bt5829_renamed, fun() ->
            try beamtalk_class_refactor:classRenameTo(ClassObj, 'Bt5829WidgetZed') of
                Renamed -> {returned, Renamed}
            catch
                error:Raised -> {raised, Raised}
            end
        end),
        ok = await_queued(Renamer)
    after
        Holder ! release
    end,
    {ok, _, _} = receive_tagged(bt5829_loaded),
    Outcome = receive_tagged(bt5829_renamed),
    [
        ?_assertMatch(
            {raised, #{error := #beamtalk_error{kind = class_already_exists}}}, Outcome
        ),
        %% Nothing moved: the class keeps its name and the loaded class keeps
        %% its own method.
        ?_assertNotEqual(undefined, beamtalk_class_registry:whereis_class('Bt3278Widget')),
        ?_assert(
            beamtalk_class_registry:class_object_from_pid(
                beamtalk_class_registry:whereis_class('Bt5829WidgetZed')
            ) =/= undefined
        ),
        ?_assertMatch(
            {ok, 1, _, _, _},
            beamtalk_repl_eval:do_eval(
                "Bt5829WidgetZed new zed", beamtalk_repl_state:new()
            )
        ),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries())
    ].

%% The revert of a `'rename-class'` entry refuses, before anything changes,
%% when a class was loaded under the name it would restore. Before the fix it
%% installed the class back over that one.
rename_revert_refuses_a_class_loaded_under_the_old_name_test_() ->
    {setup, fun setup_with_changelog_and_executor/0, fun teardown_with_changelog_and_executor/1,
        fun rename_revert_refuses_a_class_loaded_under_the_old_name/1}.

rename_revert_refuses_a_class_loaded_under_the_old_name(_Fixture) ->
    _ = beamtalk_class_refactor:classRenameTo(widget_class_object(), 'Bt3278WidgetRenamed'),
    %% A class with no source file, so the revert's sites still resolve and
    %% only the collision check can refuse it.
    {_, TakenPid} = register_dynamic_class('Bt3278Widget'),
    Outcome = beamtalk_workspace_interface_primitives:revert_method(
        <<"Bt3278WidgetRenamed">>, <<"rename-class">>
    ),
    [
        ?_assertMatch({error, #beamtalk_error{}}, Outcome),
        ?_assertNotEqual(
            nomatch,
            binary:match(
                iolist_to_binary(io_lib:format("~p", [Outcome])), <<"class_already_exists">>
            )
        ),
        ?_assertNotEqual(undefined, beamtalk_class_registry:whereis_class('Bt3278WidgetRenamed')),
        ?_assertEqual(TakenPid, beamtalk_class_registry:whereis_class('Bt3278Widget')),
        ?_assertEqual(1, length(beamtalk_workspace_changelog:active_entries()))
    ].

%%====================================================================
%% BT-5844: a Beamtalk `ClassBuilder` registration is an edit of the single
%% writer that never waits long: queued behind a running rename it is refused
%% with the busy error once its deadline passes. A registration of a name a
%% rename holds as its new name then cannot land between the rename's collision
%% check and its install, nor overwrite the class the rename installs. Before
%% the fix it queued nowhere: it registered at once, and the rename was refused
%% as a collision.
%%====================================================================

class_builder_registration_refused_while_a_rename_holds_the_name_test_() ->
    {setup,
        fun() ->
            %% The refused `register` leaves its `ClassBuilder` actor running; it
            %% would show up in later modules' `bottlenecks` scans (BT-5864).
            Fixture = setup_with_changelog_and_executor(),
            ok = application:set_env(beamtalk_workspace, registration_deadline_ms, 200),
            ok = beamtalk_test_class:snapshot_instances(?FUNCTION_NAME),
            Fixture
        end,
        fun(Fixture) ->
            stop_class('Bt3278WidgetAaa'),
            application:unset_env(beamtalk_workspace, registration_deadline_ms),
            ok = beamtalk_test_class:stop_instances_since(?FUNCTION_NAME),
            teardown_with_changelog_and_executor(Fixture)
        end,
        fun class_builder_registration_refused_while_a_rename_holds_the_name/1}.

class_builder_registration_refused_while_a_rename_holds_the_name(_Fixture) ->
    %% A running edit holds the writer; the rename queues behind it, and the
    %% registration queues behind the rename, past its deadline.
    Holder = hold_edit(<<"Bt3278WidgetUser">>),
    ClassObj = widget_class_object(),
    Renamer = spawn_tagged(bt5844_renamed, fun() ->
        try beamtalk_class_refactor:classRenameTo(ClassObj, 'Bt3278WidgetAaa') of
            Renamed -> {returned, Renamed}
        catch
            error:Raised -> {raised, Raised}
        end
    end),
    Built =
        try
            ok = await_queued(Renamer),
            beamtalk_repl_eval:do_eval(
                "Object classBuilder name: #Bt3278WidgetAaa; register",
                beamtalk_repl_state:new()
            )
        after
            Holder ! release
        end,
    Outcome = receive_tagged(bt5844_renamed),
    [
        %% Refused at its deadline, not registered: the eval is an error.
        ?_assertNotMatch({ok, _, _, _, _}, Built),
        ?_assertNotEqual(
            nomatch, string:find(io_lib:format("~p", [Built]), "being changed by another edit")
        ),
        %% The rename went through, and the class it installed is the widget.
        ?_assertMatch({returned, {?BT_CLASS_OBJECT_TAG, 'Bt3278WidgetAaa'}}, Outcome),
        ?_assertMatch(
            {ok, _, _, _, _},
            beamtalk_repl_eval:do_eval(
                "Bt3278WidgetAaa new greet", beamtalk_repl_state:new()
            )
        )
    ].

%% An edit to the class whose selector is being renamed, landing while the
%% rename waits for the writer, is seen by the rename: its sites are found
%% inside the edit, so the new selector goes where the old one now is. Before
%% the fix the spans were found before the rename's turn, and the splice landed
%% at the old offsets in the edited source.
rename_selector_discovers_sites_under_lock_test_() ->
    {setup, fun setup_with_changelog_and_executor/0, fun teardown_with_changelog_and_executor/1,
        fun rename_selector_discovers_sites_under_lock/1}.

rename_selector_discovers_sites_under_lock(_Fixture) ->
    %% One more byte before `greet`, so the old span is off by one.
    Edited = <<
        "Value subclass: Bt3278Widget\n"
        "\n"
        "  greet -> String => \"hi\""
    >>,
    ClassObj = widget_class_object(),
    Holder = hold_edit(<<"Bt3278Widget">>),
    try
        Renamer = spawn_tagged(bt5824_selector_renamed, fun() ->
            try beamtalk_selector_refactor:classRenameSelector(ClassObj, greet, hello) of
                Renamed -> {returned, Renamed}
            catch
                error:Raised -> {raised, Raised}
            end
        end),
        ok = await_queued(Renamer),
        ok = run_in_holder(Holder, fun() ->
            beamtalk_repl_loader_support:store_class_source(
                <<"Bt3278Widget">>, unicode:characters_to_list(Edited)
            )
        end)
    after
        Holder ! release
    end,
    Outcome = receive_tagged(bt5824_selector_renamed),
    [
        ?_assertMatch({returned, _}, Outcome),
        ?_assertEqual(
            <<
                "Value subclass: Bt3278Widget\n"
                "\n"
                "  hello -> String => \"hi\""
            >>,
            unicode:characters_to_binary(
                beamtalk_workspace_meta:get_class_source(<<"Bt3278Widget">>)
            )
        )
    ].

%% Run `Revert` in another process while a running edit holds the writer; once
%% `Revert` is queued behind it, store `Edited` as that class's source inside
%% the running edit, then let it finish. Answers what `Revert` returned.
revert_while_edited(ClassNameBin, Edited, Revert) ->
    Holder = hold_edit(ClassNameBin),
    Reverter = spawn_tagged(reverted, Revert),
    try
        ok = await_queued(Reverter),
        ok = run_in_holder(Holder, fun() ->
            beamtalk_repl_loader_support:store_class_source(
                ClassNameBin, unicode:characters_to_list(Edited)
            )
        end)
    after
        Holder ! release
    end,
    receive_tagged(reverted).

%% A running edit of the executor (touching `ClassNameBin`) until sent
%% `release`. Answers the pid of the edit's job; `run_in_holder/2` runs a
%% function in it, inside the edit.
hold_edit(ClassNameBin) ->
    Parent = self(),
    _ = spawn_link(fun() ->
        beamtalk_workspace_edit_executor:run(#{keys => [ClassNameBin]}, fun() ->
            Parent ! {holding, self()},
            holder_loop()
        end)
    end),
    receive
        {holding, Job} -> Job
    after 10000 -> error(hold_timeout)
    end.

holder_loop() ->
    receive
        {run, From, Ref, Fun} ->
            From ! {Ref, Fun()},
            holder_loop();
        release ->
            ok
    end.

run_in_holder(Holder, Fun) ->
    Ref = make_ref(),
    Holder ! {run, self(), Ref, Fun},
    receive
        {Ref, Result} -> Result
    after 10000 -> error(holder_timeout)
    end.

%% Run `Fun` in a linked process and send its result back as `{Tag, Result}`.
spawn_tagged(Tag, Fun) ->
    Parent = self(),
    spawn_link(fun() -> Parent ! {Tag, Fun()} end).

%% Block until `Pid`'s edit is queued behind the running one.
await_queued(Pid) ->
    beamtalk_test_wait:until(fun() ->
        lists:member(Pid, beamtalk_workspace_edit_executor:queued())
    end).

receive_tagged(Tag) ->
    receive
        {Tag, Result} -> Result
    after 60000 -> error({timeout, Tag})
    end.

stop_class(ClassName) ->
    case beamtalk_class_registry:whereis_class(ClassName) of
        undefined -> ok;
        Pid -> beamtalk_test_proc:stop(Pid)
    end.

%%====================================================================
%% ADR 0114 Phase 4: `revert_rename_sites/2`
%% has the SAME dynamic-class ordering hazard `do_rename_and_rewrite/5` was
%% fixed for on PR #3523 (see that function's own doc, mirrored above) —
%% except in reverse. A dynamic class's identity restore
%% (`finish_rename_revert/1` -> `beamtalk_object_class:rename/2`) is a
%% separate mutation from its reference-site reversal (no definition site
%% of its own to fold into the same `rewrite_sites/2` transaction). Splicing
%% the reference sites back FIRST and restoring identity SECOND — the order
%% that is correct for an ordinary class — would leave those sites pointing
%% at a name nothing answers to if the identity restore then failed, with
%% no way to retry (the sites are already spliced, so `verify_current_
%% spans/1`'s drift check refuses a second attempt). Fixed the same way:
%% validate the splice first (non-mutating), restore identity second,
%% splice last. Reuses `setup_dynamic_with_reference/0`'s exact fixture
%% (a dynamic class referenced by an in-project file) plus a real
%% ChangeLog, and asserts the ordering itself via call tracing — same
%% happy-path-tracing approach as the forward-rename test above, for the
%% same reason (forcing the identity-restore failure deterministically
%% through the full revert call chain isn't practical here either).
%%====================================================================

setup_dynamic_with_reference_and_changelog() ->
    Fixture = setup_dynamic_with_reference(),
    Fixture#{changelog_ws => beamtalk_test_fs:start_changelog_workspace()}.

teardown_dynamic_with_reference_and_changelog(#{changelog_ws := Ws} = Fixture) ->
    beamtalk_test_fs:stop_changelog_workspace(Ws),
    teardown_dynamic_with_reference(Fixture).

dynamic_class_rename_revert_orders_identity_move_before_reference_rewrite_test_() ->
    {setup, fun setup_dynamic_with_reference_and_changelog/0,
        fun teardown_dynamic_with_reference_and_changelog/1,
        fun dynamic_class_rename_revert_orders_identity_move_before_reference_rewrite/1}.

dynamic_class_rename_revert_orders_identity_move_before_reference_rewrite(#{class_obj := ClassObj}) ->
    _ = beamtalk_class_refactor:classRenameTo(ClassObj, 'Bt3278DynRenamed'),
    [Entry] = beamtalk_workspace_changelog:entries(),
    'rename-class' = beamtalk_workspace_changelog:entry_kind(Entry),

    Self = self(),
    Worker = spawn(fun() ->
        receive
            go ->
                Result = beamtalk_workspace_interface_primitives:revert_method(
                    <<"Bt3278DynRenamed">>, <<"rename-class">>
                ),
                Self ! {bt3278_revert_reorder_result, Result}
        end
    end),
    1 = erlang:trace(Worker, true, [call, {tracer, Self}]),
    1 = erlang:trace_pattern({beamtalk_repl_loader_rewrite, validate_sites, 2}, true, [local]),
    1 = erlang:trace_pattern({beamtalk_object_class, rename, 2}, true, [global]),
    1 = erlang:trace_pattern({beamtalk_repl_loader_rewrite, rewrite_sites, 2}, true, [local]),
    Worker ! go,
    Result =
        begin
            ?awaitMessage({bt3278_revert_reorder_result, R}),
            R
        end,
    _ = erlang:trace_pattern({beamtalk_repl_loader_rewrite, validate_sites, 2}, false, [local]),
    _ = erlang:trace_pattern({beamtalk_object_class, rename, 2}, false, [global]),
    _ = erlang:trace_pattern({beamtalk_repl_loader_rewrite, rewrite_sites, 2}, false, [local]),
    (try
        erlang:trace(Worker, false, [call])
    catch
        error:badarg -> ok
    end),
    CallOrder = bt3278_drain_revert_call_order(),
    [
        ?_assertMatch({ok, _}, Result),
        %% The old name is live again; the new name is gone.
        ?_assertMatch(P when is_pid(P), beamtalk_class_registry:whereis_class('Bt3278DynSource')),
        ?_assertEqual(undefined, beamtalk_class_registry:whereis_class('Bt3278DynRenamed')),
        %% The reference site was reverted too, and is genuinely live.
        ?_assertEqual(
            dyn_user_source(),
            unicode:characters_to_binary(
                beamtalk_workspace_meta:get_class_source(<<"Bt3278DynUser">>)
            )
        ),
        ?_assertMatch(
            {ok, _, _, _, _},
            beamtalk_repl_eval:do_eval(
                "Bt3278DynUser new makeThing class name",
                beamtalk_repl_state:new()
            )
        ),
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries()),
        %% Validate (non-mutating) THEN the identity move THEN the reference
        %% splice — the reverse-of-forward ordering this fix establishes.
        ?_assertEqual([validate_sites, rename, rewrite_sites], CallOrder)
    ].

bt3278_drain_revert_call_order() ->
    bt3278_drain_revert_call_order([]).

bt3278_drain_revert_call_order(Acc) ->
    receive
        {trace, _Pid, call, {beamtalk_repl_loader_rewrite, validate_sites, _Args}} ->
            bt3278_drain_revert_call_order([validate_sites | Acc]);
        {trace, _Pid, call, {beamtalk_object_class, rename, _Args}} ->
            bt3278_drain_revert_call_order([rename | Acc]);
        {trace, _Pid, call, {beamtalk_repl_loader_rewrite, rewrite_sites, _Args}} ->
            bt3278_drain_revert_call_order([rewrite_sites | Acc])
    after 200 ->
        lists:reverse(Acc)
    end.

%%====================================================================
%% BT-6544: what names the renamed class follows it. After `renameTo:` the
%% class's subclasses (direct and transitive), its `uses:` list and each
%% subclass's superclass answer for the new name, for an ordinary (compiled,
%% in-project) class and for a dynamic (`ClassBuilder`) one. All three
%% user-facing flows (the REPL `:rename-class` command, LSP rename and the MCP
%% rename tool) send the workspace's `rename-class` op, which is
%% `classRenameTo/2`, so these two cases cover them.
%%====================================================================

bt6544_base_source() ->
    <<
        "Value subclass: Bt6544Base\n"
        "  uses: Comparable\n"
        "  field: level :: Integer = 0\n\n"
        "  < other -> Boolean => self.level < other level"
    >>.

bt6544_mid_source() ->
    <<"Bt6544Base subclass: Bt6544Mid\n  extra -> Integer => 1">>.

bt6544_leaf_source() ->
    <<"Bt6544Mid subclass: Bt6544Leaf\n  more -> Integer => 2">>.

setup_bt6544_ordinary() ->
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    beamtalk_test_boot:compiler(),
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    ProjDir = filename:join(beamtalk_test_fs:base_dir(), "bt-6544-" ++ beamtalk_test_unique:id()),
    ok = filelib:ensure_path(ProjDir),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => <<"bt6544_ordinary_ws">>,
        project_path => list_to_binary(ProjDir),
        created_at => erlang:system_time(second),
        mode => run
    }),
    beamtalk_compiler_server:clear_classes(),
    lists:foreach(
        fun({File, Source}) ->
            Path = filename:join(ProjDir, File),
            ok = file:write_file(Path, Source),
            {ok, _, _} = beamtalk_repl_loader:handle_load(
                Path, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
            )
        end,
        [
            {"bt6544_base.bt", bt6544_base_source()},
            {"bt6544_mid.bt", bt6544_mid_source()},
            {"bt6544_leaf.bt", bt6544_leaf_source()}
        ]
    ),
    #{proj_dir => ProjDir}.

setup_bt6544_dynamic() ->
    Fixture = setup_dynamic_with_reference(),
    {ok, _} = beamtalk_class_registrar:register('Bt6544DynMid', #{
        superclass => 'Bt3278DynSource', instance_methods => #{}
    }),
    {ok, _} = beamtalk_class_registrar:register('Bt6544DynLeaf', #{
        superclass => 'Bt6544DynMid', instance_methods => #{}
    }),
    %% A dynamic class's `uses:` list, as a define that carries one registers it.
    ok = beamtalk_protocol_registry:register_uses('Bt3278DynSource', ['Comparable']),
    Fixture.

teardown_bt6544(Fixture) ->
    lists:foreach(fun stop_class/1, [
        'Bt6544Leaf',
        'Bt6544Mid',
        'Bt6544Base',
        'Bt6544Renamed',
        'Bt6544DynLeaf',
        'Bt6544DynMid'
    ]),
    lists:foreach(fun beamtalk_protocol_registry:unregister_uses/1, [
        'Bt6544Base', 'Bt6544Renamed', 'Bt3278DynSource', 'Bt3278DynRenamed'
    ]),
    case Fixture of
        #{class_obj := _} ->
            teardown_dynamic_with_reference(Fixture);
        _ ->
            ok = beamtalk_workspace_callback:unregister(),
            ok = beamtalk_capability:clear(),
            beamtalk_test_proc:stop_registered(beamtalk_workspace_meta)
    end.

bt6544_ordinary_rename_carries_subclasses_and_uses_test_() ->
    {setup, fun setup_bt6544_ordinary/0, fun teardown_bt6544/1, fun(_) ->
        Base = beamtalk_class_registry:class_object_from_pid(
            beamtalk_class_registry:whereis_class('Bt6544Base')
        ),
        Renamed = beamtalk_class_refactor:classRenameTo(Base, 'Bt6544Renamed'),
        bt6544_follows('Bt6544Base', 'Bt6544Renamed', Renamed, 'Bt6544Mid', 'Bt6544Leaf')
    end}.

bt6544_dynamic_rename_carries_subclasses_and_uses_test_() ->
    {setup, fun setup_bt6544_dynamic/0, fun teardown_bt6544/1, fun(#{class_obj := ClassObj}) ->
        Renamed = beamtalk_class_refactor:classRenameTo(ClassObj, 'Bt3278DynRenamed'),
        bt6544_follows(
            'Bt3278DynSource', 'Bt3278DynRenamed', Renamed, 'Bt6544DynMid', 'Bt6544DynLeaf'
        )
    end}.

bt6544_follows(Old, New, Renamed, Mid, Leaf) ->
    Names = fun(Objs) -> lists:sort([beamtalk_class_object:name(O) || O <- Objs]) end,
    MidPid = beamtalk_class_registry:whereis_class(Mid),
    [
        ?_assertMatch({?BT_CLASS_OBJECT_TAG, New}, Renamed),
        ?_assertEqual([Mid], Names(beamtalk_behaviour_intrinsics:classSubclasses(Renamed))),
        ?_assertEqual(
            [Leaf, Mid], Names(beamtalk_behaviour_intrinsics:classAllSubclasses(Renamed))
        ),
        ?_assertEqual(['Comparable'], beamtalk_behaviour_intrinsics:classUsedProtocols(Renamed)),
        ?_assertEqual([], beamtalk_protocol_registry:used_protocols(Old)),
        ?_assertEqual(New, beamtalk_object_class_read:superclass_safe(MidPid)),
        ?_assert(beamtalk_class_registry:inherits_from(Leaf, New))
    ].
