%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_behaviour_intrinsics_rename_selector_tests).

-moduledoc """
Integration tests for `beamtalk_selector_refactor:classRenameSelector/3`
and `classRenameSelectorIfAbsent/4` (ADR 0114 Phase 3) against real,
in-project fixture graphs.

Mirrors `beamtalk_behaviour_intrinsics_rename_to_tests.erl`'s fixture
pattern exactly (real `.bt` files on disk, loaded through the real
file-compile path so `beamtalk_xref`'s senders/implementors indexes are
actually populated — `senders_of/1`/`implementors_of/1` only see what was
compiled, not hand-constructed maps). Each scenario below uses its own
`Bt3279<Scenario>*` class-name prefix so the scenarios never share
xref/registry state.

## Scenarios

- `rename_selector_success_test_`: the basic happy path — an unoverridden
  selector with self-sends inside its own defining class AND a subclass;
  both confirmed and rewritten, in-memory dispatch to the new name works.
- `rename_selector_cross_hierarchy_test_`: an UNRELATED class (no
  inheritance relation) self-sending the same selector name lands in
  `candidate_sites`, never `sites`.
- `rename_selector_override_family_test_`: a subclass overriding the
  renamed selector, with a further subclass sending `self` to it — the
  whole override family is renamed and every self send in the subclass tree
  is confirmed (BT-5888).
- `rename_selector_read_only_override_test_`: an override in a dependency
  class refuses the whole rename, changing nothing.
- `rename_selector_collision_test_`: `NewSelector` already locally defined
  raises with the ADR's exact hint text.
- `rename_selector_if_absent_test_`: the `ifAbsent:` escape hatch runs its
  block when `OldSelector` is absent, without touching the class.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%====================================================================
%% Shared harness (mirrors beamtalk_behaviour_intrinsics_rename_to_tests.erl)
%%====================================================================

start_fixture(Prefix, Files) ->
    %% ADR 0129: workspace-only operations (rename/remove/revert) refuse with
    %% `no_workspace` unless this node records a workspace capability.
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    %% BT-4792: the runtime reaches the workspace pipeline through this callback.
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    beamtalk_test_boot:compiler(),
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    Unique = beamtalk_test_unique:id(),
    ProjDir = filename:join(beamtalk_test_fs:base_dir(), Prefix ++ "-" ++ Unique),
    ok = filelib:ensure_path(ProjDir),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => list_to_binary(Prefix ++ "_ws"),
        project_path => list_to_binary(ProjDir),
        created_at => erlang:system_time(second),
        mode => run
    }),
    beamtalk_compiler_server:clear_classes(),
    State0 = beamtalk_repl_state:new(),
    lists:foreach(
        fun({FileName, Source}) ->
            Path = filename:join(ProjDir, FileName),
            ok = file:write_file(Path, Source),
            {ok, _Classes, _State} = beamtalk_repl_loader:handle_load(
                Path, State0, beamtalk_repl_compiler:build_class_indexes()
            )
        end,
        Files
    ),
    #{proj_dir => ProjDir}.

%% `purge_class/1` is a call to the named xref server and exits `noproc` when an
%% earlier suite stopped it; its rows are gone with the server then.
purge_xref_rows(ClassName) ->
    case whereis(beamtalk_xref) of
        undefined -> ok;
        _ -> beamtalk_xref:purge_class(ClassName)
    end.

stop_classes(ClassNames) ->
    lists:foreach(
        fun(ClassName) ->
            beamtalk_test_class:stop(ClassName),
            %% The fixture's classes were indexed in the xref server; leaving
            %% their rows makes `implementors_of/1` in a later suite list them
            %% (BT-4934).
            purge_xref_rows(ClassName)
        end,
        ClassNames
    ),
    beamtalk_test_class:unload_unused().

stop_meta() ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear(),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta).

class_object(ClassName) ->
    beamtalk_class_object:new(ClassName).

tracked_source(ClassNameBin) ->
    unicode:characters_to_binary(beamtalk_workspace_meta:get_class_source(ClassNameBin)).

%%====================================================================
%% The override-then-call-`super` idiom (review finding on PR #3529, round
%% 3): a `super` send inside the class being renamed reaches an ancestor's
%% same-named method, so the class overrides it. BT-5895 refuses that rename
%% (the LSP's rule: renaming only the override would detach it from the
%% ancestor's callers), so nothing changes. Before BT-5895 the definition was
%% renamed and the `super` send left as a candidate.
%%====================================================================

super_in_self_grandbase_source() ->
    <<
        "Value subclass: Bt3279SuperInSelfGrandBase\n"
        "  bump -> String => \"grand-bump\""
    >>.

super_in_self_base_source() ->
    <<
        "Bt3279SuperInSelfGrandBase subclass: Bt3279SuperInSelfBase\n"
        "  bump -> String => super bump"
    >>.

rename_selector_super_in_self_test_() ->
    {setup, fun setup_super_in_self/0, fun teardown_super_in_self/1,
        fun rename_selector_super_in_self/1}.

setup_super_in_self() ->
    Fixture = start_fixture("bt3279-superinself", [
        {"bt3279_superinself_grandbase.bt", super_in_self_grandbase_source()},
        {"bt3279_superinself_base.bt", super_in_self_base_source()}
    ]),
    start_changelog(Fixture).

teardown_super_in_self(Fixture) ->
    stop_changelog(Fixture),
    stop_classes(['Bt3279SuperInSelfGrandBase', 'Bt3279SuperInSelfBase']),
    stop_meta().

rename_selector_super_in_self(_Fixture) ->
    Message = fill_refusal(<<"ancestor_override_template">>, [
        {<<"{old}">>, <<"bump">>},
        {<<"{class}">>, <<"Bt3279SuperInSelfBase">>},
        {<<"{ancestor}">>, <<"Bt3279SuperInSelfGrandBase">>}
    ]),
    [
        ?_test(
            ?assertBtErrorMessage(
                runtime_error,
                'Bt3279SuperInSelfBase',
                _,
                {beamtalk_string, Message},
                beamtalk_selector_refactor:classRenameSelector(
                    class_object('Bt3279SuperInSelfBase'), bump, boost
                )
            )
        ),
        %% Nothing was changed, in either class.
        ?_assertEqual(
            super_in_self_base_source(), tracked_source(<<"Bt3279SuperInSelfBase">>)
        ),
        ?_assertEqual(
            super_in_self_grandbase_source(),
            tracked_source(<<"Bt3279SuperInSelfGrandBase">>)
        ),
        ?_assertEqual([], beamtalk_workspace_changelog:entries())
    ].

%%====================================================================
%% Happy path: unoverridden selector, self-sends in the defining class AND
%% a subclass — both confirmed, rewritten, and live post-rename.
%%====================================================================

happy_base_source() ->
    <<
        "Value subclass: Bt3279HappyBase\n"
        "  bump -> String => \"bumped\"\n"
        "  increment -> String => self bump"
    >>.

happy_sub_source() ->
    <<
        "Bt3279HappyBase subclass: Bt3279HappySub\n"
        "  extra -> String => self bump"
    >>.

rename_selector_success_test_() ->
    {setup, fun setup_happy/0, fun teardown_happy/1, fun rename_selector_success/1}.

setup_happy() ->
    start_fixture("bt3279-happy", [
        {"bt3279_happy_base.bt", happy_base_source()},
        {"bt3279_happy_sub.bt", happy_sub_source()}
    ]).

teardown_happy(_Fixture) ->
    stop_classes(['Bt3279HappyBase', 'Bt3279HappySub']),
    stop_meta().

rename_selector_success(_Fixture) ->
    Result = beamtalk_selector_refactor:classRenameSelector(
        class_object('Bt3279HappyBase'), bump, boost
    ),
    [
        %% Method rename never changes the class's own identity.
        ?_assertMatch({?BT_CLASS_OBJECT_TAG, 'Bt3279HappyBase'}, Result),
        %% Definition site rewritten (own class).
        ?_assertEqual(
            <<
                "Value subclass: Bt3279HappyBase\n"
                "  boost -> String => \"bumped\"\n"
                "  increment -> String => self boost"
            >>,
            tracked_source(<<"Bt3279HappyBase">>)
        ),
        %% Confirmed reference site: the subclass's own self-send.
        ?_assertEqual(
            <<
                "Bt3279HappyBase subclass: Bt3279HappySub\n"
                "  extra -> String => self boost"
            >>,
            tracked_source(<<"Bt3279HappySub">>)
        ),
        %% Genuinely live: the recompiled+hot-reloaded subclass now
        %% dispatches its self-send under the new name.
        ?_assertMatch(
            {ok, _, _, _, _},
            beamtalk_repl_eval:do_eval(
                "Bt3279HappySub new extra", beamtalk_repl_state:new()
            )
        )
    ].

%%====================================================================
%% ADR 0114 Phase 4: `Workspace changes revert:` undoes a pending
%% `'rename-method'` entry — restores the original selector everywhere,
%% including the SAME-CLASS multi-site case (`Bt3279HappyBase`'s own
%% definition PLUS its own self-send inside `increment`, both rewritten
%% within the ONE `Bt3279HappyBase` class-group — exactly the shape
%% `beamtalk_repl_loader_rewrite:current_spans_for_group/1`'s cumulative-offset math
%% exists to get right, since `bump` (4 chars) -> `boost` (5 chars) shifts
%% everything after the first site by +1), plus the subclass's own confirmed
%% sender site.
%%====================================================================

setup_happy_with_changelog() ->
    Fixture = setup_happy(),
    Fixture#{changelog_ws => beamtalk_test_fs:start_changelog_workspace()}.

teardown_happy_with_changelog(#{changelog_ws := Ws} = Fixture) ->
    beamtalk_test_fs:stop_changelog_workspace(Ws),
    teardown_happy(Fixture).

rename_selector_revert_test_() ->
    {setup, fun setup_happy_with_changelog/0, fun teardown_happy_with_changelog/1,
        fun rename_selector_revert/1}.

rename_selector_revert(_Fixture) ->
    _ = beamtalk_selector_refactor:classRenameSelector(
        class_object('Bt3279HappyBase'), bump, boost
    ),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(
        <<"Bt3279HappyBase">>, <<"boost">>, instance
    ),
    [
        ?_assertMatch({ok, _}, RevertResult),
        %% Both the definition AND the same-class self-send restored.
        ?_assertEqual(happy_base_source(), tracked_source(<<"Bt3279HappyBase">>)),
        %% The subclass's own confirmed sender site restored too.
        ?_assertEqual(happy_sub_source(), tracked_source(<<"Bt3279HappySub">>)),
        %% No active entry remains — revert retired the original one.
        ?_assertEqual([], beamtalk_workspace_changelog:active_entries()),
        %% Genuinely live: the subclass's self-send dispatches under the
        %% original selector again.
        ?_assertMatch(
            {ok, _, _, _, _},
            beamtalk_repl_eval:do_eval(
                "Bt3279HappySub new extra", beamtalk_repl_state:new()
            )
        )
    ].

%% Post-flush revert is unsupported by design (ADR 0082/0113/0114:
%% "best-effort, pre-flush semantics only") — same degrade `'rename-class'`/
%% `'remove-class'`/`'remove-method'` revert already have.
rename_selector_revert_after_flush_is_unsupported_test_() ->
    {setup, fun setup_happy_with_changelog/0, fun teardown_happy_with_changelog/1,
        fun rename_selector_revert_after_flush_is_unsupported/1}.

rename_selector_revert_after_flush_is_unsupported(_Fixture) ->
    _ = beamtalk_selector_refactor:classRenameSelector(
        class_object('Bt3279HappyBase'), bump, boost
    ),
    {ok, _Summary} = beamtalk_workspace_flush:flush_including_destructive(),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(
        <<"Bt3279HappyBase">>, <<"boost">>, instance
    ),
    [
        ?_assertMatch({error, #beamtalk_error{}}, RevertResult)
    ].

%% An unrelated edit landing on `Bt3279HappyBase` AFTER the rename but BEFORE
%% the revert (e.g. a separate, independently-issued `compile:source:` patch)
%% must be refused, not silently spliced over — `current_spans_for_group/1`'s
%% cumulative-offset math assumes nothing else touched the class in between,
%% and `verify_current_spans/1` is the check that catches a violation of that
%% assumption rather than corrupting the file. The class's tracked source is
%% asserted UNCHANGED afterward — a failed revert must leave the intervening
%% edit intact, not partially applied.
rename_selector_revert_after_intervening_edit_is_refused_test_() ->
    {setup, fun setup_happy_with_changelog/0, fun teardown_happy_with_changelog/1,
        fun rename_selector_revert_after_intervening_edit_is_refused/1}.

rename_selector_revert_after_intervening_edit_is_refused(_Fixture) ->
    _ = beamtalk_selector_refactor:classRenameSelector(
        class_object('Bt3279HappyBase'), bump, boost
    ),
    %% An out-of-band edit to the SAME class the rename touched, landing
    %% while the rename entry sits pending — simulates another session/tool
    %% patching the class independently, without going through revert at all.
    ok = beamtalk_workspace_meta:set_class_source(
        <<"Bt3279HappyBase">>,
        binary_to_list(<<
            "Value subclass: Bt3279HappyBase\n"
            "  boost -> String => \"changed-by-someone-else\"\n"
            "  increment -> String => self boost"
        >>)
    ),
    RevertResult = beamtalk_workspace_interface_primitives:revert_method(
        <<"Bt3279HappyBase">>, <<"boost">>, instance
    ),
    [
        ?_assertMatch({error, #beamtalk_error{}}, RevertResult),
        %% The intervening edit survives untouched — never partially spliced.
        ?_assertEqual(
            <<
                "Value subclass: Bt3279HappyBase\n"
                "  boost -> String => \"changed-by-someone-else\"\n"
                "  increment -> String => self boost"
            >>,
            tracked_source(<<"Bt3279HappyBase">>)
        ),
        %% The original rename entry is still active/pending — a failed
        %% revert never retires it.
        ?_assertEqual(1, length(beamtalk_workspace_changelog:active_entries()))
    ].

%%====================================================================
%% Cross-hierarchy false positive: an unrelated class (no inheritance
%% relation) defining/sending the same selector name lands in
%% `candidate_sites`, never `sites`.
%%====================================================================

xclass_base_source() ->
    <<
        "Value subclass: Bt3279XClassBase\n"
        "  bump -> String => \"bumped\"\n"
        "  increment -> String => self bump"
    >>.

xclass_unrelated_source() ->
    <<
        "Value subclass: Bt3279XClassUnrelated\n"
        "  ping -> String => self bump"
    >>.

rename_selector_cross_hierarchy_test_() ->
    {setup, fun setup_xclass/0, fun teardown_xclass/1, fun rename_selector_cross_hierarchy/1}.

setup_xclass() ->
    Fixture = start_fixture("bt3279-xclass", [
        {"bt3279_xclass_base.bt", xclass_base_source()},
        {"bt3279_xclass_unrelated.bt", xclass_unrelated_source()}
    ]),
    start_changelog(Fixture).

teardown_xclass(Fixture) ->
    stop_changelog(Fixture),
    stop_classes(['Bt3279XClassBase', 'Bt3279XClassUnrelated']),
    stop_meta().

rename_selector_cross_hierarchy(_Fixture) ->
    _ = beamtalk_selector_refactor:classRenameSelector(
        class_object('Bt3279XClassBase'), bump, boost
    ),
    [Entry] = beamtalk_workspace_changelog:entries(),
    CandidateSourceFiles = [
        maps:get(source_file, C)
     || C <- beamtalk_workspace_changelog:entry_candidate_sites(Entry)
    ],
    [
        %% Own definition + own self-send confirmed and rewritten.
        ?_assertEqual(
            <<
                "Value subclass: Bt3279XClassBase\n"
                "  boost -> String => \"bumped\"\n"
                "  increment -> String => self boost"
            >>,
            tracked_source(<<"Bt3279XClassBase">>)
        ),
        %% The unrelated class's self-send is NEVER rewritten...
        ?_assertEqual(
            <<
                "Value subclass: Bt3279XClassUnrelated\n"
                "  ping -> String => self bump"
            >>,
            tracked_source(<<"Bt3279XClassUnrelated">>)
        ),
        %% ...it is reported as a candidate instead.
        ?_assert(
            lists:any(
                fun(F) -> binary:match(F, <<"bt3279_xclass_unrelated">>) =/= nomatch end,
                CandidateSourceFiles
            )
        )
    ].

%%====================================================================
%% A message sent later (ADR 0172): `(self after: ms) bump` goes to `self` in an
%% actor, so it is renamed like `self bump`. In a class that is no actor `after:`
%% is a method like any other, so nothing says where the message goes. Both
%% classes define `bump`; the renames start at either.
%%====================================================================

rename_selector_later_send_test_() ->
    {setup, fun setup_later/0, fun teardown_later/1, fun rename_selector_later_send/1}.

setup_later() ->
    Fixture = start_fixture("bt7317-later", [
        {"bt7317_later_watch.bt", <<
            "Actor subclass: Bt7317LaterWatch\n"
            "  bump -> Integer => 1\n"
            "  start -> Timer => (self after: 60000) bump\n"
            "  other: x => (x after: 1) bump"
        >>},
        {"bt7317_later_night.bt", <<
            "Bt7317LaterWatch subclass: Bt7317LaterNight\n"
            "  begin -> Timer => self after: 60000 |> bump"
        >>},
        {"bt7317_later_clock.bt", later_clock_source()}
    ]),
    start_changelog(Fixture).

later_clock_source() ->
    <<
        "Value subclass: Bt7317LaterClock\n"
        "  after: ms => self\n"
        "  bump => 2\n"
        "  start => (self after: 1) bump"
    >>.

teardown_later(Fixture) ->
    stop_changelog(Fixture),
    stop_classes(['Bt7317LaterNight', 'Bt7317LaterWatch', 'Bt7317LaterClock']),
    stop_meta().

rename_selector_later_send(_Fixture) ->
    _ = beamtalk_selector_refactor:classRenameSelector(
        class_object('Bt7317LaterWatch'), bump, boost
    ),
    [Entry] = beamtalk_workspace_changelog:entries(),
    CandidateFiles = lists:usort([
        filename:basename(maps:get(source_file, C))
     || C <- beamtalk_workspace_changelog:entry_candidate_sites(Entry)
    ]),
    Watch = tracked_source(<<"Bt7317LaterWatch">>),
    Night = tracked_source(<<"Bt7317LaterNight">>),
    ClockBefore = tracked_source(<<"Bt7317LaterClock">>),
    _ = beamtalk_selector_refactor:classRenameSelector(
        class_object('Bt7317LaterClock'), bump, advance
    ),
    [
        ?_assertEqual(
            <<
                "Actor subclass: Bt7317LaterWatch\n"
                "  boost -> Integer => 1\n"
                "  start -> Timer => (self after: 60000) boost\n"
                "  other: x => (x after: 1) bump"
            >>,
            Watch
        ),
        ?_assertEqual(
            <<
                "Bt7317LaterWatch subclass: Bt7317LaterNight\n"
                "  begin -> Timer => self after: 60000 |> boost"
            >>,
            Night
        ),
        ?_assertEqual(later_clock_source(), ClockBefore),
        ?_assertEqual([<<"bt7317_later_clock.bt">>, <<"bt7317_later_watch.bt">>], CandidateFiles),
        %% The other direction: only the definition is certain there.
        ?_assertEqual(
            <<
                "Value subclass: Bt7317LaterClock\n"
                "  after: ms => self\n"
                "  advance => 2\n"
                "  start => (self after: 1) bump"
            >>,
            tracked_source(<<"Bt7317LaterClock">>)
        ),
        ?_assertEqual(Watch, tracked_source(<<"Bt7317LaterWatch">>)),
        ?_assertEqual(Night, tracked_source(<<"Bt7317LaterNight">>))
    ].

%%====================================================================
%% Override family (ADR 0114 § "The whole override family is renamed
%% together", BT-5888): a subclass overrides the renamed selector and a
%% further subclass sends `self` to it. The definition AND the override are
%% renamed, and every self send in the subclass tree is confirmed, including
%% the one in the renamed class itself, so dispatch stays consistent. The
%% same edits the LSP's `plan_selector_rename` makes.
%%====================================================================

override_base_source() ->
    <<
        "Value subclass: Bt3279OverrideBase\n"
        "  bump -> String => \"bumped\"\n"
        "  increment -> String => self bump"
    >>.

override_sub_source() ->
    <<
        "Bt3279OverrideBase subclass: Bt3279OverrideSub\n"
        "  bump -> String => \"overridden\""
    >>.

override_deep_source() ->
    <<
        "Bt3279OverrideSub subclass: Bt3279OverrideDeep\n"
        "  deeper -> String => self bump"
    >>.

rename_selector_override_family_test_() ->
    {setup, fun setup_override/0, fun teardown_override/1, fun rename_selector_override_family/1}.

setup_override() ->
    Fixture = start_fixture("bt3279-override", [
        {"bt3279_override_base.bt", override_base_source()},
        {"bt3279_override_sub.bt", override_sub_source()},
        {"bt3279_override_deep.bt", override_deep_source()}
    ]),
    start_changelog(Fixture).

teardown_override(Fixture) ->
    stop_changelog(Fixture),
    stop_classes(['Bt3279OverrideBase', 'Bt3279OverrideSub', 'Bt3279OverrideDeep']),
    stop_meta().

rename_selector_override_family(_Fixture) ->
    _ = beamtalk_selector_refactor:classRenameSelector(
        class_object('Bt3279OverrideBase'), bump, boost
    ),
    [Entry] = beamtalk_workspace_changelog:entries(),
    [
        %% The definition and the self send in `increment` are renamed...
        ?_assertEqual(
            <<
                "Value subclass: Bt3279OverrideBase\n"
                "  boost -> String => \"bumped\"\n"
                "  increment -> String => self boost"
            >>,
            tracked_source(<<"Bt3279OverrideBase">>)
        ),
        %% ...and so is the override, which stays attached to the selector.
        ?_assertEqual(
            <<
                "Bt3279OverrideBase subclass: Bt3279OverrideSub\n"
                "  boost -> String => \"overridden\""
            >>,
            tracked_source(<<"Bt3279OverrideSub">>)
        ),
        %% The deep subclass's self send is confirmed and rewritten.
        ?_assertEqual(
            <<
                "Bt3279OverrideSub subclass: Bt3279OverrideDeep\n"
                "  deeper -> String => self boost"
            >>,
            tracked_source(<<"Bt3279OverrideDeep">>)
        ),
        %% Nothing in the tree is left as a candidate.
        ?_assertEqual([], beamtalk_workspace_changelog:entry_candidate_sites(Entry))
    ].

%%====================================================================
%% A read-only override (a class loaded from outside the project is a
%% dependency) refuses the whole family rename before anything changes,
%% with the LSP's wording.
%%====================================================================

readonly_override_base_source() ->
    <<
        "Value subclass: Bt5888RoBase\n"
        "  speak -> String => \"base\"\n"
        "  describe -> String => self speak"
    >>.

readonly_override_sub_source() ->
    <<
        "Bt5888RoBase subclass: Bt5888RoSub\n"
        "  speak -> String => \"sub\""
    >>.

rename_selector_read_only_override_test_() ->
    {setup, fun setup_read_only_override/0, fun teardown_read_only_override/1,
        fun rename_selector_read_only_override/1}.

setup_read_only_override() ->
    Fixture = start_fixture("bt5888-readonly", [
        {"bt5888_ro_base.bt", readonly_override_base_source()}
    ]),
    %% Outside the project directory, so the class classifies as a dependency.
    DepDir = filename:join(beamtalk_test_fs:base_dir(), "bt5888-dep-" ++ beamtalk_test_unique:id()),
    ok = filelib:ensure_path(DepDir),
    DepPath = filename:join(DepDir, "bt5888_ro_sub.bt"),
    ok = file:write_file(DepPath, readonly_override_sub_source()),
    {ok, _, _} = beamtalk_repl_loader:handle_load(
        DepPath, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
    ),
    start_changelog(Fixture#{dep_dir => DepDir}).

teardown_read_only_override(Fixture) ->
    _ = file:del_dir_r(maps:get(dep_dir, Fixture)),
    stop_changelog(Fixture),
    stop_classes(['Bt5888RoBase', 'Bt5888RoSub']),
    stop_meta().

rename_selector_read_only_override(_Fixture) ->
    Base = <<
        "Value subclass: Bt5888RoBase\n"
        "  speak -> String => \"base\"\n"
        "  describe -> String => self speak"
    >>,
    %% The LSP's text: both surfaces read this template, so a change to
    %% either wording fails the other's test.
    Message = read_only_override_refusal(<<"speak">>, <<"Bt5888RoBase">>, <<"Bt5888RoSub">>),
    Refused = fun() ->
        ?assertBtErrorMessage(
            runtime_error,
            'Bt5888RoBase',
            _,
            {beamtalk_string, Message},
            beamtalk_selector_refactor:classRenameSelector(
                class_object('Bt5888RoBase'), speak, talk
            )
        )
    end,
    [
        ?_test(Refused()),
        %% Nothing was changed.
        ?_assertEqual(Base, tracked_source(<<"Bt5888RoBase">>)),
        ?_assertEqual([], beamtalk_workspace_changelog:entries())
    ].

read_only_override_refusal(Old, Class, Override) ->
    fill_refusal(<<"template">>, [
        {<<"{old}">>, Old}, {<<"{class}">>, Class}, {<<"{override}">>, Override}
    ]).

%% A refusal's text from the template shared with the LSP's tests.
fill_refusal(Key, Replacements) ->
    #{Key := Template} = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "rename_selector_read_only_override_refusal.json"
    ]),
    lists:foldl(
        fun({K, V}, Acc) -> binary:replace(Acc, K, V, [global]) end,
        Template,
        Replacements
    ).

%%====================================================================
%% Ancestor-side refusals (BT-5895), the LSP's rule: renaming a method that
%% overrides an ancestor's would detach it, and renaming to a selector an
%% ancestor already defines would create or hide an override. Both refuse
%% before anything changes, with the LSP's wording.
%%====================================================================

ancestor_base_source() ->
    <<
        "Value subclass: Bt5895Base\n"
        "  speak -> String => \"base\"\n"
        "  talk -> String => \"talk\""
    >>.

ancestor_sub_source() ->
    <<
        "Bt5895Base subclass: Bt5895Sub\n"
        "  speak -> String => \"sub\"\n"
        "  other -> String => \"other\""
    >>.

rename_selector_ancestor_refusals_test_() ->
    {setup, fun setup_ancestor/0, fun teardown_ancestor/1, fun rename_selector_ancestor_refusals/1}.

setup_ancestor() ->
    Fixture = start_fixture("bt5895-ancestor", [
        {"bt5895_base.bt", ancestor_base_source()},
        {"bt5895_sub.bt", ancestor_sub_source()}
    ]),
    start_changelog(Fixture).

teardown_ancestor(Fixture) ->
    stop_changelog(Fixture),
    stop_classes(['Bt5895Base', 'Bt5895Sub']),
    stop_meta().

rename_selector_ancestor_refusals(_Fixture) ->
    Rename = fun(Old, New) ->
        beamtalk_selector_refactor:classRenameSelector(class_object('Bt5895Sub'), Old, New)
    end,
    OverrideMsg = fill_refusal(<<"ancestor_override_template">>, [
        {<<"{old}">>, <<"speak">>},
        {<<"{class}">>, <<"Bt5895Sub">>},
        {<<"{ancestor}">>, <<"Bt5895Base">>}
    ]),
    TakenMsg = fill_refusal(<<"ancestor_defines_new_template">>, [
        {<<"{old}">>, <<"other">>},
        {<<"{new}">>, <<"talk">>},
        {<<"{ancestor}">>, <<"Bt5895Base">>}
    ]),
    [
        %% Renaming the override would detach it from the ancestor's callers.
        ?_test(
            ?assertBtErrorMessage(
                runtime_error, 'Bt5895Sub', _, {beamtalk_string, OverrideMsg}, Rename(speak, boost)
            )
        ),
        %% `talk` is defined by the ancestor: the rename would hide it.
        ?_test(
            ?assertBtErrorMessage(
                selector_already_exists,
                'Bt5895Sub',
                _,
                {beamtalk_string, TakenMsg},
                Rename(other, talk)
            )
        ),
        %% `speak` is defined by the class itself AND its ancestor: the
        %% class's own collision wins, as in the LSP, so the error names
        %% `Bt5895Sub`, not the ancestor.
        ?_test(
            ?assertBtErrorMessageContains(
                selector_already_exists, 'Bt5895Sub', _, <<"Bt5895Sub">>, Rename(other, speak)
            )
        ),
        %% Nothing was changed.
        ?_assertEqual(ancestor_sub_source(), tracked_source(<<"Bt5895Sub">>)),
        ?_assertEqual(ancestor_base_source(), tracked_source(<<"Bt5895Base">>)),
        ?_assertEqual([], beamtalk_workspace_changelog:entries())
    ].

%%====================================================================
%% Collision refusal: `NewSelector` already locally defined raises with
%% the ADR's exact hint text.
%%====================================================================

collision_source() ->
    <<
        "Value subclass: Bt3279CollisionClass\n"
        "  foo -> String => \"foo\"\n"
        "  bar -> String => \"bar\""
    >>.

rename_selector_collision_test_() ->
    {setup, fun setup_collision/0, fun teardown_collision/1, fun rename_selector_collision/1}.

setup_collision() ->
    start_fixture("bt3279-collision", [
        {"bt3279_collision_class.bt", collision_source()}
    ]).

teardown_collision(_Fixture) ->
    stop_classes(['Bt3279CollisionClass']),
    stop_meta().

rename_selector_collision(_Fixture) ->
    try
        beamtalk_selector_refactor:classRenameSelector(
            class_object('Bt3279CollisionClass'), foo, bar
        ),
        [?_assert(false)]
    catch
        error:#{
            '$beamtalk_class' := _,
            error := #beamtalk_error{kind = Kind, message = Message, hint = Hint}
        } ->
            [
                ?_assertEqual(selector_already_exists, Kind),
                ?_assert(
                    binary:match(element(2, Message), <<"already defines #bar locally">>) =/=
                        nomatch
                ),
                ?_assert(
                    binary:match(element(2, Message), <<"refusing to overwrite">>) =/= nomatch
                ),
                ?_assert(binary:match(element(2, Hint), <<"removeSelector: #bar">>) =/= nomatch)
            ]
    end.

%%====================================================================
%% Target-selector collision in the confirmed-rewrite hierarchy (review
%% finding on PR #3529): a subclass whose self-send is about to be
%% auto-rewritten to `NewSelector` already independently defines its OWN,
%% unrelated `NewSelector` method. Rewriting the confirmed site would
%% silently redirect dispatch to that pre-existing method instead of the
%% just-renamed definition — refused before any mutation, mirroring the
%% override-freedom check's own reasoning for `OldSelector`.
%%====================================================================

target_collision_base_source() ->
    <<
        "Value subclass: Bt3279TargetCollisionBase\n"
        "  bump -> String => \"bumped\"\n"
        "  increment -> String => self bump"
    >>.

target_collision_sub_source() ->
    <<
        "Bt3279TargetCollisionBase subclass: Bt3279TargetCollisionSub\n"
        "  extra -> String => self bump\n"
        "  boost -> String => \"pre-existing, unrelated\""
    >>.

rename_selector_target_collision_test_() ->
    {setup, fun setup_target_collision/0, fun teardown_target_collision/1,
        fun rename_selector_target_collision/1}.

setup_target_collision() ->
    start_fixture("bt3279-tcollision", [
        {"bt3279_tcollision_base.bt", target_collision_base_source()},
        {"bt3279_tcollision_sub.bt", target_collision_sub_source()}
    ]).

teardown_target_collision(_Fixture) ->
    stop_classes(['Bt3279TargetCollisionBase', 'Bt3279TargetCollisionSub']),
    stop_meta().

rename_selector_target_collision(_Fixture) ->
    try
        beamtalk_selector_refactor:classRenameSelector(
            class_object('Bt3279TargetCollisionBase'), bump, boost
        ),
        [?_assert(false)]
    catch
        error:#{
            '$beamtalk_class' := _,
            error := #beamtalk_error{kind = Kind, message = Message}
        } ->
            [
                ?_assertEqual(selector_already_exists, Kind),
                ?_assert(
                    binary:match(element(2, Message), <<"Bt3279TargetCollisionSub">>) =/= nomatch
                ),
                %% Nothing was mutated: the refusal happens before any rewrite.
                ?_assertEqual(
                    target_collision_base_source(),
                    tracked_source(<<"Bt3279TargetCollisionBase">>)
                ),
                ?_assertEqual(
                    target_collision_sub_source(),
                    tracked_source(<<"Bt3279TargetCollisionSub">>)
                )
            ]
    end.

%%====================================================================
%% Target-selector collision one level further down the inheritance chain
%% (review finding on PR #3529, round 2): the colliding subclass does NOT
%% itself send the renamed selector at all — it merely INHERITS the base
%% class's confirmed self-send unchanged. Since `self` dispatch is
%% late-bound to the runtime receiver's actual class (not the confirmed
%% site's own textual owner), this must still be refused: an owner-scoped
%% check (round 1's fix) would miss it entirely.
%%====================================================================

inherited_target_collision_base_source() ->
    <<
        "Value subclass: Bt3279InheritedTCollisionBase\n"
        "  bump -> String => \"bumped\"\n"
        "  increment -> String => self bump"
    >>.

inherited_target_collision_sub_source() ->
    <<
        "Bt3279InheritedTCollisionBase subclass: Bt3279InheritedTCollisionSub\n"
        %% No override of `increment` or `bump`, and no self/super send of
        %% `bump` of its own — `increment` is inherited unchanged.
        "  boost -> String => \"pre-existing, unrelated\""
    >>.

rename_selector_inherited_target_collision_test_() ->
    {setup, fun setup_inherited_target_collision/0, fun teardown_inherited_target_collision/1,
        fun rename_selector_inherited_target_collision/1}.

setup_inherited_target_collision() ->
    start_fixture("bt3279-itcollision", [
        {"bt3279_itcollision_base.bt", inherited_target_collision_base_source()},
        {"bt3279_itcollision_sub.bt", inherited_target_collision_sub_source()}
    ]).

teardown_inherited_target_collision(_Fixture) ->
    stop_classes(['Bt3279InheritedTCollisionBase', 'Bt3279InheritedTCollisionSub']),
    stop_meta().

rename_selector_inherited_target_collision(_Fixture) ->
    try
        beamtalk_selector_refactor:classRenameSelector(
            class_object('Bt3279InheritedTCollisionBase'), bump, boost
        ),
        [?_assert(false)]
    catch
        error:#{
            '$beamtalk_class' := _,
            error := #beamtalk_error{kind = Kind, message = Message}
        } ->
            [
                ?_assertEqual(selector_already_exists, Kind),
                ?_assert(
                    binary:match(element(2, Message), <<"Bt3279InheritedTCollisionSub">>) =/=
                        nomatch
                ),
                %% Nothing was mutated: the refusal happens before any rewrite.
                ?_assertEqual(
                    inherited_target_collision_base_source(),
                    tracked_source(<<"Bt3279InheritedTCollisionBase">>)
                ),
                ?_assertEqual(
                    inherited_target_collision_sub_source(),
                    tracked_source(<<"Bt3279InheritedTCollisionSub">>)
                )
            ]
    end.

%%====================================================================
%% `renameSelector:to:ifAbsent:` runs the block when OldSelector is absent.
%%====================================================================

absent_source() ->
    <<
        "Value subclass: Bt3279AbsentClass\n"
        "  onlyThis -> String => \"here\""
    >>.

rename_selector_if_absent_test_() ->
    {setup, fun setup_absent/0, fun teardown_absent/1, fun rename_selector_if_absent/1}.

setup_absent() ->
    start_fixture("bt3279-absent", [
        {"bt3279_absent_class.bt", absent_source()}
    ]).

teardown_absent(_Fixture) ->
    stop_classes(['Bt3279AbsentClass']),
    stop_meta().

rename_selector_if_absent(_Fixture) ->
    Result = beamtalk_selector_refactor:classRenameSelectorIfAbsent(
        class_object('Bt3279AbsentClass'),
        missingSelector,
        newName,
        fun() -> not_found_marker end
    ),
    [
        ?_assertEqual(not_found_marker, Result),
        %% The class is untouched.
        ?_assertEqual(
            <<
                "Value subclass: Bt3279AbsentClass\n"
                "  onlyThis -> String => \"here\""
            >>,
            tracked_source(<<"Bt3279AbsentClass">>)
        )
    ].

%%====================================================================
%% ChangeLog harness helper (mirrors
%% beamtalk_behaviour_intrinsics_rename_to_tests.erl's setup_with_changelog/0)
%%====================================================================

start_changelog(Fixture) ->
    Fixture#{changelog_ws => beamtalk_test_fs:start_changelog_workspace()}.

stop_changelog(#{changelog_ws := Ws}) ->
    beamtalk_test_fs:stop_changelog_workspace(Ws).

%%====================================================================
%% Resolver miss on the definition (BT-5728 review): when the compiler's
%% definition resolver answers `ambiguous`, `class_not_found` or
%% `selector_not_found`, the rename
%% must be refused before anything changes. Continuing without the
%% definition site would rewrite the self/super sends to the new selector
%% while the definition keeps the old one, so every rewritten send would
%% raise `does_not_understand`.
%%====================================================================

resolver_miss_source() ->
    <<
        "Value subclass: Bt5728ResolverMissClass\n"
        "  ping -> String => \"pong\"\n"
        "  callPing -> String => self ping"
    >>.

rename_selector_refuses_resolver_miss_test_() ->
    {setup, fun setup_resolver_miss/0, fun teardown_resolver_miss/1,
        fun rename_selector_refuses_resolver_miss/1}.

setup_resolver_miss() ->
    Fixture = start_fixture("bt5728-resolver-miss", [
        {"bt5728_resolver_miss_class.bt", resolver_miss_source()}
    ]),
    meck:new(beamtalk_compiler, [passthrough]),
    Fixture.

teardown_resolver_miss(_Fixture) ->
    meck:unload(beamtalk_compiler),
    stop_classes(['Bt5728ResolverMissClass']),
    stop_meta().

rename_selector_refuses_resolver_miss(_Fixture) ->
    Class = class_object('Bt5728ResolverMissClass'),
    Before = tracked_source(<<"Bt5728ResolverMissClass">>),
    Refused = fun(Reason) ->
        meck:expect(
            beamtalk_compiler,
            find_definition_selector_spans,
            fun(_Source, _Class, _Old, _New, _Side) ->
                {error, Reason, <<"stubbed resolver miss">>}
            end
        ),
        ?assertBtError(
            runtime_error,
            beamtalk_selector_refactor:classRenameSelector(Class, ping, pong2)
        ),
        %% Nothing changed: the old selector still answers, the new one is
        %% not defined, and the tracked source is untouched.
        ?assertMatch(
            {ok, {beamtalk_string, <<"pong">>}, _, _, _},
            beamtalk_repl_eval:do_eval(
                "Bt5728ResolverMissClass new callPing", beamtalk_repl_state:new()
            )
        ),
        ?assertEqual(Before, tracked_source(<<"Bt5728ResolverMissClass">>))
    end,
    [
        ?_test(Refused(ambiguous)),
        ?_test(Refused(class_not_found)),
        ?_test(Refused(selector_not_found))
    ].

%%====================================================================
%% BT-5819: the send side refuses as the definition side does. A confirmed
%% self/super send whose spans cannot be resolved (the compiler times out,
%% its server is down or absent, or the sending method is not found in its
%% source) refuses the rename before anything is rewritten. Renaming the
%% definition without the send would leave the send on the old selector,
%% which then raises `does_not_understand`.
%%====================================================================

send_miss_source() ->
    <<
        "Value subclass: Bt5819SendMissClass\n"
        "  ping -> String => \"pong\"\n"
        "  callPing -> String => self ping"
    >>.

rename_selector_refuses_send_miss_test_() ->
    {setup, fun setup_send_miss/0, fun teardown_send_miss/1,
        fun rename_selector_refuses_send_miss/1}.

setup_send_miss() ->
    Fixture = start_fixture("bt5819-send-miss", [
        {"bt5819_send_miss_class.bt", send_miss_source()}
    ]),
    meck:new(beamtalk_compiler, [passthrough]),
    Fixture.

teardown_send_miss(_Fixture) ->
    meck:unload(beamtalk_compiler),
    stop_classes(['Bt5819SendMissClass']),
    stop_meta().

rename_selector_refuses_send_miss(_Fixture) ->
    Class = class_object('Bt5819SendMissClass'),
    Before = tracked_source(<<"Bt5819SendMissClass">>),
    Unchanged = fun() ->
        ?assertMatch(
            {ok, {beamtalk_string, <<"pong">>}, _, _, _},
            beamtalk_repl_eval:do_eval(
                "Bt5819SendMissClass new callPing", beamtalk_repl_state:new()
            )
        ),
        ?assertEqual(Before, tracked_source(<<"Bt5819SendMissClass">>))
    end,
    StubSends = fun(Fun) ->
        meck:expect(beamtalk_compiler, find_selector_send_spans, Fun)
    end,
    Refused = fun(Kind, Stub) ->
        StubSends(Stub),
        try
            ?assertBtError(
                Kind, beamtalk_selector_refactor:classRenameSelector(Class, ping, pong2)
            ),
            Unchanged()
        after
            meck:delete(beamtalk_compiler, find_selector_send_spans, 4)
        end
    end,
    RefusedSpan = fun(Kind, Result, MessagePart) ->
        meck:expect(beamtalk_compiler, resolve_method_span, fun
            (_Source, <<"Bt5819SendMissClass">>, <<"callPing">>, instance) ->
                Result;
            (Source, ClassBin, MethodBin, Side) ->
                meck:passthrough([Source, ClassBin, MethodBin, Side])
        end),
        try
            ?assertBtErrorMessageContains(
                Kind,
                _,
                _,
                MessagePart,
                beamtalk_selector_refactor:classRenameSelector(Class, ping, pong2)
            ),
            Unchanged()
        after
            meck:delete(beamtalk_compiler, resolve_method_span, 4)
        end
    end,
    [
        ?_test(
            Refused(runtime_error, fun(_, _, _, _InActor) ->
                {error, timeout, <<"stubbed timeout">>}
            end)
        ),
        ?_test(
            Refused(runtime_error, fun(_, _, _, _InActor) ->
                {error, port_error, <<"stubbed port">>}
            end)
        ),
        %% No compiler server and no compiler module are the same
        %% `no_workspace` refusal the definition side gives.
        ?_test(
            Refused(no_workspace, fun(_, _, _, _InActor) ->
                {error, noproc, <<"stubbed noproc">>}
            end)
        ),
        ?_test(Refused(no_workspace, fun(_, _, _, _InActor) -> erlang:error(undef) end)),
        %% The index says `callPing` sends `ping`, but no send is found in
        %% its tracked source (stale or unparseable).
        ?_test(Refused(runtime_error, fun(_, _, _, _InActor) -> {ok, []} end)),
        %% The sending method's own span (BT-5832): a method the class's
        %% tracked source does not have refuses with a message that names the
        %% cause, a missing compiler is `no_workspace`, and a transport error
        %% is a `runtime_error` naming it.
        ?_test(
            RefusedSpan(
                runtime_error, {error, selector_not_found, <<"stubbed miss">>}, <<"cannot rewrite">>
            )
        ),
        ?_test(RefusedSpan(no_workspace, {error, noproc, <<"stubbed noproc">>}, <<"workspace">>)),
        ?_test(RefusedSpan(runtime_error, {error, timeout, <<"stubbed timeout">>}, <<"timeout">>))
    ].

%% BT-5819: no compiler server (`noproc`) on the definition side is the same
%% `no_workspace` refusal as no compiler module (`undef`), not a generic
%% `runtime_error`.
rename_selector_definition_noproc_is_no_workspace_test_() ->
    {setup, fun setup_resolver_miss/0, fun teardown_resolver_miss/1, fun(_Fixture) ->
        [
            ?_test(begin
                meck:expect(
                    beamtalk_compiler,
                    find_definition_selector_spans,
                    fun(_, _, _, _, _) -> {error, noproc, <<"stubbed noproc">>} end
                ),
                ?assertBtError(
                    no_workspace,
                    beamtalk_selector_refactor:classRenameSelector(
                        class_object('Bt5728ResolverMissClass'), ping, pong2
                    )
                )
            end)
        ]
    end}.

%%====================================================================
%% BT-5832: a real trait. A protocol's default method `callPing` sends
%% `self ping`, and a class `uses:` the protocol and defines `ping`.
%% Renaming `ping` on the class is refused with a message naming the cause:
%% the send is in the protocol's source, which the rename cannot rewrite.
%% Before BT-5819 the send was skipped and the trait method then raised
%% `does_not_understand`.
%%====================================================================

%% Two files, loaded with one REPL state so the class sees the protocol (a
%% class and a protocol cannot share a file).
setup_trait() ->
    Fixture = start_fixture("bt5832-trait", []),
    ProjDir = maps:get(proj_dir, Fixture),
    ProtoPath = filename:join(ProjDir, "bt5832_pinger.bt"),
    UserPath = filename:join(ProjDir, "bt5832_trait_user.bt"),
    ok = file:write_file(
        ProtoPath,
        <<"Protocol define: Bt5832Pinger\n  ping -> Integer\n  callPing -> Integer => self ping\n">>
    ),
    ok = file:write_file(
        UserPath,
        <<"Value subclass: Bt5832TraitUser\n  uses: Bt5832Pinger\n  ping -> Integer => 7\n">>
    ),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        ProtoPath,
        beamtalk_repl_state:new(),
        beamtalk_repl_compiler:build_class_indexes()
    ),
    {ok, _, _} = beamtalk_repl_loader:handle_load(
        UserPath, State1, beamtalk_repl_compiler:build_class_indexes()
    ),
    Fixture.

rename_selector_sent_from_a_trait_method_test_() ->
    {setup, fun setup_trait/0,
        fun(_Fixture) ->
            stop_classes(['Bt5832TraitUser']),
            %% The protocol's module, whatever prefix the loader gave it.
            [
                beamtalk_protocol_registry:unregister_protocol(M)
             || {M, _} <- code:all_loaded(), lists:suffix("bt5832_pinger", atom_to_list(M))
            ],
            stop_meta()
        end,
        fun(_Fixture) ->
            [
                %% Refused, naming why: the trait method's send is in source
                %% the rename cannot rewrite.
                ?_test(
                    ?assertBtErrorMessageContains(
                        runtime_error,
                        _,
                        _,
                        <<"cannot rewrite">>,
                        beamtalk_selector_refactor:classRenameSelector(
                            class_object('Bt5832TraitUser'), ping, pong
                        )
                    )
                ),
                %% Nothing changed: the trait method still sends `ping`.
                ?_assertMatch(
                    {ok, 7, _, _, _},
                    beamtalk_repl_eval:do_eval(
                        "Bt5832TraitUser new callPing", beamtalk_repl_state:new()
                    )
                )
            ]
        end}.

%%====================================================================
%% BT-5888: an override that a `uses:` protocol provides has no definition in
%% its own source, so the family rename is refused with the trait error naming
%% that class (not the generic "could not be resolved").
%%====================================================================

setup_trait_override() ->
    Fixture = start_fixture("bt5888-trait", [
        {"bt5888_tr_base.bt", <<"Value subclass: Bt5888TrBase\n  ping -> Integer => 1\n">>}
    ]),
    ProjDir = maps:get(proj_dir, Fixture),
    ProtoPath = filename:join(ProjDir, "bt5888_tr_pinger.bt"),
    SubPath = filename:join(ProjDir, "bt5888_tr_sub.bt"),
    ok = file:write_file(
        ProtoPath, <<"Protocol define: Bt5888TrPinger\n  ping -> Integer => 2\n">>
    ),
    ok = file:write_file(
        SubPath,
        <<"Bt5888TrBase subclass: Bt5888TrSub\n  uses: Bt5888TrPinger overriding: #(#ping)\n">>
    ),
    {ok, _, State1} = beamtalk_repl_loader:handle_load(
        ProtoPath,
        beamtalk_repl_state:new(),
        beamtalk_repl_compiler:build_class_indexes()
    ),
    {ok, _, _} = beamtalk_repl_loader:handle_load(
        SubPath, State1, beamtalk_repl_compiler:build_class_indexes()
    ),
    start_changelog(Fixture).

rename_selector_protocol_provided_override_test_() ->
    {setup, fun setup_trait_override/0,
        fun(Fixture) ->
            stop_changelog(Fixture),
            stop_classes(['Bt5888TrBase', 'Bt5888TrSub']),
            [
                beamtalk_protocol_registry:unregister_protocol(M)
             || {M, _} <- code:all_loaded(), lists:suffix("bt5888_tr_pinger", atom_to_list(M))
            ],
            stop_meta()
        end,
        fun(_Fixture) ->
            [
                ?_test(
                    ?assertBtError(
                        protocol_provided_selector,
                        'Bt5888TrSub',
                        ping,
                        beamtalk_selector_refactor:classRenameSelector(
                            class_object('Bt5888TrBase'), ping, pong
                        )
                    )
                ),
                ?_assertEqual(
                    <<"Value subclass: Bt5888TrBase\n  ping -> Integer => 1\n">>,
                    tracked_source(<<"Bt5888TrBase">>)
                )
            ]
        end}.
