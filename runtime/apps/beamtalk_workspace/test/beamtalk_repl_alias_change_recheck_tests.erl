%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_alias_change_recheck_tests).

-moduledoc """
End-to-end wiring tests for ADR 0108's hot-reload re-check trigger:
a real live alias redefinition (`beamtalk_repl_eval:handle_type_alias_definition/3`,
the one production call site) through `beamtalk_alias_xref`'s dependent
lookup, `beamtalk_recheck:trigger_alias_change/1`'s re-check, and the same
publish path other reload-triggered re-checks established
(`beamtalk_workspace_findings_store` + the `'ReloadCheckCompleted'`
announcement).

Mirrors `beamtalk_repl_loader_leaf_change_recheck_tests.erl`'s structure —
same fixture shape, same real-compiler-port/real-class-hierarchy philosophy
— but exercises a dependent that a real lookup (`beamtalk_alias_xref`) finds,
not a whole-image sweep: the dependent class is actually loaded/compiled
(`beamtalk_repl_loader:handle_load/3`), not just registered via
`beamtalk_workspace_meta:set_class_source/2`, because populating
`beamtalk_alias_xref`'s index requires a real compile (see
`beamtalk_repl_compiler:register_alias_xref_for_classes/3`).

The regression pin ADR 0108's Implementation section calls for directly: "a
live image holding a `matchExhaustive:` proof against a stale alias member
set is impossible after this lands" — declare an alias, `matchExhaustive:`
over it, redefine the alias to add a member, confirm the proof re-fires as
newly non-exhaustive.
""".

-include_lib("eunit/include/eunit.hrl").

alias_recheck_setup() ->
    beamtalk_test_recheck_fixtures:setup(fixture_opts()).

alias_recheck_teardown(_) ->
    beamtalk_test_recheck_fixtures:teardown(fixture_opts()).

fixture_opts() ->
    #{
        workspace_id => <<"alias_change_recheck_test_ws">>,
        restart => [
            beamtalk_alias_xref,
            beamtalk_workspace_shape_recheck_worker,
            beamtalk_workspace_findings_store
        ],
        clear_xref => false
    }.

%%====================================================================
%% Integration fixture: real compiler port + alias_xref + workspace_meta +
%% stores
%%====================================================================

%% Forces the (asynchronous, `beamtalk_workspace_shape_recheck_worker`-queued)
%% alias-change re-check to have run to completion before a test asserts on
%% its outcome — mirrors `beamtalk_repl_loader_leaf_change_recheck_tests`'s
%% own reliance on the worker's mailbox being strictly FIFO. Alias-change
%% shares the same worker/queue as leaf-change and shape re-checks (see
%% `beamtalk_workspace_shape_recheck_worker`'s moduledoc).
wait_for_alias_change_worker() ->
    ok = beamtalk_test_wait:sync(beamtalk_workspace_shape_recheck_worker),
    ok.

declare_alias(Name, Expansion, State) ->
    AliasInfo = #{alias_name => Name, expansion => Expansion, doc_comment => undefined},
    {ok, _, _, _, NewState} = beamtalk_repl_eval:handle_type_alias_definition(AliasInfo, [], State),
    NewState.

%%====================================================================
%% Fixtures
%%====================================================================

user_source() ->
    <<
        "Object subclass: AliasChangeRecheckUser\n"
        "  test: x :: AliasChangeDirection => x matchExhaustive: [\n"
        "    #north -> 0;\n"
        "    #south -> 1;\n"
        "    #east -> 2\n"
        "  ]\n"
    >>.

%%====================================================================
%% End-to-end: a live alias redefinition invalidates a `matchExhaustive:`
%% proof over a dependent class real-compiled/indexed via `beamtalk_alias_xref`
%%====================================================================

live_alias_redefinition_invalidates_a_matchexhaustive_proof_test_() ->
    {timeout, 30,
        {foreach, fun alias_recheck_setup/0, fun alias_recheck_teardown/1, [
            ?_test(begin
                %% Turn 1: declare the alias with three members — the
                %% dependent's matchExhaustive: below covers exactly
                %% these three, so it is sound (no exhaustiveness error)
                %% at the moment the dependent compiles.
                State0 = beamtalk_repl_state:new(),
                State1 = declare_alias(
                    <<"AliasChangeDirection">>,
                    <<"#north | #south | #east">>,
                    State0
                ),

                %% Sanity check: the dependent's matchExhaustive: compiles
                %% clean while the alias still has exactly the three
                %% members it matches against — no error diagnostics.
                {ok, SanityDiagnostics} = beamtalk_compiler:diagnostics(
                    user_source(), <<"expression">>, #{class_hierarchy => true}
                ),
                ?assertEqual(
                    [],
                    [D || D <- SanityDiagnostics, maps:get(severity, D) =:= <<"error">>]
                ),

                %% Load the dependent for real (not set_class_source/2 —
                %% populating beamtalk_alias_xref's index requires an
                %% actual compile, see this module's moduledoc) so its
                %% referenced_aliases (["AliasChangeDirection"]) land in
                %% the alias-xref index that trigger_alias_change/1
                %% looks up by key, rather than sweeping every live class.
                UserPath = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("alias_recheck_user_~s.bt", [
                        beamtalk_test_unique:id()
                    ])
                ),
                ok = file:write_file(UserPath, user_source()),
                {ok, _, _State2} = beamtalk_repl_loader:handle_load(
                    UserPath, State1, beamtalk_repl_compiler:build_class_indexes()
                ),

                ?assertEqual(
                    [<<"AliasChangeRecheckUser">>],
                    beamtalk_alias_xref:dependents_of(<<"AliasChangeDirection">>)
                ),

                beamtalk_test_recheck_fixtures:subscribe_self_to_reload_check(),

                %% Turn 2: redefine the alias, adding `#west` — the
                %% dependent's matchExhaustive: (still only covering
                %% north/south/east) is now newly non-exhaustive. This is
                %% the ADR 0108 headline scenario: "a live image holding
                %% a matchExhaustive: proof against a stale alias member
                %% set is impossible after this lands".
                _State3 = declare_alias(
                    <<"AliasChangeDirection">>,
                    <<"#north | #south | #east | #west">>,
                    State1
                ),
                wait_for_alias_change_worker(),

                Event = beamtalk_test_recheck_fixtures:receive_reload_check_announcement(),
                ?assertEqual(
                    <<"AliasChangeDirection">>, maps:get(changedClass, Event)
                ),
                ?assertEqual(alias_change, maps:get(classification, Event)),
                ?assert(
                    lists:member(
                        <<"AliasChangeRecheckUser">>, maps:get(checkedOwners, Event)
                    )
                ),

                Findings = beamtalk_workspace_findings_store:for_owner(
                    <<"AliasChangeRecheckUser">>
                ),
                ?assert(length(Findings) > 0),
                ?assert(
                    lists:all(
                        fun(F) -> maps:get(classification, F) =:= alias_change end,
                        Findings
                    )
                ),
                ?assert(
                    lists:any(
                        fun(F) ->
                            binary:match(maps:get(message, F), <<"exhaustive">>) =/= nomatch
                        end,
                        Findings
                    )
                )
            end)
        ]}}.

%%====================================================================
%% Regression: redefining the alias to the SAME expansion (no member added)
%% must not produce a spurious non-exhaustive finding — the dependent's
%% matchExhaustive: is still sound. Nothing was found and nothing was
%% cleared (no dependent had a stored finding for this origin), so the
%% re-check stays silent — the announce gate is "produced findings or
%% cleared something", not "checked any owner" (PR #2965 review; see
%% `publish/3`'s doc).
%%====================================================================

live_alias_redefinition_to_same_expansion_does_not_produce_findings_test_() ->
    {timeout, 30,
        {foreach, fun alias_recheck_setup/0, fun alias_recheck_teardown/1, [
            ?_test(begin
                State0 = beamtalk_repl_state:new(),
                State1 = declare_alias(
                    <<"AliasChangeDirection">>,
                    <<"#north | #south | #east">>,
                    State0
                ),

                UserPath = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("alias_recheck_user_same_~s.bt", [
                        beamtalk_test_unique:id()
                    ])
                ),
                ok = file:write_file(UserPath, user_source()),
                {ok, _, _State2} = beamtalk_repl_loader:handle_load(
                    UserPath, State1, beamtalk_repl_compiler:build_class_indexes()
                ),

                beamtalk_test_recheck_fixtures:subscribe_self_to_reload_check(),
                %% Same expansion, verbatim — no new staleness.
                _State3 = declare_alias(
                    <<"AliasChangeDirection">>,
                    <<"#north | #south | #east">>,
                    State1
                ),
                wait_for_alias_change_worker(),

                %% Nothing found, nothing cleared — no announcement. A
                %% no-op redefinition must not push a frame to every
                %% subscriber (contrast the back-to-sound test below,
                %% where a real stored finding IS cleared).
                ?assertError(
                    timeout_waiting_for_reload_check_announcement,
                    beamtalk_test_recheck_fixtures:receive_reload_check_announcement()
                ),
                ?assertEqual(
                    [],
                    beamtalk_workspace_findings_store:for_owner(
                        <<"AliasChangeRecheckUser">>
                    )
                )
            end)
        ]}}.

%%====================================================================
%% Regression (PR #2965 review): "redefinition fixes redefinition" — a
%% dependent flagged by one alias redefinition and re-checked clean by the
%% next must get a clearing announcement (empty findings), not just a
%% quiet findings-store write. Before the `CheckedOwners` announce gate,
%% the store was cleared but no `'ReloadCheckCompleted'` fired, so a
%% surface kept showing the stale finding indefinitely.
%%====================================================================

live_alias_redefinition_back_to_sound_expansion_announces_clearing_test_() ->
    {timeout, 30,
        {foreach, fun alias_recheck_setup/0, fun alias_recheck_teardown/1, [
            ?_test(begin
                State0 = beamtalk_repl_state:new(),
                State1 = declare_alias(
                    <<"AliasChangeDirection">>,
                    <<"#north | #south | #east">>,
                    State0
                ),

                UserPath = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("alias_recheck_user_fix_~s.bt", [
                        beamtalk_test_unique:id()
                    ])
                ),
                ok = file:write_file(UserPath, user_source()),
                {ok, _, State2} = beamtalk_repl_loader:handle_load(
                    UserPath, State1, beamtalk_repl_compiler:build_class_indexes()
                ),

                beamtalk_test_recheck_fixtures:subscribe_self_to_reload_check(),

                %% Turn 2: add `#west` — the dependent's matchExhaustive:
                %% is newly non-exhaustive; findings are stored and
                %% announced (same as the headline test above).
                State3 = declare_alias(
                    <<"AliasChangeDirection">>,
                    <<"#north | #south | #east | #west">>,
                    State2
                ),
                wait_for_alias_change_worker(),
                BreakEvent = beamtalk_test_recheck_fixtures:receive_reload_check_announcement(),
                ?assertNotEqual([], maps:get(findings, BreakEvent)),
                ?assertNotEqual(
                    [],
                    beamtalk_workspace_findings_store:for_owner(
                        <<"AliasChangeRecheckUser">>
                    )
                ),

                %% Turn 3: redefine back to the original three members —
                %% the dependent is sound again. The re-check clears the
                %% store AND announces the cleared state.
                _State4 = declare_alias(
                    <<"AliasChangeDirection">>,
                    <<"#north | #south | #east">>,
                    State3
                ),
                wait_for_alias_change_worker(),
                ClearEvent = beamtalk_test_recheck_fixtures:receive_reload_check_announcement(),
                ?assertEqual(<<"AliasChangeDirection">>, maps:get(changedClass, ClearEvent)),
                ?assertEqual(alias_change, maps:get(classification, ClearEvent)),
                ?assertEqual([], maps:get(findings, ClearEvent)),
                ?assert(
                    lists:member(
                        <<"AliasChangeRecheckUser">>, maps:get(checkedOwners, ClearEvent)
                    )
                ),
                ?assertEqual(
                    [],
                    beamtalk_workspace_findings_store:for_owner(
                        <<"AliasChangeRecheckUser">>
                    )
                )
            end)
        ]}}.

%%====================================================================
%% Regression: the `>>` method-patch path
%% (`beamtalk_repl_compiler:compile_method_reload/3`, the structured
%% single-method compile backing IDE save / `compile:source:` / REPL `>>`)
%% must populate `beamtalk_alias_xref` exactly like a fresh class load does
%% — only `handle_load/3`'s path (a full file compile) was covered above;
%% a class whose alias-typed method arrives via a *patch* instead is a
%% materially different code path (`compile_method_reload/3` ->
%% `register_alias_xref_for_classes/2`, not `compile_file_core/4`) that
%% needs its own proof it wires the index the same way.
%%====================================================================

compile_method_patch_registers_alias_dependency_test_() ->
    {timeout, 30,
        {foreach, fun alias_recheck_setup/0, fun alias_recheck_teardown/1, [
            ?_test(begin
                State0 = beamtalk_repl_state:new(),
                _State1 = declare_alias(
                    <<"AliasChangeMethodPatchDirection">>,
                    <<"#north | #south">>,
                    State0
                ),

                ClassSource =
                    <<"Object subclass: AliasChangeMethodPatchUser\n  hello => 42\n">>,
                MethodSource =
                    <<
                        "test: x :: AliasChangeMethodPatchDirection => x matchExhaustive: [\n"
                        "    #north -> 0;\n"
                        "    #south -> 1\n"
                        "  ]\n"
                    >>,
                Options = #{
                    class_name => <<"AliasChangeMethodPatchUser">>,
                    is_class_method => false
                },
                Result = beamtalk_repl_compiler:compile_method_reload(
                    ClassSource, MethodSource, Options
                ),
                ?assertMatch({ok, _}, Result),

                ?assertEqual(
                    [<<"AliasChangeMethodPatchUser">>],
                    beamtalk_alias_xref:dependents_of(
                        <<"AliasChangeMethodPatchDirection">>
                    )
                )
            end)
        ]}}.

%% `compile_method_reload/3`'s `ClassSource` is the
%% class's own reconstructed source (`beamtalk_workspace_meta:get_class_source/1`,
%% keyed by class name) — it does NOT include a `type Name = ...` alias
%% declared as a *sibling* of the class in its originating source file (the
%% same `stdlib/src/ets.bt` shape `compile_class_definition_result/2` and
%% `compile_protocol_definition_result/2` were fixed for). A method-reload
%% compile must not clobber the real alias-xref edge a prior `:load`
%% registered, even though this compile's own `referenced_aliases` omits
%% the file-local alias.
compile_method_patch_preserves_file_local_alias_dependency_test_() ->
    {timeout, 30,
        {foreach, fun alias_recheck_setup/0, fun alias_recheck_teardown/1, [
            ?_test(begin
                %% Turn 1: `:load` a file declaring BOTH the alias and
                %% the class referencing it.
                FileSource =
                    "type AliasChangeMethodPatchFileLocalDirection = #north | #south\n"
                    "\n"
                    "Object subclass: AliasChangeMethodPatchFileLocalUser\n"
                    "  heading: d :: AliasChangeMethodPatchFileLocalDirection => d\n"
                    "  hello => 42\n",
                FilePath = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("alias_recheck_method_patch_file_local_~s.bt", [
                        beamtalk_test_unique:id()
                    ])
                ),
                ok = file:write_file(FilePath, FileSource),
                State0 = beamtalk_repl_state:new(),
                {ok, _, _State1} = beamtalk_repl_loader:handle_load(
                    FilePath, State0, beamtalk_repl_compiler:build_class_indexes()
                ),
                ?assertEqual(
                    [<<"AliasChangeMethodPatchFileLocalUser">>],
                    beamtalk_alias_xref:dependents_of(
                        <<"AliasChangeMethodPatchFileLocalDirection">>
                    )
                ),

                %% Turn 2: patch an UNRELATED method on the same class
                %% via compile_method_reload/3 — WITHOUT the alias in
                %% session state (no declare_alias/3 call), so this
                %% compile's ClassSource/referenced_aliases has no way
                %% to see `AliasChangeMethodPatchFileLocalDirection`.
                %% Before this fix, `replace` mode here would clobber
                %% the real edge above with `[]`.
                ClassSource =
                    <<"Object subclass: AliasChangeMethodPatchFileLocalUser\n  hello => 42\n">>,
                MethodSource = <<"hello => 43\n">>,
                Options = #{
                    class_name => <<"AliasChangeMethodPatchFileLocalUser">>,
                    is_class_method => false
                },
                Result = beamtalk_repl_compiler:compile_method_reload(
                    ClassSource, MethodSource, Options
                ),
                ?assertMatch({ok, _}, Result),
                ?assertEqual(
                    [<<"AliasChangeMethodPatchFileLocalUser">>],
                    beamtalk_alias_xref:dependents_of(
                        <<"AliasChangeMethodPatchFileLocalDirection">>
                    )
                )
            end)
        ]}}.

%%====================================================================
%% End-to-end: a live redefinition of a
%% *deeply* (3-level) transitively referenced alias still fires the
%% dependent's re-check.
%%
%% `type AliasChangeDeepC = AliasChangeDeepB`,
%% `type AliasChangeDeepB = AliasChangeDeepA` — the dependent class's only
%% written annotation is `:: AliasChangeDeepC`, yet its compile's
%% `referenced_aliases` must span the *full* transitive walk (all three
%% names — see `resolve_type_annotation_with_alias_deps`'s doc and the
%% Rust-level `alias_deps_records_both_levels_of_a_chained_alias` unit test
%% for the 2-level version of this same guarantee), so
%% `beamtalk_alias_xref` records the class as a dependent of the
%% *innermost* name too. Redefining only `AliasChangeDeepA` (never
%% `AliasChangeDeepB`/`AliasChangeDeepC` themselves) must still trigger
%% `beamtalk_recheck:trigger_alias_change/1` for that class — proving the
%% chain-recording guarantee actually reaches the live hot-reload trigger,
%% not just the recording logic in isolation.
%%====================================================================

deep_chain_user_source() ->
    <<
        "Object subclass: AliasChangeDeepChainUser\n"
        "  test: x :: AliasChangeDeepC => x matchExhaustive: [\n"
        "    #north -> 0;\n"
        "    #south -> 1;\n"
        "    #east -> 2\n"
        "  ]\n"
    >>.

live_redefinition_of_a_deeply_transitive_alias_triggers_recheck_test_() ->
    {timeout, 30,
        {foreach, fun alias_recheck_setup/0, fun alias_recheck_teardown/1, [
            ?_test(begin
                %% Turn 1-3: build the 3-level chain
                %% C -> B -> A, innermost first so each declaration's RHS
                %% resolves against an already-known name.
                State0 = beamtalk_repl_state:new(),
                State1 = declare_alias(
                    <<"AliasChangeDeepA">>,
                    <<"#north | #south | #east">>,
                    State0
                ),
                State2 = declare_alias(
                    <<"AliasChangeDeepB">>,
                    <<"AliasChangeDeepA">>,
                    State1
                ),
                State3 = declare_alias(
                    <<"AliasChangeDeepC">>,
                    <<"AliasChangeDeepB">>,
                    State2
                ),

                %% Sanity check: the dependent's matchExhaustive: (written
                %% against `:: AliasChangeDeepC`) compiles clean while the
                %% chain still bottoms out at exactly the three members it
                %% matches against.
                {ok, SanityDiagnostics} = beamtalk_compiler:diagnostics(
                    deep_chain_user_source(), <<"expression">>, #{class_hierarchy => true}
                ),
                ?assertEqual(
                    [],
                    [D || D <- SanityDiagnostics, maps:get(severity, D) =:= <<"error">>]
                ),

                %% Load the dependent for real so its referenced_aliases
                %% (all three chain names, per the full-transitive-walk
                %% guarantee) land in beamtalk_alias_xref's index.
                UserPath = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("alias_recheck_deep_chain_user_~s.bt", [
                        beamtalk_test_unique:id()
                    ])
                ),
                ok = file:write_file(UserPath, deep_chain_user_source()),
                {ok, _, State4} = beamtalk_repl_loader:handle_load(
                    UserPath, State3, beamtalk_repl_compiler:build_class_indexes()
                ),

                %% The class only ever wrote `:: AliasChangeDeepC`, but
                %% the innermost name of the chain, `AliasChangeDeepA`,
                %% must still have it recorded as a dependent — this is
                %% the crux of the deep-chain guarantee.
                ?assertEqual(
                    [<<"AliasChangeDeepChainUser">>],
                    beamtalk_alias_xref:dependents_of(<<"AliasChangeDeepA">>)
                ),
                %% And so must the middle name.
                ?assertEqual(
                    [<<"AliasChangeDeepChainUser">>],
                    beamtalk_alias_xref:dependents_of(<<"AliasChangeDeepB">>)
                ),
                %% And the directly written annotation name.
                ?assertEqual(
                    [<<"AliasChangeDeepChainUser">>],
                    beamtalk_alias_xref:dependents_of(<<"AliasChangeDeepC">>)
                ),

                beamtalk_test_recheck_fixtures:subscribe_self_to_reload_check(),

                %% Turn 4: redefine only the innermost alias, adding
                %% `#west` — never touching `AliasChangeDeepB` or
                %% `AliasChangeDeepC` directly. The dependent's
                %% matchExhaustive: (still only covering north/south/east)
                %% is now newly non-exhaustive.
                _State5 = declare_alias(
                    <<"AliasChangeDeepA">>,
                    <<"#north | #south | #east | #west">>,
                    State4
                ),
                wait_for_alias_change_worker(),

                Event = beamtalk_test_recheck_fixtures:receive_reload_check_announcement(),
                ?assertEqual(
                    <<"AliasChangeDeepA">>, maps:get(changedClass, Event)
                ),
                ?assertEqual(alias_change, maps:get(classification, Event)),
                ?assert(
                    lists:member(
                        <<"AliasChangeDeepChainUser">>, maps:get(checkedOwners, Event)
                    )
                ),

                Findings = beamtalk_workspace_findings_store:for_owner(
                    <<"AliasChangeDeepChainUser">>
                ),
                ?assert(length(Findings) > 0),
                ?assert(
                    lists:any(
                        fun(F) ->
                            binary:match(maps:get(message, F), <<"exhaustive">>) =/= nomatch
                        end,
                        Findings
                    )
                )
            end)
        ]}}.

%%====================================================================
%% A protocol's own method-signature
%% annotation registers the same `beamtalk_alias_xref` dependency edge a
%% class-defining compile gets — exercised through the file-compile
%% (`handle_load/3` -> `protocol_definition`) path, the protocol-shaped
%% sibling of `compile_method_patch_registers_alias_dependency_test_` above.
%%
%% Unlike a class, a protocol has no live source tracked in
%% `beamtalk_workspace_meta` (`load_protocol_module/3` never calls
%% `set_class_source/2` — only classes do), so `trigger_alias_change/1`'s
%% re-check of the protocol as an owner degrades to `skipped` (no source to
%% recompile against) rather than `ok`. That's a separate, larger gap
%% (protocol source isn't tracked for re-check at all yet) than this issue's
%% scope: the assertion below proves the alias-xref edge is registered *and*
%% that the trigger mechanism recognises the protocol as a genuine re-check
%% candidate (`total_candidates => 1`) the moment the alias changes — i.e. a
%% re-check is triggered for it — without depending on that separate gap
%% being closed.
%%====================================================================

protocol_definition_registers_alias_dependency_test_() ->
    {timeout, 30,
        {foreach, fun alias_recheck_setup/0, fun alias_recheck_teardown/1, [
            ?_test(begin
                State0 = beamtalk_repl_state:new(),
                State1 = declare_alias(
                    <<"AliasChangeProtocolDirection">>,
                    <<"#north | #south | #east">>,
                    State0
                ),

                ProtocolSource =
                    <<
                        "Protocol define: AliasChangeProtocolDirectional\n"
                        "  heading: d :: AliasChangeProtocolDirection -> Boolean\n"
                    >>,
                ProtocolPath = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("alias_recheck_protocol_~s.bt", [
                        beamtalk_test_unique:id()
                    ])
                ),
                ok = file:write_file(ProtocolPath, ProtocolSource),
                {ok, _, _State2} = beamtalk_repl_loader:handle_load(
                    ProtocolPath, State1, beamtalk_repl_compiler:build_class_indexes()
                ),

                %% The protocol itself gets the same alias-xref
                %% dependency edge a class-defining compile gets.
                ?assertEqual(
                    [<<"AliasChangeProtocolDirectional">>],
                    beamtalk_alias_xref:dependents_of(<<"AliasChangeProtocolDirection">>)
                ),

                %% A live redefinition of the alias picks the protocol up
                %% as a real re-check candidate — confirming a re-check
                %% is actually triggered for it, not just silently
                %% indexed.
                Result = beamtalk_recheck:trigger_alias_change([
                    <<"AliasChangeProtocolDirection">>
                ]),
                ?assertEqual(1, maps:get(total_candidates, Result)),
                ?assert(
                    lists:member(
                        <<"AliasChangeProtocolDirectional">>,
                        maps:get(not_verified_owners, Result)
                    )
                )
            end)
        ]}}.

%%====================================================================
%% Regression: a REPL-inline redefinition of the SAME protocol
%% (`compile_expression`, not `:load`) must NOT lose the alias-xref edge a
%% prior file-compile registered.
%%
%% `beamtalk_alias_xref:register_class/2` is whole-set replacement, not a
%% delta (see its own doc). `compile_protocol_definition_result/1` computes
%% a genuine `referenced_aliases` set for both the file-compile and
%% REPL-inline paths and registers unconditionally for both callers (see
%% that function's doc), so retyping the IDENTICAL protocol inline at the
%% REPL leaves the edge unchanged: the REPL-inline recompile registers the
%% same real `referenced_aliases` set the file-compile did (idempotent
%% re-registration).
%%====================================================================

protocol_definition_repl_inline_recompile_preserves_alias_dependency_test_() ->
    {timeout, 30,
        {foreach, fun alias_recheck_setup/0, fun alias_recheck_teardown/1, [
            ?_test(begin
                State0 = beamtalk_repl_state:new(),
                State1 = declare_alias(
                    <<"AliasChangeProtocolClobberDirection">>,
                    <<"#north | #south | #east">>,
                    State0
                ),

                ProtocolSource =
                    "Protocol define: AliasChangeProtocolClobberDirectional\n"
                    "  heading: d :: AliasChangeProtocolClobberDirection -> Boolean\n",

                %% Turn 1: `:load` the protocol from a file — registers
                %% the real alias-xref edge (same as
                %% protocol_definition_registers_alias_
                %% dependency_test_ above).
                ProtocolPath = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("alias_recheck_protocol_clobber_~s.bt", [
                        beamtalk_test_unique:id()
                    ])
                ),
                ok = file:write_file(ProtocolPath, ProtocolSource),
                {ok, _, _State2} = beamtalk_repl_loader:handle_load(
                    ProtocolPath, State1, beamtalk_repl_compiler:build_class_indexes()
                ),
                ?assertEqual(
                    [<<"AliasChangeProtocolClobberDirectional">>],
                    beamtalk_alias_xref:dependents_of(
                        <<"AliasChangeProtocolClobberDirection">>
                    )
                ),

                %% Turn 2: retype the IDENTICAL protocol inline at the
                %% REPL (`compile_expression`, the `Protocol define:`
                %% typed-directly path) — must compile successfully and
                %% leave the resulting edge unchanged (it re-registers,
                %% but with the same genuinely-computed set, so the
                %% observable dependents_of/1 result is identical to
                %% Turn 1's). Passes State1's
                %% `known_type_alias_sources` explicitly, mirroring the
                %% real production call shape (`beamtalk_repl_eval:do_eval/3`).
                ExprResult = beamtalk_repl_compiler:compile_expression(
                    ProtocolSource,
                    alias_recheck_protocol_clobber_expr,
                    #{},
                    beamtalk_repl_state:known_type_alias_sources(State1)
                ),
                ?assertMatch({ok, protocol_definition, _, _}, ExprResult),
                ?assertEqual(
                    [<<"AliasChangeProtocolClobberDirectional">>],
                    beamtalk_alias_xref:dependents_of(
                        <<"AliasChangeProtocolClobberDirection">>
                    )
                )
            end)
        ]}}.

%%====================================================================
%% A class/protocol declared PURELY inline at the REPL (`compile_expression`,
%% never `:load`ed from a file) with a method signature referencing a type
%% alias registers a `beamtalk_alias_xref` dependency edge: the compiler
%% port computes `referenced_aliases` for the REPL-expression path for both
%% class and protocol definitions, `beamtalk_compiler_port:handle_response/1`
%% forwards the field, and `beamtalk_repl_compiler:compile_class_definition_result/2`
%% calls `register_alias_xref_for_classes/2` the same as the file-compile
%% path (`compile_file_core/4`) does.
%% These two tests are the class/protocol siblings of
%% `protocol_definition_registers_alias_dependency_test_` above, which
%% proves the identical thing through the file-compile (`:load`) path.
%%====================================================================

class_definition_repl_inline_registers_alias_dependency_test_() ->
    {timeout, 30,
        {foreach, fun alias_recheck_setup/0, fun alias_recheck_teardown/1, [
            ?_test(begin
                State0 = beamtalk_repl_state:new(),
                State1 = declare_alias(
                    <<"AliasChangeInlineClassDirection">>,
                    <<"#north | #south | #east">>,
                    State0
                ),

                ClassSource =
                    "Object subclass: AliasChangeInlineClassUser\n"
                    "  heading: d :: AliasChangeInlineClassDirection => d\n",

                %% Declared purely at the REPL (`Object subclass: ...`
                %% typed directly, the `compile_expression` path) —
                %% never `:load`ed from a file. Passes State1's
                %% `known_type_alias_sources` explicitly, mirroring the
                %% real production call shape (`beamtalk_repl_eval:do_eval/3`).
                ExprResult = beamtalk_repl_compiler:compile_expression(
                    ClassSource,
                    alias_recheck_inline_class_expr,
                    #{},
                    beamtalk_repl_state:known_type_alias_sources(State1)
                ),
                ?assertMatch({ok, class_definition, _, _}, ExprResult),
                ?assertEqual(
                    [<<"AliasChangeInlineClassUser">>],
                    beamtalk_alias_xref:dependents_of(
                        <<"AliasChangeInlineClassDirection">>
                    )
                )
            end)
        ]}}.

%% BT-6367: a class whose only use of an alias is one the type checker never
%% resolves itself (a `late` slot's nil-admission check) is still registered as
%% a dependent, so a live redefinition of the alias rechecks it.
late_slot_only_alias_use_registers_alias_dependency_test_() ->
    {timeout, 30,
        {foreach, fun alias_recheck_setup/0, fun alias_recheck_teardown/1, [
            ?_test(begin
                State0 = beamtalk_repl_state:new(),
                State1 = declare_alias(
                    <<"AliasChangeLateSlotKind">>,
                    <<"Integer | String">>,
                    State0
                ),
                ClassSource =
                    "Actor subclass: AliasChangeLateSlotHolder\n"
                    "  late state: kind :: AliasChangeLateSlotKind\n",
                ExprResult = beamtalk_repl_compiler:compile_expression(
                    ClassSource,
                    alias_recheck_late_slot_expr,
                    #{},
                    beamtalk_repl_state:known_type_alias_sources(State1)
                ),
                ?assertMatch({ok, class_definition, _, _}, ExprResult),
                ?assertEqual(
                    [<<"AliasChangeLateSlotHolder">>],
                    beamtalk_alias_xref:dependents_of(<<"AliasChangeLateSlotKind">>)
                )
            end)
        ]}}.

protocol_definition_repl_inline_registers_alias_dependency_test_() ->
    {timeout, 30,
        {foreach, fun alias_recheck_setup/0, fun alias_recheck_teardown/1, [
            ?_test(begin
                State0 = beamtalk_repl_state:new(),
                State1 = declare_alias(
                    <<"AliasChangeInlineProtocolDirection">>,
                    <<"#north | #south | #east">>,
                    State0
                ),

                ProtocolSource =
                    "Protocol define: AliasChangeInlineProtocolDirectional\n"
                    "  heading: d :: AliasChangeInlineProtocolDirection -> Boolean\n",

                %% Declared purely at the REPL (`Protocol define: ...`
                %% typed directly, the `compile_expression` path) —
                %% never `:load`ed from a file. Passes State1's
                %% `known_type_alias_sources` explicitly, mirroring the
                %% real production call shape (`beamtalk_repl_eval:do_eval/3`).
                ExprResult = beamtalk_repl_compiler:compile_expression(
                    ProtocolSource,
                    alias_recheck_inline_protocol_expr,
                    #{},
                    beamtalk_repl_state:known_type_alias_sources(State1)
                ),
                ?assertMatch({ok, protocol_definition, _, _}, ExprResult),
                ?assertEqual(
                    [<<"AliasChangeInlineProtocolDirectional">>],
                    beamtalk_alias_xref:dependents_of(
                        <<"AliasChangeInlineProtocolDirection">>
                    )
                )
            end)
        ]}}.

%%====================================================================
%% A REPL-inline class/protocol redefinition must not clobber a
%% beamtalk_alias_xref edge that came from a FILE-LOCAL type alias — one
%% declared in the same source file as the class/protocol, never entered
%% into the REPL session's own known_type_alias_sources (mirrors the real
%% `stdlib/src/ets.bt` shape: a `type Name = ...` alias and a class
%% referencing it, both declared in the same file).
%%====================================================================

class_definition_repl_inline_redefinition_preserves_file_local_alias_dependency_test_() ->
    {timeout, 30,
        {foreach, fun alias_recheck_setup/0, fun alias_recheck_teardown/1, [
            ?_test(begin
                %% Turn 1: `:load` a file declaring BOTH the alias and
                %% the class referencing it — registers the real
                %% alias-xref edge via the file-compile path (`replace`
                %% mode is correct here: this compile has the complete
                %% picture for its own file).
                FileSource =
                    "type AliasChangeFileLocalDirection = #north | #south | #east\n"
                    "\n"
                    "Object subclass: AliasChangeFileLocalUser\n"
                    "  heading: d :: AliasChangeFileLocalDirection => d\n",
                FilePath = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("alias_recheck_file_local_~s.bt", [
                        beamtalk_test_unique:id()
                    ])
                ),
                ok = file:write_file(FilePath, FileSource),
                State0 = beamtalk_repl_state:new(),
                {ok, _, _State1} = beamtalk_repl_loader:handle_load(
                    FilePath, State0, beamtalk_repl_compiler:build_class_indexes()
                ),
                ?assertEqual(
                    [<<"AliasChangeFileLocalUser">>],
                    beamtalk_alias_xref:dependents_of(<<"AliasChangeFileLocalDirection">>)
                ),

                %% Turn 2: redefine the SAME class purely inline at the
                %% REPL — WITHOUT ever declaring
                %% `AliasChangeFileLocalDirection` at the REPL (no
                %% known_type_alias_sources passed; a fresh session that
                %% never called declare_alias/3 wouldn't have it either),
                %% so this compile's own AliasRegistry has no entry for
                %% it and `referenced_aliases` comes back without it.
                %% `compile_class_definition_result/2`'s whole-set-replace
                %% registration must not clobber the real edge above
                %% with `[]`.
                ClassSource =
                    "Object subclass: AliasChangeFileLocalUser\n"
                    "  heading: d :: AliasChangeFileLocalDirection => d\n",
                ExprResult = beamtalk_repl_compiler:compile_expression(
                    ClassSource, alias_recheck_file_local_expr, #{}
                ),
                ?assertMatch({ok, class_definition, _, _}, ExprResult),
                ?assertEqual(
                    [<<"AliasChangeFileLocalUser">>],
                    beamtalk_alias_xref:dependents_of(<<"AliasChangeFileLocalDirection">>)
                )
            end)
        ]}}.

%% Protocol sibling of
%% `class_definition_repl_inline_redefinition_preserves_file_local_alias_dependency_test_`
%% above — same file-local-alias shape, but for `Protocol define: ...`
%% (`compile_protocol_definition_result/2`'s `additive` branch).
protocol_definition_repl_inline_redefinition_preserves_file_local_alias_dependency_test_() ->
    {timeout, 30,
        {foreach, fun alias_recheck_setup/0, fun alias_recheck_teardown/1, [
            ?_test(begin
                %% Turn 1: `:load` a file declaring BOTH the alias and
                %% the protocol referencing it — registers the real
                %% alias-xref edge via the file-compile path (`replace`
                %% mode is correct here: this compile has the complete
                %% picture for its own file).
                FileSource =
                    "type AliasChangeProtocolFileLocalDirection = #north | #south | #east\n"
                    "\n"
                    "Protocol define: AliasChangeProtocolFileLocalDirectional\n"
                    "  heading: d :: AliasChangeProtocolFileLocalDirection -> Boolean\n",
                FilePath = filename:join(
                    beamtalk_test_fs:base_dir(),
                    io_lib:format("alias_recheck_protocol_file_local_~s.bt", [
                        beamtalk_test_unique:id()
                    ])
                ),
                ok = file:write_file(FilePath, FileSource),
                State0 = beamtalk_repl_state:new(),
                {ok, _, _State1} = beamtalk_repl_loader:handle_load(
                    FilePath, State0, beamtalk_repl_compiler:build_class_indexes()
                ),
                ?assertEqual(
                    [<<"AliasChangeProtocolFileLocalDirectional">>],
                    beamtalk_alias_xref:dependents_of(
                        <<"AliasChangeProtocolFileLocalDirection">>
                    )
                ),

                %% Turn 2: redefine the SAME protocol purely inline at
                %% the REPL — WITHOUT ever declaring
                %% `AliasChangeProtocolFileLocalDirection` at the REPL,
                %% so this compile's own AliasRegistry has no entry for
                %% it and `referenced_aliases` comes back without it.
                %% `compile_protocol_definition_result/2`'s whole-set-replace
                %% registration must not clobber the real edge above
                %% with `[]`.
                ProtocolSource =
                    "Protocol define: AliasChangeProtocolFileLocalDirectional\n"
                    "  heading: d :: AliasChangeProtocolFileLocalDirection -> Boolean\n",
                ExprResult = beamtalk_repl_compiler:compile_expression(
                    ProtocolSource, alias_recheck_protocol_file_local_expr, #{}
                ),
                ?assertMatch({ok, protocol_definition, _, _}, ExprResult),
                ?assertEqual(
                    [<<"AliasChangeProtocolFileLocalDirectional">>],
                    beamtalk_alias_xref:dependents_of(
                        <<"AliasChangeProtocolFileLocalDirection">>
                    )
                )
            end)
        ]}}.

%%====================================================================
%% BT-6330: a class that names the alias only as a field type, a method
%% return type (through another class) or a generic superclass argument is
%% indexed in `beamtalk_alias_xref` and re-checked when the alias changes.
%%
%% The same sources are checked by `beamtalk check` in
%% `crates/beamtalk-cli/tests/cli/cli_check_alias_deps.rs`.
%%====================================================================

%% {Scenario, Dependent, [{ClassName, Source}]}: the files are loaded in
%% order, Dependent last. Each source is `Value subclass:` so a field is legal.
bt6330_scenarios() ->
    [
        {
            field_type_only,
            <<"Bt6330FieldUser">>,
            [
                {<<"Bt6330FieldUser">>, <<
                    "Value subclass: Bt6330FieldUser\n"
                    "  field: n :: Bt6330Num\n"
                    "  total => self.n abs\n"
                >>}
            ]
        },
        {
            return_type_only,
            <<"Bt6330Caller">>,
            [
                {<<"Bt6330Maker">>, <<
                    "Value subclass: Bt6330Maker\n"
                    "  make -> Bt6330Num => self subclassResponsibility\n"
                >>},
                {<<"Bt6330Caller">>, <<
                    "Value subclass: Bt6330Caller\n"
                    "  run: m :: Bt6330Maker => m make abs\n"
                >>}
            ]
        },
        {
            %% `Bag(E)` is a stdlib generic class, so its type parameters are
            %% in the compiler's own hierarchy. The next scenario covers a
            %% user generic class, which is only in the live hierarchy
            %% decoded from BEAM metadata (BT-6368).
            generic_superclass_argument_only,
            <<"Bt6330SuperUser">>,
            [
                {<<"Bt6330SuperUser">>, <<
                    "Bag(Bt6330Num) subclass: Bt6330SuperUser\n"
                    "  total -> Object => super anyOne abs\n"
                >>}
            ]
        },
        {
            %% BT-6368: the same, with a *user* generic class loaded earlier.
            %% Its `type_params` and the subclass's superclass type argument
            %% must survive the BEAM-metadata round trip, or the live recheck
            %% cannot see `first` returns `Bt6330Num` and reports nothing.
            user_generic_superclass_argument_only,
            <<"Bt6368BoxUser">>,
            [
                {<<"Bt6368Box">>, <<
                    "Value subclass: Bt6368Box(T)\n"
                    "  first -> T => self subclassResponsibility\n"
                >>},
                {<<"Bt6368BoxUser">>, <<
                    "Bt6368Box(Bt6330Num) subclass: Bt6368BoxUser\n"
                    "  total -> Object => super first abs\n"
                >>}
            ]
        }
    ].

load_bt6330_class(Source, State) ->
    Path = filename:join(
        beamtalk_test_fs:base_dir(),
        io_lib:format("bt6330_~s.bt", [beamtalk_test_unique:id()])
    ),
    ok = file:write_file(Path, Source),
    {ok, _, NewState} = beamtalk_repl_loader:handle_load(
        Path, State, beamtalk_repl_compiler:build_class_indexes()
    ),
    NewState.

bt6330_alias_change_rechecks_the_dependent_test_() ->
    {timeout, 60,
        {foreach, fun alias_recheck_setup/0, fun alias_recheck_teardown/1, [
            {
                atom_to_list(Scenario),
                ?_test(begin
                    State1 = declare_alias(
                        <<"Bt6330Num">>, <<"Integer">>, beamtalk_repl_state:new()
                    ),
                    lists:foldl(
                        fun({_Class, Source}, State) -> load_bt6330_class(Source, State) end,
                        State1,
                        Classes
                    ),

                    %% The dependency edge itself: the class that names the alias
                    %% only through a field, a return type or a superclass
                    %% argument is a dependent of it.
                    ?assert(
                        lists:member(
                            Dependent, beamtalk_alias_xref:dependents_of(<<"Bt6330Num">>)
                        )
                    ),

                    beamtalk_test_recheck_fixtures:subscribe_self_to_reload_check(),

                    %% Redefine the alias so the dependent's `abs` is no longer
                    %% understood, and the dependent must be re-checked.
                    _State2 = declare_alias(<<"Bt6330Num">>, <<"String">>, State1),
                    wait_for_alias_change_worker(),

                    Event = beamtalk_test_recheck_fixtures:receive_reload_check_announcement(),
                    ?assertEqual(<<"Bt6330Num">>, maps:get(changedClass, Event)),
                    ?assert(lists:member(Dependent, maps:get(checkedOwners, Event))),
                    Findings = beamtalk_workspace_findings_store:for_owner(Dependent),
                    ?assert(
                        lists:any(
                            fun(F) -> binary:match(maps:get(message, F), <<"abs">>) =/= nomatch end,
                            Findings
                        )
                    )
                end)
            }
         || {Scenario, Dependent, Classes} <- bt6330_scenarios()
        ]}}.
