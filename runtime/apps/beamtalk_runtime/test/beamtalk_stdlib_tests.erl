%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_stdlib_tests).

%%% **DDD Context:** Object System Context

-moduledoc "Unit tests for beamtalk_stdlib module.".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

%%% ============================================================================
%%% Test Fixtures
%%% ============================================================================

%% Setup and teardown for stdlib tests
stdlib_setup() ->
    %% Start the real runtime application (xref, ETS heir, bootstrap, pg, ...) the
    %% way a release does, instead of hand-starting bare pieces. The class
    %% registry's shared ETS tables (`beamtalk_class_pids`, ...) are created
    %% by whichever process registers a class first; without the supervised
    %% `beamtalk_ets_heir` they die with that short-lived owner, and every
    %% class then reads as unregistered (BT-4934). xref and bootstrap come up
    %% in their real order, ahead of stdlib, so the xref-indexing regression
    %% test still sees a populated index.
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    %% Class-side shadow flags authoritative
    beamtalk_class_shadow_flags:mark_ready(),
    %% Protocol-only modules (e.g. Printable) register during stdlib load and
    %% their on_load `register_protocol/1` crashes on a missing ETS table.
    beamtalk_protocol_registry:init(),
    %% Cold-boot semantics: `boot_real_stdlib/1` reloads the stdlib modules when
    %% an earlier suite left them loaded without their class processes or xref
    %% rows, so the registration and xref-index assertions below see a real boot.
    %% A surviving class is not re-created by the reload, so its baked xref rows
    %% are not re-indexed after an earlier suite restarted the xref server.
    %% Stop the classes whose index rows `method_bearing_classes_indexed_test`
    %% asserts, so the reload registers them (and their rows) again.
    lists:foreach(
        fun beamtalk_test_class:stop_graceful/1,
        ['Printable', 'TranscriptStream', 'Subprocess']
    ),
    ok = beamtalk_test_boot:reload_stdlib_modules(),
    ok = beamtalk_test_boot:boot_real_stdlib('Printable'),
    ok.

stdlib_teardown(_) ->
    %% Classes are gen_servers that get cleaned up automatically
    ok.

stdlib_test_() ->
    {setup, fun stdlib_setup/0, fun stdlib_teardown/1, [
        {"init registers all primitive classes", fun init_registers_all_classes_test/0},
        {"init is idempotent", fun init_idempotent_test/0},
        {"Integer class is registered", fun integer_class_registered_test/0},
        {"String class is registered", fun string_class_registered_test/0},
        {"True class is registered", fun true_class_registered_test/0},
        {"False class is registered", fun false_class_registered_test/0},
        {"UndefinedObject class is registered", fun nil_class_registered_test/0},
        {"Block class is registered", fun block_class_registered_test/0},
        {"Tuple class is registered", fun tuple_class_registered_test/0},
        {"Beamtalk class is registered", fun system_dictionary_class_registered_test/0},
        {"TranscriptStream class is registered", fun transcript_stream_class_registered_test/0},
        {"backing-module reverse index reflects real native stdlib classes (BT-2736)",
            fun backing_module_index_reflects_real_stdlib_native_classes_test/0},
        {"method-bearing stdlib classes carry baked method_xref (BT-2385)",
            fun method_bearing_classes_indexed_test/0},
        {"Integer class has correct superclass", fun integer_superclass_test/0},
        {"Integer class has expected methods", fun integer_methods_test/0},
        %% Beamtalk class method tests
        {"Beamtalk allClasses returns all classes as class objects",
            fun beamtalk_all_classes_test/0},
        {"Beamtalk classNamed: finds existing class", fun beamtalk_class_named_found_test/0},
        {"Beamtalk classNamed: returns nil for missing class",
            fun beamtalk_class_named_not_found_test/0},
        {"Beamtalk version returns version string", fun beamtalk_version_test/0},
        {"Beamtalk has_method returns true for known methods", fun beamtalk_has_method_test/0}
    ]}.

%%% ============================================================================
%%% Test Cases
%%% ============================================================================

init_registers_all_classes_test() ->
    %% Initialize stdlib (may already be initialized from fixture)
    ok = beamtalk_stdlib:init(),

    %% After init, should have bootstrap + stdlib classes
    ClassesAfter = [
        beamtalk_object_class:class_name(Pid)
     || Pid <- beamtalk_class_registry:all_classes()
    ],
    %% At least 15 expected (3 bootstrap + 10 primitives + 2 workspace-registered classes).
    %% May be more if test fixtures have registered additional classes via on_load.
    ?assert(length(ClassesAfter) >= 15),

    %% Verify expected classes are present
    ?assert(lists:member('ProtoObject', ClassesAfter)),
    ?assert(lists:member('Object', ClassesAfter)),
    ?assert(lists:member('Actor', ClassesAfter)),
    ?assert(lists:member('Integer', ClassesAfter)),
    ?assert(lists:member('String', ClassesAfter)),
    ?assert(lists:member('True', ClassesAfter)),
    ?assert(lists:member('False', ClassesAfter)),
    ?assert(lists:member('UndefinedObject', ClassesAfter)),
    ?assert(lists:member('Block', ClassesAfter)),
    ?assert(lists:member('Tuple', ClassesAfter)),
    ?assert(lists:member('Float', ClassesAfter)),
    ?assert(lists:member('Beamtalk', ClassesAfter)),
    ?assert(lists:member('TranscriptStream', ClassesAfter)).

init_idempotent_test() ->
    %% Call init multiple times
    ok = beamtalk_stdlib:init(),
    ok = beamtalk_stdlib:init(),

    %% Should still have same number of classes (no duplicates)
    Classes = [
        beamtalk_object_class:class_name(Pid)
     || Pid <- beamtalk_class_registry:all_classes()
    ],
    ?assert(length(Classes) >= 15).

integer_class_registered_test() ->
    Pid = beamtalk_class_registry:whereis_class('Integer'),
    ?assertNotEqual(undefined, Pid),
    ?assertEqual('Integer', beamtalk_object_class:class_name(Pid)).

string_class_registered_test() ->
    Pid = beamtalk_class_registry:whereis_class('String'),
    ?assertNotEqual(undefined, Pid),
    ?assertEqual('String', beamtalk_object_class:class_name(Pid)).

true_class_registered_test() ->
    Pid = beamtalk_class_registry:whereis_class('True'),
    ?assertNotEqual(undefined, Pid),
    ?assertEqual('True', beamtalk_object_class:class_name(Pid)).

false_class_registered_test() ->
    Pid = beamtalk_class_registry:whereis_class('False'),
    ?assertNotEqual(undefined, Pid),
    ?assertEqual('False', beamtalk_object_class:class_name(Pid)).

nil_class_registered_test() ->
    Pid = beamtalk_class_registry:whereis_class('UndefinedObject'),
    ?assertNotEqual(undefined, Pid),
    ?assertEqual('UndefinedObject', beamtalk_object_class:class_name(Pid)).

block_class_registered_test() ->
    Pid = beamtalk_class_registry:whereis_class('Block'),
    ?assertNotEqual(undefined, Pid),
    ?assertEqual('Block', beamtalk_object_class:class_name(Pid)).

tuple_class_registered_test() ->
    Pid = beamtalk_class_registry:whereis_class('Tuple'),
    ?assertNotEqual(undefined, Pid),
    ?assertEqual('Tuple', beamtalk_object_class:class_name(Pid)).

system_dictionary_class_registered_test() ->
    Pid = beamtalk_class_registry:whereis_class('Beamtalk'),
    ?assertNotEqual(undefined, Pid),
    ?assertEqual('Beamtalk', beamtalk_object_class:class_name(Pid)).

transcript_stream_class_registered_test() ->
    Pid = beamtalk_class_registry:whereis_class('TranscriptStream'),
    ?assertNotEqual(undefined, Pid),
    ?assertEqual('TranscriptStream', beamtalk_object_class:class_name(Pid)).

%% The backing-module reverse index (write side: beamtalk_object_class
%% :init/1's beamtalk_class_registry:record_backing_module_entry/3 call) is
%% populated from each class's *real, compiled* `__beamtalk_meta/0` here —
%% unlike the beamtalk_class_registry_tests.erl coverage, which passes a
%% hand-built `meta` map directly in ClassInfo. `Subprocess` / `TranscriptStream`
%% / `ReactiveSubprocess` (Actor subclass: ... native: ...) are exactly the
%% shape `delegate_callers_of_native_module/1` (LiveView "Callers" op) looks up
%% by backing module, so this is the real end-to-end write-side contract: a
%% normal stdlib load must leave the index resolvable by native module name,
%% with no unrelated classes bleeding into the wrong bucket.
backing_module_index_reflects_real_stdlib_native_classes_test() ->
    ?assertEqual(
        ['Subprocess'], beamtalk_class_registry:classes_backing_module(beamtalk_subprocess)
    ),
    %% BT-5862: TranscriptStream is a plain Beamtalk actor, with no native backing module.
    ?assertEqual(
        [],
        beamtalk_class_registry:classes_backing_module(beamtalk_transcript_stream)
    ),
    ?assertEqual(
        ['ReactiveSubprocess'],
        beamtalk_class_registry:classes_backing_module(beamtalk_reactive_subprocess)
    ),
    %% A module that backs no stdlib class stays the honest empty state.
    ?assertEqual(
        [], beamtalk_class_registry:classes_backing_module(bt_no_such_native_backing_module_xyz)
    ),
    %% A plain (non-native) class is never indexed under its own module name.
    ?assertEqual([], beamtalk_class_registry:classes_backing_module('Integer')).

%% These method-bearing stdlib classes each need their own baked method_xref
%% so they appear in `xref_class_gen` rather than falling to the miss-policy
%% source-scan fallback (one `xref_miss` warning per query). Three distinct
%% class shapes:
%%   * `Printable` — a `Protocol define:`; its class object's two class-side
%%     methods (`requiredMethods`/`conformingClasses`) are runtime funs created
%%     in beamtalk_protocol_registry, which bakes their method_xref.
%%   * `TranscriptStream` / `Subprocess` — `native:` actors whose facade
%%     `register_class/0` (native_facade.rs) bakes method_xref like the
%%     standard path.
%% Asserts each appears in the `xref_class_gen` index after a normal stdlib load.
%% White-box: reads the `xref_class_gen` index table; the test is that each method-bearing class appears there, and no public reader answers that.
method_bearing_classes_indexed_test() ->
    Indexed = fun(Class) -> ets:lookup(xref_class_gen, Class) =/= [] end,
    ?assert(Indexed('Printable')),
    ?assert(Indexed('TranscriptStream')),
    ?assert(Indexed('Subprocess')).

integer_superclass_test() ->
    Pid = beamtalk_class_registry:whereis_class('Integer'),
    Superclass = beamtalk_object_class:superclass(Pid),
    ?assertEqual('Number', Superclass).

integer_methods_test() ->
    Pid = beamtalk_class_registry:whereis_class('Integer'),
    %% ADR 0032 Phase 1: methods/1 returns local-only selectors.
    %% Inherited methods (e.g. 'class' from Object) are not included.
    Methods = beamtalk_object_class:methods(Pid),

    %% Check Integer-local expected methods
    ?assert(lists:member('+', Methods)),
    ?assert(lists:member('-', Methods)),
    ?assert(lists:member('*', Methods)),
    ?assert(lists:member('asString', Methods)),
    %% 'class' is inherited from Object — not in local methods list
    ?assertNot(lists:member('class', Methods)).

%%% ============================================================================
%%% Beamtalk Class Method Tests
%%% ============================================================================

beamtalk_all_classes_test() ->
    %% Call Beamtalk allClasses via dispatch
    Classes = beamtalk_stdlib:dispatch(allClasses, [], 'Beamtalk'),

    %% Should return a list of class objects (class-tagged tuples)
    ?assert(is_list(Classes)),
    % At least bootstrap + stdlib classes
    ?assert(length(Classes) >= 10),

    %% All entries should be class objects
    lists:foreach(
        fun(C) -> ?assertMatch({?BT_CLASS_OBJECT_TAG, _, _}, C) end,
        Classes
    ),

    %% Extract class names for membership checks
    ClassTags = [element(2, C) || C <- Classes],
    ?assert(lists:member('Integer', ClassTags)),
    ?assert(lists:member('String', ClassTags)),
    ?assert(lists:member('True', ClassTags)),
    ?assert(lists:member('False', ClassTags)),
    ?assert(lists:member('Block', ClassTags)),
    ?assert(lists:member('Beamtalk', ClassTags)),
    ?assert(lists:member('TranscriptStream', ClassTags)),
    ?assert(lists:member('ProtoObject', ClassTags)),
    ?assert(lists:member('Object', ClassTags)),
    ?assert(lists:member('Actor', ClassTags)).

beamtalk_class_named_found_test() ->
    %% Look up an existing class
    Result = beamtalk_stdlib:dispatch('classNamed:', ['Integer'], 'Beamtalk'),

    %% Should return a wrapped class object
    ?assertMatch({?BT_CLASS_OBJECT_TAG, 'Integer', _Pid}, Result),

    %% Extract the pid and verify it's the Integer class
    {?BT_CLASS_OBJECT_TAG, 'Integer', Pid} = Result,
    ?assert(is_pid(Pid)),
    ?assertEqual('Integer', beamtalk_object_class:class_name(Pid)).

beamtalk_class_named_not_found_test() ->
    %% Look up a non-existent class
    Result = beamtalk_stdlib:dispatch('classNamed:', ['NonExistentClass'], 'Beamtalk'),

    %% Should return nil
    ?assertEqual(nil, Result).

beamtalk_version_test() ->
    %% Call Beamtalk version
    Version = beamtalk_stdlib:dispatch(version, [], 'Beamtalk'),

    %% Should return a non-empty binary version string
    ?assert(is_binary(Version)),
    ?assert(byte_size(Version) > 0).

beamtalk_has_method_test() ->
    %% Check has_method for known methods
    ?assert(beamtalk_stdlib:has_method(allClasses)),
    ?assert(beamtalk_stdlib:has_method('classNamed:')),
    ?assert(beamtalk_stdlib:has_method(version)),

    %% Check has_method for unknown methods
    ?assertNot(beamtalk_stdlib:has_method(unknownMethod)),
    ?assertNot(beamtalk_stdlib:has_method(fooBar)).

%%% ============================================================================
%%% Topological Sort Tests
%%% ============================================================================

topo_sort_test_() ->
    [
        {"linear chain sorts correctly (tuples)", fun topo_sort_linear_chain_test/0},
        {"diamond dependency sorts correctly", fun topo_sort_diamond_test/0},
        {"single entry sorts correctly", fun topo_sort_single_test/0},
        {"empty list sorts correctly", fun topo_sort_empty_test/0},
        {"external superclass treated as ready", fun topo_sort_external_super_test/0},
        {"map entries sort correctly (ADR 0070)", fun topo_sort_map_entries_test/0},
        {"mixed tuple and map entries sort correctly", fun topo_sort_mixed_test/0}
    ].

topo_sort_linear_chain_test() ->
    %% C -> B -> A (C depends on B, B depends on A)
    Entries = [{mod_c, 'C', 'B'}, {mod_a, 'A', 'External'}, {mod_b, 'B', 'A'}],
    Result = beamtalk_module_activation:topo_sort(Entries),
    Names = [Class || {_, Class, _} <- Result],
    %% A must come before B, B must come before C
    PosA = pos(Names, 'A'),
    PosB = pos(Names, 'B'),
    PosC = pos(Names, 'C'),
    ?assert(PosA < PosB),
    ?assert(PosB < PosC).

topo_sort_diamond_test() ->
    %% D depends on B and C; B and C both depend on A
    Entries = [{mod_d, 'D', 'B'}, {mod_b, 'B', 'A'}, {mod_c, 'C', 'A'}, {mod_a, 'A', 'External'}],
    Result = beamtalk_module_activation:topo_sort(Entries),
    Names = [Class || {_, Class, _} <- Result],
    PosA = pos(Names, 'A'),
    PosB = pos(Names, 'B'),
    PosD = pos(Names, 'D'),
    ?assert(PosA < PosB),
    ?assert(PosB < PosD orelse pos(Names, 'C') < PosD).

topo_sort_single_test() ->
    Result = beamtalk_module_activation:topo_sort([{mod_a, 'A', 'Object'}]),
    ?assertEqual([{mod_a, 'A', 'Object'}], Result).

topo_sort_empty_test() ->
    ?assertEqual([], beamtalk_module_activation:topo_sort([])).

topo_sort_external_super_test() ->
    %% Both depend on external 'Object' — both should be ready in first wave
    Entries = [{mod_a, 'A', 'Object'}, {mod_b, 'B', 'Object'}],
    Result = beamtalk_module_activation:topo_sort(Entries),
    ?assertEqual(2, length(Result)).

topo_sort_map_entries_test() ->
    %% ADR 0070 Phase 4: Map format class entries sort correctly
    Entries = [
        #{
            name => 'C',
            module => mod_c,
            parent => 'B',
            package => stdlib,
            kind => object,
            type_params => []
        },
        #{
            name => 'A',
            module => mod_a,
            parent => 'External',
            package => stdlib,
            kind => object,
            type_params => []
        },
        #{
            name => 'B',
            module => mod_b,
            parent => 'A',
            package => stdlib,
            kind => value,
            type_params => []
        }
    ],
    Result = beamtalk_module_activation:topo_sort(Entries),
    Names = [maps:get(name, E) || E <- Result],
    PosA = pos(Names, 'A'),
    PosB = pos(Names, 'B'),
    PosC = pos(Names, 'C'),
    ?assert(PosA < PosB),
    ?assert(PosB < PosC).

topo_sort_mixed_test() ->
    %% Backward compatibility: mixed tuple and map entries
    Entries = [
        #{
            name => 'B',
            module => mod_b,
            parent => 'A',
            package => stdlib,
            kind => actor,
            type_params => []
        },
        {mod_a, 'A', 'External'}
    ],
    Result = beamtalk_module_activation:topo_sort(Entries),
    ?assertEqual(2, length(Result)).

pos(List, Elem) ->
    pos(List, Elem, 1).
pos([Elem | _], Elem, N) -> N;
pos([_ | T], Elem, N) -> pos(T, Elem, N + 1).

%%% ============================================================================
%%% Dispatch Error Tests
%%% ============================================================================

dispatch_unknown_selector_test_() ->
    {setup, fun stdlib_setup/0, fun stdlib_teardown/1, [
        {"dispatch unknown selector raises does_not_understand",
            fun dispatch_unknown_selector_test/0}
    ]}.

dispatch_unknown_selector_test() ->
    ?assertBtError(
        does_not_understand, 'Beamtalk', beamtalk_stdlib:dispatch(nonExistentMethod, [], 'Beamtalk')
    ).

%%% ============================================================================
%%% format_bt_module/1 Tests
%%% ============================================================================

format_bt_module_test_() ->
    [
        {"dotted module path",
            ?_assertEqual(
                "bt.stdlib.integer", beamtalk_stdlib:format_bt_module('bt@stdlib@integer')
            )},
        {"single segment module",
            ?_assertEqual("beamtalk_runtime", beamtalk_stdlib:format_bt_module(beamtalk_runtime))},
        {"deeply nested module",
            ?_assertEqual(
                "bt.sicp.scheme.lambda",
                beamtalk_stdlib:format_bt_module('bt@sicp@scheme@lambda')
            )},
        {"no @ signs", ?_assertEqual("simple", beamtalk_stdlib:format_bt_module(simple))}
    ].

%%% ============================================================================
%%% class_entry_module/1 Tests
%%% ============================================================================

class_entry_module_map_test() ->
    Entry = #{
        name => 'Integer',
        module => 'bt@stdlib@integer',
        parent => 'Number',
        package => stdlib,
        kind => value,
        type_params => []
    },
    ?assertEqual('bt@stdlib@integer', beamtalk_stdlib:class_entry_module(Entry)).

class_entry_module_tuple_test() ->
    Entry = {mod_a, 'A', 'Object'},
    ?assertEqual(mod_a, beamtalk_stdlib:class_entry_module(Entry)).

%%% ============================================================================
%%% find_stdlib_ebin/0 Tests
%%% ============================================================================

find_stdlib_ebin_test() ->
    %% After build, stdlib should be loaded and ebin should exist
    Dir = beamtalk_stdlib:find_stdlib_ebin(),
    ?assert(is_list(Dir)),
    %% Should end with "ebin"
    ?assertEqual("ebin", filename:basename(Dir)).

%%% ============================================================================
%%% start_link/0 Tests
%%% ============================================================================

start_link_test_() ->
    {setup, fun stdlib_setup/0, fun stdlib_teardown/1, [
        {"start_link returns pid", fun start_link_returns_pid_test/0}
    ]}.

start_link_returns_pid_test() ->
    %% start_link spawns a proc_lib process
    %% Trap exits so the test process isn't killed when we clean up.
    OldTrap = process_flag(trap_exit, true),
    try
        {ok, Pid} = beamtalk_stdlib:start_link(),
        ?assert(is_pid(Pid)),
        ?assert(is_process_alive(Pid)),
        %% Cleanup
        exit(Pid, shutdown),
        receive
            {'EXIT', Pid, _} -> ok
        after 1000 -> error({exit_not_received, Pid})
        end
    after
        process_flag(trap_exit, OldTrap)
    end.

%%% ============================================================================
%%% stdlib_loop/0 Tests
%%% ============================================================================

start_link_stays_alive_on_message_test_() ->
    {setup, fun stdlib_setup/0, fun stdlib_teardown/1, [
        fun start_link_handles_unknown_message_test/0
    ]}.

start_link_handles_unknown_message_test() ->
    %% The idle loop drains arbitrary messages and keeps running.
    OldTrap = process_flag(trap_exit, true),
    try
        {ok, Pid} = beamtalk_stdlib:start_link(),
        %% Send an arbitrary message — the loop should consume it and continue.
        Pid ! {arbitrary, message, 123},
        Pid ! another_message,
        %% Wait until the loop has processed the messages.
        ok = beamtalk_test_wait:idle(Pid),
        ?assert(is_process_alive(Pid)),
        exit(Pid, shutdown),
        receive
            {'EXIT', Pid, _} -> ok
        after 1000 -> error({exit_not_received, Pid})
        end
    after
        process_flag(trap_exit, OldTrap)
    end.

%%% ============================================================================
%%% load_protocol_modules/0 Tests
%%% ============================================================================

load_protocol_modules_test_() ->
    {setup, fun stdlib_setup/0, fun stdlib_teardown/1, [
        fun load_protocol_modules_idempotent_test/0,
        fun load_protocol_modules_missing_module_test/0,
        fun load_protocol_modules_unset_env_test/0
    ]}.

load_protocol_modules_idempotent_test() ->
    %% Calling load_protocol_modules/0 after stdlib init should be a no-op
    %% that successfully re-loads the already-loaded protocol modules.
    ?assertEqual(ok, beamtalk_stdlib:load_protocol_modules()).

load_protocol_modules_missing_module_test() ->
    %% Inject a non-existent module name and verify the warning path runs
    %% without crashing the loader.
    Original = application:get_env(beamtalk_stdlib, protocol_modules),
    try
        application:set_env(
            beamtalk_stdlib, protocol_modules, [nonexistent_bt_module_xyz]
        ),
        ?assertEqual(ok, beamtalk_stdlib:load_protocol_modules())
    after
        case Original of
            {ok, Value} -> application:set_env(beamtalk_stdlib, protocol_modules, Value);
            undefined -> application:unset_env(beamtalk_stdlib, protocol_modules)
        end
    end.

load_protocol_modules_unset_env_test() ->
    %% Temporarily unset protocol_modules env — should return ok without crashing.
    Original = application:get_env(beamtalk_stdlib, protocol_modules),
    try
        application:unset_env(beamtalk_stdlib, protocol_modules),
        ?assertEqual(ok, beamtalk_stdlib:load_protocol_modules())
    after
        case Original of
            {ok, Value} -> application:set_env(beamtalk_stdlib, protocol_modules, Value);
            undefined -> ok
        end
    end.

%%% ============================================================================
%%% discover_and_load_fallback/1 Tests
%%% ============================================================================

discover_and_load_fallback_missing_dir_test() ->
    %% Non-existent directory should log a warning but not crash.
    ?assertEqual(
        ok, beamtalk_stdlib:discover_and_load_fallback("_bt_nonexistent_ebin_dir_for_test")
    ).

discover_and_load_fallback_empty_dir_test() ->
    %% Create an empty temp directory — should list it successfully with no modules.
    TmpDir = filename:join(
        "_bt_eunit_stdlib_fallback", beamtalk_test_unique:id()
    ),
    try
        ok = filelib:ensure_path(TmpDir),
        ?assertEqual(ok, beamtalk_stdlib:discover_and_load_fallback(TmpDir))
    after
        file:del_dir_r("_bt_eunit_stdlib_fallback")
    end.

discover_and_load_fallback_with_beam_files_test() ->
    %% Directory with a valid .beam file (use the stdlib ebin itself).
    EbinDir = beamtalk_stdlib:find_stdlib_ebin(),
    case filelib:is_dir(EbinDir) of
        true ->
            ?assertEqual(ok, beamtalk_stdlib:discover_and_load_fallback(EbinDir));
        false ->
            %% Stdlib not built — skip
            ok
    end.
