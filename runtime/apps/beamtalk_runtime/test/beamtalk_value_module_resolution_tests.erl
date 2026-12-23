%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_value_module_resolution_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
Regression tests for BT-4053: a dynamic send to a Value instance of a
registered class must not reach `code_server`.

`beamtalk_primitive:send/3` on a tagged map resolves the class's module through
`module_for_value/1` (the `bt@stdlib@…` candidate) and `class_name_to_module/1`
(the `bt@…` candidate). For a package-qualified class
(`bt@{package}@{snake_case}`) neither candidate exists, and both used to be
probed with `code:ensure_loaded/1` on every send: two failed `code_server`
round trips (~70-190 µs each), serialised across every process in the node.
Resolution now reads the class's registered module from
`beamtalk_class_metadata` first.

The tests trace `code_server:call/1` (the single entry point for every
`code:ensure_loaded/1` miss) on a worker process that performs the sends, so
any reintroduced probe on the hot path fails them.

BT-4071: a send the class module does not define falls through to
`beamtalk_primitive:runtime_instance_method/2`. That lookup must resolve from
the published method records (cached), never building a `CompiledMethod` or
reading `beamtalk_xref`. `self hasField: #x` used to cost ~15-20 µs, almost
all of it two full copies of `xref_class_gen` to fill a provenance field
nobody read.

`class_of_object_by_name/1` memoises the class object in
`beamtalk_class_derived_cache`, so a warm `p class` makes no registry,
metadata or atom-construction call.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").
-include("beamtalk_class_derived_cache.hrl").

%% A class name whose `bt@pkg_hot_value` / `bt@stdlib@pkg_hot_value`
%% convention modules do not exist, registered with package-qualified modules.
-define(CLASS, 'PkgHotValue').
-define(MOD, 'bt@hotpkg@pkg_hot_value').
-define(MOD2, 'bt@hotpkg2@pkg_hot_value').
-define(MODULE_LESS, 'PkgHotModuleLess').

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    %% A release loads every module up front (embedded mode); a bare EUnit node
    %% loads them lazily, and each lazy load is a code_server call that the
    %% "no code_server call" assertions below would count (BT-4934).
    ok = beamtalk_test_boot:load_runtime_modules(),
    ok = load_accessor_module(?MOD, x),
    ok = load_accessor_module(?MOD2, y),
    ok.

cleanup(_) ->
    lists:foreach(
        fun(M) ->
            beamtalk_test_module:unload(M)
        end,
        [?MOD, ?MOD2]
    ).

value_module_resolution_test_() ->
    {setup, fun setup/0, fun cleanup/1, [
        {"package Value send and respondsTo: make no code_server call",
            fun package_value_send_makes_no_code_server_call/0},
        {"redefinition and removal of the class are seen by the next send",
            fun resolution_follows_class_redefinition/0},
        {"module-less class resolves without a code_server call",
            fun module_less_class_makes_no_code_server_call/0},
        {"builder-class new/lookup/has_method_local make no code_server call (BT-4056)",
            fun module_less_class_paths_make_no_code_server_call/0},
        {"warm Value sends do no module-name string work (BT-4064)",
            fun warm_value_send_does_no_string_work/0},
        {"warm `class` builds no atoms and reads no registry (BT-4117)",
            fun warm_class_of_object_builds_no_atoms/0},
        {"exception bit follows a superclass change (BT-4064)",
            fun exception_bit_follows_superclass_change/0},
        {"a cached module that is purged and reloaded is re-derived (BT-4064)",
            fun purged_module_is_rederived/0},
        {"inherited Object send makes no xref or CompiledMethod work (BT-4071)",
            fun inherited_object_send_makes_no_xref_call/0},
        {"fun-backed methods added or replaced at runtime are seen by the next send (BT-4071)",
            fun runtime_method_changes_are_seen_by_next_send/0},
        {"BT-4624: perform: finds fun-backed methods of a module-less class",
            fun perform_finds_runtime_fun_methods/0},
        {"BT-4642: perform: of a fun-backed method relays `^` and script-exit throws",
            fun perform_relays_nlr_and_script_exit_from_runtime_fun/0},
        {"method_origin/3 copies no generation table (BT-4071)",
            fun method_origin_copies_no_generation_table/0},
        {"warm tagged-class dispatch is a per-process memo hit, no ETS read (BT-4623)",
            fun memo_hit_reads_no_ets/0},
        {"memo follows re-registration under another module (BT-4623)",
            fun memo_follows_reregistration/0},
        {"memo follows an ancestor reparented into Exception (BT-4623)",
            fun memo_follows_ancestor_reparent/0},
        {"memo of a purged module is re-derived (BT-4623)",
            fun memo_of_purged_module_is_rederived/0},
        {"an uncacheable answer is not memoised (BT-4623)",
            fun uncacheable_answer_is_not_memoised/0},
        {"without a generation nothing is memoised (BT-4623)", fun no_generation_memoises_nothing/0}
    ]}.

%% BT-4984: an untyped send to a Value whose class module exports `dispatch/3`
%% takes a short path through `beamtalk_primitive:send/3`. These tests pin the
%% behaviour that path must keep (they pass on the tree before it), and the one
%% thing it must change (the call count).
untyped_value_send_test_() ->
    {setup, fun setup/0, fun fast_cleanup/1, [
        {"BT-4984: reload that changes, removes or adds a method is seen by the next send",
            fun fast_reload_is_seen_by_next_send/0},
        {"BT-4984: re-registration under another module is seen by the next send",
            fun fast_reregistration_is_seen_by_next_send/0},
        {"BT-4984: an inherited method follows a reload of the superclass module",
            fun fast_inherited_follows_superclass_reload/0},
        {"BT-4984: receivers that are not a tagged-map Value dispatch as before",
            fun fast_other_receivers_dispatch_as_before/0},
        {"BT-4984: does_not_understand and immutable_value errors are the same cold and warm",
            fun fast_errors_are_same_cold_and_warm/0},
        {"BT-4984: a warm untyped Value send makes at most 9 calls",
            fun fast_warm_send_call_count/0},
        {"BT-5988: a warm untyped Value send probes function_exported/3 not at all",
            fun fast_warm_send_makes_no_function_exported_probe/0},
        {"BT-5988: unloading a warm class module and bumping the generation re-resolves",
            fun fast_unload_then_invalidate_is_seen_by_next_send/0},
        {"BT-6608: a warm untyped Value send reads the generation with one BIF",
            fun fast_warm_send_reads_generation_once/0},
        {"BT-6608: a warm sender's next send sees a re-registration made by another process",
            fun fast_warm_sender_sees_other_process_reregistration/0},
        {"BT-6571: an exception class's own dispatch/3 answers its sends",
            fun fast_exception_class_dispatches_through_own_module/0}
    ]}.

package_value_send_makes_no_code_server_call() ->
    %% Neither naming-convention candidate exists, so probing either one would
    %% be a code_server miss.
    ?assertNot(erlang:module_loaded(beamtalk_module_name:to_module_atom(?CLASS))),
    ?assertNot(erlang:module_loaded(beamtalk_module_name:to_stdlib_module_atom(?CLASS))),
    Class = beamtalk_test_class:start(?CLASS, class_info(?MOD)),
    Self = #{'$beamtalk_class' => ?CLASS, x => 7},
    try
        {Results, Calls} = code_server_calls_during(fun() ->
            [
                beamtalk_primitive:class_name_to_module(?CLASS),
                beamtalk_primitive:send(Self, getX, []),
                beamtalk_primitive:send(Self, getX, []),
                beamtalk_primitive:responds_to(Self, getX),
                beamtalk_primitive:responds_to(Self, nonexistent)
            ]
        end),
        ?assertEqual([?MOD, 7, 7, true, false], Results),
        ?assertEqual([], Calls)
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

resolution_follows_class_redefinition() ->
    %% Resolution reads the class's metadata row on every send — there is no
    %% separate cache — so a redefinition that moves the class to another
    %% module (merge_identity/5, the hot-reload write) or the class's removal
    %% (terminate/2 deletes the row) is seen by the very next send.
    Class = beamtalk_test_class:start(?CLASS, class_info(?MOD)),
    Self = #{'$beamtalk_class' => ?CLASS, x => 1, y => 2},
    try
        ?assertEqual(1, beamtalk_primitive:send(Self, getX, [])),
        ok = beamtalk_test_class_row:merge_identity(?CLASS, ?MOD2, [], none, false),
        ?assertEqual(?MOD2, beamtalk_primitive:class_name_to_module(?CLASS)),
        ?assertEqual(2, beamtalk_primitive:send(Self, getX, []))
    after
        beamtalk_test_class:stop_graceful(Class)
    end,
    ?assertEqual(not_found, beamtalk_class_metadata:lookup_module(?CLASS)),
    ?assertEqual(
        beamtalk_module_name:to_module_atom(?CLASS),
        beamtalk_primitive:class_name_to_module(?CLASS)
    ),
    ?assertBtError(does_not_understand, _, getX, beamtalk_primitive:send(Self, getX, [])).

module_less_class_makes_no_code_server_call() ->
    %% A builder-built class registers its own name as its "module"
    %% (beamtalk_object_class:init/1's default). That is never a loadable
    %% module, so it must not be probed on each send either.
    Class = beamtalk_test_class:start(?MODULE_LESS, class_info(undefined)),
    try
        {Module, Calls} = code_server_calls_during(fun() ->
            beamtalk_primitive:class_name_to_module(?MODULE_LESS)
        end),
        ?assertEqual(?MODULE_LESS, Module),
        ?assertEqual([], Calls)
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

module_less_class_paths_make_no_code_server_call() ->
    %% BT-4056: module-less ancestors and the class itself must not be probed
    %% by `new`, dispatch lookup or has_method_local/2. Trace the class processes too.
    Base = beamtalk_test_class:start('ZzMlBase', class_info(undefined, 'Object', [foo])),
    Sub = beamtalk_test_class:start('ZzMlSub', class_info(undefined, 'ZzMlBase')),
    try
        {Result, Calls} = calls_during([{code_server, call, 1}], class_pids([Base, Sub]), fun() ->
            _ = beamtalk_class_dispatch:class_send(Sub, new, []),
            _ = beamtalk_class_dispatch:class_send(Base, new, []),
            %% `foo` is defined on Base, so the walk reaches
            %% dispatchable_module/1 (and its class-name thunk).
            _ = beamtalk_dispatch:lookup(
                foo, [], #{'$beamtalk_class' => 'ZzMlSub'}, #{}, 'ZzMlSub'
            ),
            _ = beamtalk_object_class:has_method_local(Base, foo),
            ok
        end),
        ?assertEqual(ok, Result),
        ?assertEqual([], [R || {code_server, call, [R]} <- Calls])
    after
        beamtalk_test_class:stop_graceful(Sub),
        beamtalk_test_class:stop_graceful(Base)
    end.

warm_value_send_does_no_string_work() ->
    %% BT-4064: after the first send, resolving a Value class's dispatch module
    %% is a cache hit — no CamelCase -> snake_case conversion
    %% (beamtalk_module_name, built on `string`) and no superclass walk.
    Class = beamtalk_test_class:start(?CLASS, class_info(?MOD)),
    Self = #{'$beamtalk_class' => ?CLASS, x => 7},
    Duration = #{'$beamtalk_class' => 'Duration', millis => 5},
    try
        %% Warm both classes (the first send derives and caches).
        7 = beamtalk_primitive:send(Self, getX, []),
        5 = beamtalk_primitive:send(Duration, asMilliseconds, []),
        {Results, Calls} = calls_during(
            [
                {beamtalk_module_name, '_', '_'},
                {string, '_', '_'},
                {beamtalk_class_registry, inherits_from, 2},
                {code_server, call, 1}
            ],
            fun() ->
                [
                    beamtalk_primitive:send(Self, getX, []),
                    beamtalk_primitive:responds_to(Self, getX),
                    beamtalk_primitive:send(Duration, asMilliseconds, []),
                    beamtalk_primitive:responds_to(Duration, asMilliseconds)
                ]
            end
        ),
        ?assertEqual([7, true, 5, true], Results),
        ?assertEqual([], Calls)
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

warm_class_of_object_builds_no_atoms() ->
    %% With the class object cached, a warm class_of_object_by_name/1
    %% is a counter read + ETS read + pid liveness check — no registry_name,
    %% class_object_tag, whereis or metadata read. The cold call is traced
    %% first as a positive control that the patterns actually catch those.
    Patterns = [
        {beamtalk_class_registry, '_', '_'},
        {beamtalk_class_metadata, '_', '_'},
        {beamtalk_object_class, module_name, 1},
        {erlang, list_to_atom, 1},
        {erlang, atom_to_list, 1},
        {erlang, binary_to_atom, 2},
        {erlang, atom_to_binary, 2}
    ],
    Class = beamtalk_test_class:start(?CLASS, class_info(?MOD)),
    try
        {Cold, ColdCalls} = calls_during(Patterns, fun() ->
            beamtalk_primitive:class_of_object_by_name(?CLASS)
        end),
        ?assertMatch({?BT_CLASS_OBJECT_TAG, 'PkgHotValue'}, Cold),
        ?assertNotEqual([], [C || C = {beamtalk_class_registry, _, _} <- ColdCalls]),
        {Warm, WarmCalls} = calls_during(Patterns, fun() ->
            [beamtalk_primitive:class_of_object_by_name(?CLASS) || _ <- lists:seq(1, 10)]
        end),
        ?assertEqual([Cold || _ <- lists:seq(1, 10)], Warm),
        ?assertEqual([], WarmCalls)
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

exception_bit_follows_superclass_change() ->
    %% The cached "is this an Exception subclass?" bit depends on the class's
    %% superclass row; re-parenting the class (merge_identity/5, the hot-reload
    %% write) must be seen by the next send.
    Class = beamtalk_test_class:start(?CLASS, class_info(?MOD)),
    Self = #{'$beamtalk_class' => ?CLASS, x => 7},
    try
        ?assert(beamtalk_primitive:responds_to(Self, getX)),
        ?assertNot(beamtalk_class_derived_cache:inherits_from(?CLASS, 'Exception')),
        ok = beamtalk_test_class_row:merge_identity(?CLASS, ?MOD, [], 'Exception', false),
        ?assert(beamtalk_class_derived_cache:inherits_from(?CLASS, 'Exception')),
        %% Now dispatched by bt@stdlib@exception, which has no getX.
        ?assertNot(beamtalk_primitive:responds_to(Self, getX)),
        ok = beamtalk_test_class_row:merge_identity(?CLASS, ?MOD, [], none, false),
        ?assertNot(beamtalk_class_derived_cache:inherits_from(?CLASS, 'Exception')),
        ?assert(beamtalk_primitive:responds_to(Self, getX))
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

purged_module_is_rederived() ->
    %% Code loading is not a metadata write, so the cache re-checks that a
    %% cached module is still loaded. Purging the class's module (the class
    %% stays registered) must not leave sends calling into a stale answer, and
    %% reloading it must bring the warm path back.
    Class = beamtalk_test_class:start(?CLASS, class_info(?MOD)),
    Self = #{'$beamtalk_class' => ?CLASS, x => 7},
    try
        ?assertEqual(7, beamtalk_primitive:send(Self, getX, [])),
        beamtalk_test_module:unload(?MOD),
        code:purge(?MOD),
        ?assertNot(erlang:module_loaded(?MOD)),
        ?assertBtError(does_not_understand, _, getX, beamtalk_primitive:send(Self, getX, [])),
        ok = load_accessor_module(?MOD, x),
        ?assertEqual(7, beamtalk_primitive:send(Self, getX, [])),
        {Results, Calls} = code_server_calls_during(fun() ->
            [beamtalk_primitive:send(Self, getX, []), beamtalk_primitive:send(Self, getX, [])]
        end),
        ?assertEqual([7, 7], Results),
        ?assertEqual([], Calls)
    after
        beamtalk_test_class:stop_graceful(Class),
        _ = load_accessor_module(?MOD, x)
    end.

inherited_object_send_makes_no_xref_call() ->
    %% `hasField:` is not in the class module, so the send falls through to
    %% runtime_instance_method/2, which resolves ?CLASS -> Object.
    Class = beamtalk_test_class:start(?CLASS, class_info(?MOD, 'Object')),
    Self = #{'$beamtalk_class' => ?CLASS, x => 7},
    try
        true = beamtalk_primitive:send(Self, 'hasField:', [x]),
        {Results, Calls} = calls_during(
            [
                {beamtalk_xref, '_', '_'},
                {ets, tab2list, 1},
                {beamtalk_object_class_read, compiled_method_map, 7},
                {beamtalk_object_class, method, 2},
                {gen_server, call, '_'}
            ],
            fun() ->
                [
                    beamtalk_primitive:send(Self, 'hasField:', [x]),
                    beamtalk_primitive:send(Self, 'hasField:', [nope]),
                    beamtalk_primitive:responds_to(Self, 'hasField:')
                ]
            end
        ),
        ?assertEqual([true, false, true], Results),
        ?assertEqual([], Calls)
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

runtime_method_changes_are_seen_by_next_send() ->
    %% The dispatch-time lookup is memoised; installing a fun (publish_reflection ->
    %% put_method_records/3) must invalidate it.
    Class = beamtalk_test_class:start(?MODULE_LESS, class_info(undefined, 'Object')),
    Self = #{'$beamtalk_class' => ?MODULE_LESS},
    try
        ?assertBtError(does_not_understand, _, answer, beamtalk_primitive:send(Self, answer, [])),
        ?assertNot(beamtalk_primitive:responds_to(Self, answer)),
        ok = beamtalk_test_class_row:install_instance_fun(Class, answer, fun(_Self) -> 42 end),
        ?assertEqual(42, beamtalk_primitive:send(Self, answer, [])),
        ?assert(beamtalk_primitive:responds_to(Self, answer)),
        ok = beamtalk_test_class_row:install_instance_fun(Class, answer, fun(_Self) -> 43 end),
        ?assertEqual(43, beamtalk_primitive:send(Self, answer, []))
    after
        beamtalk_test_class:stop_graceful(Class)
    end,
    %% Re-parenting (merge_identity/5, the hot-reload write) is seen too.
    Class2 = beamtalk_test_class:start(?MODULE_LESS, class_info(undefined, none)),
    try
        ?assertEqual(
            not_found, beamtalk_method_resolver:instance_method_info(?MODULE_LESS, 'hasField:')
        ),
        ok = beamtalk_test_class_row:merge_identity(
            ?MODULE_LESS, ?MODULE_LESS, [], 'Object', false
        ),
        ?assertMatch(
            {ok, _}, beamtalk_method_resolver:instance_method_info(?MODULE_LESS, 'hasField:')
        ),
        ok = beamtalk_test_class_row:merge_identity(?MODULE_LESS, ?MODULE_LESS, [], none, false),
        ?assertEqual(
            not_found, beamtalk_method_resolver:instance_method_info(?MODULE_LESS, 'hasField:')
        )
    after
        beamtalk_test_class:stop_graceful(Class2)
    end,
    %% Removing the class drops its cached resolution too.
    ?assertEqual(
        unpublished, beamtalk_method_resolver:instance_method_info(?MODULE_LESS, answer)
    ).

perform_finds_runtime_fun_methods() ->
    %% BT-4624: the reflective path (beamtalk_dispatch:lookup/5) must resolve
    %% fun-backed methods of module-less classes, including inherited ones,
    %% exactly as the direct send does.
    Parent = beamtalk_test_class:start(?MODULE_LESS, class_info(undefined, 'Object')),
    Child = beamtalk_test_class:start('PkgHotModuleLessChild', class_info(undefined, ?MODULE_LESS)),
    Self = #{'$beamtalk_class' => 'PkgHotModuleLessChild'},
    try
        ok = beamtalk_test_class_row:install_instance_fun(Parent, answer, fun(_S) -> 42 end),
        ok = beamtalk_test_class_row:install_instance_fun(Parent, 'plus:', fun(_S, N) -> N + 1 end),
        ?assertEqual(42, beamtalk_primitive:send(Self, answer, [])),
        ?assertEqual(42, beamtalk_primitive:send(Self, 'perform:', [answer])),
        ?assertEqual(
            8, beamtalk_primitive:send(Self, 'perform:withArguments:', ['plus:', [7]])
        ),
        ?assertEqual(
            8,
            beamtalk_primitive:send(
                Self, 'perform:withArguments:timeout:', ['plus:', [7], 1000]
            )
        ),
        ?assertEqual(
            {reply, 42, #{}},
            beamtalk_dispatch:lookup(answer, [], Self, #{}, 'PkgHotModuleLessChild')
        ),
        ?assertMatch(
            {error, #beamtalk_error{kind = does_not_understand}},
            beamtalk_dispatch:lookup(nope, [], Self, #{}, 'PkgHotModuleLessChild')
        ),
        %% A fun overriding a selector a compiled ancestor (Object) defines must
        %% win under perform: exactly as under a direct send.
        ok = beamtalk_test_class_row:install_instance_fun(Parent, 'printString', fun(_S) ->
            <<"foo">>
        end),
        ?assertEqual(<<"foo">>, beamtalk_primitive:send(Self, 'printString', [])),
        ?assertEqual(
            <<"foo">>, beamtalk_primitive:send(Self, 'perform:', ['printString'])
        )
    after
        beamtalk_test_class:stop_graceful(Child),
        beamtalk_test_class:stop_graceful(Parent)
    end.

perform_relays_nlr_and_script_exit_from_runtime_fun() ->
    %% BT-4642: a `^` NLR throw (ADR 0041) or script exit (ADR 0099 §3) raised in
    %% a fun-backed method (or a block passed to it) is control flow: perform:
    %% must let it propagate exactly as a direct send does, not wrap it.
    Class = beamtalk_test_class:start(?MODULE_LESS, class_info(undefined, 'Object')),
    Self = #{'$beamtalk_class' => ?MODULE_LESS},
    Nlr = ?NLR(make_ref(), 7, #{}),
    try
        ok = beamtalk_test_class_row:install_instance_fun(Class, 'do:', fun(_S, Blk) -> Blk(1) end),
        Throwing = fun(_) -> erlang:throw(Nlr) end,
        ?assertThrow(Nlr, beamtalk_primitive:send(Self, 'do:', [Throwing])),
        ?assertThrow(
            Nlr, beamtalk_primitive:send(Self, 'perform:withArguments:', ['do:', [Throwing]])
        ),
        Exit = {beamtalk_script_exit, 3},
        ExitBlk = fun(_) -> erlang:throw(Exit) end,
        ?assertThrow(Exit, beamtalk_primitive:send(Self, 'do:', [ExitBlk])),
        ?assertThrow(
            Exit, beamtalk_primitive:send(Self, 'perform:withArguments:', ['do:', [ExitBlk]])
        )
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

method_origin_copies_no_generation_table() ->
    %% Reflection (`CompiledMethod origin`) still reads xref, but a one-class
    %% read snapshots only that class's generation (read_stable/2), not the
    %% whole xref_class_gen table twice.
    {Results, Calls} = calls_during(
        [{ets, tab2list, 1}],
        fun() ->
            [
                beamtalk_xref:method_origin('Object', false, 'hasField:'),
                beamtalk_xref:method_info('Object', false, 'hasField:')
            ]
        end
    ),
    ?assertMatch([nil, _], Results),
    ?assertEqual([], Calls).

memo_hit_reads_no_ets() ->
    %% BT-4623: the first dispatch in a process fetches from the derived cache
    %% and memoises; later ones in the same process read no ETS entry for it.
    Class = beamtalk_test_class:start(?CLASS, class_info(?MOD)),
    Self = #{'$beamtalk_class' => ?CLASS, x => 7},
    try
        {Results, Calls} = calls_during([{ets, lookup, 2}], fun() ->
            [beamtalk_primitive:tagged_map_dispatch(Self) || _ <- lists:seq(1, 5)]
        end),
        ?assertEqual([{value, ?CLASS, ?MOD} || _ <- lists:seq(1, 5)], Results),
        ?assertEqual(
            1,
            length([
                K
             || {ets, lookup, [beamtalk_class_derived_cache, {tagged_class_dispatch, _} = K]} <-
                    Calls
            ])
        ),
        _ = beamtalk_primitive:tagged_map_dispatch(Self),
        ?assertEqual(
            {beamtalk_class_derived_cache:generation(), {value, ?MOD}}, memo(?CLASS)
        )
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

memo_follows_reregistration() ->
    %% A module move in the same process (merge_identity/5) bumps the
    %% generation, so the memo is a miss and the class is re-resolved.
    Class = beamtalk_test_class:start(?CLASS, class_info(?MOD)),
    Self = #{'$beamtalk_class' => ?CLASS, x => 7},
    try
        ?assertEqual({value, ?CLASS, ?MOD}, beamtalk_primitive:tagged_map_dispatch(Self)),
        ?assertMatch({_, {value, ?MOD}}, memo(?CLASS)),
        ok = beamtalk_test_class_row:merge_identity(?CLASS, ?MOD2, [], none, false),
        ?assertEqual({value, ?CLASS, ?MOD2}, beamtalk_primitive:tagged_map_dispatch(Self)),
        ?assertMatch({_, {value, ?MOD2}}, memo(?CLASS))
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

memo_follows_ancestor_reparent() ->
    %% Reparenting an ancestor into Exception makes an already-memoised
    %% subclass an Exception too; it must resolve as one. ?MOD has no
    %% `dispatch/3`, so it falls back to bt@stdlib@exception, and that
    %% fallback is not memoised (the module may be mid-`on_load`, BT-6571).
    Parent = beamtalk_test_class:start('ZzMemoParent', class_info(undefined, 'Object')),
    Child = beamtalk_test_class:start(?CLASS, class_info(?MOD, 'ZzMemoParent')),
    Self = #{'$beamtalk_class' => ?CLASS, x => 7},
    try
        ?assertEqual({value, ?CLASS, ?MOD}, beamtalk_primitive:tagged_map_dispatch(Self)),
        ?assertMatch({_, {value, ?MOD}}, memo(?CLASS)),
        ok = beamtalk_test_class_row:merge_identity(
            'ZzMemoParent', 'ZzMemoParent', [], 'Exception', false
        ),
        ?assertEqual(
            {module, 'bt@stdlib@exception'}, beamtalk_primitive:tagged_map_dispatch(Self)
        ),
        ?assertEqual(undefined, memo(?CLASS))
    after
        beamtalk_test_class:stop_graceful(Child),
        beamtalk_test_class:stop_graceful(Parent)
    end.

memo_of_purged_module_is_rederived() ->
    %% Purging is not a metadata write, so the generation stays put: the memo
    %% hit's own purge check must send it back to the derived cache.
    Class = beamtalk_test_class:start(?CLASS, class_info(?MOD)),
    Self = #{'$beamtalk_class' => ?CLASS, x => 7},
    try
        ?assertEqual({value, ?CLASS, ?MOD}, beamtalk_primitive:tagged_map_dispatch(Self)),
        Gen = beamtalk_class_derived_cache:generation(),
        ?assertEqual({Gen, {value, ?MOD}}, memo(?CLASS)),
        beamtalk_test_module:unload(?MOD),
        code:purge(?MOD),
        ?assertEqual(Gen, beamtalk_class_derived_cache:generation()),
        ?assertBtError(does_not_understand, _, getX, beamtalk_primitive:send(Self, getX, [])),
        ok = load_accessor_module(?MOD, x),
        ?assertEqual(7, beamtalk_primitive:send(Self, getX, []))
    after
        beamtalk_test_class:stop_graceful(Class),
        _ = load_accessor_module(?MOD, x)
    end.

uncacheable_answer_is_not_memoised() ->
    %% An unregistered class's answer comes from the code path, which the
    %% cache does not track, so Compute says `nocache` and nothing is memoised
    %% (and no `nocache` marker is left behind).
    Class = 'ZzMemoUnregistered',
    ?assertEqual(not_found, beamtalk_class_metadata:lookup_module(Class)),
    ?assertMatch(
        {value, Class, _}, beamtalk_primitive:tagged_map_dispatch(#{'$beamtalk_class' => Class})
    ),
    ?assertEqual(undefined, memo(Class)).

no_generation_memoises_nothing() ->
    %% Before beamtalk_class_derived_cache:new/0 there is no generation: every
    %% call computes, the answer is still right, and nothing is memoised.
    Class = beamtalk_test_class:start(?CLASS, class_info(?MOD)),
    Self = #{'$beamtalk_class' => ?CLASS, x => 7},
    GenKey = ?DERIVED_CACHE_GEN_KEY,
    Ref = persistent_term:get(GenKey),
    %% BT-6608: per-process memos are tagged with the memo generation, which
    %% is also missing right after a hot upgrade from a version without it.
    MemoGenKey = ?DERIVED_CACHE_GENERATION_KEY,
    MemoGen = persistent_term:get(MemoGenKey),
    try
        erase({beamtalk_primitive, tagged_class_dispatch, ?CLASS}),
        persistent_term:erase(GenKey),
        persistent_term:erase(MemoGenKey),
        ?assertEqual(undefined, beamtalk_class_derived_cache:generation()),
        ?assertEqual({value, ?CLASS, ?MOD}, beamtalk_primitive:tagged_map_dispatch(Self)),
        ?assertEqual({value, ?CLASS, ?MOD}, beamtalk_primitive:tagged_map_dispatch(Self)),
        ?assertEqual(undefined, memo(?CLASS))
    after
        persistent_term:put(GenKey, Ref),
        %% Put back the value it had, so the `invalidate/0` below moves it to
        %% one no memo has ever been tagged with.
        persistent_term:put(MemoGenKey, MemoGen),
        beamtalk_class_derived_cache:invalidate(),
        beamtalk_test_class:stop_graceful(Class)
    end.

%%% ============================================================================
%%% BT-4984: untyped Value send
%%% ============================================================================

-define(FCLASS, 'ZzFastValue').
-define(FMOD, 'bt@zzfast@zz_fast_value').
-define(FMOD2, 'bt@zzfast2@zz_fast_value').
-define(FPARENT, 'ZzFastParent').
-define(FPMOD, 'bt@zzfast@zz_fast_parent').
%% The hint the fixture's DNU carries, as the error record holds it.
-define(FHINT, {beamtalk_string, <<"fixture hint">>}).

fast_cleanup(_) ->
    lists:foreach(fun beamtalk_test_module:unload/1, [?FMOD, ?FMOD2, ?FPMOD]).

fast_reload_is_seen_by_next_send() ->
    Class = beamtalk_test_class:start(?FCLASS, class_info(?FMOD)),
    Self = #{'$beamtalk_class' => ?FCLASS, x => 7},
    try
        ok = fast_load(?FMOD, ?FCLASS, v1, [x], none),
        ?assertEqual({v1, x}, fast_send(Self, x)),
        %% warm: the memo is populated, then the class module is reloaded
        ?assertEqual({v1, x}, fast_send(Self, x)),
        %% method changed
        ok = fast_reload(?FMOD, ?FCLASS, v2, [x], none),
        ?assertEqual({v2, x}, fast_send(Self, x)),
        %% method removed
        ok = fast_reload(?FMOD, ?FCLASS, v3, [], none),
        ?assertEqual(
            {bt_error, does_not_understand, ?FCLASS, x, ?FHINT}, fast_outcome(Self, x)
        ),
        %% method added
        ok = fast_reload(?FMOD, ?FCLASS, v4, [x, y], none),
        ?assertEqual({v4, x}, fast_send(Self, x)),
        ?assertEqual({v4, y}, fast_send(Self, y))
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

fast_exception_class_dispatches_through_own_module() ->
    %% BT-6571: an Exception subclass whose module exports `dispatch/3` (every
    %% compiled one) is dispatched by that module, so its own methods are
    %% understood, and the answer is memoised like any settled one.
    Class = beamtalk_test_class:start(?FCLASS, class_info(?FMOD, 'Error')),
    Self = #{'$beamtalk_class' => ?FCLASS},
    try
        ok = fast_load(?FMOD, ?FCLASS, v1, [extra], 'bt@stdlib@error'),
        ?assert(beamtalk_exception_handler:is_exception_class(?FCLASS)),
        ?assertEqual({module, ?FMOD}, beamtalk_primitive:tagged_map_dispatch(Self)),
        ?assertMatch({_, {exception, ?FMOD}}, memo(?FCLASS)),
        ?assertEqual({v1, extra}, fast_send(Self, extra)),
        %% A selector it does not define reaches Object through the chain.
        ?assertEqual(false, fast_send(Self, isNil))
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

fast_reregistration_is_seen_by_next_send() ->
    Class = beamtalk_test_class:start(?FCLASS, class_info(?FMOD)),
    Self = #{'$beamtalk_class' => ?FCLASS, x => 7},
    try
        ok = fast_load(?FMOD, ?FCLASS, v1, [x], none),
        ok = fast_load(?FMOD2, ?FCLASS, other, [x], none),
        ?assertEqual({v1, x}, fast_send(Self, x)),
        ?assertEqual({v1, x}, fast_send(Self, x)),
        ok = beamtalk_test_class_row:merge_identity(?FCLASS, ?FMOD2, [], none, false),
        ?assertEqual({other, x}, fast_send(Self, x)),
        ?assertEqual({other, x}, fast_send(Self, x)),
        ok = beamtalk_test_class_row:merge_identity(?FCLASS, ?FMOD, [], none, false),
        ?assertEqual({v1, x}, fast_send(Self, x))
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

fast_inherited_follows_superclass_reload() ->
    ParentClass = beamtalk_test_class:start(?FPARENT, class_info(?FPMOD, 'Object')),
    ChildClass = beamtalk_test_class:start(?FCLASS, class_info(?FMOD, ?FPARENT)),
    Self = #{'$beamtalk_class' => ?FCLASS, x => 7},
    try
        ok = fast_load(?FPMOD, ?FPARENT, pv1, [base], none),
        ok = fast_load(?FMOD, ?FCLASS, v1, [x], ?FPMOD),
        ?assertEqual({pv1, base}, fast_send(Self, base)),
        ?assertEqual({pv1, base}, fast_send(Self, base)),
        ok = fast_reload(?FPMOD, ?FPARENT, pv2, [base], none),
        ?assertEqual({pv2, base}, fast_send(Self, base)),
        %% inherited method removed from the superclass
        ok = fast_reload(?FPMOD, ?FPARENT, pv3, [], none),
        ?assertMatch(
            {bt_error, does_not_understand, ?FPARENT, base, _}, fast_outcome(Self, base)
        ),
        ?assertEqual({v1, x}, fast_send(Self, x)),
        %% the superclass becomes an Exception: the subclass follows it, still
        %% dispatched by its own module (BT-6571)
        ?assertMatch({_, {value, ?FMOD}}, memo(?FCLASS)),
        ok = beamtalk_test_class_row:merge_identity(
            ?FPARENT, ?FPARENT, [], 'Exception', false
        ),
        ?assertEqual({module, ?FMOD}, beamtalk_primitive:tagged_map_dispatch(Self)),
        ?assertMatch({_, {exception, ?FMOD}}, memo(?FCLASS))
    after
        beamtalk_test_class:stop_graceful(ChildClass),
        beamtalk_test_class:stop_graceful(ParentClass)
    end.

fast_other_receivers_dispatch_as_before() ->
    Class = beamtalk_test_class:start(?FCLASS, class_info(?FMOD)),
    try
        ok = fast_load(?FMOD, ?FCLASS, v1, [x], none),
        %% warm the Value memo first, so a wrongly shared fast path would show
        ?assertEqual({v1, x}, fast_send(#{'$beamtalk_class' => ?FCLASS}, x)),
        %% primitives, nil, a foreign term and an untagged map (Dictionary)
        ?assertEqual(7, fast_send(3, '+', [4])),
        ?assertEqual(true, fast_send(nil, isNil)),
        ?assertEqual(false, fast_send(make_ref(), isNil)),
        ?assertEqual(1, fast_send(#{a => 1}, size)),
        %% a tag that is not a class atom is not a Value of that class
        ?assertEqual(false, fast_send(#{'$beamtalk_class' => <<"x">>}, isNil)),
        %% a tagged map of an unregistered class is not routed to ?FMOD
        ?assertMatch(
            {bt_error, does_not_understand, 'ZzFastUnregistered', x, _},
            fast_outcome(#{'$beamtalk_class' => 'ZzFastUnregistered'}, x)
        ),
        %% an actor-shaped record whose process is gone
        Dead = spawn(fun() -> ok end),
        MRef = erlang:monitor(process, Dead),
        ?awaitMessage({'DOWN', MRef, process, Dead, _}),
        Actor = #beamtalk_object{class = 'ZzFastNoSuchActor', class_mod = 'zz_no_mod', pid = Dead},
        ?assertMatch({bt_error, _, _, x, _}, fast_outcome(Actor, x))
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

fast_errors_are_same_cold_and_warm() ->
    Class = beamtalk_test_class:start(?FCLASS, class_info(?FMOD)),
    Self = #{'$beamtalk_class' => ?FCLASS, x => 7},
    try
        ok = fast_load(?FMOD, ?FCLASS, v1, [x], none),
        %% unknown selector answered by the compiled dispatch/3
        DnuCold = fast_cold_outcome(Self, nope),
        ?assertEqual(
            {bt_error, does_not_understand, ?FCLASS, nope, ?FHINT}, DnuCold
        ),
        ?assertEqual(DnuCold, fast_outcome(Self, nope)),
        %% a Value cannot be mutated through fieldAt:put:
        Imm = fast_cold_outcome(Self, 'fieldAt:put:', [x, 1]),
        ?assertMatch({bt_error, immutable_value, ?FCLASS, 'fieldAt:put:', _}, Imm),
        ?assertEqual(Imm, fast_outcome(Self, 'fieldAt:put:', [x, 1])),
        %% a class whose module has no dispatch/3: the value-type fallback
        beamtalk_test_module:unload(?FMOD),
        ok = beamtalk_test_module:load(
            ?FMOD, "-module('" ++ atom_to_list(?FMOD) ++ "'). -export([]).\n"
        ),
        %% BT-5988: a warm send no longer probes for dispatch/3. A real module
        %% swap registers the class from `on_load`, which bumps the generation;
        %% this bare load does not, so bump it as that registration would.
        beamtalk_class_derived_cache:invalidate(),
        NoDispatch = fast_cold_outcome(Self, nope),
        ?assertEqual(
            {bt_error, does_not_understand, ?FCLASS, nope,
                {beamtalk_string, <<"Value type does not understand this message">>}},
            NoDispatch
        ),
        ?assertEqual(NoDispatch, fast_outcome(Self, nope))
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

fast_warm_send_call_count() ->
    %% Before BT-4984 a warm send made 17 calls (18 in bench-dispatch p3, which
    %% also counts the loop closure): send/3 x2, send_map/3, tagged_map_dispatch/1,
    %% tagged_class_dispatch/1, class_of/1, maps:find/2, generation/0,
    %% persistent_term:get/2, atomics:get/2, resolved_module_loaded/2,
    %% module_loaded/1, value_type_send/5, is_ivar_method/1, function_exported/3,
    %% dispatch/3 and the method.
    Class = beamtalk_test_class:start(?FCLASS, class_info(?FMOD)),
    Self = #{'$beamtalk_class' => ?FCLASS, x => 7},
    try
        ok = fast_load(?FMOD, ?FCLASS, v1, [x], none),
        Patterns = [
            {beamtalk_message_dispatch, '_', '_'},
            {beamtalk_primitive, '_', '_'},
            {beamtalk_tagged_map, '_', '_'},
            {beamtalk_class_derived_cache, '_', '_'},
            {?FMOD, '_', '_'},
            {erlang, function_exported, 3},
            {erlang, module_loaded, 1},
            {persistent_term, get, 2},
            {atomics, get, 2},
            {maps, find, 2}
        ],
        {Result, Calls} = calls_during(Patterns, fun() ->
            _ = beamtalk_message_dispatch:send(Self, x, []),
            %% only the second (warm) send is counted: drop what the first made
            {warm, beamtalk_message_dispatch:send(Self, x, [])}
        end),
        ?assertEqual({warm, {v1, x}}, Result),
        %% the first send's calls precede the second's; count the second send
        %% by locating the last entry into beamtalk_message_dispatch:send/3
        Warm = lists:last(split_at_each_send(Calls)),
        ?assert(length(Warm) =< 9, {warm_send_calls, Warm})
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

fast_warm_send_makes_no_function_exported_probe() ->
    %% `calls_during/2` runs the sends in a fresh process, whose memo starts
    %% empty: the first send resolves the class (one probe in value_type_send/5),
    %% the second memoises the dispatch module (one probe), the rest take none.
    Class = beamtalk_test_class:start(?FCLASS, class_info(?FMOD)),
    Self = #{'$beamtalk_class' => ?FCLASS, x => 7},
    try
        ok = fast_load(?FMOD, ?FCLASS, v1, [x, y], none),
        {Result, Calls} = calls_during([{erlang, function_exported, 3}], fun() ->
            [fast_send(Self, S) || S <- [x, y, x, y, x, x]]
        end),
        ?assertEqual([{v1, x}, {v1, y}, {v1, x}, {v1, y}, {v1, x}, {v1, x}], Result),
        ?assertEqual(2, length(Calls), {probes, Calls}),
        %% a hot reload is still seen (same module name, new code)
        ok = fast_reload(?FMOD, ?FCLASS, v2, [x], none),
        {Result2, Calls2} = calls_during([{erlang, function_exported, 3}], fun() ->
            [fast_send(Self, x) || _ <- lists:seq(1, 5)]
        end),
        ?assertEqual(lists:duplicate(5, {v2, x}), Result2),
        ?assertEqual(2, length(Calls2), {probes, Calls2})
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

fast_unload_then_invalidate_is_seen_by_next_send() ->
    %% Every deletion of a class module goes through
    %% beamtalk_class_derived_cache:delete_module_code/1 (class removal, the
    %% REPL `:unload`, project sync); the warm dispatch memo must not survive it.
    Class = beamtalk_test_class:start(?FCLASS, class_info(?FMOD)),
    Self = #{'$beamtalk_class' => ?FCLASS, x => 7},
    try
        ok = fast_load(?FMOD, ?FCLASS, v1, [x], none),
        ?assertEqual({v1, x}, fast_send(Self, x)),
        ?assertEqual({v1, x}, fast_send(Self, x)),
        ?assertNotEqual(undefined, get({beamtalk_primitive, value_dispatch, ?FCLASS})),
        _ = code:purge(?FMOD),
        true = beamtalk_class_derived_cache:delete_module_code(?FMOD),
        _ = code:purge(?FMOD),
        ?assertMatch(
            {bt_error, does_not_understand, ?FCLASS, x, _}, fast_outcome(Self, x)
        ),
        ok = fast_load(?FMOD, ?FCLASS, v1, [x], none),
        ?assertEqual({v1, x}, fast_send(Self, x))
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

fast_warm_send_reads_generation_once() ->
    %% BT-6608 (ADR 0166 Decision 3): the memo generation is one
    %% `persistent_term:get/2` of a small integer. The counter it replaced cost
    %% a `persistent_term:get/2` of the atomics ref and an `atomics:get/2`,
    %% about 40% of the send.
    Class = beamtalk_test_class:start(?FCLASS, class_info(?FMOD)),
    Self = #{'$beamtalk_class' => ?FCLASS, x => 7},
    try
        ok = fast_load(?FMOD, ?FCLASS, v1, [x], none),
        Patterns = [
            {beamtalk_message_dispatch, send, 3},
            {persistent_term, get, '_'},
            {atomics, get, 2}
        ],
        {Result, Calls} = calls_during(Patterns, fun() ->
            [fast_send(Self, x) || _ <- lists:seq(1, 3)]
        end),
        ?assertEqual(lists:duplicate(3, {v1, x}), Result),
        Warm = lists:last(split_at_each_send(Calls)),
        ?assertEqual(
            [
                {beamtalk_message_dispatch, send, [Self, x, []]},
                {persistent_term, get, [?DERIVED_CACHE_GENERATION_KEY, undefined]}
            ],
            Warm
        )
    after
        beamtalk_test_class:stop_graceful(Class)
    end.

fast_warm_sender_sees_other_process_reregistration() ->
    %% The memo lives in the sender's dictionary; only the generation reaches
    %% it. Once a class write in another process has returned, the sender's
    %% next send must answer from the new module, and a removal of the module
    %% must not leave it calling the deleted code.
    Class = beamtalk_test_class:start(?FCLASS, class_info(?FMOD)),
    Self = #{'$beamtalk_class' => ?FCLASS, x => 7},
    Parent = self(),
    Sender = spawn_link(fun() -> sender_loop(Parent, Self) end),
    Ask = fun() ->
        Sender ! {send, self()},
        ?awaitMessage({sent, Sender, Answer}),
        Answer
    end,
    try
        ok = fast_load(?FMOD, ?FCLASS, v1, [x], none),
        ok = fast_load(?FMOD2, ?FCLASS, other, [x], none),
        ?assertEqual({ok, {v1, x}}, Ask()),
        ?assertEqual({ok, {v1, x}}, Ask()),
        ok = beamtalk_test_class_row:merge_identity(?FCLASS, ?FMOD2, [], none, false),
        ?assertEqual({ok, {other, x}}, Ask()),
        ?assertEqual({ok, {other, x}}, Ask()),
        _ = code:purge(?FMOD2),
        true = beamtalk_class_derived_cache:delete_module_code(?FMOD2),
        _ = code:purge(?FMOD2),
        ?assertMatch({bt_error, does_not_understand, ?FCLASS, x, _}, Ask())
    after
        unlink(Sender),
        exit(Sender, kill),
        beamtalk_test_class:stop_graceful(Class)
    end.

sender_loop(Parent, Self) ->
    receive
        {send, Parent} ->
            Parent ! {sent, self(), fast_outcome(Self, x)},
            sender_loop(Parent, Self)
    end.

%% Split a call list into one list per top-level beamtalk_message_dispatch:send/3.
split_at_each_send(Calls) ->
    lists:foldl(
        fun
            ({beamtalk_message_dispatch, send, [_, _, _]} = C, Acc) ->
                Acc ++ [[C]];
            (C, []) ->
                [[C]];
            (C, Acc) ->
                Init = lists:droplast(Acc),
                Init ++ [lists:last(Acc) ++ [C]]
        end,
        [],
        Calls
    ).

fast_send(Self, Selector) ->
    fast_send(Self, Selector, []).

fast_send(Self, Selector, Args) ->
    beamtalk_message_dispatch:send(Self, Selector, Args).

%% What a send did, as a comparable term: the result, or the structured error.
fast_outcome(Self, Selector) ->
    fast_outcome(Self, Selector, []).

fast_outcome(Self, Selector, Args) ->
    try
        {ok, fast_send(Self, Selector, Args)}
    catch
        %% Kept hand-written: value-returning outcome helper (also catches non-Beamtalk raises)
        error:#{error := #beamtalk_error{kind = K, class = C, selector = S, hint = H}} ->
            {bt_error, K, C, S, H};
        Class:Reason ->
            {Class, Reason}
    end.

%% fast_outcome/3 with this process's memo of the class erased first.
fast_cold_outcome(Self, Selector) ->
    fast_cold_outcome(Self, Selector, []).

fast_cold_outcome(Self, Selector, Args) ->
    erase({beamtalk_primitive, tagged_class_dispatch, ?FCLASS}),
    fast_outcome(Self, Selector, Args).

fast_load(Module, Class, Version, Selectors, Parent) ->
    beamtalk_test_module:load(Module, fast_source(Module, Class, Version, Selectors, Parent)).

fast_reload(Module, Class, Version, Selectors, Parent) ->
    _ = code:purge(Module),
    fast_load(Module, Class, Version, Selectors, Parent).

%% Source of a throwaway Value class module in the shape of a compiled one:
%% `dispatch/3` answers `{Version, Selector}` for its own selectors, then asks
%% the parent module (or raises the DNU).
fast_source(Module, Class, Version, Selectors, Parent) ->
    Own = [io_lib:format("'~s' -> {~s, '~s'};~n", [S, Version, S]) || S <- Selectors],
    Fallback =
        case Parent of
            none ->
                io_lib:format(
                    "beamtalk_error:raise(beamtalk_error:new("
                    "does_not_understand, '~s', Sel, <<\"fixture hint\">>))",
                    [Class]
                );
            _ ->
                io_lib:format("'~s':dispatch(Sel, Args, Self)", [Parent])
        end,
    io_lib:format(
        "-module('~s').~n-export([dispatch/3]).~n"
        "dispatch(Sel, Args, Self) ->~n  case Sel of~n~s  _ -> ~s~n  end.~n",
        [Module, Own, Fallback]
    ).

%%% ============================================================================
%%% Helpers
%%% ============================================================================

class_info(Module) ->
    class_info(Module, none).

class_info(Module, Superclass) ->
    class_info(Module, Superclass, []).

class_info(Module, Superclass, Selectors) ->
    Base = #{
        superclass => Superclass,
        class_methods => #{},
        instance_methods => maps:from_list([{S, #{}} || S <- Selectors])
    },
    case Module of
        undefined -> Base;
        _ -> Base#{module => Module}
    end.

%% The calling process's tagged_class_dispatch/1 memo for Class (BT-4623).
memo(Class) ->
    get({beamtalk_primitive, tagged_class_dispatch, Class}).

-doc """
Load a module exporting `getX/1`, which returns `Field` from the receiver map —
the shape of a compiled Value class's getter (`Module:Selector(Self)`).
""".
load_accessor_module(Module, Field) ->
    Forms = [
        {attribute, 1, module, Module},
        {attribute, 1, export, [{getX, 1}]},
        {function, 1, getX, 1, [
            {clause, 1, [{var, 1, 'Self'}], [], [
                {call, 1, {remote, 1, {atom, 1, maps}, {atom, 1, get}}, [
                    {atom, 1, Field}, {var, 1, 'Self'}
                ]}
            ]}
        ]}
    ],
    ok = beamtalk_test_module:load(Module, Forms),
    ok.

class_pids(Names) ->
    [beamtalk_class_registry:whereis_class(Name) || Name <- Names].

-doc """
Run `Fun` in a fresh process and return `{Result, CodeServerRequests}`, where
`CodeServerRequests` lists every `code_server:call/1` request that process
made. The worker is traced rather than the test process because a process
cannot be its own tracer.
""".
code_server_calls_during(Fun) ->
    {Result, Calls} = calls_during([{code_server, call, 1}], Fun),
    {Result, [Request || {code_server, call, [Request]} <- Calls]}.

-doc """
Run `Fun` in a fresh process and return `{Result, Calls}`, where `Calls` lists
every `{M, F, Args}` call that process made to a function matching one of
`Patterns` (`{M, F, Arity}`, `'_'` wildcards allowed, traced as local calls).
""".
calls_during(Patterns, Fun) ->
    calls_during(Patterns, [], Fun).

-doc """
As `calls_during/2`, additionally tracing `ExtraPids` (e.g. class gen_servers
that run part of `Fun`'s work); their calls are included in `Calls`.
""".
calls_during(Patterns, ExtraPids, Fun) ->
    Parent = self(),
    Worker = spawn(fun() ->
        receive
            go -> ok
        end,
        Parent !
            {
                result,
                self(),
                try
                    Fun()
                catch
                    throw:BtThrown -> BtThrown;
                    error:BtReason:BtStack -> {'EXIT', {BtReason, BtStack}};
                    exit:BtExitReason -> {'EXIT', BtExitReason}
                end
            }
    end),
    lists:foreach(fun(P) -> erlang:trace_pattern(P, true, [local]) end, Patterns),
    %% Always remove the local trace patterns, even on a timeout, so they never
    %% leak into (and slows down) the rest of the EUnit run, and never leave
    %% the (unlinked, unmonitored) worker behind: if erlang:trace/3 fails it
    %% never receives `go`, and on worker_timeout it is still running. On the
    %% success path it has already exited, so the kill is a no-op.
    Result =
        try
            lists:foreach(fun(P) -> 1 = erlang:trace(P, true, [call]) end, [Worker | ExtraPids]),
            Worker ! go,
            ?awaitMessage({result, Worker, R}),
            R
        after
            lists:foreach(fun(P) -> erlang:trace_pattern(P, false, [local]) end, Patterns),
            exit(Worker, kill)
        end,
    %% Make sure every trace message the worker generated has arrived.
    Pids = [Worker | ExtraPids],
    lists:foreach(
        fun(P) ->
            Ref = erlang:trace_delivered(P),
            ?awaitMessage({trace_delivered, P, Ref})
        end,
        Pids
    ),
    {Result, drain_calls(Pids, [])}.

drain_calls(Pids, Acc) ->
    receive
        {trace, P, call, MFA} when is_pid(P) ->
            case lists:member(P, Pids) of
                true -> drain_calls(Pids, [MFA | Acc]);
                false -> drain_calls(Pids, Acc)
            end
    after 0 -> lists:reverse(Acc)
    end.
