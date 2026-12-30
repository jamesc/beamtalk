%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_delegate_direct_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
BT-4765: conformance for `self delegate` methods the compiler switched from
`beamtalk_erlang_proxy:native_call/5` to a guarded direct call.

Each row calls the *compiled* stdlib method (the shape codegen emitted: a guard,
the direct call, `ffi_call_raised/9` on a raise, `native_call/5` as the
fallback) and the proxy's `native_call/5` for the same backing function, and
asserts the two agree on results and on structured errors, the
`{Class, Selector}` context included. Delegates whose two calls cannot be
compared (clocks, global state) are listed in `exempt/0` with the reason. Rows cover an argument that passes the
runtime guard, one the backing function rejects (the error path), and one the
guard rejects (a tagged String: the fallback arm).

`switched_delegates_are_covered_test/0` fails when a stdlib method becomes a
direct delegate without a row here, so a newly proved delegate cannot ship
without its differential.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% {CompiledModule, CompiledFun, BackingModule, BackingFun, Class, Selector,
%%  ArgSets}. A class-side method is called with a placeholder `ClassSelf`,
%% which the proxy call omits. `ArgSets` are the user arguments (the receiver
%% first for an instance method).
rows() ->
    Tagged = {beamtalk_string, <<"x">>},
    [
        {'bt@stdlib@binary', '__method_bitSize', beamtalk_binary, bitSize, 'Binary', bitSize,
            instance, [
                [<<"abc">>], [42], [Tagged], [foo]
            ]},
        {'bt@stdlib@binary', '__method_asHex', beamtalk_binary, asHex, 'Binary', asHex, instance, [
            [<<"abc">>], [42], [Tagged]
        ]},
        {'bt@stdlib@binary', '__method_asStringLossy', beamtalk_binary, asStringLossy, 'Binary',
            asStringLossy, instance, [[<<"abc">>], [<<255, 97>>], [42], [Tagged]]},
        {'bt@stdlib@binary', '__method_asBase64', beamtalk_binary, asBase64, 'Binary', asBase64,
            instance, [
                [<<"abc">>], [42], [Tagged]
            ]},
        {'bt@stdlib@binary', '__method_asBase64Url', beamtalk_binary, asBase64Url, 'Binary',
            asBase64Url, instance, [[<<"abc">>], [42], [Tagged]]},
        {'bt@stdlib@binary', '__method_asBase64UrlUnpadded', beamtalk_binary, asBase64UrlUnpadded,
            'Binary', asBase64UrlUnpadded, instance, [[<<"abc">>], [42], [Tagged]]},
        %% BT-4770: a `Dictionary` parameter is proved behind `is_map`; a non-map
        %% reaches the backing function's own error, a tagged String takes the
        %% fallback arm.
        {'bt@stdlib@tracing', 'class_setContext:', beamtalk_tracing, setContext, 'Tracing',
            'setContext:', class, [[#{workflowId => <<"wf-bt4770">>}], [42], [Tagged]]},
        {'bt@stdlib@digest', 'class_sha256:', beamtalk_digest, sha256, 'Digest', 'sha256:', class, [
                [<<"abc">>], [Tagged]
            ]},
        {'bt@stdlib@digest', 'class_md5:', beamtalk_digest, md5, 'Digest', 'md5:', class, [
            [<<"abc">>], [Tagged]
        ]},
        {'bt@stdlib@file', 'class_parentDirectory:', beamtalk_file, parentDirectory, 'File',
            'parentDirectory:', class, [
                [<<"/a/b.txt">>], [42], [Tagged]
            ]},
        {'bt@stdlib@file', 'class_fileName:', beamtalk_file, fileName, 'File', 'fileName:', class, [
                [<<"/a/b.txt">>], [42], [Tagged]
            ]},
        {'bt@stdlib@file', 'class_extension:', beamtalk_file, extension, 'File', 'extension:',
            class, [
                [<<"/a/b.txt">>], [42], [Tagged]
            ]},
        {'bt@stdlib@file', 'class_exists:', beamtalk_file, exists, 'File', 'exists:', class, [
            [<<"no_such_file_bt4765">>], [42], [Tagged]
        ]},
        {'bt@stdlib@file', 'class_isFile:', beamtalk_file, isFile, 'File', 'isFile:', class, [
            [<<"no_such_file_bt4765">>], [42]
        ]},
        {'bt@stdlib@file', 'class_isSymlink:', beamtalk_file, isSymlink, 'File', 'isSymlink:',
            class, [[<<".">>], [<<"no_such_file_bt6703">>], [42]]},
        {'bt@stdlib@system', class_osFamily, beamtalk_system, osFamily, 'System', osFamily, class, [
                []
            ]},
        {'bt@stdlib@system', class_maxOpenFiles, beamtalk_system, maxOpenFiles, 'System',
            maxOpenFiles, class, [[]]},
        {'bt@stdlib@system', class_processorCount, beamtalk_system, processorCount, 'System',
            processorCount, class, [[]]},
        {'bt@stdlib@system', class_originalPath, beamtalk_system, originalPath, 'System',
            originalPath, class, [[]]},
        {'bt@stdlib@system', 'class_findExecutable:', beamtalk_system, findExecutable, 'System',
            'findExecutable:', class, [[<<"erl">>], [<<"no_such_program_bt7267">>], [42], [Tagged]]},
        {'bt@stdlib@system', class_hostname, beamtalk_system, hostname, 'System', hostname, class, [
                []
            ]},
        {'bt@stdlib@system', class_osPlatform, beamtalk_system, osPlatform, 'System', osPlatform,
            class, [[]]},
        {'bt@stdlib@system', class_architecture, beamtalk_system, architecture, 'System',
            architecture, class, [[]]},
        {'bt@stdlib@system', class_erlangVersion, beamtalk_system, erlangVersion, 'System',
            erlangVersion, class, [[]]},
        {'bt@stdlib@system', 'class_getEnv:', beamtalk_system, getEnv, 'System', 'getEnv:', class, [
                [<<"BT4765_UNSET_VARIABLE">>], [42], [Tagged]
            ]},
        {'bt@stdlib@digest', 'class_sha512:', beamtalk_digest, sha512, 'Digest', 'sha512:', class, [
                [<<"abc">>], [Tagged]
            ]},
        {'bt@stdlib@digest', 'class_hmacSha256:key:', beamtalk_digest, hmacSha256, 'Digest',
            'hmacSha256:key:', class, [[<<"abc">>, <<"k">>]]},
        {'bt@stdlib@digest', 'class_hmacSha512:key:', beamtalk_digest, hmacSha512, 'Digest',
            'hmacSha512:key:', class, [[<<"abc">>, <<"k">>]]},
        {'bt@stdlib@digest', 'class_constantTimeEqual:to:', beamtalk_digest, constantTimeEqual,
            'Digest', 'constantTimeEqual:to:', class, [
                [<<"abc">>, <<"abc">>], [<<"abc">>, <<"abd">>]
            ]},
        {'bt@stdlib@file', 'class_isDirectory:', beamtalk_file, isDirectory, 'File', 'isDirectory:',
            class, [[<<".">>], [<<"no_such_dir_bt4765">>], [42]]},
        {'bt@stdlib@file', class_cwd, beamtalk_file, cwd, 'File', cwd, class, [[]]},
        {'bt@stdlib@file', class_tempDirectory, beamtalk_file, tempDirectory, 'File', tempDirectory,
            class, [[]]},
        {'bt@stdlib@uuid', 'class_isValid:', beamtalk_uuid, isValid, 'Uuid', 'isValid:', class, [
            [<<"not-a-uuid">>], [42], [Tagged]
        ]},
        {'bt@stdlib@workspace', class_isAvailable, beamtalk_workspace_facade, isAvailable,
            'Workspace', isAvailable, class, [[]]}
    ].

%% Switched delegates with no row above, and why: each either answers a
%% different value on every call (clocks, ids, randomness), changes global
%% state (the environment, tracing, telemetry handlers, the console), blocks on
%% input, or needs a live workspace/package to answer at all. The differential
%% above cannot compare two calls of these, and the `{Class, Selector}` error
%% translation they share is covered for any backing function by
%% `beamtalk_erlang_proxy_tests:bt4765_delegate_direct_matches_native_call_test_/0`.
exempt() ->
    #{
        nondeterministic => [
            {'bt@stdlib@date_time', class_monotonicNow},
            {'bt@stdlib@random', class_next},
            {'bt@stdlib@random', 'class_nextInteger:'},
            {'bt@stdlib@random', 'class_secureBytes:'},
            {'bt@stdlib@system', class_memory},
            {'bt@stdlib@system', class_pid},
            {'bt@stdlib@system', class_processCount},
            {'bt@stdlib@system', class_uniqueId},
            {'bt@stdlib@time', class_monotonic},
            {'bt@stdlib@time', class_nowMs},
            {'bt@stdlib@time', class_nowS},
            {'bt@stdlib@time', class_nowUs},
            {'bt@stdlib@time', class_systemTime},
            {'bt@stdlib@file', class_openHandles}
        ],
        global_state_or_blocking => [
            {'bt@stdlib@console', class_columns},
            {'bt@stdlib@console', class_flush},
            {'bt@stdlib@console', class_isErrorTerminal},
            {'bt@stdlib@console', class_isInputTerminal},
            {'bt@stdlib@console', class_isTerminal},
            {'bt@stdlib@console', class_readAll},
            {'bt@stdlib@console', class_readLine},
            {'bt@stdlib@console', 'class_readLine:'},
            {'bt@stdlib@console', 'class_writeBytes:'},
            {'bt@stdlib@system', 'class_setEnv:value:'},
            {'bt@stdlib@system', 'class_unsetEnv:'},
            {'bt@stdlib@system', 'class_getEnv:default:'},
            {'bt@stdlib@tracing', class_clear},
            {'bt@stdlib@tracing', class_clearContext},
            {'bt@stdlib@tracing', class_context},
            {'bt@stdlib@tracing', class_disable},
            {'bt@stdlib@tracing', class_disableStats},
            {'bt@stdlib@tracing', class_enable},
            {'bt@stdlib@tracing', class_enableStats},
            {'bt@stdlib@tracing', class_isEnabled},
            {'bt@stdlib@tracing', class_isStatsEnabled},
            {'bt@stdlib@tracing', class_maxEvents},
            {'bt@stdlib@tracing', 'class_maxEvents:'},
            {'bt@stdlib@tracing', class_stats},
            {'bt@stdlib@tracing', class_systemHealth},
            {'bt@stdlib@transcript', class_clear},
            {'bt@stdlib@transcript', class_cr}
        ],
        needs_live_workspace => [
            {'bt@stdlib@beamtalk', 'class_erlangHelp:'},
            {'bt@stdlib@beamtalk', 'class_erlangHelp:selector:'},
            {'bt@stdlib@beamtalk', class_version},
            {'bt@stdlib@package', 'class_packageNameFor:'},
            {'bt@stdlib@program', class_commandName}
        ]
    }.

%% Delegates to a module that returns raw results (BT-7108), run against a live
%% `Ets` table and a missing one. Same columns as `rows/0`; the atoms `live` and
%% `gone` in an argument set stand for the two tables.
raw_rows() ->
    Tagged = {beamtalk_string, <<"x">>},
    EtsRow = fun(Fun, BFun, Sel, Kind, ArgSets) ->
        {'bt@stdlib@ets', Fun, beamtalk_ets, BFun, 'Ets', Sel, Kind, ArgSets}
    end,
    TelemetryRow = fun(Fun, BFun, Sel, ArgSets) ->
        {'bt@stdlib@telemetry', Fun, beamtalk_telemetry, BFun, 'Telemetry', Sel, class, ArgSets}
    end,
    Keys = [
        nil_key,
        ok_value,
        ok_tuple,
        error_tuple,
        old_class,
        Tagged,
        <<"x">>,
        missing,
        '_',
        [1],
        {a, b, c},
        fun lists:reverse/1
    ],
    PerKey = [[live, K] || K <- Keys] ++ [[gone, k], [not_a_table, k]],
    Whole = [[live], [gone], [not_a_table]],
    Name = bt7108_named,
    [
        EtsRow('__method_at:', at, 'at:', instance, PerKey),
        EtsRow('__method_includesKey:', includesKey, 'includesKey:', instance, PerKey),
        EtsRow('__method_removeKey:', removeKey, 'removeKey:', instance, PerKey),
        EtsRow('__method_keys', keys, keys, instance, Whole),
        EtsRow('__method_values', values, values, instance, Whole),
        EtsRow('__method_asDictionary', asDictionary, asDictionary, instance, Whole),
        EtsRow('__method_removeAll', removeAll, removeAll, instance, Whole),
        EtsRow('class_new:type:', new, 'new:type:', class, [
            [Name, set], [Name, no_such_type], [42, set], [Name, fun lists:reverse/1]
        ]),
        EtsRow('class_newOrExisting:type:', newOrExisting, 'newOrExisting:type:', class, [
            [Name, set], [Name, no_such_type], [42, set]
        ]),
        EtsRow('class_private:', private, 'private:', class, [[set], [no_such_type], [42]]),
        EtsRow('class_protected:', protected, 'protected:', class, [[set], [no_such_type], [42]]),
        EtsRow('class_named:', named, 'named:', class, [[bt7108_no_such_table], [42], [Tagged]]),
        EtsRow('class_exists:', exists, 'exists:', class, [
            [bt7108_no_such_table], [beamtalk_no_table], [42]
        ]),
        TelemetryRow(
            'class_execute:measurements:metadata:', execute, 'execute:measurements:metadata:', [
                [[bt7108, event], #{}, #{}], [not_a_list, #{}, #{}], [[bt7108], not_a_map, #{}]
            ]
        ),
        TelemetryRow('class_hasHandlers:', hasHandlers, 'hasHandlers:', [
            [[bt7108, event]], [not_a_list]
        ]),
        TelemetryRow('class_detach:', detach, 'detach:', [[bt7108_no_such_handler], [42]])
    ].

%% Outcome of a call, with a wrapped error reduced to its `#beamtalk_error{}`;
%% the recorded `erlang_stacktrace` differs by construction (the proxy's frame
%% on one path, the delegate's on the other).
outcome(Fun) ->
    try Fun() of
        V -> {ok, V}
    catch
        %% BT-4900: kept hand-written - value-returning helper with a pattern guard on details
        error:#{error := #beamtalk_error{details = D} = E} when is_map(D) ->
            {beamtalk_error, E#beamtalk_error{details = maps:remove(erlang_stacktrace, D)}};
        %% BT-4900: kept hand-written - value-returning helper with a pattern guard on details
        error:#{error := #beamtalk_error{} = E} ->
            {beamtalk_error, E};
        C:R ->
            {C, R}
    end.

delegate_matches_native_call_test_() ->
    [
        {lists:flatten(io_lib:format("~p:~p ~p", [CMod, CFun, Args])), fun() ->
            ?assertMatch({module, CMod}, code:ensure_loaded(CMod)),
            Compiled =
                case Kind of
                    instance -> Args;
                    %% BT-6267: the argument error names the receiver's class
                    %% (`class_of(Self)`), so the receiver is the class object, as
                    %% every real caller passes, not a `nil` placeholder.
                    class -> [{?BT_CLASS_OBJECT_TAG, Class} | Args]
                end,
            ?assertEqual(
                outcome(fun() ->
                    beamtalk_erlang_proxy:native_call(BMod, BFun, Args, {Class, Sel}, beamtalk)
                end),
                outcome(fun() -> erlang:apply(CMod, CFun, Compiled) end)
            )
        end}
     || {CMod, CFun, BMod, BFun, Class, Sel, Kind, ArgSets} <- rows(), Args <- ArgSets
    ].

%% BT-7108: the compiled delegate and `native_call/5` agree on raw results (a
%% stored `ok`, `{ok, _}` or class object of an earlier release) and on errors.
raw_delegate_matches_native_call_test_() ->
    [
        {lists:flatten(io_lib:format("~p:~p ~p", [CMod, CFun, Args])), fun() ->
            ?assertMatch({module, CMod}, code:ensure_loaded(CMod)),
            Self = [{?BT_CLASS_OBJECT_TAG, Class} || Kind =:= class],
            ?assertEqual(
                raw_outcome(Args, fun(A) ->
                    beamtalk_erlang_proxy:native_call(BMod, BFun, A, {Class, Sel}, beamtalk)
                end),
                raw_outcome(Args, fun(A) -> erlang:apply(CMod, CFun, Self ++ A) end)
            )
        end}
     || {CMod, CFun, BMod, BFun, Class, Sel, Kind, ArgSets} <- raw_rows(), Args <- ArgSets
    ].

%% The comparison above cannot be vacuous: this is what the live table holds.
raw_delegate_hands_values_back_as_stored_test() ->
    At = fun(Key) ->
        {Outcome, _Contents} = raw_outcome([live, Key], fun(A) ->
            erlang:apply('bt@stdlib@ets', '__method_at:', A)
        end),
        Outcome
    end,
    ?assertEqual({ok, ok}, At(ok_value)),
    ?assertEqual({ok, {ok, 1}}, At(ok_tuple)),
    ?assertEqual({ok, {error, "why"}}, At(error_tuple)),
    ?assertEqual({ok, {?BT_CLASS_OBJECT_TAG, 'Counter'}}, At(old_class)),
    ?assertEqual({ok, nil}, At(missing)).

%% Run `Fun` on `Args` with `live` standing for a freshly filled table; answers
%% the outcome and what the table holds afterwards. The tables made on the way
%% are dropped, so two runs start alike.
raw_outcome(Args, Fun) ->
    Table = ets:new(bt7108_live, [set, private]),
    try
        ets:insert(Table, [
            {nil_key, nil},
            {ok_value, ok},
            {ok_tuple, {ok, 1}},
            {error_tuple, {error, "why"}},
            {old_class, {?BT_CLASS_OBJECT_TAG, 'Counter', self()}},
            {{a, b, c}, {a, b, c}},
            {<<"x">>, [1, 2, 3]}
        ]),
        Facade = fun(T) -> #{?BT_CLASS_TAG_KEY => 'Ets', table => T} end,
        Real = fun
            (live) -> Facade(Table);
            (gone) -> Facade(bt7108_no_such_table);
            (Arg) -> Arg
        end,
        Outcome =
            case outcome(fun() -> Fun(lists:map(Real, Args)) end) of
                {ok, #{table := New} = Made} ->
                    true = ets:delete(New),
                    {ok, Made#{table := is_reference(New) orelse New}};
                Other ->
                    without_table_id(Other)
            end,
        {Outcome, lists:sort(ets:tab2list(Table))}
    after
        ets:delete(Table)
    end.

%% An error names an unnamed table by its reference, which differs per run.
without_table_id({beamtalk_error, #beamtalk_error{details = #{table := T} = D} = E}) when
    is_reference(T)
->
    {beamtalk_error, E#beamtalk_error{details = D#{table := table}}};
without_table_id(Outcome) ->
    Outcome.

%% Every compiled stdlib method that calls `ffi_call_raised/9` (a switched
%% delegate) has a row above, so a delegate that becomes provable has to come
%% with a differential. Class-side methods are matched by name, since the
%% other half of the key is not in the compiled code.
switched_delegates_are_covered_test() ->
    Exempt = lists:append(maps:values(exempt())),
    Covered = ordsets:from_list(
        [{CMod, CFun} || {CMod, CFun, _, _, _, _, _, _} <- rows() ++ raw_rows()] ++ Exempt
    ),
    Switched = ordsets:from_list(switched_delegates()),
    ?assert(ordsets:size(Switched) > 0),
    ?assertEqual(
        [],
        ordsets:to_list(ordsets:subtract(Switched, Covered)),
        "switched delegates without a conformance row"
    ).

switched_delegates() ->
    Dir = filename:dirname(code:which('bt@stdlib@binary')),
    Beams = filelib:wildcard(filename:join(Dir, "bt@stdlib@*.beam")),
    %% Disassembling every module takes most of the 5 s limit on a busy machine, so only the ones
    %% that import the function are.
    [
        {Mod, Fun}
     || Beam <- Beams,
        imports_ffi_call_raised_9(Beam),
        {beam_file, Mod, _, _, _, Funs} <- [beam_disasm:file(Beam)],
        {function, Fun, _Arity, _, Code} <- Funs,
        lists:any(fun calls_ffi_call_raised_9/1, Code)
    ].

imports_ffi_call_raised_9(Beam) ->
    {ok, {_Mod, [{imports, Imports}]}} = beam_lib:chunks(Beam, [imports]),
    lists:member({beamtalk_erlang_proxy, ffi_call_raised, 9}, Imports).

calls_ffi_call_raised_9(Instr) when is_tuple(Instr) ->
    lists:any(
        fun(E) -> E =:= {extfunc, beamtalk_erlang_proxy, ffi_call_raised, 9} end,
        tuple_to_list(Instr)
    );
calls_ffi_call_raised_9(_) ->
    false.

%%% Module-level fixture (BT-4962): loading a compiled `bt@stdlib@*` module starts
%%% classes; with no runtime app to own them they would outlive this suite.
eunit_wrapper_(Tests) -> beamtalk_test_class_teardown:leak_free(Tests).
