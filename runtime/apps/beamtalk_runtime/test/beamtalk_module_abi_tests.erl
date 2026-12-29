%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Object System Context

-module(beamtalk_module_abi_tests).
-moduledoc """
EUnit tests for the `module_abi` load gate (ADR 0130 Phase 3, moved by ADR 0153 Phase 3):
`beamtalk_module_abi:check_class_info_abi/2`, enforced at class registration
(`beamtalk_object_class:start/2`, including through a module's `-on_load`
hook), at hot reload (`beamtalk_object_class:update_class/2`) and by the
release preflight (`beamtalk_release_shapes:extract_shapes/2`).

The "pre-change" modules are compiled at test time exactly as an older
compiler shaped them: a `__beamtalk_meta/0` with no `module_abi` entry (or
a different value) and an `-on_load` hook that registers through the
ClassBuilder with the meta literal.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%====================================================================
%% Fixtures
%%====================================================================

setup() ->
    %% Owned by this setup process, not by the short-lived `-on_load` hook
    %% process that would otherwise create it on the first parked refusal
    %% (and take it down when that process exits, before the test drains it).
    %% Created without an heir and deleted in teardown, so it is never handed
    %% to `beamtalk_ets_heir`. Created before the shared registry boot so
    %% `registry/0` finds it present instead of creating it with an heir.
    PendingTable = ensure_pending_errors_table(),
    beamtalk_test_boot:registry(),
    PendingTable.

ensure_pending_errors_table() ->
    case ets:info(beamtalk_pending_load_errors) of
        undefined ->
            _ = ets:new(beamtalk_pending_load_errors, [set, public, named_table]),
            created;
        _ ->
            existing
    end.

teardown(PendingTable) ->
    case PendingTable of
        %% White-box on purpose: drops the pending-errors table this test created, so later suites recreate it with the right owner.
        created -> ets:delete(beamtalk_pending_load_errors);
        existing -> ok
    end,
    lists:foreach(
        fun(Name) ->
            beamtalk_test_class:stop(Name)
        end,
        class_names()
    ),
    lists:foreach(
        fun(Mod) ->
            beamtalk_test_module:unload(Mod)
        end,
        modules()
    ).

class_names() ->
    ['BT5950OldSuper', 'BT5950NewSub', 'BT5950NewSuper', 'BT5950OldSub', 'BT5950Refused'] ++
        [
            'BT3713AbiOldMissing',
            'BT3713AbiOldZero',
            'BT3713AbiCurrent',
            'BT3713AbiHot',
            'BT3713AbiErl',
            'BT6713AbiUpgrade'
        ] ++
        ['BT3722AbiPending', 'BT3722AbiCollected'].

modules() ->
    [
        'bt@bt5950_old_super',
        'bt@bt5950_refused',
        'bt@bt5950_new_sub',
        'bt@bt5950_new_super',
        'bt@bt5950_old_sub',
        'bt@bt3713_abi_old_missing',
        'bt@bt3713_abi_old_zero',
        'bt@bt3713_abi_current',
        'bt@bt3713_abi_hot_old',
        'bt3713_abi_erlang_class',
        'bt@bt6713_abi_upgrade',
        'bt@bt3722_abi_pending',
        'bt@bt3722_abi_collected'
    ].

%% The abstract forms of a compiled-class-shaped module. `AbiEntry` is the
%% source of the `module_abi` map entry (empty for a pre-change module).
%% `OnLoad = true` adds the `-on_load` registration hook a compiled class has.
compiled_class_source(Module, ClassName, AbiEntry, OnLoad) ->
    compiled_class_source(Module, ClassName, 'Object', AbiEntry, OnLoad).

compiled_class_source(Module, ClassName, Superclass, AbiEntry, OnLoad) ->
    OnLoadAttr =
        case OnLoad of
            true -> "-on_load(register_class/0).\n";
            false -> ""
        end,
    lists:flatten(
        io_lib:format(
            "-module('~s').\n"
            "~s"
            "-export(['__beamtalk_meta'/0, register_class/0]).\n"
            "'__beamtalk_meta'() ->\n"
            "    #{class => '~s', superclass => '~s', kind => object~s}.\n"
            "register_class() ->\n"
            "    case beamtalk_class_builder:register(#{className => '~s',\n"
            "                                         superclassRef => '~s',\n"
            "                                         moduleName => '~s',\n"
            "                                         meta => '__beamtalk_meta'()}) of\n"
            "        {ok, _Pid} -> ok;\n"
            "        {error, _} = Err -> Err\n"
            "    end.\n",
            [Module, OnLoadAttr, ClassName, Superclass, AbiEntry, ClassName, Superclass, Module]
        )
    ).

compile_source(Source) ->
    {_Mod, Binary} = beamtalk_test_module:compile(Source),
    Binary.

load(Module, Binary) ->
    code:load_binary(Module, atom_to_list(Module) ++ ".beam", Binary).

old_binary(Module, ClassName, AbiEntry) ->
    compile_source(compiled_class_source(Module, ClassName, AbiEntry, true)).

%% A build of a class that `Module:version/0` tells from the others.
versioned_binary(Module, ClassName, AbiEntry, Version) ->
    Source = compiled_class_source(Module, ClassName, AbiEntry, true),
    compile_source(
        lists:flatten([
            string:replace(Source, "-export([", "-export([version/0, "),
            io_lib:format("version() -> ~p.\n", [Version])
        ])
    ).

%% A module of a class below `Superclass`, declaring `AbiEntry`.
subclass_binary(Module, ClassName, Superclass, AbiEntry) ->
    compile_source(compiled_class_source(Module, ClassName, Superclass, AbiEntry, true)).

current_abi_entry() ->
    lists:flatten(io_lib:format(", module_abi => ~p", [beamtalk_module_abi:abi()])).

%%====================================================================
%% Registration (the module's -on_load hook)
%%====================================================================

registration_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            {"a pre-change module (no module_abi) is refused at load", fun() ->
                Mod = 'bt@bt3713_abi_old_missing',
                Bin = old_binary(Mod, 'BT3713AbiOldMissing', ""),
                ?assertMatch({error, on_load_failure}, load(Mod, Bin)),
                ?assertNot(beamtalk_class_registry:class_exists('BT3713AbiOldMissing'))
            end},
            {"a module with a different module_abi (0) is refused at load", fun() ->
                Mod = 'bt@bt3713_abi_old_zero',
                Bin = old_binary(Mod, 'BT3713AbiOldZero', ", module_abi => 0"),
                ?assertMatch({error, on_load_failure}, load(Mod, Bin)),
                ?assertNot(beamtalk_class_registry:class_exists('BT3713AbiOldZero'))
            end},
            {"a module of the previous release is refused, and the error says to recompile it",
                fun() ->
                    Mod = 'bt@bt6713_abi_previous',
                    Previous = beamtalk_module_abi:abi() - 1,
                    Bin = old_binary(
                        Mod,
                        'BT6713AbiPrevious',
                        ", module_abi => " ++ integer_to_list(Previous)
                    ),
                    ?assertMatch({error, on_load_failure}, load(Mod, Bin)),
                    [{'BT6713AbiPrevious', Error}] =
                        beamtalk_class_registry:drain_pending_load_errors_by_names([
                            'BT6713AbiPrevious'
                        ]),
                    ?assertMatch(
                        #beamtalk_error{kind = abi_mismatch, details = #{found := Previous}}, Error
                    ),
                    {beamtalk_string, Message} = Error#beamtalk_error.message,
                    ?assertNotEqual(
                        nomatch, binary:match(Message, <<"compiled by an older beamtalk compiler">>)
                    ),
                    {beamtalk_string, Hint} = Error#beamtalk_error.hint,
                    ?assertNotEqual(nomatch, binary:match(Hint, <<"Recompile the package">>))
                end},
            {"a module built before ADR 0153 (class_var_abi 3, no module_abi) is refused with a clear message, not undef",
                fun() ->
                    %% The exact shape the previous compiler emitted: its meta
                    %% declares the old `class_var_abi => 3` key and nothing under
                    %% `module_abi`, and its `on:do:` calls the since-deleted
                    %% class-variable snapshot. The gate must refuse it before any
                    %% of that code can run.
                    ?assertEqual(10, beamtalk_module_abi:abi()),
                    Mod = 'bt@bt5163_pre_adr0153',
                    Bin = old_binary(Mod, 'BT5163PreAdr0153', ", class_var_abi => 3"),
                    ?assertMatch({error, on_load_failure}, load(Mod, Bin)),
                    ?assertNot(beamtalk_class_registry:class_exists('BT5163PreAdr0153')),
                    [{'BT5163PreAdr0153', Error}] =
                        beamtalk_class_registry:drain_pending_load_errors_by_names([
                            'BT5163PreAdr0153'
                        ]),
                    ?assertMatch(
                        #beamtalk_error{
                            kind = abi_mismatch,
                            details = #{expected := 10, found := missing}
                        },
                        Error
                    ),
                    {beamtalk_string, Message} = Error#beamtalk_error.message,
                    ?assertNotEqual(nomatch, binary:match(Message, <<"bt@bt5163_pre_adr0153">>)),
                    ?assertNotEqual(
                        nomatch, binary:match(Message, <<"compiled by an older beamtalk compiler">>)
                    ),
                    ?assertEqual(nomatch, binary:match(Message, <<"undef">>)),
                    {beamtalk_string, Hint} = Error#beamtalk_error.hint,
                    ?assertNotEqual(nomatch, binary:match(Hint, <<"Recompile">>))
                end},
            {"the refusal is parked for the REPL/CLI loaders as a structured abi_mismatch (BT-3722)",
                fun() ->
                    Mod = 'bt@bt3722_abi_pending',
                    Bin = old_binary(Mod, 'BT3722AbiPending', ", module_abi => 0"),
                    ?assertMatch({error, on_load_failure}, load(Mod, Bin)),
                    ?assertMatch(
                        [
                            {'BT3722AbiPending', #beamtalk_error{
                                kind = abi_mismatch,
                                class = 'BT3722AbiPending',
                                details = #{expected := _, found := 0},
                                hint = {beamtalk_string, <<"Recompile", _/binary>>}
                            }}
                        ],
                        beamtalk_class_registry:drain_pending_load_errors_by_names([
                            'BT3722AbiPending'
                        ])
                    ),
                    %% Drained exactly once.
                    ?assertEqual(
                        [],
                        beamtalk_class_registry:drain_pending_load_errors_by_names([
                            'BT3722AbiPending'
                        ])
                    )
                end},
            {"a refusal collected for a release preflight is not parked (BT-3722)", fun() ->
                Mod = 'bt@bt3722_abi_collected',
                Bin = old_binary(Mod, 'BT3722AbiCollected', ""),
                {Result, Refusals} = beamtalk_module_abi:collect_abi_refusals(fun() ->
                    load(Mod, Bin)
                end),
                ?assertMatch({error, on_load_failure}, Result),
                ?assertMatch([{Mod, #beamtalk_error{kind = abi_mismatch}}], Refusals),
                ?assertEqual(
                    [],
                    beamtalk_class_registry:drain_pending_load_errors_by_names([
                        'BT3722AbiCollected'
                    ])
                )
            end},
            {"a module with the current module_abi registers", fun() ->
                Mod = 'bt@bt3713_abi_current',
                Abi = lists:flatten(
                    io_lib:format(", module_abi => ~p", [beamtalk_module_abi:abi()])
                ),
                Bin = old_binary(Mod, 'BT3713AbiCurrent', Abi),
                ?assertMatch({module, Mod}, load(Mod, Bin)),
                ?assert(beamtalk_class_registry:class_exists('BT3713AbiCurrent'))
            end}
        ]
    end}.

%%====================================================================
%% Mixed-mode cells (ADR 0156 Phase 3): an old module never meets a new one
%%====================================================================

%% Before ADR 0156 a compiled actor method threaded its own `State`; now every
%% one stores the `State` it is given to the cell on entry and answers the
%% cell. Old code passing `State` to new code that ignores it, or new code
%% reading the cell after old code that never wrote it, would see a cell that
%% is behind, silently. The gate keeps the two kinds apart in both directions:
%% the older module is refused with `abi_mismatch` (found = 5, the previous
%% ABI) and nothing of it registers, so no old class ever joins the chain of a
%% new class, as its superclass or its subclass.
mixed_mode_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            {"a send to a class whose module was refused names the refusal and the remedy", fun() ->
                    Mod = 'bt@bt5950_refused',
                    Send = fun() ->
                        beamtalk_error:raise(
                            beamtalk_class_dispatch:no_class_error('BT5950Refused', foo)
                        )
                    end,
                    %% The name typed at the prompt, or the filter of an `on:do:`.
                    Typed = fun() ->
                        beamtalk_class_dispatch:raise_undefined_class('BT5950Refused')
                    end,
                    HintHas = fun(Part, Raise) ->
                        ?assertBtErrorHintContains(
                            class_not_found, 'BT5950Refused', _, Part, Raise()
                        )
                    end,
                    Define = <<"Define BT5950Refused with: Object subclass: BT5950Refused">>,
                    NoHint = fun() ->
                        ?assertBtErrorWith(
                            class_not_found,
                            'BT5950Refused',
                            foo,
                            fun(Error) -> ?assertEqual(undefined, Error#beamtalk_error.hint) end,
                            Send()
                        )
                    end,
                    NoHint(),
                    HintHas(Define, Typed),
                    Old = subclass_binary(Mod, 'BT5950Refused', 'Object', ", module_abi => 6"),
                    ?assertMatch({error, on_load_failure}, load(Mod, Old)),
                    [
                        HintHas(Part, Raise)
                     || Raise <- [Send, Typed],
                        Part <- [<<"module_abi 6">>, <<"beamtalk clean --all">>]
                    ],
                    %% A load that is accepted ends it: the class is there, and a removal later is
                    %% not blamed on the refusal.
                    New = subclass_binary(Mod, 'BT5950Refused', 'Object', current_abi_entry()),
                    ?assertMatch({module, Mod}, load(Mod, New)),
                    NoHint(),
                    HintHas(Define, Typed)
                end},
            {"an old superclass is refused and never joins its new subclass's chain", fun() ->
                Super = 'bt@bt5950_old_super',
                Sub = 'bt@bt5950_new_sub',
                OldBin = subclass_binary(Super, 'BT5950OldSuper', 'Object', ", module_abi => 5"),
                ?assertMatch({error, on_load_failure}, load(Super, OldBin)),
                ?assertNot(beamtalk_class_registry:class_exists('BT5950OldSuper')),
                ?assertMatch(
                    [
                        {'BT5950OldSuper', #beamtalk_error{
                            kind = abi_mismatch, details = #{expected := 10, found := 5}
                        }}
                    ],
                    beamtalk_class_registry:drain_pending_load_errors_by_names([
                        'BT5950OldSuper'
                    ])
                ),
                %% The new subclass registers (a class does not need its superclass
                %% registered first), but the old superclass never joins its chain:
                %% none of its threaded-convention code can run under a new class.
                NewBin = subclass_binary(
                    Sub, 'BT5950NewSub', 'BT5950OldSuper', current_abi_entry()
                ),
                ?assertMatch({module, Sub}, load(Sub, NewBin)),
                ?assert(beamtalk_class_registry:class_exists('BT5950NewSub')),
                ?assertNot(beamtalk_class_registry:class_exists('BT5950OldSuper'))
            end},
            {"a new superclass registers and its old subclass is refused", fun() ->
                Super = 'bt@bt5950_new_super',
                Sub = 'bt@bt5950_old_sub',
                NewBin = subclass_binary(Super, 'BT5950NewSuper', 'Object', current_abi_entry()),
                ?assertMatch({module, Super}, load(Super, NewBin)),
                ?assert(beamtalk_class_registry:class_exists('BT5950NewSuper')),
                OldBin = subclass_binary(
                    Sub, 'BT5950OldSub', 'BT5950NewSuper', ", module_abi => 5"
                ),
                ?assertMatch({error, on_load_failure}, load(Sub, OldBin)),
                ?assertNot(beamtalk_class_registry:class_exists('BT5950OldSub')),
                ?assertMatch(
                    [
                        {'BT5950OldSub', #beamtalk_error{
                            kind = abi_mismatch, details = #{expected := 10, found := 5}
                        }}
                    ],
                    beamtalk_class_registry:drain_pending_load_errors_by_names([
                        'BT5950OldSub'
                    ])
                ),
                %% The new superclass is untouched by the refused subclass.
                ?assert(beamtalk_class_registry:class_exists('BT5950NewSuper'))
            end}
        ]
    end}.

%%====================================================================
%% The structured error, through the public registration API
%%====================================================================

refusal_error_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            {"abi_mismatch names the module and says to recompile", fun() ->
                Mod = 'bt@bt3713_abi_old_missing',
                %% No -on_load here: loaded and queried like a module that
                %% finished loading (the hot-reload shape).
                Bin = compile_source(
                    compiled_class_source(Mod, 'BT3713AbiOldMissing', "", false)
                ),
                {module, Mod} = load(Mod, Bin),
                {error, Error} = beamtalk_object_class:start(
                    'BT3713AbiOldMissing',
                    #{
                        name => 'BT3713AbiOldMissing',
                        module => Mod,
                        superclass => none,
                        instance_methods => #{},
                        class_methods => #{}
                    }
                ),
                ?assertMatch(
                    #beamtalk_error{kind = abi_mismatch, class = 'BT3713AbiOldMissing'}, Error
                ),
                ?assertNotEqual(
                    nomatch,
                    binary:match(
                        element(2, Error#beamtalk_error.message), atom_to_binary(Mod, utf8)
                    )
                ),
                ?assertNotEqual(
                    nomatch, binary:match(element(2, Error#beamtalk_error.hint), <<"Recompile">>)
                ),
                ?assertEqual(
                    #{module => Mod, expected => beamtalk_module_abi:abi(), found => missing},
                    Error#beamtalk_error.details
                ),
                ?assertNot(beamtalk_class_registry:class_exists('BT3713AbiOldMissing'))
            end},
            {"the meta map in ClassInfo is checked while the module is still loading", fun() ->
                %% During -on_load erlang:function_exported/3 is false, so the
                %% compiler-emitted meta literal in ClassInfo is the only source.
                Meta = #{class => 'BT3713AbiOldMissing', superclass => 'Object'},
                ?assertMatch(
                    {error, #beamtalk_error{kind = abi_mismatch}},
                    beamtalk_module_abi:check_class_info_abi(
                        'BT3713AbiOldMissing', #{module => not_loaded_yet, meta => Meta}
                    )
                ),
                ?assertEqual(
                    ok,
                    beamtalk_module_abi:check_class_info_abi(
                        'BT3713AbiOldMissing',
                        #{
                            module => not_loaded_yet,
                            meta => Meta#{module_abi => beamtalk_module_abi:abi()}
                        }
                    )
                ),
                %% "Equal to the current value", never "present and unequal".
                ?assertMatch(
                    {error, #beamtalk_error{kind = abi_mismatch}},
                    beamtalk_module_abi:check_class_info_abi(
                        'BT3713AbiOldMissing',
                        #{
                            module => not_loaded_yet,
                            meta => Meta#{module_abi => beamtalk_module_abi:abi() + 1}
                        }
                    )
                )
            end}
        ]
    end}.

%%====================================================================
%% Invalid __beamtalk_meta/0 and refusal collection (BT-3726)
%%====================================================================

invalid_meta_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            {"a crashing __beamtalk_meta/0 is refused as invalid_meta, not 'compiled before'",
                fun() ->
                    Mod = 'bt3726_crashing_meta',
                    Bin = compile_source(
                        "-module('bt3726_crashing_meta').\n"
                        "-export(['__beamtalk_meta'/0]).\n"
                        "'__beamtalk_meta'() -> erlang:error(boom).\n"
                    ),
                    {module, Mod} = load(Mod, Bin),
                    {error, Error} = beamtalk_module_abi:check_class_info_abi(
                        'BT3726Crash', #{module => Mod}
                    ),
                    ?assertEqual(abi_mismatch, Error#beamtalk_error.kind),
                    ?assertMatch(
                        #{found := invalid_meta}, Error#beamtalk_error.details
                    ),
                    ?assertNotEqual(
                        nomatch,
                        binary:match(
                            element(2, Error#beamtalk_error.message),
                            <<"invalid __beamtalk_meta/0">>
                        )
                    ),
                    ?assertEqual(
                        nomatch,
                        binary:match(
                            element(2, Error#beamtalk_error.message), <<"compiled before">>
                        )
                    )
                end},
            {"a non-map __beamtalk_meta/0 is refused as invalid_meta", fun() ->
                Mod = 'bt3726_nonmap_meta',
                Bin = compile_source(
                    "-module('bt3726_nonmap_meta').\n"
                    "-export(['__beamtalk_meta'/0]).\n"
                    "'__beamtalk_meta'() -> not_a_map.\n"
                ),
                {module, Mod} = load(Mod, Bin),
                ?assertMatch(
                    {error, #beamtalk_error{details = #{found := invalid_meta}}},
                    beamtalk_module_abi:check_class_info_abi('BT3726NonMap', #{module => Mod})
                )
            end}
        ]
    end}.

collect_abi_refusals_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            {"collects refusals and releases the collector", fun() ->
                Meta = #{class => 'BT3726Coll', superclass => 'Object'},
                {Result, Refusals} = beamtalk_module_abi:collect_abi_refusals(fun() ->
                    _ = beamtalk_module_abi:check_class_info_abi(
                        'BT3726Coll', #{module => bt3726_coll, meta => Meta}
                    ),
                    done
                end),
                ?assertEqual(done, Result),
                ?assertMatch([{bt3726_coll, #beamtalk_error{kind = abi_mismatch}}], Refusals),
                ?assertEqual(undefined, ets:whereis(beamtalk_abi_refusals))
            end},
            {"a leftover/concurrent collection raises instead of blaming it", fun() ->
                {{ok, ok}, []} = beamtalk_module_abi:collect_abi_refusals(fun() ->
                    ?assertError(
                        abi_collection_in_progress,
                        beamtalk_module_abi:collect_abi_refusals(fun() -> ok end)
                    ),
                    {ok, ok}
                end),
                ?assertEqual(undefined, ets:whereis(beamtalk_abi_refusals))
            end},
            {"the collector is released when its owner is killed", fun() ->
                Self = self(),
                Pid = spawn(fun() ->
                    beamtalk_module_abi:collect_abi_refusals(fun() ->
                        Self ! collecting,
                        receive
                            never -> ok
                        end
                    end)
                end),
                ?awaitMessage(collecting),
                ?assertNotEqual(undefined, ets:whereis(beamtalk_abi_refusals)),
                Ref = monitor(process, Pid),
                exit(Pid, kill),
                ?awaitMessage({'DOWN', Ref, process, Pid, killed}),
                ?assertEqual(undefined, ets:whereis(beamtalk_abi_refusals)),
                ?assertMatch({ok, []}, beamtalk_module_abi:collect_abi_refusals(fun() -> ok end))
            end},
            {"the collector is released when Fun crashes", fun() ->
                ?assertError(
                    boom,
                    beamtalk_module_abi:collect_abi_refusals(fun() -> erlang:error(boom) end)
                ),
                ?assertEqual(undefined, ets:whereis(beamtalk_abi_refusals))
            end}
        ]
    end}.

%%====================================================================
%% Modules outside the gate: no __beamtalk_meta/0
%%====================================================================

metadata_less_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            {"a metadata-less Erlang class module still registers", fun() ->
                Mod = 'bt3713_abi_erlang_class',
                Bin = compile_source(
                    "-module('bt3713_abi_erlang_class').\n"
                    "-export([class_ping/1]).\n"
                    "class_ping(_ClassSelf) -> pong.\n"
                ),
                {module, Mod} = load(Mod, Bin),
                ?assertNot(erlang:function_exported(Mod, '__beamtalk_meta', 0)),
                {ok, 'BT3713AbiErl'} = beamtalk_object_class:start(
                    'BT3713AbiErl',
                    #{
                        name => 'BT3713AbiErl',
                        module => Mod,
                        superclass => none,
                        instance_methods => #{},
                        class_methods => #{}
                    }
                ),
                ?assert(beamtalk_class_registry:class_exists('BT3713AbiErl'))
            end},
            {"a ClassInfo with neither a module nor a meta map is outside the gate", fun() ->
                ?assertEqual(
                    ok,
                    beamtalk_module_abi:check_class_info_abi('NoModule', #{name => 'NoModule'})
                ),
                %% A hand-built meta map without the compiler's `class` key is not
                %% compiler metadata.
                ?assertEqual(
                    ok,
                    beamtalk_module_abi:check_class_info_abi(
                        'NoModule', #{module => 'NoModule', meta => #{backing_module => x}}
                    )
                )
            end}
        ]
    end}.

%%====================================================================
%% Hot reload
%%====================================================================

hot_reload_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            {"update_class refuses a pre-change module and keeps the class", fun() ->
                Current = 'bt3713_abi_erlang_class',
                {module, Current} = load(
                    Current,
                    compile_source(
                        "-module('bt3713_abi_erlang_class').\n"
                        "-export([class_ping/1]).\n"
                        "class_ping(_ClassSelf) -> pong.\n"
                    )
                ),
                {ok, Pid} = beamtalk_object_class:start(
                    'BT3713AbiHot',
                    #{
                        name => 'BT3713AbiHot',
                        module => Current,
                        superclass => none,
                        instance_methods => #{},
                        class_methods => #{}
                    }
                ),
                Old = 'bt@bt3713_abi_hot_old',
                {module, Old} = load(
                    Old,
                    compile_source(compiled_class_source(Old, 'BT3713AbiHot', "", false))
                ),
                ?assertMatch(
                    {error, #beamtalk_error{kind = abi_mismatch, class = 'BT3713AbiHot'}},
                    beamtalk_object_class:update_class(
                        'BT3713AbiHot',
                        #{module => Old, instance_methods => #{}, class_methods => #{}}
                    )
                ),
                ?assertEqual(Current, beamtalk_object_class:module_name(Pid))
            end},
            %% BT-6713: an application upgraded in a running node, with modules
            %% the previous release compiled.
            {"loading the previous release's build of a running class leaves the class as it is",
                fun() ->
                    Mod = 'bt@bt6713_abi_upgrade',
                    Class = 'BT6713AbiUpgrade',
                    Previous = beamtalk_module_abi:abi() - 1,
                    {module, Mod} = load(Mod, versioned_binary(Mod, Class, current_abi_entry(), 1)),
                    ?assert(beamtalk_class_registry:class_exists(Class)),
                    PreviousEntry = lists:flatten(io_lib:format(", module_abi => ~p", [Previous])),
                    ?assertMatch(
                        {error, on_load_failure},
                        load(Mod, versioned_binary(Mod, Class, PreviousEntry, 2))
                    ),
                    [{Class, Error}] =
                        beamtalk_class_registry:drain_pending_load_errors_by_names([Class]),
                    ?assertMatch(
                        #beamtalk_error{kind = abi_mismatch, details = #{found := Previous}}, Error
                    ),
                    ?assertEqual(1, Mod:version()),
                    ?assertEqual({ok, Mod}, beamtalk_class_metadata:lookup_module(Class)),
                    %% A build of this release still replaces it.
                    ?assertEqual(
                        {module, Mod},
                        load(Mod, versioned_binary(Mod, Class, current_abi_entry(), 3))
                    ),
                    ?assertEqual(3, Mod:version())
                end}
        ]
    end}.

%%====================================================================
%% The one source of the expected value
%%====================================================================

abi_single_source_test() ->
    %% The compiler emits `module_abi` from the Rust `MODULE_ABI`; the runtime
    %% accepts `?BT_MODULE_ABI` from the header the Rust test keeps equal to it. A module compiled by the real compiler (the shape fixtures,
    %% built by `compile_fixtures.escript`) must therefore carry exactly the
    %% value the gate requires.
    Mod = 'bt@release_shapes_root',
    {module, Mod} = code:ensure_loaded(Mod),
    #{module_abi := Emitted} = Mod:'__beamtalk_meta'(),
    ?assertEqual(beamtalk_module_abi:abi(), Emitted).

%%====================================================================
%% The release preflight (extract_shapes/2)
%%====================================================================

preflight_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(_) ->
        [
            {"extract_shapes fails on a module compiled for a different ABI", fun() ->
                Dir = scratch_dir("abi_preflight"),
                try
                    Mod = 'bt@bt3713_abi_old_missing',
                    ok = file:write_file(
                        filename:join(Dir, atom_to_list(Mod) ++ ".beam"),
                        old_binary(Mod, 'BT3713AbiOldMissing', "")
                    ),
                    Result = beamtalk_release_shapes:extract_shapes([], [Dir]),
                    ?assertMatch({error, {abi_mismatch, [_]}}, Result),
                    {error, {abi_mismatch, [Message]}} = Result,
                    ?assertNotEqual(nomatch, binary:match(Message, atom_to_binary(Mod, utf8))),
                    ?assertNotEqual(nomatch, binary:match(Message, <<"Recompile">>)),
                    %% The refusals table is gone again.
                    ?assertEqual(undefined, ets:whereis(beamtalk_abi_refusals))
                after
                    file:del_dir_r(Dir)
                end
            end}
        ]
    end}.

scratch_dir(Name) ->
    Dir = filename:join(
        binary_to_list(element(2, beamtalk_file:'tempDirectory'())),
        Name ++ "_" ++ beamtalk_test_unique:id()
    ),
    ok = filelib:ensure_path(Dir),
    Dir.
