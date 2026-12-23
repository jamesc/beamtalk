%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_interface_primitives_load_tests).

-moduledoc """
EUnit coverage for the `beamtalk_workspace_interface_primitives.erl`
branches that need a live compiler + a registered class to exercise — the
`load:`/supervisor/singleton paths this module fills in:

  - `load/1` / `handle_load/1`: the SUCCESS path (a real `.bt` file compiled
    and registered, its source recorded via `workspace_meta:set_class_source/2`,
    `loaded_class_objects/1` resolving the live class pid), the semantic
    compile-error path (`ensure_structured_error/1`), and the native `.erl`
    compilation-failure path (`maybe_recompile_native_deps/2` finding a
    referenced-but-broken native module before the `.bt` file is even
    compiled). Only the type-error and file-not-found arms had EUnit coverage
    before this module — see `beamtalk_workspace_interface_primitives_tests.erl`.
  - `moveClass/2`: the success path (dispatch routing, source-path update,
    same class pid/name preserved) — previously untested at any layer
    (`dispatch('moveClass:to:', ...)`, line 148, had zero EUnit coverage).
  - `newClass/2`: the success path (a brand-new class installed and returned)
    complementing the existing arg-type-error coverage.
  - `startSupervisor/1` / `stopSupervisor/1`: the full attach/detach lifecycle
    against a real `Supervisor subclass:` — idempotent re-attach
    (`{error, {already_started, _}}`), re-attach after a manual stop
    (`{error, already_present}`), and the "not attached to the workspace"
    refusal — complementing the existing type-error-only coverage.
  - `dependencies/0`: the populated-map branch with a real dependency name AND
    the `catch error:_ -> false` branch for a dependency `beamtalk_package:named/1`
    cannot resolve — both needed `beamtalk_package`/`beamtalk_workspace_meta`
    faulted or fed real data, which the existing "empty package" tests don't
    cover.
  - `resolve_name/2` / `resolve_class_reference/2` class-registry tier, and
    the resolver order (session locals, then `bind:as:`, then class registry).

These boot the full stack (compiler port + runtime + workspace_meta +
changelog) against an isolated, in-project temp tree, mirroring
`beamtalk_workspace_revert_tests.erl`'s scaffolding. Each test uses a UNIQUE
workspace_id + temp project dir and cleans up in an `after`/teardown block.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% supervisor behaviour callback used by with_bare_workspace_sup/1 (a minimal
%% childless workspace_sup stand-in, mirroring
%% beamtalk_workspace_interface_primitives_tests:start_bare_workspace_sup/0).
-behaviour(supervisor).
-export([init/1]).

%%====================================================================
%% Suite-level setup: the heavy, node-global apps (compiler port + runtime).
%%====================================================================

primitives_load_test_() ->
    {setup, fun suite_setup/0, fun suite_teardown/1,
        {foreach, fun case_setup/0, fun case_teardown/1, [
            fun load_success_returns_class_object/1,
            fun load_from_a_non_ascii_directory/1,
            fun load_missing_non_ascii_file_is_file_not_found/1,
            fun load_semantic_compile_error_is_structured/1,
            fun load_native_compile_failure_is_structured/1,
            fun move_class_success_updates_source_path/1,
            fun move_class_via_dispatch_success/1,
            fun new_class_success_installs_and_returns_class/1,
            fun string_arguments_of_compiled_code/1,
            fun wrong_arguments_of_compiled_code/1,
            fun dependencies_with_real_dependency_returns_populated_map/1,
            fun dependencies_skips_a_dependency_that_fails_to_resolve/1,
            fun start_supervisor_attaches_and_is_idempotent/1,
            fun start_supervisor_restarts_after_child_spec_deleted/1,
            fun stop_supervisor_detaches_workspace_child/1,
            fun stop_supervisor_not_attached_raises_runtime_error/1,
            fun resolve_name_class_registry_tier_hit/1,
            fun resolve_class_reference_class_registry_tier_hit/1,
            fun resolve_name_order_locals_bind_class/1,
            fun bind_refuses_stdlib_class_name/1,
            fun bind_refuses_project_class_name/1,
            fun bind_refuses_dependency_class_name/1,
            fun defining_class_evicts_same_named_binding/1
        ]}}.

suite_setup() ->
    beamtalk_test_boot:compiler(),
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    %% Let the runtime register bootstrap classes before compiling user code.
    ok = beamtalk_test_wait:class('Object'),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}).

suite_teardown(_) ->
    ok = beamtalk_capability:clear().

%% Per-case: an isolated workspace (unique id + temp HOME/project) plus the
%% changelog and meta gen_servers, with `project_path` pointing at the temp
%% tree so files written there classify as in-project.
case_setup() ->
    Unique = beamtalk_test_unique:id(),
    {WorkspaceId, Tmp, OldHome} = beamtalk_test_fs:changelog_workspace(),
    stop_existing(beamtalk_workspace_changelog),
    stop_existing(beamtalk_workspace_meta),
    {ok, ClogPid} = beamtalk_workspace_changelog:start_link(#{workspace_id => WorkspaceId}),
    {ok, MetaPid} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WorkspaceId,
        project_path => list_to_binary(Tmp),
        created_at => erlang:system_time(second),
        last_activity => erlang:system_time(second)
    }),
    #{
        clog_pid => ClogPid,
        meta_pid => MetaPid,
        workspace_id => WorkspaceId,
        tmp => Tmp,
        unique => Unique,
        old_home => OldHome
    }.

case_teardown(#{clog_pid := ClogPid, meta_pid := MetaPid, tmp := Tmp, old_home := OldHome}) ->
    beamtalk_test_proc:shutdown(MetaPid),
    beamtalk_test_proc:shutdown(ClogPid),
    beamtalk_test_fs:restore_home(OldHome),
    _ = file:del_dir_r(Tmp),
    ok.

%%====================================================================
%% load/1 — handle_load/1 success + error-shape paths
%%====================================================================

%% A real `.bt` file compiles, registers, records its source (so a later
%% `Class >> selector => body` patch resolves its span), and `load/1` returns
%% the loaded class object.
load_success_returns_class_object(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("WiLoadOk" ++ U),
    Path = filename:join(Tmp, binary_to_list(ClassName) ++ ".bt"),
    ok = file:write_file(
        Path, iolist_to_binary([<<"Object subclass: ">>, ClassName, <<"\n  value => 1\n">>])
    ),
    Result = beamtalk_workspace_interface_primitives:load(list_to_binary(Path)),
    ClassAtom = binary_to_atom(ClassName, utf8),
    [
        ?_assertMatch([{?BT_CLASS_OBJECT_TAG, _}], Result),
        ?_assertNotEqual(
            undefined, beamtalk_workspace_meta:get_class_source(ClassName)
        ),
        ?_assert(is_pid(beamtalk_runtime_api:whereis_class(ClassAtom)))
    ].

%% BT-6752: the path reaches the OS as its UTF-8 bytes, not as one Latin-1
%% character per byte.
load_from_a_non_ascii_directory(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("WiLoadNihon" ++ U),
    %% 日本, as UTF-8 bytes.
    Dir = <<(unicode:characters_to_binary(Tmp))/binary, "/", 16#65E5/utf8, 16#672C/utf8>>,
    ok = file:make_dir(Dir),
    Path = <<Dir/binary, "/", ClassName/binary, ".bt">>,
    ok = file:write_file(
        Path, <<"Object subclass: ", ClassName/binary, "\n  value => 1\n">>
    ),
    Result = beamtalk_workspace_interface_primitives:load({beamtalk_string, Path}),
    [?_assertMatch([{?BT_CLASS_OBJECT_TAG, _}], Result)].

load_missing_non_ascii_file_is_file_not_found(#{tmp := Tmp}) ->
    Path = <<(unicode:characters_to_binary(Tmp))/binary, "/", 16#65E5/utf8, ".bt">>,
    [
        ?_test(
            ?assertBtError(
                file_not_found, beamtalk_workspace_interface_primitives:load(Path)
            )
        )
    ].

%% A `.bt` file with a genuine syntax error surfaces as a structured error
%% (via `ensure_structured_error/1`), not a raw compiler tuple or a crash.
load_semantic_compile_error_is_structured(#{tmp := Tmp, unique := U}) ->
    Path = filename:join(Tmp, "WiLoadBroken" ++ U ++ ".bt"),
    ok = file:write_file(Path, <<"invalid @@@ syntax">>),
    [
        ?_test(
            ?assertBtError(_, beamtalk_workspace_interface_primitives:load(list_to_binary(Path)))
        )
    ].

%% A `.bt` file referencing a native module whose `.erl` fails to compile is
%% rejected with a `native_compile_failed` structured error, before the `.bt`
%% file itself is even handed to the compiler (the native pre-step).
load_native_compile_failure_is_structured(#{tmp := Tmp, unique := U}) ->
    ok = file:write_file(
        filename:join(Tmp, "beamtalk.toml"), <<"[package]\nname = \"wiloadnative\"\n">>
    ),
    NativeDir = filename:join(Tmp, "native"),
    ok = file:make_dir(NativeDir),
    ModName = "wi_load_native_broken_" ++ U,
    ok = file:write_file(
        filename:join(NativeDir, ModName ++ ".erl"),
        iolist_to_binary([<<"-module(">>, ModName, <<").\ngo( -> broken.\n">>])
    ),
    ClassName = "WiLoadNativeUser" ++ U,
    Path = filename:join(Tmp, ClassName ++ ".bt"),
    ok = file:write_file(
        Path,
        iolist_to_binary([
            <<"Object subclass: ">>,
            ClassName,
            <<"\n  go => (Erlang ">>,
            ModName,
            <<") go\n">>
        ])
    ),
    try
        beamtalk_workspace_interface_primitives:load(list_to_binary(Path)),
        [?_assert(false)]
    catch
        %% BT-4900: kept hand-written - builds a generator from the raised kind, not an assertion site
        error:#{error := #beamtalk_error{kind = Kind, selector = Selector}} ->
            [
                ?_assertEqual(native_compile_failed, Kind),
                ?_assertEqual('load:', Selector)
            ]
    end.

%%====================================================================
%% moveClass/2 (ADR 0114 Phase 2) — success path
%%====================================================================

move_class_success_updates_source_path(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("WiMoveOk" ++ U),
    {ClassObj, OldPath} = define_project_class(Tmp, ClassName),
    NewPath = list_to_binary(filename:join(Tmp, binary_to_list(ClassName) ++ "_moved.bt")),
    EntriesBefore = length(beamtalk_workspace_changelog:entries()),
    Result = beamtalk_workspace_interface_primitives:moveClass(ClassObj, NewPath),
    EntriesAfter = beamtalk_workspace_changelog:entries(),
    ClassAtom = binary_to_atom(ClassName, utf8),
    %% moveClass:to: is a pure filesystem-organization ChangeEntry, like
    %% newClass:at: — no disk write until `Workspace flush` (ADR 0114 Phase 2
    %% mirrors ADR 0082 Phase 1's deferred-write contract). The class's own
    %% pid never moves.
    [MoveEntry] = [
        E
     || E <- EntriesAfter,
        beamtalk_workspace_changelog:entry_kind(E) =:= 'rename-class',
        beamtalk_workspace_changelog:entry_class(E) =:= ClassName
    ],
    [
        %% moveClass:to: returns the same class object unchanged.
        ?_assertEqual(ClassObj, Result),
        %% The class is still live under the same pid/name.
        ?_assert(is_pid(beamtalk_runtime_api:whereis_class(ClassAtom))),
        ?_assertEqual(EntriesBefore + 1, length(EntriesAfter)),
        ?_assert(MoveEntry =/= undefined),
        %% Deferred write (ADR 0082 Phase 2 / ADR 0114 Phase 2): the old file
        %% still holds the source until an explicit `Workspace flush`.
        ?_assert(filelib:is_regular(OldPath)),
        ?_assertEqual(false, filelib:is_regular(binary_to_list(NewPath)))
    ].

%% A String that compiled code passes is accepted (BT-6986): by each `Workspace` message
%% that takes one, sent by a method of a compiled class.
string_arguments_of_compiled_code(#{tmp := Tmp, unique := U} = Ctx) ->
    Class = "WiArg" ++ U,
    New = "WiArgNew" ++ U,
    [Path, Moved, NewPath] = [
        filename:join(Tmp, File)
     || File <- [Class ++ ".bt", Class ++ "_moved.bt", New ++ ".bt"]
    ],
    define_project_class(Tmp, list_to_binary(Class)),
    Self = compiled_caller(Ctx, [
        ["  load => Workspace load: \"", Path, "\"\n"],
        ["  move => Workspace moveClass: ", Class, " to: \"", Moved, "\"\n"],
        ["  add => Workspace newClass: \"Object subclass: ", New, "\" at: \"", NewPath, "\"\n"],
        ["  flush => Workspace flush: #{#file => \"", NewPath, "\"}\n"]
    ]),
    ClassObject = beamtalk_class_object:new(list_to_atom(Class)),
    [
        ?_assertEqual([ClassObject], send(Self, load)),
        ?_assertEqual(ClassObject, send(Self, move)),
        ?_assertEqual([beamtalk_class_object:new(list_to_atom(New))], send(Self, add)),
        ?_assertMatch(#{flushed := 1, conflicts := []}, send(Self, flush)),
        ?_assertEqual([true, false], [filelib:is_file(File) || File <- [NewPath, Moved]])
    ].

%% An argument that is no String is named by its class.
wrong_arguments_of_compiled_code(Ctx) ->
    Self = compiled_caller(Ctx, [
        "  load: path => Workspace load: path\n",
        "  move: path => Workspace moveClass: Object to: path\n",
        "  add: path => Workspace newClass: \"Object subclass: X\" at: path\n",
        "  flush: path => Workspace flush: #{#file => path}\n"
    ]),
    [
        ?_test(
            ?assertBtErrorMessageContains(
                _, _, _, <<"must be a String">>, send(Self, 'flush:', [Value])
            )
        )
     || Value <- [42, [], [{beamtalk_string, <<"a">>}]]
    ] ++
        [
            ?_test(
                ?assertBtErrorMessageContains(type_error, _, _, Name, send(Self, Selector, [Value]))
            )
         || Selector <- ['load:', 'move:', 'add:'],
            {Name, Value} <- [
                {<<"got Integer">>, 42},
                {<<"got Symbol">>, foo},
                {<<"got UndefinedObject">>, nil},
                {<<"got List">>, [{beamtalk_string, <<"a">>}]},
                {<<"got Object class">>, beamtalk_class_object:new('Object')}
            ]
        ].

%% An instance of a class whose file has `Methods`, compiled and loaded.
compiled_caller(#{tmp := Tmp, unique := U}, Methods) ->
    ok = beamtalk_test_boot:boot_real_stdlib('Workspace'),
    Name = "WiCaller" ++ U,
    Path = filename:join(Tmp, Name ++ ".bt"),
    ok = file:write_file(Path, ["Object subclass: ", Name, "\n" | Methods]),
    {ok, _} = beamtalk_repl_loader_reload:reload_class_file(Path),
    send(beamtalk_class_object:new(list_to_atom(Name)), new).

send(Receiver, Selector) ->
    send(Receiver, Selector, []).

send(Receiver, Selector, Args) ->
    beamtalk_message_dispatch:send(Receiver, Selector, Args).

%% dispatch('moveClass:to:', ...) routes to moveClass/2 — previously
%% completely uncovered (line 148 of the source).
move_class_via_dispatch_success(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("WiMoveDispatch" ++ U),
    {ClassObj, _OldPath} = define_project_class(Tmp, ClassName),
    NewPath = list_to_binary(filename:join(Tmp, binary_to_list(ClassName) ++ "_moved2.bt")),
    Self = beamtalk_test_repl:fake_self(workspace, self()),
    Result = beamtalk_workspace_interface_primitives:dispatch(
        'moveClass:to:', [ClassObj, NewPath], Self
    ),
    [?_assertEqual(ClassObj, Result)].

%%====================================================================
%% newClass/2 (ADR 0082 Phase 1) — success path
%%====================================================================

new_class_success_installs_and_returns_class(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("WiNewOk" ++ U),
    Path = list_to_binary(filename:join(Tmp, binary_to_list(ClassName) ++ ".bt")),
    Source = iolist_to_binary([<<"Object subclass: ">>, ClassName, <<"\n  value => 7\n">>]),
    Result = beamtalk_workspace_interface_primitives:newClass(Source, Path),
    ClassAtom = binary_to_atom(ClassName, utf8),
    [
        ?_assertMatch([{?BT_CLASS_OBJECT_TAG, _}], Result),
        ?_assert(is_pid(beamtalk_runtime_api:whereis_class(ClassAtom))),
        %% newClass:at: installs in memory only — the disk write happens later,
        %% at `Workspace flush` (ADR 0082 Phase 2).
        ?_assertEqual(false, filelib:is_regular(binary_to_list(Path)))
    ].

%%====================================================================
%% dependencies/0 (ADR 0070 Phase 5) — populated-map + resolve-failure branch
%%====================================================================

%% get_package_name/0 is read from workspace_meta's init-time state (cached,
%% not re-read per call), so the `root_package` env must be set BEFORE
%% workspace_meta starts — `case_setup/0` already started one against `Tmp` with no
%% beamtalk.toml present yet, so this restarts it against the same
%% WorkspaceId/Tmp after writing the file (mirroring
%% `beamtalk_workspace_interface_primitives_tests:dependencies_with_package_name_returns_map_test/0`'s
%% write-before-start ordering).
dependencies_with_real_dependency_returns_populated_map(#{
    tmp := Tmp, workspace_id := WorkspaceId
}) ->
    application:set_env(beamtalk_runtime, root_package, <<"wideps_pkg">>),
    meck:new(beamtalk_package, [passthrough]),
    meck:expect(beamtalk_package, dependencies, fun(<<"wideps_pkg">>) -> [<<"utils">>] end),
    meck:expect(beamtalk_package, named, fun(<<"utils">>) -> #{name => <<"utils">>} end),
    try
        with_reloaded_meta(WorkspaceId, Tmp, fun() ->
            Result = beamtalk_workspace_interface_primitives:dependencies(),
            [?_assertEqual(#{<<"utils">> => #{name => <<"utils">>}}, Result)]
        end)
    after
        meck:unload(beamtalk_package)
    end.

%% A dependency name the package registry cannot resolve (`beamtalk_package:named/1`
%% raises) is silently skipped rather than crashing `dependencies/0` — the
%% `catch error:_ -> false` arm of the filtermap.
dependencies_skips_a_dependency_that_fails_to_resolve(#{tmp := Tmp, workspace_id := WorkspaceId}) ->
    application:set_env(beamtalk_runtime, root_package, <<"wideps_pkg2">>),
    meck:new(beamtalk_package, [passthrough]),
    meck:expect(beamtalk_package, dependencies, fun(<<"wideps_pkg2">>) ->
        [<<"missing_dep">>]
    end),
    meck:expect(beamtalk_package, named, fun(<<"missing_dep">>) -> error(not_found) end),
    try
        with_reloaded_meta(WorkspaceId, Tmp, fun() ->
            Result = beamtalk_workspace_interface_primitives:dependencies(),
            [?_assertEqual(#{}, Result)]
        end)
    after
        meck:unload(beamtalk_package)
    end.

%% Restart workspace_meta against the same WorkspaceId/Tmp so its init-time
%% `get_package_name/0` cache picks up a `root_package` set after
%% `case_setup/0`'s original start. Runs `Fun/0` while the fresh meta is up,
%% then stops it; restoring the registered name is left to
%% `case_teardown/1` (which tolerates the already-dead original pid).
with_reloaded_meta(WorkspaceId, Tmp, Fun) ->
    stop_existing(beamtalk_workspace_meta),
    {ok, FreshMetaPid} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WorkspaceId,
        project_path => list_to_binary(Tmp),
        created_at => erlang:system_time(second),
        last_activity => erlang:system_time(second)
    }),
    try
        Fun()
    after
        application:unset_env(beamtalk_runtime, root_package),
        beamtalk_test_proc:shutdown(FreshMetaPid)
    end.

%%====================================================================
%% startSupervisor:/stopSupervisor: — full lifecycle against a
%% real `Supervisor subclass:` and a bare, locally-registered
%% beamtalk_workspace_sup.
%%====================================================================

%% NOTE: `with_bare_workspace_sup/1`'s `after` clause stops the stand-in
%% supervisor as soon as its argument function returns — so every assertion
%% against that supervisor must run EAGERLY (?assert*, not the lazy ?_assert*
%% fixture forms) *inside* that function, wrapped in a single `?_test/1` so
%% EUnit defers setup + assertions + teardown together as one unit rather
%% than evaluating the (by-then-torn-down) lazy fixtures afterward.
start_supervisor_attaches_and_is_idempotent(#{tmp := Tmp, unique := U}) ->
    [
        ?_test(
            with_bare_workspace_sup(fun() ->
                {SupClassObj, SupClassAtom} = define_supervisor_class(Tmp, U),
                First = beamtalk_workspace_interface_primitives:startSupervisor(SupClassObj),
                Second = beamtalk_workspace_interface_primitives:startSupervisor(SupClassObj),
                ?assertMatch({beamtalk_supervisor, SupClassAtom, _Module, _Pid}, First),
                %% Idempotent: re-attaching an already-running supervisor
                %% returns the SAME handle rather than erroring or
                %% double-registering.
                ?assertEqual(First, Second),
                ?assertEqual(1, length(beamtalk_node:local_supervisors()))
            end)
        )
    ].

%% After the child spec is deleted (stale, not running) a re-attach recreates
%% it (`{error, already_present}` branch of `do_start_supervisor/2`).
start_supervisor_restarts_after_child_spec_deleted(#{tmp := Tmp, unique := U}) ->
    [
        ?_test(
            with_bare_workspace_sup(fun() ->
                {SupClassObj, SupClassAtom} = define_supervisor_class(Tmp, U),
                {beamtalk_supervisor, SupClassAtom, _Mod, Pid1} =
                    beamtalk_workspace_interface_primitives:startSupervisor(SupClassObj),
                %% Kill the child directly (bypassing stopSupervisor:) so the
                %% spec is left registered but not running —
                %% "already_present" on restart.
                ChildId = {user_supervisor, SupClassAtom},
                ok = supervisor:terminate_child(beamtalk_workspace_sup, ChildId),
                Restarted = beamtalk_workspace_interface_primitives:startSupervisor(SupClassObj),
                ?assertMatch({beamtalk_supervisor, SupClassAtom, _, _}, Restarted),
                ?assertNotEqual(Pid1, erlang:element(4, Restarted))
            end)
        )
    ].

stop_supervisor_detaches_workspace_child(#{tmp := Tmp, unique := U}) ->
    [
        ?_test(
            with_bare_workspace_sup(fun() ->
                {SupClassObj, _SupClassAtom} = define_supervisor_class(Tmp, U),
                _ = beamtalk_workspace_interface_primitives:startSupervisor(SupClassObj),
                StopResult = beamtalk_workspace_interface_primitives:stopSupervisor(SupClassObj),
                ?assertEqual(nil, StopResult),
                ?assertEqual(0, length(beamtalk_node:local_supervisors()))
            end)
        )
    ].

%% Stopping a Supervisor subclass that was never attached (and isn't the root
%% supervisor either) raises a directed runtime_error.
stop_supervisor_not_attached_raises_runtime_error(#{tmp := Tmp, unique := U}) ->
    [
        ?_test(
            with_bare_workspace_sup(fun() ->
                {SupClassObj, _SupClassAtom} = define_supervisor_class(Tmp, U),
                ?assertBtError(
                    runtime_error,
                    _,
                    'stopSupervisor:',
                    beamtalk_workspace_interface_primitives:stopSupervisor(SupClassObj)
                )
            end)
        )
    ].

%%====================================================================
%% resolve_name/2, resolve_class_reference/2 — class-registry tier hits and the
%% locals > bind:as: > class registry order (ADR 0081 Phase 1).
%%====================================================================

%% Tier 3: a real registered class resolves to a `{'$beamtalk_class', Name,
%% Pid}` tuple via lookup_class_object/1.
resolve_name_class_registry_tier_hit(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("WiResolveName" ++ U),
    {_ClassObj, _Path} = define_project_class(Tmp, ClassName),
    ClassAtom = binary_to_atom(ClassName, utf8),
    Result = beamtalk_workspace_interface_primitives:resolve_name(#{}, ClassAtom),
    [
        ?_assertEqual({?BT_CLASS_OBJECT_TAG, ClassAtom}, Result)
    ].

resolve_class_reference_class_registry_tier_hit(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("WiResolveClsRef" ++ U),
    {_ClassObj, _Path} = define_project_class(Tmp, ClassName),
    ClassAtom = binary_to_atom(ClassName, utf8),
    Result = beamtalk_workspace_interface_primitives:resolve_class_reference(#{}, ClassAtom),
    [?_assertMatch({?BT_CLASS_OBJECT_TAG, _}, Result)].

%% REPL resolver order (ADR 0081 / ADR 0129): session locals, then `bind:as:`,
%% then the class registry. The same name is made visible at every tier and
%% each tier is peeled off in turn, so the winner at each step is unambiguous.
resolve_name_order_locals_bind_class(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("WiResolveOrder" ++ U),
    {_ClassObj, _Path} = define_project_class(Tmp, ClassName),
    Name = binary_to_atom(ClassName, utf8),
    ok = beamtalk_workspace_interface_primitives:create_bindings_table(),
    %% White-box on purpose: `bind:as:` refuses a name that is a loaded class, so the direct row is the only way to make one name visible at the bind tier and the class tier.
    true = ets:insert(beamtalk_wi_user_bindings, {Name, bound_value}),
    try
        AllTiers = beamtalk_workspace_interface_primitives:resolve_name(
            #{Name => local_value}, Name
        ),
        BindOverClass = beamtalk_workspace_interface_primitives:resolve_name(#{}, Name),
        %% White-box on purpose: peels the bind tier off again; `unbind:` raises when the name is not registered.
        true = ets:delete(beamtalk_wi_user_bindings, Name),
        ClassOnly = beamtalk_workspace_interface_primitives:resolve_name(#{}, Name),
        [
            ?_assertEqual(local_value, AllTiers),
            ?_assertEqual(bound_value, BindOverClass),
            ?_assertMatch({?BT_CLASS_OBJECT_TAG, _}, ClassOnly)
        ]
    after
        %% White-box: removes the direct row if the test failed before peeling it off.
        ets:delete(beamtalk_wi_user_bindings, Name)
    end.

%% BT-6185: `bind:as:` refuses every registered class name, not only stdlib ones.
bind_refuses_stdlib_class_name(_Ctx) ->
    ok = beamtalk_workspace_interface_primitives:create_bindings_table(),
    [?_test(?assertBtError(name_conflict, bind_via_primitives(5, 'Object')))].

bind_refuses_project_class_name(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("WiBindProject" ++ U),
    {_ClassObj, _Path} = define_project_class(Tmp, ClassName),
    ok = beamtalk_workspace_interface_primitives:create_bindings_table(),
    Name = binary_to_atom(ClassName, utf8),
    [
        ?_test(?assertBtError(name_conflict, bind_via_primitives(5, Name))),
        ?_assertNot(maps:is_key(Name, beamtalk_workspace_interface_primitives:get_user_bindings()))
    ].

%% A dependency class is loaded from a source file outside the project tree.
bind_refuses_dependency_class_name(#{tmp := Tmp, unique := U}) ->
    %% A sibling of the project tree, so the class is not classified in-project.
    DepDir = filename:join(filename:dirname(Tmp), "wi_bind_dep_" ++ U),
    ok = filelib:ensure_path(DepDir),
    ClassName = list_to_binary("WiBindDep" ++ U),
    {_ClassObj, _Path} = define_project_class(DepDir, ClassName),
    ok = beamtalk_workspace_interface_primitives:create_bindings_table(),
    Name = binary_to_atom(ClassName, utf8),
    [?_test(?assertBtError(name_conflict, bind_via_primitives(5, Name)))].

%% BT-6185: a class defined after a same-named binding wins; the binding is
%% evicted so the class is not hidden.
defining_class_evicts_same_named_binding(#{tmp := Tmp, unique := U}) ->
    ClassName = list_to_binary("WiBindLater" ++ U),
    Name = binary_to_atom(ClassName, utf8),
    ok = beamtalk_workspace_interface_primitives:create_bindings_table(),
    nil = bind_via_primitives(5, Name),
    Before = beamtalk_workspace_interface_primitives:get_user_bindings(),
    {_ClassObj, _Path} = define_project_class(Tmp, ClassName),
    After = beamtalk_workspace_interface_primitives:get_user_bindings(),
    Resolved = beamtalk_workspace_interface_primitives:resolve_name(#{}, Name),
    [
        ?_assertEqual(5, maps:get(Name, Before)),
        ?_assertNot(maps:is_key(Name, After)),
        ?_assertMatch({?BT_CLASS_OBJECT_TAG, _}, Resolved)
    ].

bind_via_primitives(Value, Name) ->
    beamtalk_workspace_interface_primitives:dispatch(
        'bind:as:', [Value, Name], beamtalk_test_repl:fake_self(workspace, self())
    ).

%%====================================================================
%% Helpers
%%====================================================================

%% Define a class backed by a real in-project `.bt` file (mirrors
%% `beamtalk_workspace_revert_tests:define_project_class/3`). Returns
%% `{ClassObj, Path}` where `ClassObj` is the `#beamtalk_object{}` class
%% object (element 4 = the class's own gen_server pid) `moveClass/2` and
%% `resolve_name/2`/`resolve_class_reference/2` expect.
define_project_class(Tmp, ClassNameBin) ->
    Path = filename:join(Tmp, binary_to_list(ClassNameBin) ++ ".bt"),
    Source = iolist_to_binary([<<"Object subclass: ">>, ClassNameBin, <<"\n  value => 1\n">>]),
    ok = file:write_file(Path, Source),
    {ok, _ClassNames} = beamtalk_repl_loader_reload:reload_class_file(Path),
    ok = beamtalk_workspace_meta:set_class_source(ClassNameBin, binary_to_list(Source)),
    ClassAtom = binary_to_atom(ClassNameBin, utf8),
    _ = wait_for_class(ClassAtom, 50),
    {beamtalk_class_object:new(ClassAtom), Path}.

%% Define a `Supervisor subclass:` with a real `Counter` child so
%% `startSupervisor:`/`stopSupervisor:` drive the real OTP supervisor
%% behaviour codegen generates. Returns `{ClassObj, ClassAtom}`.
define_supervisor_class(Tmp, Unique) ->
    CounterName = "WiSupCounter" ++ Unique,
    CounterPath = filename:join(Tmp, CounterName ++ ".bt"),
    ok = file:write_file(
        CounterPath,
        iolist_to_binary([
            <<"Actor subclass: ">>,
            CounterName,
            <<"\n  state: value = 0\n\n  getValue => self.value\n">>
        ])
    ),
    {ok, _} = beamtalk_repl_loader_reload:reload_class_file(CounterPath),
    _ = wait_for_class(list_to_atom(CounterName), 50),

    SupName = "WiSup" ++ Unique,
    SupPath = filename:join(Tmp, SupName ++ ".bt"),
    ok = file:write_file(
        SupPath,
        iolist_to_binary([
            <<"Supervisor subclass: ">>,
            SupName,
            <<"\n  childSpecs -> List => #(">>,
            CounterName,
            <<")\n">>
        ])
    ),
    {ok, _} = beamtalk_repl_loader_reload:reload_class_file(SupPath),
    SupAtom = list_to_atom(SupName),
    _ = wait_for_class(SupAtom, 50),
    {beamtalk_class_object:new(SupAtom), SupAtom}.

%% Run `Fun/0` with a bare, locally-registered `beamtalk_workspace_sup`
%% (mirrors `beamtalk_workspace_interface_primitives_tests:start_bare_workspace_sup/0`)
%% — skips starting one if a real workspace_sup is already up (suite-ordering
%% safe), matching that module's existing convention.
with_bare_workspace_sup(Fun) ->
    case whereis(beamtalk_workspace_sup) of
        undefined ->
            {ok, SupPid} = supervisor:start_link(
                {local, beamtalk_workspace_sup}, ?MODULE, bare_sup
            ),
            try
                Fun()
            after
                beamtalk_test_proc:shutdown(SupPid)
            end;
        _ ->
            Fun()
    end.

%% supervisor init/1 callback used only by with_bare_workspace_sup/1.
init(bare_sup) ->
    {ok, {#{strategy => one_for_one, intensity => 1, period => 5}, []}}.

wait_for_class(ClassAtom, N) ->
    try
        ok = beamtalk_test_wait:class(ClassAtom, N * 20)
    catch
        error:{class_not_registered, _} -> error(class_not_registered)
    end,
    beamtalk_runtime_api:whereis_class(ClassAtom).

stop_existing(Name) ->
    case whereis(Name) of
        undefined -> ok;
        Pid -> beamtalk_test_proc:shutdown(Pid)
    end.
