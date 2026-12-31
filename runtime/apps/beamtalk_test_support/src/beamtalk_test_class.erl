%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_class).

%%% **DDD Context:** Runtime Context (test support)

-moduledoc """
Shared EUnit class fixtures (BT-4677): define and remove a class through
`beamtalk_object_class`, and load a fixture module on demand. A class is held by
its name, never by a process (ADR 0167). Replaces the per-file `start_class/N`, `stop_class/1`,
`ensure_fixture_loaded/1` copies.
""".

-export([
    start/2, start/3,
    start_or_get/2,
    stop/1,
    forget_moves/1,
    with_class/2,
    start_known/2,
    stop_known/1,
    with_known/3,
    ensure_fixture_loaded/2,
    fixture/1,
    forget_secrets/0,
    ensure_counter_loaded/0,
    snapshot_instances/1,
    stop_instances_since/1,
    live_names/0,
    classless_modules/0,
    remove_since/1,
    unload_unused/0
]).

-doc "`start/3` with the default `ClassInfo` overrides (none).".
-spec start(atom(), map()) -> atom().
start(Name, ClassInfo) -> start(Name, ClassInfo, #{}).

-doc "Define class `Name` with `ClassInfo` merged over `Overrides` (overrides win); answers its name.".
-spec start(atom(), map(), map()) -> atom().
start(Name, ClassInfo, Overrides) ->
    {ok, Name} = beamtalk_object_class:start(Name, maps:merge(ClassInfo, Overrides)),
    Name.

-doc "Like `start/2`, but tolerates a class that exists already under `Name`, and keeps that one.".
-spec start_or_get(atom(), map()) -> atom().
start_or_get(Name, ClassInfo) ->
    case beamtalk_object_class:start(Name, ClassInfo) of
        {ok, Name} -> Name;
        {error, {already_started, Name}} -> Name
    end.

-doc "Remove the class `Name`: its row and what hangs off it. Nothing when there is none.".
-spec stop(atom()) -> ok.
stop(Name) ->
    case beamtalk_class_registrar:remove(Name) of
        ok -> ok;
        gone -> ok
    end.

-doc """
Forget that the classes `Names` were removed, renamed or moved to another module. The runtime
keeps that in `persistent_term`, where no table restore reaches it, and
`beamtalk_module_activation:activate_modules/2` passes over the module of such a class. So a test
that activates a class by its module calls this first, or it depends on the tests before it.
""".
-spec forget_moves([atom()]) -> ok.
forget_moves(Names) ->
    lists:foreach(
        fun(Name) -> persistent_term:erase(beamtalk_superclass_module:key(Name)) end, Names
    ).

-doc """
Run `Fun()` and always stop the class or classes afterwards (`stop/1`,
which tolerates a class that is gone). `Names` is one name or a list, stopped in
list order (children before parents). Returns `Fun()`'s value; an exception from `Fun` propagates after the
stops.
""".
-spec with_class(atom() | [atom()], fun(() -> Result)) -> Result.
with_class(Name, Fun) when is_atom(Name) ->
    with_class([Name], Fun);
with_class(Names, Fun) when is_list(Names) ->
    try
        Fun()
    after
        lists:foreach(fun stop/1, Names)
    end.

-doc """
Register each of `Names` as a class without fields or methods of its own, backed
by the loaded `Module` (the test module), and return `Names` for `stop_known/1`.
A hand-built tagged map then shows its fields when printed or inspected: those of
a class that is not registered, or whose code is not loaded, are all hidden
(`beamtalk_value_redaction`, BT-6812).
""".
-spec start_known([atom()], module()) -> [atom()].
start_known(Names, Module) ->
    _ = beamtalk_test_boot:registry(),
    [
        begin
            _ = start(Name, #{
                name => Name,
                module => Module,
                superclass => none,
                instance_methods => #{},
                class_methods => #{}
            }),
            Name
        end
     || Name <- Names
    ].

-doc """
Remove the classes of `start_known/2`, so
that a later test does not find an everyday name like `Point` there.
""".
-spec stop_known([atom()]) -> ok.
stop_known(Names) ->
    lists:foreach(fun stop/1, Names).

-doc "Run `Fun` with `start_known/2` classes, and stop them after it.".
-spec with_known([atom()], module(), fun(() -> Result)) -> Result.
with_known(Names, Module, Fun) ->
    Known = start_known(Names, Module),
    try
        Fun()
    after
        stop_known(Known)
    end.

-doc """
Ensure fixture `Module` (a compiled class module, e.g. `'bt@counter'`) is
loaded and `ClassName` is registered: loads it (from the code path, or from a
`.beam` path when `Module` is a string), calls its `register_class/0` when the
class is not yet registered, then waits for the registration. Idempotent;
crashes the test (never skips) if the class does not register.

Starts the runtime first: without it the class table belongs to the process that made it. A test's
table is gone with the test, while the flag that `class_exists/1` reads stays (BT-7091).
""".
-spec ensure_fixture_loaded(atom(), atom() | file:filename()) -> ok.
ensure_fixture_loaded(ClassName, Module) when is_atom(Module) ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    {module, Module} = code:ensure_loaded(Module),
    ok = beamtalk_test_wait:caching(),
    register_if_needed(ClassName, Module);
ensure_fixture_loaded(ClassName, BeamPath) ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    {module, Module} = code:load_abs(BeamPath),
    ok = beamtalk_test_wait:caching(),
    register_if_needed(ClassName, Module).

-doc """
The compiled fixture class `Module`, loaded and registered as by
`ensure_fixture_loaded/2`, for a test that calls the module itself:
`(beamtalk_test_class:fixture('bt@counter')):spawn()`. An actor of a class that has no
row does not start.
""".
-spec fixture(module()) -> module().
fixture(Module) ->
    %% First: the call below loads the module, which registers its class.
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = ensure_fixture_loaded(Module:class_name(), Module),
    Module.

-doc """
Remove every class outside the standard library that declares something secret, or whose
declaration can't be read, and unload its module. While one is there, no crash shows the text of its error
(`beamtalk_actor_redaction:may_name_secrets/2`), so a test of such a text calls this first. A
test that needs one of them again loads it with `fixture/1` or `ensure_fixture_loaded/2`.

The Erlang module behind a `native:` class says what that class declares only once it is loaded.
So each is loaded first, or the class counts from the moment that a test loads it (BT-7468).
""".
-spec forget_secrets() -> ok.
forget_secrets() ->
    lists:foreach(
        fun code:ensure_loaded/1,
        [
            Native
         || Module <- erlang:loaded(),
            beamtalk_module_name:is_user_class_module(Module),
            {ok, Meta} <- [beamtalk_class_metadata:read_meta_detailed(Module)],
            Native <- [beamtalk_class_registry:meta_backing_module(Meta)],
            Native =/= none
        ]
    ),
    Classes = beamtalk_class_metadata:foldl_modules(
        fun({Class, Module}, Found) ->
            case beamtalk_module_name:is_stdlib_module(Module) of
                true -> Found;
                false -> [Class || beamtalk_actor_redaction:class_has_secrets(Class)] ++ Found
            end
        end,
        []
    ),
    lists:foreach(fun stop/1, Classes),
    lists:foreach(
        fun(Module) ->
            _ = code:purge(Module),
            true = code:delete(Module)
        end,
        [
            Module
         || {Module, _File} <- code:all_loaded(),
            beamtalk_module_name:is_class_module(Module),
            not beamtalk_module_name:is_stdlib_module(Module),
            beamtalk_actor_redaction:module_has_secrets(Module)
        ]
    ).

register_if_needed(ClassName, Module) ->
    case beamtalk_class_registry:class_exists(ClassName) of
        false ->
            register_fixture(ClassName, Module);
        true ->
            %% A class of this name is registered. It is only the fixture if the
            %% fixture module backs it; an earlier test may have left a
            %% different definition under the same name (BT-4934), which would
            %% make this a silent no-op and the caller's asserts fail on the
            %% wrong class. Replace such a stray with the fixture.
            case beamtalk_object_class:module_name_safe(ClassName) of
                Module ->
                    ok;
                _Other ->
                    ok = stop(ClassName),
                    register_fixture(ClassName, Module)
            end
    end.

register_fixture(ClassName, Module) ->
    case erlang:function_exported(Module, register_class, 0) of
        true ->
            Module:register_class(),
            beamtalk_test_wait:class(ClassName);
        false ->
            %% Registered by the module's own on_load, if at all.
            beamtalk_test_wait:class(ClassName)
    end.

-doc "Ensure the compiled `Counter` fixture (`bt@counter`) is loaded and registered.".
-spec ensure_counter_loaded() -> ok.
ensure_counter_loaded() ->
    ensure_fixture_loaded('Counter', 'bt@counter').

-doc """
Remember which actor instances are alive now, under `Key`. Pair with
`stop_instances_since/1` in a suite whose tests spawn actors through the REPL
evaluator or a compiled class and cannot stop each one: an actor left running
shows up in every later module's `bottlenecks`/`actor_health` scans (BT-4934).
Instances are found by the process scan (ADR 0150), so supervised, named and
`native:` actors are covered as well.
""".
-spec snapshot_instances(term()) -> ok.
snapshot_instances(Key) ->
    persistent_term:put({?MODULE, instances, Key}, live_instances()).

-doc """
Stop every actor instance that was not alive when `snapshot_instances(Key)`
ran, and forget the snapshot. A no-op when no snapshot exists.
""".
-spec stop_instances_since(term()) -> ok.
stop_instances_since(Key) ->
    case persistent_term:get({?MODULE, instances, Key}, undefined) of
        undefined ->
            ok;
        Before ->
            _ = persistent_term:erase({?MODULE, instances, Key}),
            lists:foreach(fun beamtalk_test_proc:stop/1, live_instances() -- Before)
    end.

-doc "The names of the classes that are live now, for `remove_since/1`.".
-spec live_names() -> [atom()].
live_names() ->
    [Name || {Name, _Module} <- beamtalk_class_registry:live_class_entries()].

-doc """
Remove every class that is live now and is not in `Before` (`live_names/0`), subclasses
first. The removal is the one of `removeFromSystem`, so the class's row, the module, the
stored source and the compiler server's copy all go; no ChangeLog entry is written. Pair
the two in the setup and teardown of a suite that loads a class per test: each class left
behind is part of every later compile request, in that suite and in all after it
(BT-6158).

Then `unload_unused/0`, so a suite stops its actors and drops its blocks first.
""".
-spec remove_since([atom()]) -> ok.
remove_since(Before) ->
    lists:foreach(fun remove_with_subclasses/1, live_names() -- Before),
    unload_unused().

-doc """
Unload the modules that no class has any more, for a teardown that removes its classes itself.

One is left when a class moved out of it, as by a rename, or was removed with `stop/1`. The runtime
keeps the first for the actors that still run it, so a node that ran the flush suites had about a
thousand, each of which a sync asks every process about (BT-7498). The module of each evaluation
goes too, if the server that uses their names again isn't there (`beamtalk_eval_module_pool`).

The VM keeps a module only for a process that is inside its code. An idle actor of the module, or a
block of it that something stores, doesn't count, and its next call fails with `undef`.
""".
-spec unload_unused() -> ok.
unload_unused() ->
    lists:foreach(fun unload_unused/1, classless_modules() ++ evaluated_modules()).

-doc """
The class modules outside the standard library that no class runs in. Not one that is in a
directory of the code path, as a fixture's: a test that wants it finds it there again.
""".
-spec classless_modules() -> [module()].
classless_modules() ->
    Used = beamtalk_class_registry:module_to_class_map(),
    [
        Module
     || Module <- erlang:loaded(),
        beamtalk_module_name:is_user_class_module(Module),
        not is_map_key(Module, Used),
        code:where_is_file(atom_to_list(Module) ++ ".beam") =:= non_existing
    ].

-spec evaluated_modules() -> [module()].
evaluated_modules() ->
    case whereis(beamtalk_eval_module_pool) of
        undefined ->
            [M || M <- erlang:loaded(), beamtalk_module_name:repl_eval_index(M) =/= error];
        _Pool ->
            []
    end.

%% One that a process still runs stays.
-spec unload_unused(module()) -> ok.
unload_unused(Module) ->
    _ = code:soft_purge(Module) andalso code:delete(Module) andalso code:soft_purge(Module),
    ok.

remove_with_subclasses(Name) ->
    lists:foreach(
        fun remove_with_subclasses/1, beamtalk_class_registry:direct_subclasses(Name)
    ),
    %% It may be removed already, as a subclass of one before it.
    case beamtalk_class_registry:class_exists(Name) of
        false ->
            ok;
        true ->
            nil = beamtalk_behaviour_intrinsics:remove_class_unrecorded(Name),
            ok
    end.

%% The runtime's own actors (`TranscriptStream`, ...) are not instances a test
%% started: stopping one would only make its supervisor restart it. Same rule
%% as the workspace `actors` op (`system`), when the workspace app is loaded.
live_instances() ->
    [
        Pid
     || {Pid, _Class, _StartedAt} <- beamtalk_actor_scan:scan_actors_by_pid(),
        not is_system_actor(Pid)
    ].

is_system_actor(Pid) ->
    case code:ensure_loaded(beamtalk_workspace_actors) of
        {module, Mod} -> Mod:is_system(Pid);
        _ -> false
    end.
