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
    with_class/2,
    start_known/2,
    stop_known/1,
    with_known/3,
    ensure_fixture_loaded/2,
    ensure_counter_loaded/0,
    stop_graceful/1,
    take_down/2,
    snapshot_instances/1,
    stop_instances_since/1,
    live_names/0,
    remove_since/1
]).

-doc """
Take the class `Name` down: spend its restart limit and kill its process `Pid`, so that nothing
starts it again. Its row stays (BT-6480).
""".
-spec take_down(atom(), pid()) -> ok.
take_down(Name, Pid) ->
    {Max, _Window} = beamtalk_class_restart_limit:limit(),
    lists:foreach(fun(_) -> ok = beamtalk_class_restart_limit:record(Name) end, lists:seq(1, Max)),
    ok = beamtalk_test_proc:kill_and_wait(Pid),
    {error, {restart_limit, _, _, _}} = beamtalk_class_restart_limit:check(Name),
    ok.

-doc "`start/3` with the default `ClassInfo` overrides (none).".
-spec start(atom(), map()) -> atom().
start(Name, ClassInfo) -> start(Name, ClassInfo, #{}).

-doc """
Start class `Name` with `ClassInfo` merged over `Overrides` (overrides win),
unlink it from the caller so a crash in the test body does not take the class
down mid-teardown, and return its name.
""".
-spec start(atom(), map(), map()) -> atom().
start(Name, ClassInfo, Overrides) ->
    {ok, Pid} = beamtalk_object_class:start_link(Name, maps:merge(ClassInfo, Overrides)),
    unlink(Pid),
    Name.

-doc """
Like `start/2`, but tolerates a class already registered under `Name` (returns
its name instead of crashing). Started with `beamtalk_object_class:start/2`,
so it is not linked to the caller.
""".
-spec start_or_get(atom(), map()) -> atom().
start_or_get(Name, ClassInfo) ->
    case beamtalk_object_class:start(Name, ClassInfo) of
        {ok, _Pid} -> Name;
        {error, {already_started, _Pid}} -> Name
    end.

-doc """
Stop a class started by `start/2,3`: unwatch from the class monitor, kill and
wait on the `'DOWN'` (see `beamtalk_test_class_teardown`). Accepts a pid or
class name; dead/unknown values are ignored.
""".
-spec stop(pid() | atom()) -> ok.
stop(Name) when is_atom(Name) ->
    case beamtalk_class_registry:whereis_class(Name) of
        undefined -> ok;
        Pid -> stop(Pid)
    end;
stop(Pid) ->
    beamtalk_test_class_teardown:stop_class_process(Pid).

-doc """
Run `Fun()` and always stop the class or classes afterwards (`stop_graceful/1`,
which tolerates a class that is gone). `Names` is one name or a list, stopped in
list order (children before parents). Returns `Fun()`'s value; an exception from `Fun` propagates after the
stops. Replaces the hand-written `try Body after stop(Pid) end` wrapper.
""".
-spec with_class(atom() | [atom()], fun(() -> Result)) -> Result.
with_class(Name, Fun) when is_atom(Name) ->
    with_class([Name], Fun);
with_class(Names, Fun) when is_list(Names) ->
    try
        Fun()
    after
        lists:foreach(fun stop_graceful/1, Names)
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
Stop the classes of `start_known/2` and drop their rows from the class table, so
that a later test does not find an everyday name like `Point` there.
""".
-spec stop_known([atom()]) -> ok.
stop_known(Names) ->
    lists:foreach(
        fun(Name) ->
            Pid = beamtalk_class_registry:whereis_class(Name),
            ok = stop(Pid),
            _ = beamtalk_class_metadata:delete_if_owner(Name, Pid)
        end,
        Names
    ).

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
""".
-spec ensure_fixture_loaded(atom(), atom() | file:filename()) -> ok.
ensure_fixture_loaded(ClassName, Module) when is_atom(Module) ->
    {module, Module} = code:ensure_loaded(Module),
    ok = beamtalk_test_wait:caching(),
    register_if_needed(ClassName, Module);
ensure_fixture_loaded(ClassName, BeamPath) ->
    {module, Module} = code:load_abs(BeamPath),
    ok = beamtalk_test_wait:caching(),
    register_if_needed(ClassName, Module).

register_if_needed(ClassName, Module) ->
    case beamtalk_class_registry:whereis_class(ClassName) of
        undefined ->
            register_fixture(ClassName, Module);
        Pid ->
            %% A class of this name is registered. It is only the fixture if the
            %% fixture module backs it; an earlier test may have left a
            %% different definition under the same name (BT-4934), which would
            %% make this a silent no-op and the caller's asserts fail on the
            %% wrong class. Replace such a stray with the fixture.
            case beamtalk_object_class:module_name_safe(Pid) of
                Module ->
                    ok;
                _Other ->
                    ok = stop_graceful(ClassName),
                    ok = beamtalk_test_wait:until(fun() ->
                        beamtalk_class_registry:whereis_class(ClassName) =:= undefined
                    end),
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
Deliberately stop the class registered as `Name` (a normal `gen_server:stop`),
if any. Unlike `stop/1` this runs the class's `terminate` path, which removes
its registration and metadata rows (BT-4622) instead of leaving them for crash
recovery.
""".
-spec stop_graceful(atom()) -> ok.
stop_graceful(Name) ->
    case beamtalk_class_registry:whereis_class(Name) of
        Pid when is_pid(Pid) ->
            unlink(Pid),
            beamtalk_test_proc:stop(Pid);
        _ ->
            ok
    end.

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
    [Name || {Name, _Module, _Pid} <- beamtalk_class_registry:live_class_entries()].

-doc """
Remove every class that is live now and is not in `Before` (`live_names/0`), subclasses
first. The removal is the one of `removeFromSystem`, so the class process, the module, the
stored source and the compiler server's copy all go; no ChangeLog entry is written. Pair
the two in the setup and teardown of a suite that loads a class per test: each class left
behind is part of every later compile request, in that suite and in all after it
(BT-6158).

Both see live classes only. A suite that kills a class process, and does not wait for the
class to come back, has to remove that class itself.
""".
-spec remove_since([atom()]) -> ok.
remove_since(Before) ->
    lists:foreach(fun remove_with_subclasses/1, live_names() -- Before).

remove_with_subclasses(Name) ->
    lists:foreach(
        fun remove_with_subclasses/1, beamtalk_class_registry:direct_subclasses(Name)
    ),
    %% `undefined`: removed already, as a subclass of one before it, or down.
    case beamtalk_class_registry:whereis_class(Name) of
        undefined ->
            ok;
        _Pid ->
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
