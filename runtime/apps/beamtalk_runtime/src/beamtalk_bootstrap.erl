%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_bootstrap).

%%% **DDD Context:** Object System Context

-moduledoc """
Bootstrap the runtime environment.

Bootstrap no longer creates class processes for ProtoObject,
Object, and Actor. Those are now registered by their compiled stdlib
modules' on_load via beamtalk_stdlib:load_compiled_stdlib_modules().

Bootstrap only ensures pg (process group) is started, which is needed
by the class registry (beamtalk_object_class) before any classes load.

ADR 0032 Phase 0: Bootstrap registers the 'Class' stub
(beamtalk_class_bt) immediately after pg starts, before stdlib loads.
This is safe because dispatch works via beamtalk_class_bt:has_method/1
and dispatch/4 even before the superclass (Object) is registered.
See beamtalk_class_bt for the stub details.

ADR 0036 Phase 1: Bootstrap also registers the 'Metaclass' stub
(beamtalk_metaclass_bt) immediately after 'Class', completing the bootstrap
order: ProtoObject → Object → Behaviour → Class → Metaclass → Actor → user modules.

ADR 0038 Phase 1: Bootstrap also registers the 'ClassBuilder' stub
(beamtalk_class_builder_bt) immediately after 'Metaclass', before Actor.
New sequence: ProtoObject → Object → Behaviour → Class → Metaclass → ClassBuilder → Actor.
""".

-export([start_link/0, init/1, stub_method_entry/2]).

-doc """
Start the bootstrap process.

This is typically called during application startup to ensure pg is
running before class modules load.
""".
-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    proc_lib:start_link(?MODULE, init, [self()]).

-doc """
Initialize the runtime environment.

Starts pg (process group) which is required by the class registry.
Class processes are created by compiled stdlib modules' on_load.

ADR 0032 Phase 0: Also registers the 'Class' stub so the
class chain dispatch fallthrough is available from startup.

ADR 0036 Phase 1: Also registers the 'Metaclass' stub so that
metaclass objects dispatch through the Metaclass → Class chain.

ADR 0038 Phase 1: Also registers the 'ClassBuilder' stub so that
compiled class on_load hooks can call ClassBuilder before user modules load.
Bootstrap order: ProtoObject → Object → Behaviour → Class → Metaclass → ClassBuilder → Actor.
""".
-spec init(pid()) -> no_return().
init(Parent) ->
    %% Ensure pg's default scope is started (the workspace's
    %% `beamtalk_repl_shells` group uses it).
    ok = beamtalk_local_pg:ensure_default_started(),
    %% The node-local scope (BT-5729) for the class and supervisor-instance
    %% groups, which no peer replicates.
    ok = beamtalk_local_pg:ensure_started(),

    %% ADR 0032 Phase 0: Register the 'Class' stub.
    %% This is safe to call before stdlib loads — the module is part of
    %% beamtalk_runtime, and dispatch works via beamtalk_class_bt:has_method/1
    %% and dispatch/4 even before the superclass (Object) is registered.
    beamtalk_class_bt:register_class(),

    %% ADR 0036 Phase 1: Register the 'Metaclass' stub after 'Class'.
    %% Metaclass has superclass 'Class', so Class must be registered first.
    beamtalk_metaclass_bt:register_class(),

    %% ADR 0038 Phase 1: Register the 'ClassBuilder' stub after 'Metaclass'.
    %% ClassBuilder has superclass 'Actor' (which may not yet be registered — safe
    %% because class references are resolved lazily). ClassBuilder must be wired
    %% before any user module loads so that on_load hooks can call ClassBuilder.
    beamtalk_class_builder_bt:register_class(),

    %% BT-5973: a future handle reports its class as `Future`; the runtime-only
    %% built-in has no `.bt` source, so register its class here.
    beamtalk_future_class_bt:register_class(),

    %% ADR 0087 Phase 2: the Erlang stub classes (`Class`, `Metaclass`) carry
    %% their sourceless `unindexed_runtime_fun` rows in their own ClassInfo
    %% (`method_xref`), so they are indexed by the same path as every other
    %% writer (BT-6292).
    proc_lib:init_ack(Parent, {ok, self()}),
    bootstrap_loop().

-doc """
Build a single `unindexed_runtime_fun` method_xref entry for a stub-class
method. The `line` is a placeholder (`1`): these methods have no source, but
`beamtalk_xref` requires a `pos_integer()`.
""".
-spec stub_method_entry(boolean(), atom()) -> map().
stub_method_entry(ClassSide, Selector) ->
    #{
        class_side => ClassSide,
        selector => Selector,
        line => 1,
        sends => [],
        references => [],
        source_status => unindexed_runtime_fun,
        provenance => class_body
    }.

-doc "Bootstrap process loop - stays alive as part of the supervision tree".
bootstrap_loop() ->
    receive
        _Any -> bootstrap_loop()
    end.
