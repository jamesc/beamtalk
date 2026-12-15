%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_bt).

%%% **DDD Context:** Object System Context

-moduledoc """
Minimal Class bootstrap stub for ADR 0032 (Early Class Protocol).

This module acts as the implementation module for the 'Class' class,
enabling ADR 0032 Phase 0 wire check: proving that class-side messages not
found in user-defined class methods can dispatch through the Class chain.

## Phase 0: Wire Check

Registered 'Class' during bootstrap to prove that class-side messages not
found in user-defined class methods can dispatch through the Class chain.
The testClassProtocol probe was used during the spike and removed once the
mechanism was verified.

## Future (ADR 0032 Phase 2)

This stub will be replaced by a compiled class.bt stdlib module once
the full Behaviour/Class/Metaclass protocol is implemented.

## Class Chain

Class objects (e.g., Counter as an object) dispatch through:
  Counter class methods → Class instance methods → Object instance methods

This module provides the 'Class' instance methods entry point.
""".

-include("beamtalk.hrl").

%% API
-export([dispatch/4, has_method/1, register_class/0, class_info/0]).

%%% ============================================================================
%%% Instance Method Dispatch (called by beamtalk_dispatch:lookup when Self is a class object)
%%% ============================================================================

-doc """
Dispatch instance messages on Class objects.

Class objects (e.g., Counter, Object, Actor as first-class objects)
respond to these messages via the Class chain.

ADR 0032 Phase 0 wire check confirmed: testClassProtocol was
used as a probe to verify the dispatch fallthrough mechanism works.
The probe method has been removed; the dispatch mechanism remains.

ADR 0038 Phase 1: Exposes `classBuilder` as an instance method so
that `Class respondsTo: #classBuilder` returns true (post-bootstrap assertion).
The full implementation (`ClassBuilder new superclass: self`) is in Phase 2
(class.bt stdlib source). This stub makes the method discoverable.

Future (ADR 0032 Phase 2): This stub will be replaced by a compiled
class.bt stdlib module with the real Class protocol methods.
""".
-spec dispatch(atom(), list(), term(), map()) ->
    {reply, term(), map()} | {error, #beamtalk_error{}, map()}.
dispatch('classBuilder', _Args, _Self, State) ->
    %% ADR 0038 Phase 1: classBuilder is wired via has_method/1 (see below), so that
    %% Class respondsTo: #classBuilder returns true after bootstrap. The dispatch here
    %% returns does_not_understand because Phase 1 only makes it discoverable; the full
    %% ClassBuilder protocol is implemented in Phase 2 (class_builder.bt stdlib module).
    Error = beamtalk_error:new(does_not_understand, 'Class', 'classBuilder'),
    {error, Error, State};
dispatch(Selector, _Args, _Self, State) ->
    beamtalk_bootstrap_stub:dnu('Class', Selector, State).

-doc """
Check if Class has an instance method.

Used by beamtalk_object_class:has_method/2 to detect methods before
looking up in the flattened table.

ADR 0038 Phase 1: Returns true for `classBuilder` so that
`Class respondsTo: #classBuilder` returns true post-bootstrap.

ADR 0032 Phase 2: Will be replaced by compiled class.bt exports.
""".
-spec has_method(atom()) -> boolean().
has_method('classBuilder') -> true;
has_method(_) -> false.

%%% ============================================================================
%%% Class Registration (called during bootstrap)
%%% ============================================================================

-doc "The `ClassInfo` the `Class` stub registers (exposed so tests can pin its baked `method_xref`).".
-spec class_info() -> map().
class_info() ->
    #{
        name => 'Class',
        superclass => 'Object',
        module => beamtalk_class_bt,
        fields => [],
        class_methods => #{
            'superclass' => #{arity => 0}
        },
        %% instance_methods is intentionally empty here. The compiled stdlib module
        %% (bt@stdlib@class) provides the real instance_methods (name, printString, etc.)
        %% via update_class on its first on_load. classBuilder is discoverable via
        %% has_method/1 below (ADR 0038 Phase 1), not via the instance_methods map.
        instance_methods => #{},
        %% ADR 0087: these hand-coded methods have no source; bake their
        %% `unindexed_runtime_fun` rows so the class is indexed at publish
        %% (BT-6292: no load-time `class_loaded_unindexed` warning at boot).
        method_xref => [
            beamtalk_xref:build_method_entry(
                false, 'classBuilder', <<>>, unindexed_runtime_fun, class_body
            ),
            beamtalk_xref:build_method_entry(
                true, 'superclass', <<>>, unindexed_runtime_fun, class_body
            )
        ]
    }.

-doc """
Register the 'Class' class in the class registry.

Called during bootstrap (beamtalk_bootstrap) to ensure 'Class' is
available before stdlib modules load. The 'Class' class:
  - superclass: 'Object' (inherits standard object protocol)
  - module: beamtalk_class_bt (this module)
  - No instance variables (Class state is managed by the class process)

ADR 0032 Phase 0: Wire check registration.
""".
-spec register_class() -> ok.
register_class() ->
    ClassInfo = class_info(),
    %% refresh_on_conflict is false: the compiled stdlib module manages
    %% instance_methods via its own update_class call. classBuilder remains
    %% discoverable via has_method/1 below regardless.
    beamtalk_bootstrap_stub:register('Class', ClassInfo, #{
        module => ?MODULE,
        registered_msg => "Registered Class (ADR 0032 Phase 0 stub)",
        refresh_on_conflict => false
    }).
