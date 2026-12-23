%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_protocol_object).

%%% **DDD Context:** Object System Context

-moduledoc """
Shared dispatch module for protocol class objects (ADR 0068).

When a protocol is registered via `beamtalk_protocol_registry:register_protocol/1`,
a class process is created (sealed abstract subclass of Protocol) using this module
for method dispatch. All protocol class objects share this single module.

Protocol class objects respond to class-side messages:
- `requiredMethods` — returns the required method selectors for this protocol
- `conformingClasses` — returns the classes conforming to this protocol

The protocol name is extracted from the ClassSelf tuple's class tag
(e.g., `'Printable class'` → `'Printable'`).
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([
    class_requiredMethods/1,
    class_conformingClasses/1
]).

%%% ============================================================================
%%% Class Method Dispatch
%%% ============================================================================

-doc """
Return the required method selectors for this protocol.

Called when a protocol class object receives `requiredMethods` as a class
method. Extracts the protocol name from ClassSelf and queries the registry.
""".
-spec class_requiredMethods(beamtalk_class_object:class_object()) -> [atom()].
class_requiredMethods(ClassSelf) ->
    ProtocolName = protocol_name_from_class_self(ClassSelf),
    beamtalk_protocol_registry:required_methods(ProtocolName).

-doc """
Return the classes conforming to this protocol.

Called when a protocol class object receives `conformingClasses` as a class
method. Extracts the protocol name from ClassSelf and queries the registry.
Returns `Behaviour` class objects (not raw name atoms).
""".
-spec class_conformingClasses(beamtalk_class_object:class_object()) ->
    [beamtalk_class_object:class_object()].
class_conformingClasses(ClassSelf) ->
    beamtalk_protocol_registry:conforming_class_objects(
        protocol_name_from_class_self(ClassSelf)
    ).

%%% ============================================================================
%%% Internal Helpers
%%% ============================================================================

-doc """
Extract the protocol name from a class self object.

A class self object is `{'$beamtalk_class', ProtocolName}`
(`beamtalk_class_object`), so the protocol name is its name slot.
""".
-spec protocol_name_from_class_self(term()) -> atom().
protocol_name_from_class_self(ClassSelf) when ?IS_CLASS_OBJECT(ClassSelf) ->
    beamtalk_class_object:name(ClassSelf);
protocol_name_from_class_self(Other) ->
    erlang:error({invalid_protocol_class_self, Other}).
