%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_runtime_api).

%%% **DDD Context:** Object System Context / Workspace Context boundary

-moduledoc """
Sole cross-context API boundary between Workspace and Runtime.

This module is the **single approved entry point** for workspace code
(`beamtalk_workspace/src/*.erl`) to call into the runtime. All direct
calls to internal runtime modules from workspace source files must be
routed through this facade.

Adding a function here constitutes explicit approval of the cross-context
call. Any call to a runtime module not delegated from here requires team
review and a corresponding update to `docs/development/erlang-guidelines.md`.

Package native Erlang code (`native/`, ADR 0072) does not use this module:
its supported entry point is `beamtalk_native_api` (BT-4556).

See `docs/development/erlang-guidelines.md` § Approved Cross-Context API.
""".

-include("beamtalk.hrl").

%%% ===================================================================
%%% Class Registry
%%% ===================================================================
-export([
    all_class_names/0,
    class_exists/1,
    find_class/1,
    user_classes/0,
    inherits_from/2,
    class_object_tag/1,
    drain_class_warnings_by_names/1,
    drain_pending_load_errors_by_names/1,
    clear_pending_load_errors_by_names/1,
    get_method_return_type/2,
    get_class_method_return_type/2
]).

%%% ===================================================================
%%% Class Objects
%%% ===================================================================
-export([
    module_name/1,
    class_methods/1,
    local_class_methods/1,
    local_instance_methods/1,
    instance_variables/1,
    superclass/1
]).

%%% ===================================================================
%%% Class Removal
%%% ===================================================================
-export([
    remove_class_from_system/1,
    remove_class_unrecorded/1
]).

%%% ===================================================================
%%% Class Introspection (docs, sealing, abstractness, visibility)
%%% ===================================================================
-export([
    is_sealed/1,
    is_typed/1,
    is_abstract/1,
    is_internal/1,
    class_doc/1,
    field_defaults/1,
    compiled_method/3,
    is_protocol/1,
    protocols_for_class/1,
    used_protocols/1,
    protocol_info/1
]).

%%% ===================================================================
%%% Object Instances
%%% ===================================================================
-export([
    all_instances/1,
    marked_instances/1
]).

%%% ===================================================================
%%% Message Dispatch
%%% ===================================================================
-export([
    dispatch_lookup/5,
    message_send/3,
    message_send/4
]).

%%% ===================================================================
%%% Reflection
%%% ===================================================================
-export([
    field_names/1,
    redact_process_state/2,
    actor_crashed/1,
    describe_actor_crash/2,
    hide_declared_in_crashes/1,
    method_in_stack/1,
    actor_activity/1
]).

%%% ===================================================================
%%% Tagged Maps
%%% ===================================================================
-export([
    tagged_map_class_of/1,
    is_tagged/1
]).

%%% ===================================================================
%%% Primitives
%%% ===================================================================
-export([
    print_string/1,
    process_label/1,
    primitive_class_of/1,
    pid_label/1,
    block_label/1,
    character_print_string/1
]).

%%% ===================================================================
%%% Hot Reload
%%% ===================================================================
-export([
    trigger_code_changes/1,
    failures_left_suspended/1,
    is_not_an_actor/1,
    failures_still_busy/1,
    failures_not_upgraded/1,
    waiting_without_method/2,
    migration_failure_text/1
]).

%%% ===================================================================
%%% Class Hierarchy Table
%%% ===================================================================
-export([
    hierarchy_foldl/2,
    renamed_class_names/0,
    restore_class_rename/2
]).

%%% ===================================================================
%%% Selector Shape
%%% ===================================================================
-export([
    is_keyword_selector/1,
    is_binary_selector_char/1
]).

%% Exported for tests only (BT-4903): no production caller.
-ifdef(TEST).
-export([
    all_field_names/1
]).
-endif.

%%% ====================================================================
%%% Class Registry Delegators
%%% ====================================================================

-spec all_class_names() -> [atom()].
all_class_names() ->
    beamtalk_class_registry:all_class_names().

-spec class_exists(atom()) -> boolean().
class_exists(ClassName) ->
    beamtalk_class_registry:class_exists(ClassName).

-doc "The loaded class a text names: `Parser`, or `json@Parser` if it is package `json`'s.".
-spec find_class(binary() | atom()) -> beamtalk_class_lookup:found().
find_class(Text) ->
    beamtalk_class_lookup:find(Text).

-spec user_classes() -> [beamtalk_class_registry:user_class_entry()].
user_classes() ->
    beamtalk_class_registry:user_classes().

-spec inherits_from(atom() | none, atom()) -> boolean().
inherits_from(ClassName, SuperName) ->
    beamtalk_class_registry:inherits_from(ClassName, SuperName).

-spec class_object_tag(atom()) -> atom().
class_object_tag(ClassName) ->
    beamtalk_class_registry:class_object_tag(ClassName).

-spec drain_class_warnings_by_names([atom()]) -> [{atom(), atom(), atom()}].
drain_class_warnings_by_names(Names) ->
    beamtalk_class_registry:drain_class_warnings_by_names(Names).

-spec drain_pending_load_errors_by_names([atom()]) -> [{atom(), #beamtalk_error{}}].
drain_pending_load_errors_by_names(Names) ->
    beamtalk_class_registry:drain_pending_load_errors_by_names(Names).

-spec clear_pending_load_errors_by_names([atom()]) -> ok.
clear_pending_load_errors_by_names(Names) ->
    beamtalk_class_registry:clear_pending_load_errors_by_names(Names).

-spec get_method_return_type(atom(), atom()) -> {ok, atom() | tuple()} | {error, not_found}.
get_method_return_type(ClassName, Selector) ->
    beamtalk_class_registry:get_method_return_type(ClassName, Selector).

-spec get_class_method_return_type(atom(), atom()) -> {ok, atom() | tuple()} | {error, not_found}.
get_class_method_return_type(ClassName, Selector) ->
    beamtalk_class_registry:get_class_method_return_type(ClassName, Selector).

%%% ====================================================================
%%% Class Removal
%%% ====================================================================

-doc """
Remove a class from the system by name, with full cleanup.

Returns the BEAM module atom of the removed class on success (so the caller
can update its own tracking state), or {error, Reason} if the removal fails
(class not found, stdlib class, has subclasses, etc.).
""".
-spec remove_class_from_system(atom()) -> {ok, module()} | {error, #beamtalk_error{}}.
remove_class_from_system(ClassName) ->
    remove_class(ClassName, fun beamtalk_behaviour_intrinsics:classRemoveFromSystemByName/1).

-doc """
`remove_class_from_system/1` without a ChangeLog entry, for a class whose source a sync
found gone (`beamtalk_behaviour_intrinsics:remove_class_unrecorded/1`).
""".
-spec remove_class_unrecorded(atom()) -> {ok, module()} | {error, #beamtalk_error{}}.
remove_class_unrecorded(ClassName) ->
    remove_class(ClassName, fun beamtalk_behaviour_intrinsics:remove_class_unrecorded/1).

-spec remove_class(atom(), fun((atom()) -> nil)) -> {ok, module()} | {error, #beamtalk_error{}}.
remove_class(ClassName, Remove) ->
    try
        %% In the protected block: the class can be removed between the two reads.
        ModuleName =
            case beamtalk_class_registry:class_exists(ClassName) of
                false -> undefined;
                true -> beamtalk_object_class_read:named_module(ClassName)
            end,
        nil = Remove(ClassName),
        {ok, ModuleName}
    catch
        error:#{error := #beamtalk_error{} = Error} -> {error, Error}
    end.

%%% ====================================================================
%%% Class Object Delegators
%%% ====================================================================

%% These take a class name. A name with no class raises `class_not_found`.
-doc "The BEAM module of a class (`beamtalk_object_class:module_name_safe/1`).".
-spec module_name(atom()) -> module().
module_name(Class) ->
    beamtalk_object_class:module_name_safe(Class).

-spec class_methods(atom()) -> [atom()].
class_methods(Class) ->
    beamtalk_object_class_read:instance_methods_safe(Class).

-spec local_class_methods(atom()) -> [atom()].
local_class_methods(Class) ->
    beamtalk_object_class_read:local_class_method_selectors_safe(Class).

-spec local_instance_methods(atom()) -> [atom()].
local_instance_methods(Class) ->
    beamtalk_object_class_read:instance_methods_safe(Class).

-spec instance_variables(atom()) -> [atom()].
instance_variables(Class) ->
    beamtalk_object_class_read:instance_variables_safe(Class).

-ifdef(TEST).
-doc """
Return all field names for a class, including inherited ones, by class
name — no live instance required. Delegates to
`beamtalk_behaviour_intrinsics:classAllFieldNamesByName/1`.

Test-only (BT-4903): no production caller. (BT-3531 added it as a reconcile
source for hot-reload field migration.)
""".
-spec all_field_names(atom()) -> [atom()].
all_field_names(ClassName) ->
    beamtalk_behaviour_intrinsics:classAllFieldNamesByName(ClassName).
-endif.

-spec superclass(atom()) -> atom() | none.
superclass(Class) ->
    beamtalk_object_class_read:superclass_safe(Class).

%%% ====================================================================
%%% Class Introspection Delegators
%%% ====================================================================

-spec is_sealed(atom()) -> boolean().
is_sealed(Class) ->
    beamtalk_object_class:is_sealed(Class).

-spec is_typed(atom()) -> boolean().
is_typed(Class) ->
    beamtalk_object_class:is_typed(Class).

-spec is_abstract(atom()) -> boolean().
is_abstract(Class) ->
    beamtalk_object_class:is_abstract(Class).

-doc "ADR 0071 Phase 5: Check if a class has internal visibility.".
-spec is_internal(atom()) -> boolean().
is_internal(Class) ->
    beamtalk_object_class:is_internal(Class).

-doc """
The class's doc, read from its published class row (ADR 0158). `none`/`nil` when unset.
""".
-spec class_doc(atom()) -> term().
class_doc(Class) ->
    beamtalk_object_class_read:class_doc_safe(Class).

-doc "The class's own field defaults (`field => default expression`), read from its published row.".
-spec field_defaults(atom()) -> map().
field_defaults(Class) ->
    beamtalk_object_class_read:field_defaults_safe(Class).

-doc """
The `CompiledMethod` map for `Selector` on the instance side (`instance`) or the
class side with its superclass walk (`class`), read from the published per-method
records; `nil` when there is none.
""".
-spec compiled_method(atom(), instance | class, atom()) -> map() | 'nil'.
compiled_method(Class, Side, Selector) ->
    beamtalk_object_class_read:compiled_method_safe(Class, Side, Selector).

-doc "Check if a class name is a registered protocol (ADR 0068).".
-spec is_protocol(atom()) -> boolean().
is_protocol(ClassName) ->
    beamtalk_protocol_registry:is_protocol(ClassName).

-doc "The protocols that a class conforms to, by name.".
-spec protocols_for_class(atom()) -> [atom()].
protocols_for_class(ClassName) ->
    beamtalk_protocol_registry:protocols_for_class(ClassName).

-doc "The protocols that a class's own `uses:` names.".
-spec used_protocols(atom()) -> [atom()].
used_protocols(ClassName) ->
    beamtalk_protocol_registry:used_protocols(ClassName).

-doc """
Full protocol metadata for a registered protocol, or `undefined` (ADR 0068).

The map carries `required_methods` / `required_class_methods` (each a list of
`#{selector, arity}`), `type_params`, and `doc` — pure registry
reflection, no user code. Used by the System Browser to surface a protocol's
required members.
""".
-spec protocol_info(atom()) -> map() | undefined.
protocol_info(ProtocolName) ->
    beamtalk_protocol_registry:protocol_info(ProtocolName).

%%% ====================================================================
%%% Object Instances Delegators
%%% ====================================================================

-doc """
The live instances of exactly `ClassName` (no descendants), supervised and
named ones included. Reads `beamtalk_actor_scan` (ADR 0150): O(processes in the
node) per call, so use it for human-driven work (`allInstances`, hot reload),
never on a hot path. Not a snapshot, and local node only.
""".
-spec all_instances(atom()) -> [pid()].
all_instances(ClassName) ->
    [Pid || {Pid, _StartedAt} <- beamtalk_actor_scan:scan_class(ClassName)].

-doc """
Like `all_instances/1`, but only processes carrying the actor marker (no
`native:` backing-module fallback). For readers that kill or migrate what they
find: the fallback also matches other classes' processes and processes Beamtalk
never started.
""".
-spec marked_instances(atom()) -> [pid()].
marked_instances(ClassName) ->
    #{ClassName := Instances} = beamtalk_actor_scan:scan_marked_classes([ClassName]),
    [Pid || {Pid, _StartedAt} <- Instances].

%%% ====================================================================
%%% Message Dispatch Delegators
%%% ====================================================================

-spec dispatch_lookup(atom(), list(), term(), term(), atom()) ->
    {reply, term(), term()} | {error, #beamtalk_error{}}.
dispatch_lookup(Selector, Args, Self, State, ClassName) ->
    beamtalk_dispatch:lookup(Selector, Args, Self, State, ClassName).

-spec message_send(term(), atom(), list()) -> term().
message_send(Receiver, Selector, Args) ->
    beamtalk_message_dispatch:send(Receiver, Selector, Args).

-spec message_send(term(), atom(), list(), timeout()) -> term().
message_send(Receiver, Selector, Args, Timeout) ->
    beamtalk_message_dispatch:send(Receiver, Selector, Args, Timeout).

%%% ====================================================================
%%% Reflection Delegators
%%% ====================================================================

-spec field_names(map()) -> [atom()].
field_names(Tagged) ->
    beamtalk_reflection:field_names(Tagged).

-doc "A process's state with its declared secret slots redacted, for a view (BT-6762, BT-6798).".
-spec redact_process_state(pid(), term()) -> term().
redact_process_state(Pid, State) ->
    beamtalk_actor_redaction:redact_process_state(Pid, State).

-doc "The class of the calling actor if `Event` reports its crash (BT-7386).".
-spec actor_crashed(logger:log_event()) -> {ok, atom()} | ignore.
actor_crashed(Event) ->
    beamtalk_actor_crash:crashed(Event).

-doc "The crash that `Event` reports, as texts to show, without secrets (BT-7386).".
-spec describe_actor_crash(logger:log_event(), atom()) -> beamtalk_actor_crash:crash().
describe_actor_crash(Event, Class) ->
    beamtalk_actor_crash:describe(Event, Class).

-doc "Such crashes, without what is declared secret by now (BT-7386).".
-spec hide_declared_in_crashes([Crash]) -> [Crash] when Crash :: map().
hide_declared_in_crashes(Crashes) ->
    beamtalk_actor_crash:hide_declared(Crashes).

-doc "The innermost method of the project in a raw stack, or else of Beamtalk (BT-7572).".
-spec method_in_stack(list()) -> beamtalk_actor_crash:place() | nil.
method_in_stack(Stack) ->
    beamtalk_actor_crash:place(Stack).

-doc "What an actor has used so far and which call it answers: `beamtalk_actor:activity/1` (BT-7572).".
-spec actor_activity(pid()) ->
    #{memory := non_neg_integer(), reductions := non_neg_integer(), call := integer() | none}
    | gone.
actor_activity(Pid) ->
    beamtalk_actor:activity(Pid).

%%% ====================================================================
%%% Tagged Map Delegators
%%% ====================================================================

-spec tagged_map_class_of(term()) -> atom() | undefined.
tagged_map_class_of(Value) ->
    beamtalk_tagged_map:class_of(Value).

-spec is_tagged(term()) -> boolean().
is_tagged(Value) ->
    beamtalk_tagged_map:is_tagged(Value).

%%% ====================================================================
%%% Primitive Delegators
%%% ====================================================================

-spec print_string(term()) -> binary().
print_string(Value) ->
    beamtalk_primitive:print_string(Value).

-doc "ADR 0094: tuple-derived kind-headed label for a live process (no message send).".
-spec process_label(term()) -> binary().
process_label(Value) ->
    beamtalk_primitive:process_label(Value).

-spec primitive_class_of(term()) -> atom().
primitive_class_of(Value) ->
    beamtalk_primitive:class_of(Value).

-doc "Canonical liveness-probed pid label (#Actor<>/#Dead<>).".
-spec pid_label(pid()) -> binary().
pid_label(Pid) ->
    beamtalk_primitive:pid_label(Pid).

-doc "Canonical `Block/N` label for a bare fun.".
-spec block_label(function()) -> binary().
block_label(Fun) ->
    beamtalk_primitive:block_label(Fun).

-doc "Canonical `$X` display for a Character codepoint (BT-4167).".
-spec character_print_string(integer()) -> binary().
character_print_string(Codepoint) ->
    beamtalk_character:print_string(Codepoint).

%%% ====================================================================
%%% Hot Reload Delegators
%%% ====================================================================

-spec trigger_code_changes([beamtalk_hot_reload:change()]) ->
    [beamtalk_hot_reload:change_result()].
trigger_code_changes(Changes) ->
    beamtalk_hot_reload:trigger_code_changes(Changes).

-spec is_not_an_actor(term()) -> boolean().
is_not_an_actor(Reason) ->
    beamtalk_migration_status:is_not_an_actor(Reason).

-spec failures_left_suspended([{pid(), term()}]) -> [{pid(), term()}].
failures_left_suspended(Failures) ->
    beamtalk_hot_reload:failures_left_suspended(Failures).

-spec failures_still_busy([{pid(), term()}]) -> [{pid(), term()}].
failures_still_busy(Failures) ->
    beamtalk_hot_reload:failures_still_busy(Failures).

-spec failures_not_upgraded([{pid(), term()}]) -> [{pid(), term()}].
failures_not_upgraded(Failures) ->
    beamtalk_hot_reload:failures_not_upgraded(Failures).

-spec waiting_without_method(beamtalk_object_class:class_name(), [pid()]) ->
    [{pid(), [atom(), ...]}].
waiting_without_method(ClassName, Pids) ->
    beamtalk_actor_waits:without_method(ClassName, Pids).

-spec migration_failure_text(term()) -> binary().
migration_failure_text(Reason) ->
    beamtalk_migration_status:failure_text(Reason).

%%% ====================================================================
%%% Class Hierarchy Table Delegators
%%% ====================================================================

-spec renamed_class_names() -> [{atom(), atom()}].
renamed_class_names() ->
    beamtalk_class_registry:renamed_names().

-spec restore_class_rename(atom(), atom()) -> ok | not_recorded | {error, term()}.
restore_class_rename(OldName, NewName) ->
    beamtalk_class_registrar:restore_rename(OldName, NewName).

-spec hierarchy_foldl(fun(), term()) -> term().
hierarchy_foldl(Fun, Acc) ->
    beamtalk_class_metadata:foldl(Fun, Acc).

%%% ====================================================================
%%% Selector Shape Delegators
%%% ====================================================================

-doc """
True when a selector is a keyword selector — non-empty and ending with `:`.
See `beamtalk_class_builder:is_keyword_selector/1` for the canonical
definition (correctly `false` for a malformed selector like `'at:put'`).
""".
-spec is_keyword_selector(atom() | binary() | string()) -> boolean().
is_keyword_selector(Selector) ->
    beamtalk_class_builder:is_keyword_selector(Selector).

-doc """
True when `C` is a binary-selector (operator) character. See
`beamtalk_class_builder:is_binary_selector_char/1`, pinned to the compiler's
`is_binary_selector_char` by `selector_shape_conformance.json`.
""".
-spec is_binary_selector_char(char()) -> boolean().
is_binary_selector_char(C) ->
    beamtalk_class_builder:is_binary_selector_char(C).
