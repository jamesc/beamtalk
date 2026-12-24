%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_reflection).

%%% **DDD Context:** Object System Context

-moduledoc """
Reflection services for instance variable access.

This domain service provides uniform access to instance variables
(fields) on Beamtalk objects. It extracts the reflection logic that
was previously inline in `beamtalk_object_ops:dispatch/4`, giving a
single source of truth for field read/write semantics.

Follows Smalltalk-80 conventions:
- `read_field/2` returns `nil` for non-existent fields
- `write_field/3` creates new fields if they don't exist
- `write_field/3` returns the value (not the object)

See also: beamtalk_object
See also: beamtalk_tagged_map
""".

-export([
    field_names/1,
    read_field/2,
    write_field/3,
    has_field/2,
    clear_field/2,
    inspect_string/1,
    source_file_from_module/1,
    source_file_bytes_from_module/1,
    source_file_bytes_from_beam/2,
    embedded_source_from_module/1,
    path_to_utf8/1,
    is_predefined_function/1
]).

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc """
Returns the list of user-visible instance variable names.

Filters out internal metadata fields (`$beamtalk_class`, `__methods__`, etc.)
leaving only the fields defined by the class or added at runtime.

A `Value` class whose instances are not maps — `Bitstring` is a raw
`bitstring()` (ADR 0141) — has no fields, so it answers `[]`, as the
primitive classes' `fieldNames` does.

A `Value` built before a hot reload changed its class's fields answers the
fields the class declares now (BT-6773, `beamtalk_value_shape`).
""".
-spec field_names(term()) -> [atom()].
field_names(State) when is_map(State) ->
    case beamtalk_value_shape:current_fields(State) of
        current -> beamtalk_tagged_map:user_field_keys(State);
        Fields -> Fields
    end;
field_names(_NotAMap) ->
    [].

-doc """
Reads an instance variable by name.

Returns `nil` for non-existent fields (Smalltalk-80 semantics) — UNLESS
`Name` is declared `late` (ADR 0124 §1/§9/B4) on the receiver's class or an
ancestor, in which case an absent key raises `uninitialized_state_error`,
agreeing with the direct `self.slot` read
(`CoreErlangGenerator::generate_late_field_read`, `expressions.rs`) instead
of silently answering `nil`. Presence — not value — is assignment (ADR 0124
§2, as amended by BT-4061): a present key holding `nil` answers `nil`. Keyed
on *declared* late, via
`beamtalk_behaviour_intrinsics:classAllFieldKindsByName/1`, not on mere
absence — a typo'd field name is also missing, and must keep today's `nil`
behaviour.

A `Value` built before a hot reload changed its class's fields is read in the
class's current shape (BT-6773, `beamtalk_value_shape`).
""".
-spec read_field(atom(), term()) -> term().
read_field(Name, State) when is_atom(Name), not is_map(State) ->
    %% A `Value` class whose instances are not maps (`Bitstring`, ADR 0141)
    %% has no fields: the same structured error a primitive class's
    %% compiled `fieldAt:` arm raises, so a dynamic send (`perform:`)
    %% agrees with the inline intrinsic.
    raise_no_fields('fieldAt:', State);
read_field(Name, #{?BT_CLASS_TAG_KEY := Class} = State) when
    is_atom(Name), ?HAS_PRIVATE_FORM(Class)
->
    raise_no_fields('fieldAt:', State);
read_field(Name, State) when is_atom(Name), is_map(State) ->
    case beamtalk_value_shape:view(State) of
        current ->
            read_held_field(Name, State);
        #{fields := Fields, unset := Unset} ->
            case lists:member(Name, Unset) of
                true -> beamtalk_value_shape:raise_unset(Name, State);
                false -> maps:get(Name, Fields, nil)
            end
    end.

-spec read_held_field(atom(), map()) -> term().
read_held_field(Name, State) ->
    case declared_late(Name, State) of
        true ->
            %% BT-4061: the presence question IS `has_field/2` — the raising
            %% read and the non-raising presence test share it, so they
            %% cannot drift apart again.
            case has_field(Name, State) of
                true -> maps:get(Name, State);
                false -> raise_uninitialized_state(Name, State)
            end;
        false ->
            maps:get(Name, State, nil)
    end.

-doc """
Writes an instance variable, returning `{Value, NewState}`.

Creates the field if it doesn't exist (Smalltalk-80 semantics).
Returns the written value (not the object), matching `fieldAt:put:`
convention.
""".
-spec write_field(atom(), term(), term()) -> {term(), map()}.
write_field(Name, _Value, #{?BT_CLASS_TAG_KEY := Class} = State) when
    is_atom(Name), ?HAS_PRIVATE_FORM(Class)
->
    raise_no_fields('fieldAt:put:', State);
write_field(Name, Value, State) when is_atom(Name), is_map(State) ->
    NewState = State#{Name => Value},
    {Value, NewState};
write_field(Name, _Value, State) when is_atom(Name) ->
    raise_no_fields('fieldAt:put:', State).

-doc """
Presence test for an instance variable by name (ADR 0124 §1/§9/B4).

Never raises, unlike `read_field/2` — the reflective counterpart to
`self hasField: #name`. `maps:is_key/2` alone answers correctly for both an
eager field and a declared-`late` one: absence is exactly what `hasField:`
means to test, and there is no separate "declared but not yet assigned" case
to special-case here the way `read_field/2` must. On a `Value` built before a hot
reload added the field, it answers whether a read of the field has a value. A
key the instance holds answers `true` with no look at the class, so a field that
a reload removed still does.
""".
-spec has_field(atom(), term()) -> boolean().
has_field(Name, #{?BT_CLASS_TAG_KEY := Class}) when
    is_atom(Name), ?HAS_PRIVATE_FORM(Class)
->
    false;
has_field(Name, State) when is_atom(Name), is_map_key(Name, State) ->
    true;
has_field(Name, State) when is_atom(Name), is_map(State) ->
    case beamtalk_value_shape:view(State) of
        current -> false;
        #{fields := Fields} -> maps:is_key(Name, Fields)
    end;
has_field(Name, _NotAMap) when is_atom(Name) ->
    %% No fields at all (see field_names/1).
    false.

-doc """
Returns a `late` instance variable to unassigned (ADR 0124 §1/§4f/B4).

The reflective counterpart to `self clearField: #name` — `maps:remove/2`,
never `maps:put/3` with a sentinel, per this ADR's "absence, not `nil`, is
the unassigned representation" rule (§2). Works uniformly on any field, not
only a declared-`late` one, exactly as `write_field/3` writes any field —
whether clearing a non-`late` field is a sound thing for a caller to do is a
question for the caller, not this primitive.
""".
-spec clear_field(atom(), term()) -> map().
clear_field(Name, #{?BT_CLASS_TAG_KEY := Class} = State) when
    is_atom(Name), ?HAS_PRIVATE_FORM(Class)
->
    raise_no_fields('clearField:', State);
clear_field(Name, State) when is_atom(Name), is_map(State) ->
    maps:remove(Name, State);
clear_field(Name, State) when is_atom(Name) ->
    raise_no_fields('clearField:', State).

-doc """
Generates a structural string for an object: `ClassName(field1: val1, field2: val2)`.

ADR 0094 (Critical Risk #4): delegates to the canonical structural renderer
(`beamtalk_object_printer`) so every value/object formatter produces
byte-identical output. There are no independent formatters left.

Extracted from beamtalk_object_ops:dispatch/4 so that compiled
Object modules can call it from generated dispatch/4 code.
""".
-spec inspect_string(term()) -> binary().
inspect_string(State) when is_map(State) ->
    beamtalk_object_printer:structural_from_state(State);
inspect_string(NotAMap) ->
    %% No fields to render structurally: the value's own printString.
    beamtalk_primitive:print_string(NotAMap).

-doc """
Raise the structured `immutable_value` error for a field operation on a
value with no fields (a non-map instance such as a `Bitstring`). Same
kind, selector and hint shape as the compiled primitive-class `fieldAt:`
arm (`value_type_codegen.rs`, `generate_dispatch_reflection_branches`).
""".
-spec raise_no_fields(atom(), term()) -> no_return().
raise_no_fields(Selector, Value) ->
    Class = beamtalk_primitive:class_of(Value),
    Hint = iolist_to_binary([atom_to_binary(Class, utf8), <<"s are immutable and have no fields.">>]),
    beamtalk_error:raise(beamtalk_error:new(immutable_value, Class, Selector, Hint)).

-doc """
True for the BEAM's predefined `module_info` function, which every module
exports: erlc adds it to Erlang sources, and Beamtalk codegen to every
generated module (BT-4067). It is reflection plumbing, never a Beamtalk
method or a user-facing Erlang function, so code that enumerates a module's
exports as methods or completions drops it. The same goes for
`'$handle_undefined_function'`, which codegen adds to every class module
(ADR 0166 §6a) and `error_handler` calls on a miss.
""".
-spec is_predefined_function(atom()) -> boolean().
is_predefined_function(module_info) -> true;
is_predefined_function('$handle_undefined_function') -> true;
is_predefined_function(_) -> false.

-doc """
Read the beamtalk_source file path from a compiled module's attributes.

Uses the erlang:get_module_info/2 BIF rather than Mod:module_info/1 so it
also works for modules compiled before BT-4067, which did not export
module_info/0,1. The BIF works regardless of exports.
Returns nil for stdlib/bootstrap/dynamically-created classes.

The attribute holds a package-relative path (BT-4940); this returns it
resolved to an absolute path via `beamtalk_source_path:resolve_strict/2`,
because every caller wants the file on disk; `nil` when the module's source
root is recorded but unreadable (BT-4957). `embedded_source_from_module/1` returns
the path exactly as embedded, for display.
""".
-spec source_file_from_module(atom()) -> binary() | 'nil'.
source_file_from_module(ModuleName) ->
    case source_file_bytes_from_module(ModuleName) of
        nil ->
            nil;
        Bytes ->
            case beamtalk_primitive:is_utf8(Bytes) of
                true -> Bytes;
                false -> nil
            end
    end.

-doc """
`source_file_from_module/1` as the bytes on disk, which need not be UTF-8 (a
project under a Latin-1 directory). For a caller that opens the file and does
not make a String of the path.
""".
-spec source_file_bytes_from_module(atom()) -> binary() | 'nil'.
source_file_bytes_from_module(ModuleName) ->
    try erlang:get_module_info(ModuleName, attributes) of
        Attrs -> source_file_from_attributes(ModuleName, Attrs)
    catch
        error:badarg -> nil
    end.

-doc """
`source_file_bytes_from_module/1` for a module that is not loaded yet, or not in
this version: the attribute is read from `Beam`, which must be on the code path.
""".
-spec source_file_bytes_from_beam(atom(), file:filename()) -> binary() | 'nil'.
source_file_bytes_from_beam(ModuleName, Beam) ->
    case beam_lib:chunks(Beam, [attributes]) of
        {ok, {ModuleName, [{attributes, Attrs}]}} ->
            source_file_from_attributes(ModuleName, Attrs);
        _ ->
            nil
    end.

-spec source_file_from_attributes(atom(), [{atom(), term()}]) -> binary() | 'nil'.
source_file_from_attributes(ModuleName, Attrs) ->
    case lists:keyfind(beamtalk_source, 1, Attrs) of
        %% Binary and list attributes take the same conversion, so a
        %% binary that is not valid UTF-8 is `nil` here too (BT-4370).
        {beamtalk_source, [Path]} when is_binary(Path); is_list(Path) ->
            absolute_bytes(ModuleName, Path);
        _ ->
            nil
    end.

-doc """
The `beamtalk_source` path exactly as embedded (package-relative, `/`
separators), or nil. For display; use `source_file_from_module/1` to open it.
""".
-spec embedded_source_from_module(atom()) -> binary() | 'nil'.
embedded_source_from_module(ModuleName) ->
    try erlang:get_module_info(ModuleName, attributes) of
        Attrs ->
            case lists:keyfind(beamtalk_source, 1, Attrs) of
                {beamtalk_source, [Path]} when is_binary(Path); is_list(Path) ->
                    path_to_utf8(Path);
                _ ->
                    nil
            end
    catch
        error:badarg -> nil
    end.

-spec absolute_bytes(atom(), binary() | string()) -> binary() | 'nil'.
absolute_bytes(ModuleName, Path) ->
    case path_to_utf8(Path) of
        nil ->
            nil;
        Utf8 ->
            case beamtalk_source_path:resolve_strict(ModuleName, Utf8) of
                %% Unreadable root (BT-4957): no usable file, never a relative
                %% path a caller could open by accident.
                unresolvable -> nil;
                {ok, Resolved} -> beamtalk_native_text:from_native(Resolved)
            end
    end.

%%% ============================================================================
%%% Internal helpers
%%% ============================================================================

-doc """
Convert a source-path list (a `beamtalk_source` attribute or a stacktrace
`file` entry) to a UTF-8 binary. Never raises; `nil` means "no usable path"
so callers keep their `binary() | nil` contract (BT-4370).

Compiler output stores the path as a list of UTF-8 *bytes* (core_scan yields
bytes for string literals), so the list is first read as bytes and accepted
when that is valid UTF-8. Otherwise (invalid UTF-8 bytes such as Latin-1
code points, or values above 255) it is read as code points via
`unicode:characters_to_binary/1`; an error or incomplete result is `nil`.

Known, accepted ambiguity: a code-point list whose low bytes happen to form
valid UTF-8 (e.g. `[195, 169]` meaning two Latin-1 characters) is read as
bytes. Real paths come from the compiler as bytes, so bytes win.
""".
-spec path_to_utf8(term()) -> binary() | 'nil'.
path_to_utf8(Path) when is_binary(Path) ->
    case unicode:characters_to_binary(Path) of
        Path -> Path;
        _ -> nil
    end;
path_to_utf8(Path) ->
    try list_to_binary(Path) of
        Bin ->
            case unicode:characters_to_binary(Bin) of
                Bin -> Bin;
                _ -> code_points_to_utf8(Path)
            end
    catch
        error:_ -> code_points_to_utf8(Path)
    end.

-spec code_points_to_utf8(term()) -> binary() | 'nil'.
code_points_to_utf8(Path) ->
    try unicode:characters_to_binary(Path) of
        Bin when is_binary(Bin) -> Bin;
        _ -> nil
    catch
        error:_ -> nil
    end.

-doc """
True when `Name` is declared `late` (ADR 0124 §1) on `State`'s class or an
ancestor — the class lookup `read_field/2` needs per reflective read (§9,
§4h), keyed on *declared* late rather than mere absence so a typo'd field
name still gets today's plain `nil` behaviour.

Resolves the class from the state map alone via `beamtalk_tagged_map:class_of/1`
(the object itself is not available here — `read_field/2` takes `(Name,
State)` only) and consults B5b's flattened field-kind metadata,
`beamtalk_behaviour_intrinsics:classAllFieldKindsByName/1`. An unresolvable
class (no `'$beamtalk_class'` key) degrades to `false`.
""".
-spec declared_late(atom(), map()) -> boolean().
declared_late(Name, State) ->
    case beamtalk_tagged_map:class_of(State) of
        undefined ->
            false;
        ClassName ->
            FieldKinds = beamtalk_behaviour_intrinsics:classAllFieldKindsByName(ClassName),
            maps:get(Name, FieldKinds, eager) =:= late
    end.

-doc """
Raises `uninitialized_state_error` for an unassigned declared-`late` field
read reflectively, matching the hint text
`CoreErlangGenerator::generate_late_field_read` emits for the direct
`self.slot` read (ADR 0124 §3) — so reflection agrees with the direct read
whichever surface a caller hits first. Uses `'fieldAt:'` as the error's
selector (this IS the `fieldAt:` reflective operation; there is no
enclosing-method selector available here the way the direct-read codegen
has `current_method_selector`).
""".
-spec raise_uninitialized_state(atom(), map()) -> no_return().
raise_uninitialized_state(Name, State) ->
    ClassName = beamtalk_tagged_map:class_of(State, 'Object'),
    FieldTypes = beamtalk_behaviour_intrinsics:classAllFieldTypesByName(ClassName),
    TypeName =
        case maps:get(Name, FieldTypes, none) of
            none -> <<"Unknown">>;
            DeclaredType -> beamtalk_meta_type:to_binary(DeclaredType)
        end,
    Hint = beamtalk_error:chars_to_binary(
        io_lib:format(
            "~ts field '~ts' (:: ~ts) is declared `late` and has not been assigned yet",
            [ClassName, Name, TypeName]
        )
    ),
    Error0 = beamtalk_error:new(uninitialized_state_error, ClassName, 'fieldAt:'),
    Error1 = beamtalk_error:with_hint(Error0, Hint),
    beamtalk_error:raise(Error1).
