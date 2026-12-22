%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_object_printer).

%%% **DDD Context:** Object System Context

-moduledoc """
Canonical structural renderer for Beamtalk objects.

This module is the **single source of truth** for the structural
`ClassName(field: value, ...)` representation (ADR 0094, Phase 1).
Both the compiled stdlib (`value.bt`) and the runtime fallback
(`beamtalk_object_ops`, `beamtalk_primitive`, `beamtalk_reflection`)
must call through this module to guarantee byte-identical output.

## Format

    ClassName(field1: value1, field2: value2)

- Fields are rendered in **sorted** order (deterministic output).
- Each field value is rendered via its own `printString` (Debug form). A nested
  value whose class overrides `printString` renders through the override, which
  is bounded and never falls back to the fields (`beamtalk_value_print`).
- A class with no fields renders as `ClassName()`.
- A declared `late` slot (ADR 0124) that has not been assigned renders as
  `<unassigned>` rather than being omitted — see `structural_from_state/1`.

## Bounded recursion

Nested values expand recursively, bounded by:
- **depth cap** (default `?DEFAULT_DEPTH_CAP`): guards pathological nesting
- **width cap** (default `?DEFAULT_WIDTH_CAP`): max fields per level
- **total-length cap** (default `?DEFAULT_LENGTH_CAP`): guards wide-and-shallow;
  fields past it are not rendered at all, nor are the elements of a collection
  held in a field

When any bound is hit, the truncated position renders as `...`.

## Usage

    beamtalk_object_printer:structural(ClassName, Fields)
    beamtalk_object_printer:structural(ClassName, Fields, Opts)

Where `Fields` is a list of `{atom(), term()}` pairs (already extracted
from the object's state map by the caller).

See also: ADR 0094 sections 3, 4, 6; Critical Risks #1, #4
""".

-export([
    structural/2,
    structural/3,
    structural_from_state/1,
    structural_from_state/2
]).

-include("beamtalk.hrl").

%%% ============================================================================
%%% Tunable constants
%%% ============================================================================

%% Maximum nesting depth before elision.
-define(DEFAULT_DEPTH_CAP, 5).

%% Maximum number of fields/elements rendered per collection level.
-define(DEFAULT_WIDTH_CAP, 50).

%% Maximum total byte length of the rendered output.
-define(DEFAULT_LENGTH_CAP, 10000).

%% A text cut to N bytes keeps whole characters, so it can be up to 3 bytes short.
%% Cut to N plus this, it still overruns N, and is right up to there.
-define(CUT_SLACK, 4).

%% Elision marker emitted when a bound is exceeded.
-define(ELISION, <<"...">>).

%% Sentinel placed in a field list for a declared-`late` slot that has not
%% been assigned (ADR 0124 §9/B8). Never a real field value — `render_value/4`
%% special-cases this exact atom before it would otherwise fall through to
%% `beamtalk_primitive:print_string/2`. Reserved-name style matches
%% `beamtalk_tagged_map:class_key/0` and `internal_fields/0`.
-define(LATE_UNASSIGNED, '$beamtalk_late_unassigned').

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc """
Render `ClassName(field: value, ...)` with default bounds.

`ClassName` is an atom. `Fields` is a list of `{Name :: atom(), Value :: term()}`
pairs. Fields are sorted by name for deterministic output.
""".
-spec structural(atom(), [{atom(), term()}]) -> binary().
structural(ClassName, Fields) ->
    structural(ClassName, Fields, #{}).

-doc """
Render `ClassName(field: value, ...)` with caller-supplied options.

Supported options:
- `depth` — maximum nesting depth (default 5)
- `width` — maximum fields per level (default 50)
- `length` — maximum total output bytes (default 10000)

All options are optional; missing keys use defaults.
""".
-spec structural(atom(), [{atom(), term()}], map()) -> binary().
structural(ClassName, Fields, Opts) ->
    Depth = maps:get(depth, Opts, ?DEFAULT_DEPTH_CAP),
    Width = maps:get(width, Opts, ?DEFAULT_WIDTH_CAP),
    Length = maps:get(length, Opts, ?DEFAULT_LENGTH_CAP),
    beamtalk_value_print:with_scope(fun() ->
        render_structural(ClassName, Fields, Depth, Width, Length)
    end).

-doc """
Render `ClassName(field: value, ...)` directly from a Beamtalk object's
state map (a tagged map).

This is the canonical entry point used by both the compiled stdlib
(`value.bt` `printString`) and the runtime fallbacks (`beamtalk_object_ops`,
`beamtalk_reflection`). The class name and user fields are extracted from the
tagged map, guaranteeing byte-identical output across every caller (ADR 0094,
Critical Risk #4). Uses default bounds.

A declared `late` slot (ADR 0124 §9/B8) that has not been assigned is
rendered too, as `<unassigned>` — `fields_for_state/2` adds it alongside the
assigned fields so it is visible rather than silently omitted, matching the
inspector's `#notAssigned` vocabulary (B7, not implemented by this module).
""".
-spec structural_from_state(map()) -> binary().
structural_from_state(State) when is_map(State) ->
    structural_from_state(State, ?DEFAULT_LENGTH_CAP).

-doc """
`structural_from_state/1` under the contract of `beamtalk_primitive:print_string/2`:
if the text has more than `Max` bytes, only its first `Max` bytes are right, and
no field or nested value past them is rendered.
""".
-spec structural_from_state(map(), non_neg_integer()) -> binary().
structural_from_state(State, Max) when is_map(State) ->
    ClassName = beamtalk_tagged_map:class_of(State, 'Object'),
    Length = min(?DEFAULT_LENGTH_CAP, Max + ?CUT_SLACK),
    structural(ClassName, fields_for_state(ClassName, State), #{length => Length}).

%%% ============================================================================
%%% Internal rendering
%%% ============================================================================

-spec render_structural(
    atom(),
    [{atom(), term()}],
    non_neg_integer(),
    non_neg_integer(),
    non_neg_integer()
) -> binary().
render_structural(ClassName, _Fields, 0, _Width, _Length) ->
    %% Depth exhausted: emit elided form.
    beamtalk_value_print:elided(ClassName);
render_structural(ClassName, Fields, Depth, Width, Length) ->
    %% Each nested level gets a fresh width budget (Width is the per-level cap).
    Open = <<(atom_to_binary(ClassName, utf8))/binary, "(">>,
    Left = Length - byte_size(Open),
    Rendered = render_fields(lists:sort(Fields), Depth - 1, Width, Width, Left),
    Result = iolist_to_binary([Open, lists:join(<<", ">>, Rendered), <<")">>]),
    maybe_truncate(Result, Length).

%% `Left` is how many bytes the enclosing level can still show. Once it is spent
%% the fields after it are not rendered, so the length cap bounds the time too:
%% a value held many times over would otherwise be rendered at every place. A
%% collection in a field gets what is left too, so its elements stop at the cap
%% (`beamtalk_primitive:print_string/2`).
-spec render_fields(
    [{atom(), term()}],
    non_neg_integer(),
    non_neg_integer(),
    non_neg_integer(),
    integer()
) -> [iodata()].
render_fields([], _Depth, _MaxWidth, _Remaining, _Left) ->
    [];
render_fields(_Fields, _Depth, _MaxWidth, Remaining, Left) when Remaining =:= 0; Left < 0 ->
    %% Width or length exhausted: append elision marker.
    [?ELISION];
render_fields([{Name, Value} | Rest], Depth, MaxWidth, Remaining, Left) ->
    Label = <<(atom_to_binary(Name, utf8))/binary, ": ">>,
    %% Nested values get the full MaxWidth budget, not the parent's remaining
    %% count, and enough length that one cut short still overruns `Left`.
    ValueLength = max(0, Left - byte_size(Label)) + ?CUT_SLACK,
    Text = render_value(Value, Depth, MaxWidth, ValueLength),
    Field = <<Label/binary, Text/binary>>,
    Separator = 2,
    Left1 = Left - byte_size(Field) - Separator,
    [Field | render_fields(Rest, Depth, MaxWidth, Remaining - 1, Left1)].

-spec render_value(term(), non_neg_integer(), non_neg_integer(), non_neg_integer()) -> binary().
render_value(Value, Depth, Width, Length) when is_map(Value) ->
    %% Tagged map (Value instance): recurse structurally if it has user fields.
    case beamtalk_tagged_map:class_of(Value) of
        undefined ->
            %% Plain map — use printString.
            beamtalk_primitive:print_string(Value, Length);
        ClassName when Depth =:= 0 ->
            beamtalk_value_print:elided(ClassName);
        ClassName ->
            case beamtalk_value_print:override(ClassName) of
                none ->
                    %% The depth cap is all the bound this needs: a Value is
                    %% immutable, so it cannot contain itself (ADR 0042).
                    Fields = fields_for_state(ClassName, Value),
                    render_structural(ClassName, Fields, Depth, Width, Length);
                _ ->
                    %% The class overrides `printString`, possibly to hide a
                    %% field, so its fields are never read here (BT-6787).
                    beamtalk_primitive:print_string(Value, Length)
            end
    end;
render_value(?LATE_UNASSIGNED, _Depth, _Width, _Length) ->
    %% Declared-`late`, unassigned field (ADR 0124 §9/B8) — never a real
    %% field value, only ever injected by `unassigned_late_fields/2`.
    <<"<unassigned>">>;
render_value(Value, _Depth, _Width, Length) ->
    %% Collections, primitives, and actor/object references (opaque, no field
    %% access).
    beamtalk_primitive:print_string(Value, Length).

-doc """
Build the `{Name, Value}` field list for a tagged map's structural render:
its assigned user fields plus a `?LATE_UNASSIGNED`-valued entry for every
declared `late` field the map has no key for (ADR 0124 §9/B8). A `Value` built
before a hot reload added a field renders that field too (BT-6773), the same way
if it has no value. Every key the map stores is listed, declared or not; the
value of a secret field, or of one that may be secret, is replaced
(`beamtalk_value_redaction`, BT-6812).

Shared by `structural_from_state/1` (top-level entry point) and
`render_value/4`, so a `late` slot renders the same
way whether it is the object being printed or a field nested inside one —
one source of truth rather than two independent field-collection sites.
""".
-spec fields_for_state(atom(), map()) -> [{atom(), term()}].
fields_for_state(ClassName, State) ->
    case beamtalk_value_shape:view(State) of
        current ->
            shown_fields(State) ++ unassigned_late_fields(ClassName, State);
        #{fields := Fields, unset := Unset} ->
            shown_fields(maps:merge(State, Fields)) ++ [{K, ?LATE_UNASSIGNED} || K <- Unset]
    end.

-spec shown_fields(map()) -> [{atom(), term()}].
shown_fields(State) ->
    Shown = beamtalk_value_redaction:redact_fields(State),
    maps:to_list(maps:with(beamtalk_tagged_map:user_field_keys(Shown), Shown)).

-doc """
Declared-`late` fields of `ClassName` that `State` has no key for — the
"declared `late`, unassigned" set `fields_for_state/2` renders as
`<unassigned>` (ADR 0124 §9/B8), told apart from "not a field at all" via
B5b's flattened kind metadata (`classAllFieldKindsByName/1`), not mere
absence.

`classAllFieldKindsByName/1` answers `#{}` for an unregistered class (a
plain/forged tagged map, or a class the printer test suite constructs by
hand with no live class process) — this degrades to `[]` in that case, same
as today's "just the present keys" behaviour.
""".
-spec unassigned_late_fields(atom(), map()) -> [{atom(), term()}].
unassigned_late_fields(ClassName, State) ->
    FieldKinds = beamtalk_behaviour_intrinsics:classAllFieldKindsByName(ClassName),
    [
        {Name, ?LATE_UNASSIGNED}
     || {Name, Kind} <- maps:to_list(FieldKinds),
        Kind =:= late,
        not maps:is_key(Name, State)
    ].

-spec maybe_truncate(binary(), non_neg_integer()) -> binary().
maybe_truncate(Bin, MaxLength) when byte_size(Bin) > MaxLength ->
    Prefix = beamtalk_text:utf8_prefix(Bin, MaxLength),
    <<Prefix/binary, ?ELISION/binary>>;
maybe_truncate(Bin, _MaxLength) ->
    Bin.
