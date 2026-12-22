%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_signature_diff).

%%% **DDD Context:** Workspace Context

-moduledoc """
Pure signature-diff classification (ADR 0105 Phase 1).

Given a method's previous-generation signature and its newly-compiled
signature, classifies the change as `signature_change` (return/param types
differ), `removal` (the selector no longer exists), or `no_op` (nothing
comparable changed, including "no previous generation to compare against").

This module is deliberately side-effect-free — it does not know about the
class registry, the compiler port, or the signature-generation store
(`beamtalk_workspace_signature_store`). Callers pass in already-resolved
signature values; `beamtalk_workspace_signature_store:capture/4` is the usual
caller (it resolves the previous generation and then delegates here).

Shape/`state:` diffs (added/removed/retyped fields) are explicitly out of
scope — ADR 0105 Phase 2.
""".

-export([diff/2]).

-export_type([signature/0, classification/0]).

%% A method's declared signature: return type + positional parameter types,
%% each rendered as the same type-name string the class hierarchy and
%% `__beamtalk_meta/0` use (`TypeAnnotation:type_name/0` on the compiler
%% side). An unannotated return/param is the `<<"Dynamic">>` sentinel, never
%% omitted, so two signatures are always directly comparable.
%% `shapes_erased` marks a signature read from `__beamtalk_meta/0` that names
%% `Dictionary`: the metadata renders a map-shape annotation (ADR 0147) as
%% `Dictionary`, so it may stand for any shape. Against such a baseline a shape
%% edit (`#{x :: Integer}` to `#{x :: String}`), or a change from `Dictionary`
%% to a shape, is therefore not reported. The next generation records the full
%% text, so only the first save after a compile is affected.
-type signature() :: #{
    return_type := binary(),
    param_types := [binary()],
    shapes_erased => true
}.

%% `removed` marks that the selector no longer exists on the class (the
%% "removal" case — the method-delete path records this
%% instead of a signature() map). `undefined` marks "no generation recorded
%% yet" — the seed state before any patch, or an unresolvable original
%% (nothing to compare against, so classification degrades to `no_op` rather
%% than risk a false "signature changed").
-type maybe_signature() :: signature() | removed | undefined.

-type classification() :: signature_change | removal | no_op.

-doc """
Classify the change from `Old` (generation N-1) to `New` (generation N).

- `New =:= removed` — the method was deleted. Always `removal`, regardless of
  `Old` (even if `Old` was itself `removed` — a double-delete is still a
  removal report, not a no-op; callers are not expected to invoke `diff/2`
  twice for the same removal, but the classification stays honest either way).
- `Old =:= undefined` — no previous generation to compare against (first-ever
  capture for this selector, or the original signature could not be
  resolved). Reporting `signature_change` here would be a guess with no
  baseline, so this is `no_op` — advisory-never-blocking (ADR 0105) means we
  do not manufacture a finding from nothing.
- `Old =:= New` (structural equality, including `Old =:= removed` and
  `New` being the same map) — `no_op`.
- Anything else — `signature_change`.
""".
-spec diff(maybe_signature(), maybe_signature()) -> classification().
diff(_Old, removed) ->
    removal;
diff(undefined, _New) ->
    no_op;
diff(Old, New) when Old =:= New ->
    no_op;
diff(#{shapes_erased := true} = Old, #{return_type := Return, param_types := Params} = New) ->
    %% Compared at the metadata's precision: an annotation that is unchanged
    %% since the module was compiled must not read as a change.
    AsMeta = New#{
        return_type := erase_shapes(Return),
        param_types := [erase_shapes(P) || P <- Params]
    },
    case maps:remove(shapes_erased, Old) =:= AsMeta of
        true -> no_op;
        false -> signature_change
    end;
diff(_Old, _New) ->
    signature_change.

%% Each `#{...}` map shape in a type's text, nested ones included, as the
%% `Dictionary` the metadata says for it. `#name` singletons are left alone.
-spec erase_shapes(binary()) -> binary().
erase_shapes(<<"#{", Rest/binary>>) ->
    <<"Dictionary", (erase_shapes(skip_shape(Rest, 1)))/binary>>;
erase_shapes(<<Char, Rest/binary>>) ->
    <<Char, (erase_shapes(Rest))/binary>>;
erase_shapes(<<>>) ->
    <<>>.

%% The text after the `}` that closes a shape opened `Depth` braces deep.
-spec skip_shape(binary(), non_neg_integer()) -> binary().
skip_shape(Rest, 0) -> Rest;
skip_shape(<<"{", Rest/binary>>, Depth) -> skip_shape(Rest, Depth + 1);
skip_shape(<<"}", Rest/binary>>, Depth) -> skip_shape(Rest, Depth - 1);
skip_shape(<<_, Rest/binary>>, Depth) -> skip_shape(Rest, Depth);
skip_shape(<<>>, _Depth) -> <<>>.
