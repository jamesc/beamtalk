%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_nav_symbols).

%%% **DDD Context:** REPL Session Context (Navigation bridge)

-moduledoc """
Op handler for the structured `nav-symbols` operation.

`nav-symbols` is the bulk class+method outline channel that the LSP uses
to back `textDocument/documentSymbol` (per-open-file outline) and
`workspace/symbol` (project-wide Ctrl-T quick-symbol-open) when the
editor's `delegateToRuntime` flag is on and a workspace is attached.

It is a deliberate sibling of `nav-query` rather than a new
`kind` on that op: `nav-query`'s wire shape is locked to selector-shaped
navigation (senders / implementors / references — selector or class
name argument, one site per call site). The outline payload here is
shaped per-class-with-method-children, which doesn't fit the
single-flat-sites schema. `textDocument/typeHierarchy` set the
precedent — when the wire shape diverges, add a new op rather than
overloading `nav-query`.

The headline win: classes loaded purely at the REPL (no backing `.bt`
file) — and methods installed via `Behaviour >>` or `compile:source:`
since the last flush — appear in workspace symbols here. The
LSP-side AST/glob fallback can't see either: it walks indexed files on
disk only.

Request shape:
```
{"op": "nav-symbols", "id": "...",
  "scope": "user" | "all"   // optional; default "all"
}
```

`scope` controls the class set:
* `"user"`  — only classes with a backing `.bt` file (mirrors
  `list-classes` `user` filter). The default for the LSP
  `document_symbol` consumer, where a file URI is the lookup key.
* `"all"` / absent — every loaded class, including stdlib, ClassBuilder-
  created, and REPL-only classes. The default for the LSP
  `workspace/symbol` consumer, where the headline win is surfacing
  source-less classes.

Response shape (success):
```
{"id": "...", "status": ["done"],
  "value": {
    "classes": [
      {"name": "Counter",
       "source_file": "/abs/path/examples/counter.bt",
       "line": 1,
       "methods": [
         {"selector": "increment", "class_side": false, "line": 7},
         {"selector": "withInitial:", "class_side": true,  "line": 3}
       ]},
      ...
    ]
  }
}
```

`source_file` is the absolute path recorded in the BEAM module's
`beamtalk_source` attribute, or `null` if the class has no backing
source. `line` is `null` when the runtime has no xref entry for the
class/method — primitives whose source is `nil`, classes still spinning
up before first xref registration.

Classes are sorted by name ascending so the LSP layer can pass the
list straight to the editor; methods within a class follow the
xref-ETS order (`defined_selectors/2` `usort` — alphabetical).

`Behaviour methods` semantics: only locally-defined selectors appear,
not inherited ones. Mirrors `nav-query` `implementors` (which reports
declaring classes only) and `Behaviour methods` (which omits the
inherited tail).
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([handle/4, handle_term/4, describe_ops/0]).

-doc """
Handle the `nav-symbols` op for the WebSocket transport — encodes the term
result to JSON at the edge.
""".
-spec handle(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) -> binary().
handle(Op, Params, Msg, SessionPid) ->
    beamtalk_repl_ops:encode(handle_term(Op, Params, Msg, SessionPid), Msg).

-doc """
Term-returning handler for `nav-symbols` (ADR 0085 read-surface).

Returns `{value, #{<<"classes">> => Sorted}}` — the class/method outline is
already a wire-shaped JSON value (see the module doc) — or
`{error, #beamtalk_error{}}` on an invalid `scope`.
""".
-spec handle_term(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
handle_term(<<"nav-symbols">>, Params, _Msg, _SessionPid) ->
    case validate_scope(maps:get(<<"scope">>, Params, undefined)) of
        {ok, Scope} ->
            ClassNames = safe_all_class_names(),
            Selectors = selectors_by_side(),
            ClassRows = lists:filtermap(
                fun(Name) -> class_to_row(Name, Scope, Selectors) end,
                ClassNames
            ),
            Sorted = lists:sort(
                fun(A, B) -> maps:get(<<"name">>, A) =< maps:get(<<"name">>, B) end,
                ClassRows
            ),
            {value, #{<<"classes">> => Sorted}};
        {error, Reason} ->
            {error,
                beamtalk_repl_errors:make(
                    argument_error, 'REPL', iolist_to_binary([<<"nav-symbols: ">>, Reason])
                )}
    end.

-doc "Advertise the `nav-symbols` op in `describe`.".
-spec describe_ops() -> map().
describe_ops() ->
    beamtalk_repl_op_table:describe_for(?MODULE).

%%% ====================================================================
%%% Internal
%%% ====================================================================

-spec validate_scope(term()) -> {ok, all | user} | {error, binary()}.
validate_scope(undefined) ->
    {ok, all};
validate_scope(<<"all">>) ->
    {ok, all};
validate_scope(<<"user">>) ->
    {ok, user};
validate_scope(Other) when is_binary(Other) ->
    {error,
        iolist_to_binary([
            <<"unknown scope `">>, Other, <<"` (expected `user` or `all`)">>
        ])};
validate_scope(_) ->
    {error, <<"`scope` must be a string (`user` or `all`)">>}.

-spec safe_all_class_names() -> [atom()].
safe_all_class_names() ->
    %% The class tables may not be there in odd boot states (e.g. the very early
    %% workspace startup). Same defensive shape used by `list-classes`.
    try
        beamtalk_runtime_api:all_class_names()
    catch
        _:_ -> []
    end.

%% Every defined selector under its class and side, read in one pass:
%% `beamtalk_xref:defined_selectors/2` goes through the whole table each time it is asked
%% about a class, which takes seconds for a project with a thousand classes.
-spec selectors_by_side() -> #{{atom(), boolean()} => [atom()]}.
selectors_by_side() ->
    maps:groups_from_list(
        fun(#{owner := Class, class_side := ClassSide}) -> {Class, ClassSide} end,
        fun(#{selector := Selector}) -> Selector end,
        beamtalk_xref:definedSelectors()
    ).

-spec class_to_row(atom(), all | user, #{{atom(), boolean()} => [atom()]}) ->
    {true, map()} | false.
class_to_row(Name, Scope, Selectors) ->
    try
        ModName = beamtalk_runtime_api:module_name(Name),
        SourceFile =
            case beamtalk_reflection:source_file_from_module(ModName) of
                nil -> null;
                Path when is_binary(Path) -> Path
            end,
        case {Scope, SourceFile} of
            {user, null} ->
                false;
            _ ->
                Methods = methods_for_class(Name, Selectors),
                ClassLine = class_header_line(Methods),
                {Origin, Package} = beamtalk_repl_row:origin_and_package(Name),
                {true, #{
                    <<"name">> => atom_to_binary(Name, utf8),
                    <<"source_file">> => SourceFile,
                    <<"source_origin">> => Origin,
                    <<"package">> => Package,
                    <<"line">> => ClassLine,
                    <<"methods">> => Methods
                }}
        end
    catch
        error:#{error := #beamtalk_error{kind = class_not_found}} ->
            false;
        Class:Reason ->
            ?LOG_WARNING(
                "nav-symbols: skipping class ~p: ~p:~p",
                [Name, Class, Reason],
                #{domain => [beamtalk, runtime]}
            ),
            false
    end.

-spec methods_for_class(atom(), #{{atom(), boolean()} => [atom()]}) -> [map()].
methods_for_class(ClassName, Selectors) ->
    [
        method_row(ClassName, ClassSide, Sel)
     || ClassSide <- [false, true],
        Sel <- lists:usort(maps:get({ClassName, ClassSide}, Selectors, []))
    ].

-spec method_row(atom(), boolean(), atom()) -> map().
method_row(ClassName, ClassSide, Selector) ->
    #{
        <<"selector">> => atom_to_binary(Selector, utf8),
        <<"class_side">> => ClassSide,
        <<"line">> => beamtalk_repl_row:method_line(ClassName, ClassSide, Selector)
    }.

-spec class_header_line([map()]) -> pos_integer() | null.
class_header_line(Methods) ->
    %% The xref index records per-method line numbers but not the class
    %% header line. Use the smallest known method line as a best-effort
    %% anchor for the class entry — same behaviour the AST walker
    %% produces for source-backed classes (the class span starts at the
    %% header). If no methods carry a line, the row falls back to `null`
    %% and the LSP consumer renders the class at row 0.
    Lines = [maps:get(<<"line">>, M) || M <- Methods, is_integer(maps:get(<<"line">>, M))],
    case Lines of
        [] -> null;
        _ -> lists:min(Lines)
    end.
