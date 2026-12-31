%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_nav).

%%% **DDD Context:** REPL Session Context (Navigation bridge)

-moduledoc """
Op handler for the structured `nav-query` operation.

`nav-query` is the runtime-attached navigation channel that the LSP uses to
delegate `textDocument/{references,implementation,callHierarchy}` (and the
matching MCP tools) to `SystemNavigation` / `beamtalk_xref` rather than its
in-process AST walker.

Why a structured op (vs. an `eval` of `SystemNavigation sendersOf:`):

* `eval` serialises result values through `beamtalk_repl_json:term_to_json/1`,
  which converts Beamtalk `Dictionary` tagged maps to their inspect string
  ("`a Dictionary(...)`"). Parsing that back into typed records on the LSP
  side is fragile.
* `beamtalk_xref` already exposes structured Erlang `site()` records with
  `owner`, `class_side`, `method`, `line`. Emitting those directly as a JSON
  array gives the LSP layer typed data with no inspect-string round-trip.

Request shape:
```
{"op": "nav-query", "id": "...",
  "kind": "<senders|implementors|references|required_methods|conforming_classes|
            type_users|callers_of_native_module|keyword_selector|text>",
  "selector": "increment"            // for senders/implementors (Beamtalk selector)
  "class":    "Counter"              // for references            (Beamtalk class name)
                                     //  and required_methods/conforming_classes
                                     //  (the *protocol* name)
                                     //  and type_users (a type alias or a class)
  "module":   "lists"                // for callers_of_native_module
                                     //  (the native Erlang module name)
  "text":     "ends with ?"          // for text                  (words of the code)
}
```

The `callers_of_native_module` kind is the reverse of "go to native source": given
a native (Erlang) module, it returns the Beamtalk `class>>method` sites that call
into it via `(Erlang <module>) …`, in the same site-row shape as senders so the IDE
reuses the senders/implementors popover. Empty when the module has no
Beamtalk callers.

The protocol kinds are the protocol equivalent of senders/implementors
— `required_methods` lists a protocol's contract selectors, `conforming_classes`
lists the classes that structurally conform to it. Both take `class` (the
protocol name) and back the System Browser's protocol-definition action row,
mirroring how `senders`/`implementors` back the method-editor action row.

The `type_users` kind lists the methods and fields that have a type with the name
in it, such as a type alias (ADR 0108). A row of a field has `field` and no `method`.
It reads the types that the compiler left in the class. Not found are a type inside a
method's body, one in the shape of a map (compiled to `Dictionary`), one in the
signature of a protocol, and the methods the compiler derives from a field.

The `text` kind finds words in the source of the loaded methods and in the comments
(`beamtalk_workspace_text_search`). Its rows have no `source_file`, but `text` (the line), `from`
and `to` (the words in it, in bytes) and `comment` (whether the line is one). `line` counts from
the first line of the method. A row for the comment of a class has neither `method` nor `line`.
There are at most 200 rows, and `total` says how many places there are.

Response shape (success):
```
{"id": "...", "status": ["done"],
  "value": {
    "sites": [
      {"class": "Counter", "class_side": false, "method": "increment",
       "line": 7, "source_file": "examples/counter.bt"},
      ...
    ]
  }
}
```

`source_file` is the absolute path recorded in the BEAM module's
`beamtalk_source` attribute (see `beamtalk_reflection:source_file_from_module/1`)
or `null` if the class has no backing source (stdlib, dynamic, bootstrap).
The LSP layer canonicalises against its workspace roots before lookup.

`implementors_of` returns one row per class — `method` and `line` are
populated when the class has its own definition of the selector, otherwise
`null`. The LSP `textDocument/implementation` consumer reads
`{class, source_file, line}` and ignores `method`.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([handle/4, handle_term/4, describe_ops/0]).

%% More rows than anyone reads.
-define(TEXT_LIMIT, 200).

-doc """
Handle the `nav-query` op for the WebSocket transport — encodes the term result
to JSON at the edge.
""".
-spec handle(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) -> binary().
handle(Op, Params, Msg, SessionPid) ->
    beamtalk_repl_ops:encode(handle_term(Op, Params, Msg, SessionPid), Msg).

-doc """
Term-returning handler for `nav-query` (ADR 0085 read-surface).

Returns `{value, #{<<"sites">> => Rows}}` — the site rows are already a
wire-shaped JSON value (the whole point of `nav-query` is to skip the
`term_to_json` inspect-string round-trip; see the module doc) — or
`{error, #beamtalk_error{}}` on a validation failure.
""".
-spec handle_term(binary(), map(), beamtalk_repl_protocol:protocol_msg(), pid()) ->
    beamtalk_repl_ops:op_result().
handle_term(<<"nav-query">>, Params, _Msg, _SessionPid) ->
    case validate_params(Params) of
        {ok, {senders, Selector}} ->
            Sites = beamtalk_xref:senders_of(Selector),
            {value, sites_value(Sites)};
        {ok, {references, ClassName}} ->
            Sites = beamtalk_xref:references_to(ClassName),
            {value, sites_value(Sites)};
        {ok, {implementors, Selector}} ->
            Pairs = beamtalk_xref:implementors_of(Selector),
            {value, implementors_value(Pairs, Selector)};
        {ok, {required_methods, ProtocolName}} ->
            Selectors = beamtalk_protocol_registry:required_methods(ProtocolName),
            {value, required_methods_value(Selectors, ProtocolName)};
        {ok, {conforming_classes, ProtocolName}} ->
            Classes = beamtalk_protocol_registry:conforming_classes(ProtocolName),
            {value, conforming_classes_value(Classes, ProtocolName)};
        {ok, {type_users, Name}} ->
            {value, #{<<"sites">> => type_users(Name)}};
        {ok, {text, Text}} ->
            #{sites := Sites, total := Total} =
                beamtalk_workspace_text_search:search(Text, ?TEXT_LIMIT),
            {value, #{<<"sites">> => Sites, <<"total">> => Total}};
        {ok, {keyword_selector, {Before, Code, Suffix}}} ->
            %% Editor go-to-definition (BT-4455): the clicked keyword part's full
            %% send selector, from the SAME recognizer cockpit hover uses
            %% (`beamtalk_repl_editor_context:keyword_send_at/3`), so the two cannot
            %% drift. `null` when no send resolves (not a keyword part, an
            %% expression receiver, a keyword inside a string/comment); the
            %% client then reports "no definition" rather than guessing.
            Selector =
                case beamtalk_repl_editor_context:keyword_send_at(Before, Code, Suffix) of
                    {ok, _Receiver, Sel} -> Sel;
                    _ -> null
                end,
            {value, #{<<"selector">> => Selector}};
        {ok, {callers_of_native_module, Module}} ->
            %% Explicit `(Erlang <module>) …` FFI callers, plus
            %% ADR 0056 `self delegate` callers (a `native:` class's delegating
            %% methods route into its backing module via generated dispatch, not
            %% `erlang_ffi` sends, so the xref index alone misses them). Both sets
            %% share the `native_caller_row()` shape; `merge_native_caller_rows/2`
            %% de-duplicates by calling method and keeps a stable order.
            FfiRows = beamtalk_xref:callers_of_native_module(Module),
            DelegateRows = beamtalk_repl_ops_browse_native:delegate_callers_of_native_module(
                Module
            ),
            {value, native_callers_value(merge_native_caller_rows(FfiRows, DelegateRows))};
        {error, Reason} ->
            {error,
                beamtalk_repl_errors:make(
                    argument_error, 'REPL', iolist_to_binary([<<"nav-query: ">>, Reason])
                )}
    end.

-doc "Advertise the `nav-query` op in `describe`.".
-spec describe_ops() -> map().
describe_ops() ->
    beamtalk_repl_op_table:describe_for(?MODULE).

%%% ====================================================================
%%% Internal
%%% ====================================================================

-spec validate_params(map()) ->
    {ok, {
        senders
        | implementors
        | references
        | required_methods
        | conforming_classes
        | type_users
        | callers_of_native_module
        | keyword_selector
        | text,
        atom() | binary() | {binary(), binary(), binary()}
    }}
    | {error, binary()}.
validate_params(Params) ->
    case maps:get(<<"kind">>, Params, undefined) of
        <<"senders">> ->
            with_selector(Params, senders);
        <<"implementors">> ->
            with_selector(Params, implementors);
        <<"references">> ->
            with_class(Params, references);
        <<"required_methods">> ->
            with_class(Params, required_methods);
        <<"conforming_classes">> ->
            with_class(Params, conforming_classes);
        <<"type_users">> ->
            with_class(Params, type_users);
        <<"callers_of_native_module">> ->
            with_module(Params);
        <<"keyword_selector">> ->
            with_editor_context(Params);
        <<"text">> ->
            with_text(Params);
        Other when is_binary(Other) ->
            {error,
                iolist_to_binary([
                    <<"unknown kind `">>,
                    Other,
                    <<
                        "` (expected senders/implementors/references/"
                        "required_methods/conforming_classes/type_users/"
                        "callers_of_native_module/keyword_selector/text)"
                    >>
                ])};
        _ ->
            {error, <<"`kind` must be a string">>}
    end.

%% `keyword_selector` takes the hover op's editor context: `code` (the line up
%% to the clicked token, required) plus optional `before` / `suffix`.
-spec with_editor_context(map()) ->
    {ok, {keyword_selector, {binary(), binary(), binary()}}} | {error, binary()}.
with_editor_context(Params) ->
    Text = fun(Key) ->
        case maps:get(Key, Params, <<>>) of
            V when is_binary(V) -> V;
            _ -> invalid
        end
    end,
    case {Text(<<"before">>), Text(<<"code">>), Text(<<"suffix">>)} of
        {B, C, S} when is_binary(B), is_binary(C), is_binary(S), C =/= <<>> ->
            {ok, {keyword_selector, {B, C, S}}};
        _ ->
            {error, <<
                "`code` (non-empty string) is required for keyword_selector; "
                "`before`/`suffix` must be strings"
            >>}
    end.

-spec with_text(map()) -> {ok, {text, binary()}} | {error, binary()}.
with_text(Params) ->
    maybe
        {ok, Text} ?= beamtalk_repl_params:nonempty_binary(Params, <<"text">>),
        [_ | _] ?= beamtalk_workspace_text_search:words(Text),
        {ok, {text, Text}}
    else
        _ -> {error, <<"`text` (a string with a word in it) is required for text">>}
    end.

-spec with_selector(map(), senders | implementors) ->
    {ok, {senders | implementors, atom()}} | {error, binary()}.
with_selector(Params, Kind) ->
    %% Untrusted client input must not grow the VM atom table. xref lookups can
    %% only succeed for selectors already known to the runtime, so an unknown
    %% name (the `sentinel` policy) returns an empty result set, not a
    %% validation failure.
    case beamtalk_repl_params:nonempty_binary(Params, <<"selector">>) of
        {ok, Sel} ->
            {ok, Atom} = beamtalk_repl_params:existing_atom_param(Sel, sentinel),
            {ok, {Kind, Atom}};
        error ->
            {error, <<"`selector` (non-empty string) is required for senders/implementors">>}
    end.

-spec with_class(map(), references | required_methods | conforming_classes | type_users) ->
    {ok, {references | required_methods | conforming_classes | type_users, atom()}}
    | {error, binary()}.
with_class(Params, Kind) ->
    %% See with_selector/2. For the protocol kinds an unknown protocol name
    %% likewise yields the sentinel — `required_methods`/`conforming_classes`
    %% return [] for an unregistered protocol, not a validation error.
    case beamtalk_repl_params:nonempty_binary(Params, <<"class">>) of
        {ok, Cls} ->
            {ok, Atom} = beamtalk_repl_params:existing_atom_param(Cls, sentinel),
            {ok, {Kind, Atom}};
        error ->
            {error, with_class_error(Kind)}
    end.

-spec with_class_error(references | required_methods | conforming_classes | type_users) ->
    binary().
with_class_error(references) ->
    <<"`class` (non-empty string) is required for references">>;
with_class_error(type_users) ->
    <<"`class` (non-empty name of a type alias or a class) is required for type_users">>;
with_class_error(_ProtocolKind) ->
    <<"`class` (non-empty protocol name) is required for required_methods/conforming_classes">>.

-spec with_module(map()) -> {ok, {callers_of_native_module, atom()}} | {error, binary()}.
with_module(Params) ->
    %% See with_selector/2. A native module name that is not yet an atom (the
    %% module is not loaded) yields the sentinel — `callers_of_native_module`
    %% returns [] for it, not a validation error.
    case beamtalk_repl_params:nonempty_binary(Params, <<"module">>) of
        {ok, Mod} ->
            {ok, Atom} = beamtalk_repl_params:existing_atom_param(Mod, sentinel),
            {ok, {callers_of_native_module, Atom}};
        error ->
            {error,
                <<"`module` (non-empty native module name) is required for callers_of_native_module">>}
    end.

%% The site rows are already a JSON-shaped map of lists / binaries / integers /
%% booleans / null; the `{value, _}` op_result tag encodes them with identity so
%% term_to_json never sees them.
-spec sites_value([beamtalk_xref:site()]) -> map().
sites_value(Sites) ->
    Rows = [site_to_row(S) || S <- Sites],
    #{<<"sites">> => Rows}.

%% Native-caller rows reuse the senders/implementors site-row shape so
%% the IDE's existing popover/list renderer handles them unchanged —
%% clicking a row opens the calling `class>>method`. The `native_caller_row()`
%% already carries `owner`/`class_side`/`method`/`line`; we just attach the
%% source file + origin the renderer needs to open the method.
-spec native_callers_value([beamtalk_xref:native_caller_row()]) -> map().
native_callers_value(Rows) ->
    SiteRows = [native_caller_to_row(R) || R <- Rows],
    #{<<"sites">> => SiteRows}.

%% Fold the FFI callers and the `self delegate` callers into a
%% single caller list. Both are already de-duplicated within their own producer;
%% here we de-dup across the two by `{owner, class_side, method}` — a `self
%% delegate` method has no explicit FFI send, so a key collision is only
%% theoretical, but if one occurred we keep the earliest line (the same anchor
%% policy `beamtalk_xref:dedup_caller_rows/1` applies to FFI sites). The result is
%% sorted by `{owner, method}` for a stable, reproducible order in the UI / tests.
-spec merge_native_caller_rows(
    [beamtalk_xref:native_caller_row()], [beamtalk_xref:native_caller_row()]
) -> [beamtalk_xref:native_caller_row()].
merge_native_caller_rows(FfiRows, DelegateRows) ->
    Folded = lists:foldl(
        fun(#{owner := Owner, class_side := ClassSide, method := Method, line := Line} = Row, Acc) ->
            Key = {Owner, ClassSide, Method},
            case Acc of
                #{Key := #{line := ExistingLine}} when ExistingLine =< Line ->
                    Acc;
                _ ->
                    Acc#{Key => Row}
            end
        end,
        #{},
        FfiRows ++ DelegateRows
    ),
    lists:sort(
        fun(
            #{owner := O1, class_side := CS1, method := M1},
            #{owner := O2, class_side := CS2, method := M2}
        ) ->
            %% Sort on the full de-dup key so rows sharing `{owner, method}` across
            %% sides (instance delegate vs class-side FFI) keep a deterministic
            %% order rather than relying on `lists:sort/2`'s tie handling.
            {O1, CS1, M1} =< {O2, CS2, M2}
        end,
        maps:values(Folded)
    ).

-spec native_caller_to_row(beamtalk_xref:native_caller_row()) -> map().
native_caller_to_row(Row) ->
    #{
        owner := Owner,
        class_side := ClassSide,
        method := Method,
        line := Line
    } = Row,
    #{
        <<"class">> => atom_to_binary(Owner, utf8),
        <<"class_side">> => ClassSide,
        <<"method">> => atom_to_binary(Method, utf8),
        <<"line">> => Line,
        <<"source_file">> => beamtalk_repl_row:class_source_file(Owner),
        <<"source_origin">> => beamtalk_repl_row:source_origin_of(Owner)
    }.

-spec implementors_value([{atom(), boolean()}], atom()) -> map().
implementors_value(Pairs, Selector) ->
    Rows = [implementor_to_row(Cls, ClassSide, Selector) || {Cls, ClassSide} <- Pairs],
    #{<<"sites">> => Rows}.

%% Required-method rows mirror the implementor row shape so the IDE
%% reuses the same popover. The `method` is the required selector; `class` is the
%% owning protocol. `beamtalk_protocol_registry:required_methods/1` prefixes
%% class-side requirements with the literal `class ` (e.g. `'class fromString:'`),
%% which we strip to recover the bare selector and set `class_side => true` — so a
%% click navigates to the right (instance- vs class-side) Implementors.
-spec required_methods_value([atom()], atom()) -> map().
required_methods_value(Selectors, ProtocolName) ->
    Rows = [required_method_to_row(Sel, ProtocolName) || Sel <- Selectors],
    #{<<"sites">> => Rows}.

-spec required_method_to_row(atom(), atom()) -> map().
required_method_to_row(Selector, ProtocolName) ->
    {ClassSide, BareSelector} = split_class_side_selector(Selector),
    #{
        <<"class">> => atom_to_binary(ProtocolName, utf8),
        <<"class_side">> => ClassSide,
        <<"method">> => BareSelector,
        %% A protocol requirement has no defining source line — the row is
        %% navigable via its selector (→ Implementors), not via goto-definition.
        <<"line">> => null,
        <<"source_file">> => beamtalk_repl_row:class_source_file(ProtocolName),
        <<"source_origin">> => beamtalk_repl_row:source_origin_of(ProtocolName)
    }.

%% Split a required-method selector atom into `{ClassSide, BareSelectorBin}`.
%% Class-side requirements carry the `class ` prefix; everything else
%% is an instance-side selector.
-spec split_class_side_selector(atom()) -> {boolean(), binary()}.
split_class_side_selector(Selector) ->
    case atom_to_binary(Selector, utf8) of
        <<"class ", Bare/binary>> -> {true, Bare};
        Bin -> {false, Bin}
    end.

%% Conforming-class rows carry only a class name — clicking opens that
%% class in the System Browser / definition pane (not a method tab), so `method`
%% is `null` and `class_side` is `false`. The shape stays compatible with the
%% senders/implementors popover rows so the IDE's popover renderer is reused.
-spec conforming_classes_value([atom()], atom()) -> map().
conforming_classes_value(Classes, _ProtocolName) ->
    Rows = [conforming_class_to_row(Cls) || Cls <- Classes],
    #{<<"sites">> => Rows}.

-spec conforming_class_to_row(atom()) -> map().
conforming_class_to_row(Cls) ->
    #{
        <<"class">> => atom_to_binary(Cls, utf8),
        <<"class_side">> => false,
        <<"method">> => null,
        <<"line">> => null,
        <<"source_file">> => beamtalk_repl_row:class_source_file(Cls),
        <<"source_origin">> => beamtalk_repl_row:source_origin_of(Cls)
    }.

%% The fields, then the methods, of every class whose types name `Name`.
-spec type_users(atom()) -> [map()].
type_users(Name) ->
    lists:flatmap(
        fun(Class) -> field_users(Class, Name) ++ method_users(Class, Name) end,
        lists:sort(beamtalk_runtime_api:all_class_names())
    ).

-spec field_users(atom(), atom()) -> [map()].
field_users(Class, Name) ->
    maybe
        {ok, Module} ?= beamtalk_class_metadata:lookup_module(Class),
        {ok, #{field_types := Types}} ?= beamtalk_class_metadata:read_meta(Module),
        [
            (type_user_row(Class, false))#{
                <<"field">> => atom_to_binary(Field, utf8),
                <<"line">> => line_or_null(beamtalk_xref:state_var_line(Class, Field))
            }
         || {Field, Type} <- lists:sort(maps:to_list(Types)),
            beamtalk_meta_type:mentions(Type, Name)
        ]
    else
        _ -> []
    end.

-spec method_users(atom(), atom()) -> [map()].
method_users(Class, Name) ->
    [
        (type_user_row(Class, Side =:= class))#{
            <<"method">> => atom_to_binary(Selector, utf8),
            <<"line">> => beamtalk_repl_row:method_line(Class, Side =:= class, Selector)
        }
     || Side <- [instance, class],
        {Selector, #{info := #{} = Info}} <-
            lists:sort(
                maps:to_list(beamtalk_class_metadata:lookup_method_records(Class, Side))
            ),
        lists:any(
            fun(Type) -> beamtalk_meta_type:mentions(Type, Name) end,
            [maps:get(return_type, Info, none) | maps:get(param_types, Info, [])]
        ),
        not is_derived(Class, Side =:= class, Selector)
    ].

%% An accessor or constructor that the compiler made: its field is in the list.
-spec is_derived(atom(), boolean(), atom()) -> boolean().
is_derived(Class, ClassSide, Selector) ->
    case beamtalk_xref:method_info(Class, ClassSide, Selector) of
        #{source_status := synthetic} -> true;
        _ -> false
    end.

-spec line_or_null(pos_integer() | undefined) -> pos_integer() | null.
line_or_null(undefined) -> null;
line_or_null(Line) -> Line.

-spec type_user_row(atom(), boolean()) -> map().
type_user_row(Class, ClassSide) ->
    #{
        <<"class">> => atom_to_binary(Class, utf8),
        <<"class_side">> => ClassSide,
        <<"method">> => null,
        <<"field">> => null,
        <<"source_file">> => beamtalk_repl_row:class_source_file(Class),
        <<"source_origin">> => beamtalk_repl_row:source_origin_of(Class)
    }.

-spec site_to_row(beamtalk_xref:site()) -> map().
site_to_row(Site) ->
    #{
        owner := Owner,
        class_side := ClassSide,
        method := Method,
        line := Line
    } = Site,
    #{
        <<"class">> => atom_to_binary(Owner, utf8),
        <<"class_side">> => ClassSide,
        <<"method">> => atom_to_binary(Method, utf8),
        <<"line">> => Line,
        <<"source_file">> => beamtalk_repl_row:class_source_file(Owner),
        <<"source_origin">> => beamtalk_repl_row:source_origin_of(Owner)
    }.

-spec implementor_to_row(atom(), boolean(), atom()) -> map().
implementor_to_row(Cls, ClassSide, Selector) ->
    %% For implementors we also surface the line of the method definition
    %% within `Cls` — `beamtalk_xref:method_info/{3,2}` is not exposed today;
    %% the LSP consumer treats `method`/`line` as best-effort and
    %% falls back to "first line of the class file" when null.
    #{
        <<"class">> => atom_to_binary(Cls, utf8),
        <<"class_side">> => ClassSide,
        <<"method">> => atom_to_binary(Selector, utf8),
        <<"line">> => beamtalk_repl_row:method_line(Cls, ClassSide, Selector),
        <<"source_file">> => beamtalk_repl_row:class_source_file(Cls),
        <<"source_origin">> => beamtalk_repl_row:source_origin_of(Cls)
    }.
