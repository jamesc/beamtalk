%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_primitive).

%%% **DDD Context:** Object System Context

-moduledoc """
Primitive type dispatch and reflection.

Provides uniform dispatch and class identity for primitive types (integers,
strings, etc.) and tagged maps. Enables reflection like `42 class` → `'Integer'`.

See also: docs/internal/design-self-as-object.md Section 3.3
""".
%% BT-6181: the largest Integer `**` result, in bits (about 500 KB, under the VM bignum limit of about 4.19M bits).
-define(POWER_MAX_BITS, 4000000).

-export([
    reflected_responds_to/3,
    reflected_perform/4,
    class_of/1,
    ensure_class_module_loaded/2,
    string_from_binary/1,
    string_to_binary/1,
    power/2,
    deep_unwrap_strings/1,
    deep_tag_strings/1,
    class_of_object/1,
    canonical_class/1,
    class_of_object_by_name/1,
    send/3,
    responds_to/2,
    class_responds_to/2,
    class_name_to_module/1,
    class_name_from_tag/1,
    runtime_instance_method/2,
    builder_super_send/4,
    print_string/1,
    print_string/2,
    print_collection/2,
    symbol_literal/1,
    display_string/1,
    process_label/1,
    pid_label/1,
    block_label/1,
    is_object/1,
    is_utf8/1,
    ensure_utf8/1
]).

%% BT-4200: the conformance test pins the routing arms against the shared
%% fixture the compiler's sealed-dispatch exclusion set is checked against;
%% BT-4206: `proxy_routes/0` lets it enumerate every class-to-fixed-module
%% arm, so a new one fails the test until the fixture names it.
%% BT-4292: the special-selector sets the fixture's `special_selectors` name.
-ifdef(TEST).
-export([
    tagged_map_dispatch/1,
    proxy_routes/0,
    is_string_binary_shared_selector/1
]).
-endif.

%% The one selector a Value rejects with `immutable_value`; shared by
%% is_ivar_method/1 and the send_value_memoised/4 clause guard (BT-4984).
-define(IMMUTABLE_SLOT_SELECTOR, 'fieldAt:put:').
%% The per-process memo key of tagged_class_dispatch/1, also read by
%% send_value_memoised/4 (BT-4984).
-define(TAGGED_CLASS_MEMO_KEY(Class), {?MODULE, tagged_class_dispatch, Class}).
%% BT-5988: `{Gen, Module}` once `Module` was seen to export `dispatch/3` under
%% cache generation `Gen`; read by `send_value_memoised/4` with no probe.
-define(VALUE_DISPATCH_MEMO_KEY(Class), {?MODULE, value_dispatch, Class}).

%% The tagged-map classes `tagged_map_dispatch/1` routes to a fixed native
%% module instead of their class's own module. Every such route lives here:
%% this map is the one source the routing conformance test enumerates.
-define(PROXY_ROUTES, #{'ErlangModule' => beamtalk_erlang_proxy}).

-include("beamtalk.hrl").
-include("beamtalk_class_derived_cache.hrl").

%% BT-4984: the untyped-Value send short path is one call fewer inlined.
-compile({inline, [send_value_memoised/4]}).
%% BT-5988: a send to a primitive (Integer, String, ...) goes
%% send/3 -> dispatch_via_module/3 -> module_for_value/2 -> binary_or_string_module/2
%% -> module_for_value/1; the three small wrappers are inlined into it.
-compile({inline, [dispatch_via_module/3, module_for_value/2, binary_or_string_module/2]}).

%% Compiled stdlib modules are generated from Core Erlang, not .erl source.
% elp:fixme W0048 intentional suppression for dynamic dispatch
-dialyzer({nowarn_function, [send/3, responds_to/2]}).

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc """
True if `X` is a Beamtalk object (as opposed to a primitive term).

Returns `true` for value-type / tagged-collection instances (maps carrying the
`'$beamtalk_class'` key) and for actor and class objects
(`#beamtalk_object{}`). Primitives — numbers, atoms, binaries, bare pids,
tagged `String` terms, characters (integers), lists, and plain (untagged)
maps — return `false`. Used, for example, to tell a `Dictionary` (an
untagged map) from a value-type instance (a tagged map).

The comparison-operator codegen guard does *not* use this: it inlines a
kind test (`is_number` → bare BIF, everything else → dispatch; a declared
`String` is tested with the `String` tag, BT-5261), so that non-object
primitives such as `nil` or a raw binary raise `does_not_understand` instead
of being silently term-ordered (BT-3924).
""".
-spec is_object(term()) -> boolean().
is_object(X) when is_map(X) ->
    is_map_key(?BT_CLASS_TAG_KEY, X);
is_object(#beamtalk_object{}) ->
    true;
is_object(_) ->
    false.

-doc """
Determine the Beamtalk class of any value.

Class is construction type (BT-4170): a `String` is the tagged term
`{beamtalk_string, Bin}` (see `string_from_binary/1`), while a bare BEAM
`binary()` is always a `Binary` — no UTF-8 sniffing. A raw binary carries
no text/bytes tag, so bytes are the default: text must be constructed
through a validating boundary (`asString`, `check_utf8/1` +
`string_from_binary/1`, `coerce_charlist_result/1`) before it dispatches
as `String`.
""".
-spec class_of(term()) -> atom().
class_of(X) when is_integer(X) -> 'Integer';
class_of(X) when is_float(X) -> 'Float';
class_of({beamtalk_string, _}) ->
    'String';
class_of(X) when is_binary(X) ->
    'Binary';
class_of(X) when is_bitstring(X) ->
    %% ADR 0141 (BT-4139): a bitstring whose bit size is a multiple of 8 is
    %% a binary (the arm above); any other bitstring is a `Bitstring`. The
    %% class follows the value's shape, as in Erlang — no tag.
    'Bitstring';
class_of(true) ->
    'True';
class_of(false) ->
    'False';
class_of(nil) ->
    'UndefinedObject';
class_of(X) when is_function(X) -> 'Block';
class_of(X) when is_atom(X) -> 'Symbol';
class_of(X) when is_list(X) -> 'List';
class_of(X) when is_map(X) ->
    beamtalk_tagged_map:class_of(X, 'Dictionary');
class_of(X) when is_tuple(X), tuple_size(X) >= 2, element(1, X) =:= beamtalk_object ->
    % Extract class field from #beamtalk_object{}
    element(2, X);
class_of(X) when ?IS_CLASS_OBJECT(X) ->
    % A class object's class is its metaclass, named by the opaque class-side
    % key (`'Foo class'`), as before ADR 0158 D2 moved the tag into the tuple.
    beamtalk_class_registry:class_object_tag(beamtalk_class_object:name(X));
class_of(X) when ?IS_METACLASS_OBJECT(X) ->
    'Metaclass';
class_of(X) when is_tuple(X), tuple_size(X) =:= 4, element(1, X) =:= beamtalk_supervisor ->
    % Extract class name from {beamtalk_supervisor, ClassName, Module, Pid}
    element(2, X);
class_of({beamtalk_future, Pid}) when is_pid(Pid) ->
    %% An FFI future handle (BT-5909) is its own class, not a 2-Tuple (BT-5973).
    'Future';
class_of(X) when is_tuple(X) -> 'Tuple';
class_of(X) when is_pid(X) -> 'Pid';
class_of(X) when is_port(X) -> 'Port';
class_of(X) when is_reference(X) -> 'Reference';
class_of(_) ->
    'Object'.

-doc """
Construct a `String` value from a binary (BT-4170).

This is the single authority for the `String` runtime representation:
the tagged term `{beamtalk_string, Bin}`. A bare `binary()` is a
`Binary`, so every native text boundary (Json/Yaml/HTTP/File leaves,
`coerce_charlist_result/1`, `asString` success) routes validated text
through here instead of passing raw binaries through.

TRUSTED: the bytes are wrapped as-is, with no UTF-8 validation (many
call sites — string BIF results, charlist conversions — already hold
validated text, so re-validating would double the scans). Callers must
establish validity first, e.g. via `beamtalk_binary:check_utf8/1` or
`is_utf8/1`. Wrapping invalid bytes builds a `String` whose grapheme
operations fail later, far from the boundary that lied.
""".
-spec string_from_binary(binary()) -> {beamtalk_string, binary()}.
string_from_binary(Bin) when is_binary(Bin) ->
    {beamtalk_string, Bin};
string_from_binary(_) ->
    beamtalk_error:raise_type_error(
        'String', string_from_binary, <<"Expected a binary to wrap as String">>
    ).

-doc """
`Base ** Exponent` / `Base raisedTo: Exponent` for `Integer` and `Float` (BT-6181).

The one implementation behind every lowering of `**` and `raisedTo:`. Answers
an exact `Integer` (arbitrary precision) when both operands are Integers and
the exponent is non-negative (`2 ** 10` is `1024`, `3 ** 40` is
`12157665459056928801`), and a `Float` otherwise (`2 ** -1` is `0.5`,
`2.5 ** 2` is `6.25`, `2 ** 0.5` is `1.4142135623730951`); the result is never
truncated. Raises `type_error` for a non-number operand, for a negative base
with a fractional exponent, for zero to a negative exponent, for an Integer
result too large to build (roughly over 4 million bits), and for a Float result outside
the Float range.
""".
-spec power(number(), number()) -> number().
power(Base, Exp) when is_integer(Base), is_integer(Exp), Exp >= 0 ->
    %% Exact: bignum arithmetic, so `3 ** 40` and `10 ** 400` are right.
    %% Bases 0, 1 and -1 never grow; for any other base the result has about
    %% `Exp * bit_length(Base)` bits, so a huge exponent is refused up front
    %% rather than allocating until the VM's bignum limit.
    case abs(Base) =< 1 orelse Exp * bit_length(abs(Base)) =< ?POWER_MAX_BITS of
        true ->
            integer_power(Base, Exp);
        false ->
            beamtalk_error:raise_type_error(
                'Number', '**', <<"The result is too large">>
            )
    end;
power(Base, Exp) when is_number(Base), is_number(Exp) ->
    try
        math:pow(float(Base), float(Exp))
    catch
        error:badarg ->
            %% `float/1` on an Integer outside the Float range.
            beamtalk_error:raise_type_error(
                'Number', '**', <<"The result is outside the Float range">>
            );
        error:badarith when Base == 0, Exp < 0 ->
            beamtalk_error:raise_type_error(
                'Number', '**', <<"Zero cannot be raised to a negative exponent">>
            );
        error:badarith when Base < 0, Exp /= trunc(Exp) ->
            beamtalk_error:raise_type_error(
                'Number',
                '**',
                <<"A negative base cannot be raised to a fractional exponent">>
            );
        error:badarith ->
            beamtalk_error:raise_type_error(
                'Number', '**', <<"The result is outside the Float range">>
            )
    end;
power(_Base, _Exp) ->
    beamtalk_error:raise_type_error('Number', '**', <<"Expected a Number">>).

%% Exact bit length in one linear pass (the byte size of the unsigned encoding,
%% plus the bits used in the top byte); a shift loop would be quadratic.
-spec bit_length(pos_integer()) -> pos_integer().
bit_length(N) ->
    Bin = binary:encode_unsigned(N),
    8 * (byte_size(Bin) - 1) + top_byte_bits(binary:first(Bin), 0).

-spec top_byte_bits(non_neg_integer(), non_neg_integer()) -> non_neg_integer().
top_byte_bits(0, Acc) -> Acc;
top_byte_bits(B, Acc) -> top_byte_bits(B bsr 1, Acc + 1).

-spec integer_power(integer(), non_neg_integer()) -> integer().
integer_power(_Base, 0) ->
    1;
integer_power(Base, Exp) when Exp rem 2 =:= 0 ->
    Half = integer_power(Base, Exp div 2),
    Half * Half;
integer_power(Base, Exp) ->
    Base * integer_power(Base, Exp - 1).

-doc """
Unwrap a `String` value to its raw bytes (BT-4170).

Strict: only the `{beamtalk_string, Bin}` representation is accepted. A
bare binary is a `Binary`, not a `String` (downcasting needs `asString`),
so it raises `type_error` rather than passing through — passing it
through would silently treat bytes as text.
""".
-spec string_to_binary({beamtalk_string, binary()}) -> binary().
string_to_binary({beamtalk_string, Bin}) when is_binary(Bin) ->
    Bin;
string_to_binary(X) when is_binary(X) ->
    beamtalk_error:raise_type_error(
        'String',
        string_to_binary,
        <<"Expected a String; bare binaries are Binary; convert with asString">>
    );
string_to_binary(_) ->
    beamtalk_error:raise_type_error(
        'String', string_to_binary, <<"Expected a String">>
    ).

-doc """
Deep-unwrap tagged `String` terms anywhere inside a term (BT-4170).

Recurses into lists (including improper tails), tuples and maps (keys
and values), unwrapping every `{beamtalk_string, Bin}` to its raw
bytes. Funs, pids, ports, references and corrupt tags pass through
untouched. Shared by the stock-mode FFI retry path (nested `String`
args) and both `fromIolist:` implementations (`String` elements in
iodata — tuples and maps cannot occur there, so those arms simply
never fire for them).
""".
-spec deep_unwrap_strings(term()) -> term().
deep_unwrap_strings({beamtalk_string, Bin}) when is_binary(Bin) ->
    Bin;
deep_unwrap_strings([H | T]) ->
    [deep_unwrap_strings(H) | deep_unwrap_strings(T)];
deep_unwrap_strings([]) ->
    [];
deep_unwrap_strings(Tuple) when is_tuple(Tuple) ->
    list_to_tuple([deep_unwrap_strings(E) || E <- tuple_to_list(Tuple)]);
deep_unwrap_strings(Map) when is_map(Map) ->
    maps:from_list([
        {deep_unwrap_strings(K), deep_unwrap_strings(V)}
     || {K, V} <- maps:to_list(Map)
    ]);
deep_unwrap_strings(Other) ->
    Other.

-doc """
Tag every bare binary in `Term` (keys and values, recursing through lists,
tuples and maps) as a `String` — the inverse of `deep_unwrap_strings/1`
(BT-4173). Already-tagged values pass through untouched, as do atoms,
numbers, booleans, pids and references.

Only for diagnostic/wire-shaped *text* (browse results, trace maps): never
apply to terms that may carry byte payloads — those would mistag as `String`.
""".
-spec deep_tag_strings(term()) -> term().
deep_tag_strings({beamtalk_string, _} = Tagged) ->
    Tagged;
deep_tag_strings(Bin) when is_binary(Bin) ->
    string_from_binary(Bin);
deep_tag_strings([H | T]) ->
    [deep_tag_strings(H) | deep_tag_strings(T)];
deep_tag_strings([]) ->
    [];
deep_tag_strings(Tuple) when is_tuple(Tuple) ->
    list_to_tuple([deep_tag_strings(E) || E <- tuple_to_list(Tuple)]);
deep_tag_strings(Map) when is_map(Map) ->
    maps:from_list([
        {deep_tag_strings(K), deep_tag_strings(V)}
     || {K, V} <- maps:to_list(Map)
    ]);
deep_tag_strings(Other) ->
    Other.

-doc """
Return the class of any value as a first-class class object.

ADR 0036: For class objects (`{'$beamtalk_class', Name}`) returns a real
metaclass object (`{'$beamtalk_metaclass', Name}`) instead of the sentinel
atom 'Metaclass'. For metaclass objects, returns the same struct (idempotent) to
enable the self-grounding invariant: `Metaclass class class == Metaclass class`.
""".
-spec class_of_object(term()) -> tuple() | atom().
class_of_object(Meta) when ?IS_METACLASS_OBJECT(Meta) ->
    %% ADR 0036 self-grounding: class of a metaclass object is itself (idempotent).
    %% This ensures `Metaclass class class == Metaclass class` holds via structural
    %% equality.
    Meta;
class_of_object(Class) when ?IS_CLASS_OBJECT(Class) ->
    %% ADR 0036: class of a class object → real metaclass object (same name).
    beamtalk_class_object:to_meta(Class);
class_of_object(#beamtalk_object{class = ClassName}) ->
    class_of_object_inner(ClassName);
class_of_object(X) ->
    ClassName = class_of(X),
    class_of_object_inner(ClassName).

-doc "Helper to construct class object from class name.".
class_of_object_inner(ClassName) ->
    class_of_object_by_name(ClassName).

-doc """
Return a class object given a class name atom.

The class object is memoised in `beamtalk_class_derived_cache` with the class
process it was derived from (`{class_object, Name}`, shared with
`beamtalk_behaviour_intrinsics`): a warm call is one counter read, one ETS
read and a liveness check on the cached pid.

Every metadata write (load, hot reload / redefinition, removal) flushes
the cache, and a hit whose pid has died without one (an untrappable kill
runs no `terminate/2`, so no row is deleted) is re-derived instead of
served — pids are never reused within a node, so a live cached pid is
still the class.
""".
-spec class_of_object_by_name(atom()) -> tuple() | atom().
class_of_object_by_name(ClassName) ->
    case canonical_class(ClassName) of
        {ClassObj, _Pid} -> ClassObj;
        undefined -> ClassName
    end.

-doc """
The class object of the class `ClassName` and the live process the class has now, or
`undefined` when no such class is registered. The one memo behind
`class_of_object_by_name/1` and `isKindOf:` (`beamtalk_behaviour_intrinsics`).
""".
-spec canonical_class(atom()) -> {beamtalk_class_object:class_object(), pid()} | undefined.
canonical_class(ClassName) ->
    beamtalk_class_derived_cache:fetch(
        {class_object, ClassName},
        fun() -> resolve_class_object(ClassName) end,
        fun valid_class_object/1
    ).

-doc """
Uncached derivation behind `canonical_class/1`.

Resolves the module via the `beamtalk_class_metadata` ETS table
(populated unconditionally alongside the class's own identity at
init/reload) rather than `beamtalk_object_class:module_name/1`'s
`gen_server:call(Pid,
module_name)`. `class_of_object`/`class` is reachable from *any* value —
including one constructed via `self new` inside a block that ADR 0109
runs in a different class's process. If that different class was itself
synchronously invoked by `ClassName`'s own process (e.g. `ClassName`
called `otherClass someBlockTakingMethod: [...]` and the block does `self
new class`), a `gen_server:call` back to `ClassName`'s pid here deadlocks:
`ClassName`'s process is blocked waiting on the very process now trying to
call it back. This is a different shape from the guarded direct-self-call
case (`ClassPid =:= self()`) — here the two pids differ,
so no existing check catches it. The metadata-table read sidesteps the
problem entirely: no message send, so no cycle to deadlock on. A class whose
process is registered but has no metadata row (a first start before `init/1`
publishes it) is no class yet (BT-6484): `ensure_class/1` answers `undefined`.
A row removed between `ensure_class/1` and the read answers the class object,
uncached.

Only answers for a registered class (one with a metadata row) are cached,
so probing arbitrary names cannot grow the table.
""".
-spec resolve_class_object(atom()) ->
    {cache | nocache, {beamtalk_class_object:class_object(), pid()} | undefined}.
resolve_class_object(ClassName) ->
    case beamtalk_class_registry:ensure_class(ClassName) of
        undefined ->
            {nocache, undefined};
        Pid when is_pid(Pid) ->
            %% The class object carries no module (ADR 0158 D2); the cache still
            %% holds only a registered class (one with a metadata row).
            case beamtalk_class_metadata:lookup_module(ClassName) of
                {ok, _Module} ->
                    {cache, {beamtalk_class_object:new(ClassName), Pid}};
                not_found ->
                    {nocache, {beamtalk_class_object:new(ClassName), Pid}}
            end
    end.

-doc """
Whether a cached `canonical_class/1` answer is still current.

Only class objects are ever cached (unregistered names answer `nocache`),
and a cached pid that is still alive is still the class — anything that
moves the class to a new pid or module (restart, reload, redefinition,
removal) either rewrites the metadata row (flushing the cache) or kills
the old pid. Anything else forces a re-derive.
""".
-spec valid_class_object(term()) -> boolean().
valid_class_object({_ClassObj, Pid}) when is_pid(Pid) ->
    is_process_alive(Pid);
valid_class_object(_) ->
    false.

%% BT-6247: the source literal for symbol `Name` — bare (`#foo`, `#at:put:`,
%% `#+`) when the lexer reads that spelling back as the same one symbol token,
%% otherwise quoted with `'` doubled (`#'foo bar'`). The rule is checked against
%% the lexer by the shared fixture `symbol_spelling_conformance.json`, asserted
%% from `beamtalk_primitive_tests` and from the Rust lexer tests.
-spec symbol_literal(binary()) -> binary().
symbol_literal(Name) ->
    case symbol_reads_back_bare(Name) of
        true -> <<"#", Name/binary>>;
        false -> <<"#'", (binary:replace(Name, <<"'">>, <<"''">>, [global]))/binary, "'">>
    end.

-spec symbol_reads_back_bare(binary()) -> boolean().
symbol_reads_back_bare(<<C, _/binary>> = Name) when
    (C >= $a andalso C =< $z); (C >= $A andalso C =< $Z); C =:= $_
->
    sym_ident(Name);
symbol_reads_back_bare(<<>>) ->
    false;
symbol_reads_back_bare(Name) ->
    %% Binary-operator symbol: every character is a binary-selector character.
    lists:all(fun(C) -> lists:member(C, "+-*/<>=~%&?,\\") end, binary_to_list(Name)).

%% identifier, then an optional keyword tail: `foo`, `foo:`, `at:put:`, `a:b`.
sym_ident(Bin) ->
    sym_after_ident(sym_skip_ident(Bin)).

sym_skip_ident(<<C, Rest/binary>>) when
    (C >= $a andalso C =< $z);
    (C >= $A andalso C =< $Z);
    (C >= $0 andalso C =< $9);
    C =:= $_
->
    sym_skip_ident(Rest);
sym_skip_ident(Rest) ->
    Rest.

sym_after_ident(<<>>) -> true;
sym_after_ident(<<$:, Rest/binary>>) -> sym_keyword_tail(Rest);
sym_after_ident(_) -> false.

sym_keyword_tail(<<>>) ->
    true;
sym_keyword_tail(<<C, _/binary>> = Bin) when
    (C >= $a andalso C =< $z); (C >= $A andalso C =< $Z); C =:= $_
->
    sym_after_ident(sym_skip_ident(Bin));
sym_keyword_tail(_) ->
    false.

-doc "Render `Name(e1, e2, ...)` with each element's `printString`.".
-spec print_collection(binary(), [term()]) -> binary().
print_collection(Name, Elems) ->
    print_enclosed(<<Name/binary, "(">>, Elems, <<")">>, infinity).

-spec print_enclosed(binary(), [term()], binary(), beamtalk_list_shape:limit()) -> binary().
print_enclosed(Open, Elems, Close, Max) ->
    Left = beamtalk_list_shape:shrink(Max, byte_size(Open)),
    iolist_to_binary([
        Open, beamtalk_list_shape:render_elements(Elems, fun print_string/2, Left), Close
    ]).

-doc """
Return the printString representation of any value.

Strings are quoted (developer representation), symbols use the `#` prefix and
are quoted (`#'foo bar'`) when the bare spelling would not read back as the
same symbol, so the display pastes back as a literal (BT-6247).
""".
-spec print_string(term()) -> binary().
print_string(X) ->
    print_string(X, infinity).

-doc """
`print_string/1` for a caller that shows only the first `Max` bytes: the whole
text if it has at most `Max` bytes, else a longer text with the same first `Max`
bytes, which the caller has to cut. A collection renders no more elements once
`Max` is spent, so the caller's length cap bounds the work too (BT-6818).

A class's own `printString` runs in full; it does not know the limit, except
`Result`'s and `Bag`'s, which are handed it. The keys of a Dictionary are the
other exception to the bound: they decide its order, so every key is rendered,
each up to the whole of `Max`, and keys nested in keys multiply that work.
""".
-spec print_string(term(), beamtalk_list_shape:limit()) -> binary().
print_string(X, _Max) when is_integer(X) -> erlang:integer_to_binary(X);
print_string(X, _Max) when is_float(X) -> erlang:float_to_binary(X, [short]);
print_string({beamtalk_string, Bin}, _Max) when is_binary(Bin) ->
    iolist_to_binary([$", escape_string_content(Bin), $"]);
print_string(X, _Max) when is_binary(X) ->
    %% A bare binary is a Binary (BT-4170): render it the way `Binary
    %% printString` does — quoted when the bytes happen to be valid UTF-8,
    %% hex otherwise. The content check stays (rendering is inherently
    %% content-based); dispatch no longer consults it.
    case is_utf8(X) of
        true ->
            iolist_to_binary([$", escape_string_content(X), $"]);
        false ->
            %% Embedding non-UTF-8 bytes raw produces an invalid-UTF-8
            %% result that later blows up anything expecting text
            %% (json:encode/1, logger, …).
            binary_hex_print_string(X)
    end;
print_string(X, _Max) when is_bitstring(X) ->
    bitstring_print_string(X);
print_string(true, _Max) ->
    <<"true">>;
print_string(false, _Max) ->
    <<"false">>;
print_string(nil, _Max) ->
    <<"nil">>;
print_string(X, _Max) when is_atom(X) ->
    symbol_literal(erlang:atom_to_binary(X, utf8));
print_string(X, Max) when is_list(X) ->
    %% An improper list prints its tail, `#(1 | 2)` (BT-6740).
    beamtalk_value_print:with_scope(fun() ->
        iolist_to_binary(beamtalk_list_shape:render(X, fun print_string/2, Max))
    end);
print_string(X, _Max) when ?IS_CLASS_OBJECT(X); ?IS_METACLASS_OBJECT(X) ->
    beamtalk_class_object:label(X);
print_string(#beamtalk_object{} = Obj, _Max) ->
    %% ADR 0094: live actor instances render kind-headed and positional,
    %% e.g. `Actor(Counter, 0.123.0)`. Derived directly from the tuple.
    process_label(Obj);
print_string(X, Max) when is_map(X) ->
    beamtalk_value_print:with_scope(fun() -> print_string_map(X, Max) end);
print_string(#beamtalk_error{} = Error, _Max) ->
    iolist_to_binary(beamtalk_error:format(Error));
print_string({beamtalk_supervisor, _, _, _} = Sup, _Max) ->
    %% Supervisors have no #beamtalk_object{} wrapper, so without this
    %% clause they fell into the generic is_tuple/1 clause below and printed as
    %% a raw Erlang tuple instead of the ADR 0094 kind-headed label — e.g. when
    %% a supervisor appears nested inside a collection being printed (printString
    %% dispatch on the supervisor itself is handled separately, in
    %% beamtalk_dispatch:invoke_runtime_fun/5).
    process_label(Sup);
print_string({beamtalk_future, Pid}, _Max) when is_pid(Pid) ->
    %% BT-5973: an FFI future handle prints as a Future, not a raw tuple.
    <<"#Future<", (identity_inner(Pid))/binary, ">">>;
print_string(X, _Max) when is_function(X) ->
    %% Without this clause, a Block nested inside a collection (whose
    %% elements are printed via direct recursion, not message dispatch — see
    %% print_string/2's is_list/1 and print_string_map/2's 'Array' clauses)
    %% fell into the ~p catch-all and rendered as a raw `#Fun<...>`, diverging
    %% from block_label/1's `Block/N` convention.
    block_label(X);
print_string(X, Max) when is_tuple(X) ->
    beamtalk_value_print:with_scope(fun() ->
        print_enclosed(<<"{">>, tuple_to_list(X), <<"}">>, Max)
    end);
print_string(X, _Max) when is_pid(X) -> beamtalk_opaque_ops:pid_to_string(X);
print_string(X, _Max) when is_port(X) -> beamtalk_opaque_ops:port_to_string(X);
print_string(X, _Max) when is_reference(X) -> beamtalk_opaque_ops:ref_to_string(X);
print_string(X, _Max) ->
    beamtalk_error:term_text(X).

-doc """
Format tagged maps for display, under the contract of `print_string/2`.
""".
-spec print_string_map(map(), beamtalk_list_shape:limit()) -> binary().
print_string_map(X, Max) ->
    case beamtalk_tagged_map:class_of(X) of
        'Set' ->
            print_enclosed(<<"Set(">>, beamtalk_set:elements(X), <<")">>, Max);
        'Array' ->
            print_enclosed(<<"#[">>, beamtalk_tagged_map:array_to_list(X), <<"]">>, Max);
        'Stream' ->
            maps:get(description, X);
        'CompiledMethod' ->
            %% BT-4173: dispatched printString answers a String — unwrap to
            %% bytes (this renderer's contract is `-> binary()`).
            beamtalk_text:to_binary(
                beamtalk_compiled_method_ops:dispatch('printString', [], X)
            );
        'ErlangModule' ->
            beamtalk_text:to_binary(beamtalk_erlang_proxy:dispatch('printString', [], X));
        undefined ->
            PlainMap = maps:remove(?BT_CLASS_TAG_KEY, X),
            Left = beamtalk_list_shape:shrink(Max, 2),
            iolist_to_binary([<<"#{">>, print_pairs(PlainMap, Left), <<"}">>]);
        Class ->
            case beamtalk_value_print:override(Class) of
                none ->
                    print_default(X, Class, Max);
                stdlib when Max =/= infinity ->
                    print_override(X, Class, Max);
                _ ->
                    %% An override (e.g. Package>>printString, or an Error
                    %% subclass's, BT-6571) is honoured, bounded, and never
                    %% raises into the text around it (BT-6787).
                    beamtalk_value_print:render(X, Class)
            end
    end.

%% A stdlib override, with a limit to hand on. `Result` and `Bag` are given it,
%% so that what they hold is not rendered past it (BT-6832). They are not sent
%% the message, and not walked for user code first, which takes as long as
%% printing all they hold: each value in them is judged when its turn comes.
%% A failure still elides the whole, as `beamtalk_value_print:render/2` does.
-spec print_override(map(), atom(), non_neg_integer() | neg_integer()) -> binary().
print_override(X, Class, Max) ->
    {ok, Owner, _Module} = beamtalk_dispatch:method_owner(Class, 'printString'),
    case lists:member(Owner, beamtalk_container_print:containers()) of
        true ->
            try
                beamtalk_container_print:text(Owner, X, Max)
            catch
                _:_ -> beamtalk_value_print:elided(Class)
            end;
        false ->
            beamtalk_value_print:render(X, Class)
    end.

%% `Value`'s own `printString` is the structural renderer, called here with what
%% is left; its own cap would let every nested collection start afresh. Any other
%% default (`Object`'s, or that of a class that is not registered) is sent.
-spec print_default(map(), atom(), beamtalk_list_shape:limit()) -> binary().
print_default(X, Class, Max) ->
    case beamtalk_dispatch:method_owner(Class, 'printString') of
        {ok, 'Value', _Module} when Max =/= infinity ->
            beamtalk_object_printer:structural_from_state(X, Max);
        _ ->
            beamtalk_text:to_binary(send_map(X, 'printString', []))
    end.

%% The `key => value` pairs of a Dictionary, in the order of their texts. The
%% keys decide that order, so each key is rendered, but a value only when its
%% turn comes and there is room for it.
-spec print_pairs(map(), beamtalk_list_shape:limit()) -> iodata().
print_pairs(_Map, Max) when Max < 0 ->
    [];
print_pairs(Map, Max) ->
    Labels = [{<<(print_string(K, Max))/binary, " => ">>, V} || K := V <- Map],
    Sorted = lists:sort(fun({A, _}, {B, _}) -> A =< B end, Labels),
    print_sorted_pairs(Sorted, Max).

-spec print_sorted_pairs([{binary(), term()}], beamtalk_list_shape:limit()) -> iodata().
print_sorted_pairs(Pairs, Max) when Pairs =:= []; Max < 0 ->
    [];
print_sorted_pairs([{Label, _} | _] = Pairs, Max) ->
    %% Keys that print alike, such as a String and a Binary of the same bytes,
    %% leave the order to the values.
    Size = byte_size(Label),
    {Alike, Rest} = lists:splitwith(
        fun({Other, _}) -> binary:longest_common_prefix([Label, Other]) =:= Size end, Pairs
    ),
    Texts = lists:sort([
        <<L/binary,
            (print_string(V, max(0, beamtalk_list_shape:shrink(Max, byte_size(L)))))/binary>>
     || {L, V} <- Alike
    ]),
    Left = beamtalk_list_shape:shrink(Max, iolist_size(Texts) + 2 * length(Texts)),
    case Rest of
        [] -> lists:join(<<", ">>, Texts);
        _ -> [lists:join(<<", ">>, Texts), <<", ">> | print_sorted_pairs(Rest, Left)]
    end.

-doc """
Return the displayString representation of any value.

Strings are returned as-is (no surrounding quotes), symbols without
the `#` prefix. This is the user-facing representation suitable for
`Transcript show:` and string interpolation.
""".
-spec display_string(term()) -> binary().
display_string({beamtalk_string, _} = X) ->
    display_string_1(X);
display_string(#beamtalk_object{} = X) ->
    %% A single actor gains nothing from a shared budget.
    display_string_1(X);
display_string(X) when is_list(X); is_tuple(X); is_map(X) ->
    %% BT-5894: one shared render budget for every actor nested in X.
    beamtalk_actor_print:with_budget(fun() ->
        beamtalk_value_print:with_scope(fun() -> display_string_1(X) end)
    end);
display_string(X) ->
    display_string_1(X).

-spec display_string_1(term()) -> binary().
display_string_1(X) when is_integer(X) -> erlang:integer_to_binary(X);
display_string_1(X) when is_float(X) -> erlang:float_to_binary(X, [short]);
display_string_1({beamtalk_string, Bin}) when is_binary(Bin) ->
    %% Trusted: a String holds valid UTF-8 by construction (boundaries
    %% validate; only asStringUnchecked can smuggle invalid bytes in, and
    %% that is explicitly the caller's responsibility). Downstream
    %% rendering barriers (term_to_json, test error_text) re-check.
    Bin;
display_string_1(X) when is_binary(X) ->
    case unicode:characters_to_binary(X) of
        Utf8 when is_binary(Utf8) -> Utf8;
        _ -> beamtalk_error:term_text(X)
    end;
display_string_1(X) when is_bitstring(X) ->
    bitstring_print_string(X);
display_string_1(true) ->
    <<"true">>;
display_string_1(false) ->
    <<"false">>;
display_string_1(nil) ->
    <<"nil">>;
display_string_1(X) when is_atom(X) -> erlang:atom_to_binary(X, utf8);
display_string_1(X) when is_list(X) ->
    %% An improper list prints its tail, `#(1 | 2)` (BT-6740).
    iolist_to_binary(beamtalk_list_shape:render(X, fun display_element/1));
display_string_1(X) when ?IS_CLASS_OBJECT(X); ?IS_METACLASS_OBJECT(X) ->
    beamtalk_class_object:label(X);
display_string_1(#beamtalk_object{} = Obj) ->
    %% ADR 0094: displayString for actors delegates to printString;
    %% BT-5894: an override is honoured, bounded, label on failure.
    beamtalk_actor_print:render(Obj);
display_string_1(X) when is_map(X) ->
    beamtalk_tagged_map:format_for_display(X);
display_string_1({beamtalk_supervisor, _, _, _} = Sup) ->
    %% See the matching print_string/1 clause.
    process_label(Sup);
display_string_1({beamtalk_future, Pid} = Future) when is_pid(Pid) ->
    %% See the matching print_string/1 clause (BT-6887).
    print_string(Future);
display_string_1(X) when is_function(X) ->
    %% See the matching print_string/1 clause.
    block_label(X);
display_string_1(X) when is_tuple(X) ->
    %% This clause was missing entirely (unlike print_string/1's),
    %% so a plain tuple fell into the ~p catch-all below instead of recursing
    %% with display_string/1 (no quotes on nested strings, matching the rest
    %% of this function's contract).
    Elements = tuple_to_list(X),
    iolist_to_binary([<<"{">>, lists:join(<<", ">>, [display_element(E) || E <- Elements]), <<"}">>]);
display_string_1(X) when is_pid(X) ->
    %% This clause was missing entirely (unlike print_string/1's),
    %% so a raw pid fell into the ~p catch-all below and rendered as the bare
    %% Erlang `<0.123.0>` instead of `#Pid<0.123.0>`.
    beamtalk_opaque_ops:pid_to_string(X);
display_string_1(X) when is_port(X) -> beamtalk_opaque_ops:port_to_string(X);
display_string_1(X) when is_reference(X) -> beamtalk_opaque_ops:ref_to_string(X);
display_string_1(X) ->
    beamtalk_error:term_text(X).

%% An element of a displayed list or tuple: a value object's `displayString` is
%% bounded and cannot raise into the text around it (BT-6787).
-spec display_element(term()) -> binary().
display_element(E) ->
    case beamtalk_tagged_map:class_of(E) of
        undefined ->
            display_string(E);
        Class when Class =:= 'Array'; Class =:= 'Set' ->
            %% Printed here, with each element bounded by itself. A bound on the
            %% whole container would cut a large one short.
            print_string(E);
        _ ->
            beamtalk_value_print:render_display(E)
    end.

-doc """
Render the kind-headed, positional label for a live process (ADR 0094).

Returns `Actor(ClassName, pid)` for actor instances and
`Supervisor(ClassName, pid)` / `DynamicSupervisor(ClassName, pid)` for
supervisors, with the kind head determined by ancestry. The label is derived
**directly from the tuple** — no message is sent to the process — so it is
safe to use as the timeout/dead-process fallback for a wedged actor.

The kind words `Actor`, `Supervisor`, and `DynamicSupervisor` are reserved and
must not be shadowed by user `Value` classes (validation tracked as follow-up).
""".
-spec process_label(#beamtalk_object{} | tuple()) -> binary().
process_label(#beamtalk_object{class = ClassName, pid = Identity}) ->
    iolist_to_binary([
        <<"Actor(">>, atom_to_binary(ClassName, utf8), <<", ">>, identity_inner(Identity), <<")">>
    ]);
process_label({beamtalk_supervisor, ClassName, _Module, Pid}) ->
    Head =
        try beamtalk_class_registry:inherits_from(ClassName, 'DynamicSupervisor') of
            true -> <<"DynamicSupervisor(">>;
            _ -> <<"Supervisor(">>
        catch
            _:_ -> <<"Supervisor(">>
        end,
    iolist_to_binary([
        Head, atom_to_binary(ClassName, utf8), <<", ">>, identity_inner(Pid), <<")">>
    ]).

-doc """
Format a process identity slot as the inner `X.Y.Z` form (no `#Pid<...>`).

Handles raw pids, ADR 0079 name-resolving proxies (`{registered, Name}`),
ADR 0126 §3 node-qualified proxies (`{registered, Name, Node}`), and ADR
0126 §4 cluster-unique `scope: #global` proxies (`{global, Name}`),
falling back defensively so the formatter never crashes on a malformed slot.
""".
-spec identity_inner(term()) -> binary().
identity_inner(Pid) when is_pid(Pid) ->
    List = erlang:pid_to_list(Pid),
    %% erlang:pid_to_list/1 returns "<X.Y.Z>"; strip the angle brackets.
    list_to_binary(lists:sublist(List, 2, length(List) - 2));
identity_inner({registered, Name}) when is_atom(Name) ->
    iolist_to_binary([<<"registered, ">>, atom_to_binary(Name, utf8)]);
identity_inner({registered, Name, Node}) when is_atom(Name), is_atom(Node) ->
    iolist_to_binary([
        <<"registered, ">>, atom_to_binary(Name, utf8), <<"@">>, atom_to_binary(Node, utf8)
    ]);
identity_inner({global, Name}) when is_atom(Name) ->
    iolist_to_binary([<<"global, ">>, atom_to_binary(Name, utf8)]);
identity_inner(Other) ->
    beamtalk_error:term_text(Other).

-doc """
`Block/N` label for a bare fun, `N` being its arity.

The single canonical algorithm shared by `print_string/1`/`display_string/1`
(for a Block nested inside a collection, printed via direct recursion
rather than message dispatch), the REPL wire encoder
(`beamtalk_repl_json:term_to_json/1`), and the stdlib-test result formatter
(`beamtalk_stdlib_test:format_result/1`) — previously four independent
copies of the same `erlang:fun_info/2` + format logic.
""".
-spec block_label(function()) -> binary().
block_label(Fun) when is_function(Fun) ->
    {arity, Arity} = erlang:fun_info(Fun, arity),
    iolist_to_binary([<<"Block/">>, integer_to_binary(Arity)]).

-doc """
Liveness-probed label for a bare pid: `#Actor<X.Y.Z>` for a live process,
`#Dead<X.Y.Z>` for a dead/unreachable one, or the matching `#Future<...>`
tag when the pid is (or was) executing `beamtalk_future` code.

This is the single canonical algorithm shared by the REPL wire encoder
(`beamtalk_repl_json:term_to_json/1`, via the `beamtalk_runtime_api` facade)
and the stdlib-test result formatter (`beamtalk_stdlib_test:format_result/1`)
for rendering a raw, unwrapped pid — previously duplicated between the two
with drifted liveness handling: the test-runner copy unconditionally
rendered `#Actor<...>`, so a dead pid was reported as alive.

Deliberately distinct from `print_string/1`'s `#Pid<...>` rendering for
`Pid`-class values (ADR-documented in `stdlib/src/pid.bt`, liveness-agnostic
by design) — this is wire/test display only, layered on top of the same
underlying pid, not a replacement for it.
""".
-spec pid_label(pid()) -> binary().
pid_label(Pid) ->
    case is_pid_alive_safe(Pid) of
        true ->
            case process_info(Pid, current_function) of
                {current_function, {beamtalk_future, pending, _}} ->
                    <<"#Future<pending>">>;
                {current_function, {beamtalk_future, resolved, _}} ->
                    <<"#Future<resolved>">>;
                {current_function, {beamtalk_future, rejected, _}} ->
                    <<"#Future<rejected>">>;
                undefined ->
                    %% Race: died between the liveness check above and here.
                    dead_pid_label(Pid);
                _ ->
                    iolist_to_binary([<<"#Actor<">>, identity_inner(Pid), <<">">>])
            end;
        false ->
            dead_pid_label(Pid)
    end.

-doc "Render the `#Dead<X.Y.Z>` label shared by both pid_label/1 branches.".
-spec dead_pid_label(pid()) -> binary().
dead_pid_label(Pid) ->
    iolist_to_binary([<<"#Dead<">>, identity_inner(Pid), <<">">>]).

-doc "Liveness probe that treats a remote/unreachable pid as not alive (never raises).".
-spec is_pid_alive_safe(pid()) -> boolean().
is_pid_alive_safe(Pid) ->
    try
        is_process_alive(Pid)
    catch
        _:_ -> false
    end.

-doc "Send a message to any value (actor or primitive).".
-spec send(term(), atom(), list()) -> term().
send(Self, Selector, Args) when ?IS_METACLASS_OBJECT(Self) ->
    %% ADR 0036: Route metaclass objects through the Metaclass dispatch chain.
    %% Must be matched before the generic tuple clauses below.
    beamtalk_class_dispatch:metaclass_object_send(
        beamtalk_class_object:name(Self), Selector, Args
    );
send(#beamtalk_object{} = Actor, Selector, Args) ->
    %% BT-6770: an actor send is the dispatcher's, so its reply is unwrapped and
    %% a failed call is a structured error without the arguments. A bare
    %% `gen_server:call` here exited with the whole request in its reason.
    beamtalk_message_dispatch:send(Actor, Selector, Args);
send({beamtalk_supervisor, _, _, _} = Sup, Selector, Args) ->
    %% BT-6887: a handle's class is not its term shape (`class_of/1`), so it
    %% must be matched before the generic tuple clause.
    beamtalk_message_dispatch:send(Sup, Selector, Args);
send(X, Selector, Args) when is_tuple(X) ->
    dispatch_via_module(X, Selector, Args);
send(#{?BT_CLASS_TAG_KEY := Class} = X, Selector, Args) when
    is_atom(Class), Selector =/= ?IMMUTABLE_SLOT_SELECTOR, not is_map_key(Class, ?PROXY_ROUTES)
->
    send_value_memoised(X, Class, Selector, Args);
send(X, Selector, Args) when is_map(X) ->
    send_map(X, Selector, Args);
send(X, Selector, Args) when is_pid(X) ->
    dispatch_via_module(X, Selector, Args);
send(X, Selector, Args) when is_bitstring(X), not is_binary(X) ->
    send_bitstring(X, Selector, Args);
send(X, Selector, Args) ->
    %% All other primitives: route through module_for_value/1
    dispatch_via_module(X, Selector, Args).

-doc """
Dispatch to an unaligned `Bitstring` (ADR 0141, BT-4139).

A `Bitstring` deliberately does not understand the byte protocol of
`Binary`/`Collection` (`size`, `do:`, `toBytes`, …). The send dispatches
through the compiled class module as usual (its own methods, `Object`'s,
the reflection arms); when the hierarchy walk ends in the
`does_not_understand` for *this* selector on a `Bitstring`, the error is
re-raised with a hint that names the bit size and the bit-level protocol
instead of the generic spelling hint — the most likely cause is a
byte-level send to an unaligned tail.
""".
-spec send_bitstring(bitstring(), atom(), list()) -> term().
send_bitstring(X, Selector, Args) ->
    Mod = module_for_value(X),
    try
        Mod:dispatch(Selector, Args, X)
    catch
        error:#{
            error := #beamtalk_error{
                kind = does_not_understand, class = 'Bitstring', selector = Selector
            } = Error
        } ->
            raise_bitstring_dnu(X, Error)
    end.

-doc "Re-raise a `Bitstring` `does_not_understand` with the bit-size hint.".
-spec raise_bitstring_dnu(bitstring(), #beamtalk_error{}) -> no_return().
raise_bitstring_dnu(X, Error) ->
    Hint = beamtalk_error:chars_to_binary(
        io_lib:format(
            "a Bitstring is not byte-aligned (~B bits); use 'bitSize'/'toBits', "
            "or 'asBinary' to check alignment",
            [bit_size(X)]
        )
    ),
    beamtalk_error:raise(beamtalk_error:with_hint(Error, Hint)).

-doc """
Short path for a send to a tagged-map Value whose class is memoised as
`{value, Module}` (BT-4984): the memo *hit* of `tagged_class_dispatch/1`,
`value_type_send/5`'s `function_exported` check and the `Module:dispatch/3`
call, without the intermediate calls (~18 -> 9 calls per send).

It reads the same per-process memo, under the same generation, as
`tagged_class_dispatch/1`, so a hot reload, redefinition, reparenting, removal
(each bumps the generation) turns it into a miss exactly
when it does there. The only thing it adds is the per-class
`?VALUE_DISPATCH_MEMO_KEY` entry (BT-5988), which holds the answer of the
`function_exported/3` probe for the generation it was taken under, so a hit
does no probe (see `send_value_memo_miss/5`). The generation is read inline,
one `persistent_term:get/2` of a small integer (BT-6608, ADR 0166 Decision 3):
the counter it replaced cost two BIFs and a call, ~40% of the send.

`erlang:function_exported(Module, dispatch, 3)` is true only for a module with
current code, so it also answers `resolved_module_loaded/2`, which the slow
path asks first. Whatever is not that one case runs `send_map/3` unchanged: no
memo or a stale one, an `{exception, _}` or `{stdlib, _}` answer, a module without
`dispatch/3` (purged, module-less, no compiled dispatch). The caller's clause
guard has already sent `fieldAt:put:` and proxy-routed classes there too.
""".
-spec send_value_memoised(map(), atom(), atom(), list()) -> term().
send_value_memoised(X, Class, Selector, Args) ->
    Gen = ?DERIVED_CACHE_GENERATION,
    case get(?VALUE_DISPATCH_MEMO_KEY(Class)) of
        {Gen, Module} when Gen =/= undefined ->
            Module:dispatch(Selector, Args, X);
        _ ->
            send_value_memo_miss(X, Class, Selector, Args, Gen)
    end.

-doc """
The slow half of `send_value_memoised/4` (BT-5988): the one probe per class
and generation.

A `{value, Module}` class memo under the current generation is probed once with
`erlang:function_exported(Module, dispatch, 3)`; when it holds, `{Gen, Module}`
is memoised under `?VALUE_DISPATCH_MEMO_KEY` so the following sends skip the
probe. `Gen` was read before the probe, so a write that lands meanwhile leaves
the memo one generation behind (a miss), never a stale hit.

What keeps the skipped probe safe: a hot reload loads new code under the same
module name (the call lands on it), and every other change that could make
`Module:dispatch/3` unavailable — redefinition, reparenting, class removal
(which invalidates *after* deleting the module's code) — bumps the generation.
Anything not that one case runs `send_map/3` unchanged.
""".
-spec send_value_memo_miss(map(), atom(), atom(), list(), integer() | undefined) -> term().
send_value_memo_miss(X, Class, Selector, Args, Gen) ->
    case get(?TAGGED_CLASS_MEMO_KEY(Class)) of
        {Gen, {value, Module}} when Gen =/= undefined ->
            case erlang:function_exported(Module, dispatch, 3) of
                true ->
                    put(?VALUE_DISPATCH_MEMO_KEY(Class), {Gen, Module}),
                    Module:dispatch(Selector, Args, X);
                false ->
                    send_map(X, Selector, Args)
            end;
        _ ->
            send_map(X, Selector, Args)
    end.

-doc """
Tagged map dispatch — resolves the map's class once through
`tagged_map_dispatch/1` (cached, BT-4064): stdlib, exception and native-proxy
classes dispatch straight to their module, every other Value class through
`value_type_send/5`.
""".
-spec send_map(map(), atom(), list()) -> term().
send_map(X, Selector, Args) ->
    case tagged_map_dispatch(X) of
        {module, Mod} ->
            Mod:dispatch(Selector, Args, X);
        {value, Class, Module} ->
            value_type_send(X, Class, Module, Selector, Args)
    end.

-doc """
Check if a value responds to a given selector.

ADR 0032 Phase 3: For actor instances (#beamtalk_object{}), delegate to
beamtalk_dispatch:responds_to/2 which walks the full class hierarchy.
The previous approach (Mod:has_method/1) only checked locally-defined methods,
causing inherited methods (e.g. 'class' from ProtoObject) to return false.
""".
-spec responds_to(term(), atom()) -> boolean().
responds_to(X, Selector) when ?IS_CLASS_OBJECT(X) ->
    %% Class objects (e.g., Counter as a value) are instances
    %% of 'Class', so fall back to the Class -> Behaviour -> Object hierarchy
    %% for generic protocol — but first check the class's OWN class-side
    %% methods (class_understands_class_selector/2), since those
    %% are not reachable via the generic 'Class' walk.
    class_responds_to(beamtalk_class_object:name(X), Selector);
responds_to(X, Selector) when ?IS_METACLASS_OBJECT(X) ->
    beamtalk_dispatch:responds_to(Selector, 'Metaclass');
responds_to(#beamtalk_object{class = ClassName}, Selector) ->
    beamtalk_dispatch:responds_to(Selector, ClassName);
responds_to({beamtalk_supervisor, ClassName, _, _}, Selector) ->
    %% BT-6887: as in send/3, a handle is answered by its class, not its shape.
    beamtalk_dispatch:responds_to(Selector, ClassName);
responds_to({beamtalk_future, Pid}, Selector) when is_pid(Pid) ->
    beamtalk_dispatch:responds_to(Selector, 'Future');
responds_to(X, Selector) when is_tuple(X) ->
    %% Handle tuples that might be beamtalk_objects not matching the record pattern
    case tuple_size(X) >= 4 andalso element(1, X) =:= beamtalk_object of
        true ->
            beamtalk_dispatch:responds_to(Selector, element(2, X));
        false ->
            responds_via_module(X, Selector)
    end;
responds_to(X, Selector) when is_map(X) ->
    responds_to_map(X, Selector);
responds_to(X, Selector) ->
    %% All other primitives: route through module_for_value/1
    responds_via_module(X, Selector).

-doc """
`respondsTo:` on a class-object receiver — checks `ClassName`'s own
class-side methods before falling back to the generic
`Class`/`Behaviour`/`Object` protocol.

`respondsTo:` is a sealed compiler intrinsic (`object.bt`), so every call
site compiles directly to `beamtalk_primitive:responds_to/2` — it never
reaches `beamtalk_dispatch:lookup/5` or a compiled class's own `dispatch/4`.
Without this, a class object's `respondsTo:` would answer against the
generic `'Class'` hierarchy only, so `SomeClass respondsTo: #foo`
for a class method `SomeClass` itself defines
answered `false` even though `SomeClass foo` (or `self foo` from another of
its class methods) would actually work.
""".
-spec class_responds_to(atom(), atom()) -> boolean().
class_responds_to(ClassName, Selector) ->
    case beamtalk_class_dispatch:class_understands_class_selector(ClassName, Selector) of
        true ->
            %% Includes a class method named `fieldAt:` etc., which a send
            %% reaches (ADR 0153 decision 7).
            true;
        false ->
            %% ADR 0153 decision 7 (BT-5155): the instance-field reflection
            %% selectors are not part of a class object's protocol (a send
            %% raises does_not_understand, `try_class_chain_fallthrough/3`),
            %% although `Object` declares them for instances.
            not beamtalk_object_class:is_field_reflection_selector(Selector) andalso
                beamtalk_dispatch:responds_to(Selector, 'Class')
    end.

-doc """
Tagged map responds_to — the same single (cached) resolution as `send_map/3`.
""".
-spec responds_to_map(map(), atom()) -> boolean().
responds_to_map(X, Selector) ->
    case tagged_map_dispatch(X) of
        {module, Mod} ->
            Mod:has_method(Selector);
        {value, Class, Module} ->
            value_type_responds_to(Class, Module, Selector)
    end.

-doc """
`respondsTo:` from a compiled class module's `dispatch/3` arm (BT-6665).

A receiver that does not run its own class's module (`reflects_by_send/1`) is
answered as a direct send is (`responds_to/2`). Any other receiver, and a
`Selector` that is not a Symbol, asks `Module`'s `has_method/1`.
""".
-spec reflected_responds_to(term(), module(), term()) -> boolean().
reflected_responds_to(Self, Module, Selector) ->
    case is_atom(Selector) andalso reflects_by_send(Self) of
        true -> responds_to(Self, Selector);
        false -> Module:has_method(Selector)
    end.

-doc """
`perform:` and `perform:withArguments:` from a compiled class module's
`dispatch/3` arm, reached by a `perform:` that names a `perform:` (BT-6665).

A receiver that does not run its own class's module (`reflects_by_send/1`) is
sent `Selector` as a direct send is; `Module`'s `dispatch/3` would only know the
protocol of the class that defines the arm. Any other receiver re-dispatches
through `Module`.
""".
-spec reflected_perform(term(), module(), term(), term()) -> term().
reflected_perform(Self, Module, Selector, Args) ->
    case is_atom(Selector) andalso is_list(Args) andalso reflects_by_send(Self) of
        true -> beamtalk_message_dispatch:send(Self, Selector, Args);
        false -> Module:dispatch(Selector, Args, Self)
    end.

%% A receiver dispatched by a hierarchy walk or by its class process: the arms it
%% reaches belong to an inherited class (`Object`, `Class`, `Metaclass`), whose
%% module does not know the receiver's own methods.
-spec reflects_by_send(term()) -> boolean().
reflects_by_send(X) when ?IS_CLASS_OBJECT(X); ?IS_METACLASS_OBJECT(X) -> true;
reflects_by_send({beamtalk_supervisor, _, _, _}) -> true;
reflects_by_send({beamtalk_future, Pid}) -> is_pid(Pid);
reflects_by_send(_) -> false.

-doc "Dispatch a value using its mapped stdlib module.".
-spec dispatch_via_module(term(), atom(), list()) -> term().
dispatch_via_module(X, Selector, Args) ->
    case module_for_value(X, Selector) of
        undefined ->
            beamtalk_error:raise(
                beamtalk_error:new(
                    does_not_understand,
                    class_of(X),
                    Selector,
                    <<"Primitive type does not support this message">>
                )
            );
        Mod ->
            Mod:dispatch(Selector, Args, X)
    end.

-doc "Check method support using the mapped stdlib module.".
-spec responds_via_module(term(), atom()) -> boolean().
responds_via_module(X, Selector) ->
    case module_for_value(X, Selector) of
        undefined -> false;
        Mod -> Mod:has_method(Selector)
    end.

-doc """
Map a runtime value to its stdlib dispatch module, selector-aware.

Overload of `module_for_value/1` for the dynamic-dispatch call sites that
already have the selector in hand (`dispatch_via_module/3`,
`responds_via_module/2`). For a binary or String whose selector is in
`is_string_binary_shared_selector/1`, routes straight to `'bt@stdlib@binary'`:
String and Binary agree on that selector's behaviour regardless of which one
the value is, so either module answers identically. Falls back to
`module_for_value/1` for every other selector.

Routes straight to `'bt@stdlib@binary'` rather than `'bt@stdlib@string'`:
all shared selectors are locally defined on `Binary` and never redefined
by `String` (stdlib classes are read-only, so nothing can add a competing
`String` method later), and going straight to `'bt@stdlib@binary'` skips the
redundant hop through `'bt@stdlib@string':dispatch/3`, which would otherwise
delegate to `'bt@stdlib@binary'` anyway.
""".
-spec module_for_value(term(), atom()) -> atom() | undefined.
module_for_value(X, Selector) when is_binary(X) ->
    binary_or_string_module(X, Selector);
module_for_value({beamtalk_string, _} = X, Selector) ->
    binary_or_string_module(X, Selector);
module_for_value(X, _Selector) ->
    module_for_value(X).

-doc "Shared-selector fast path behind both `module_for_value/2` binary arms.".
-spec binary_or_string_module(term(), atom()) -> atom().
binary_or_string_module(X, Selector) ->
    case is_string_binary_shared_selector(Selector) of
        true -> 'bt@stdlib@binary';
        false -> module_for_value(X)
    end.

-doc """
True for selectors where `String` and `Binary` behave identically.

Derived from `binary.bt`'s own instance methods that `string.bt` does *not*
redefine — per ADR 0086's method override table, these are the byte-level
primitives String inherits unchanged (`byteAt:`, `part:size:`, `concat:`,
`toBytes`, `asStringUnchecked`, `asStringLossy`, `asBase64`, `asBase64Url`, `asBase64UrlUnpadded`,
`asHex`, `asJson`, `bitSize`).
Every other Binary-defined selector (`size`, `at:`, `do:`,
`printString`, `asString`) is overridden by `String` with grapheme-aware
behaviour, and every String-only selector (`uppercase`, `split:`, …) simply
doesn't exist on `Binary` — both cases dispatch on the representation tag
(`module_for_value/1`) instead of taking this fast path.

Pinned to the `String` row's `special_selectors` in the shared fixture
`test/fixtures/tagged_map_routing_conformance.json` (BT-4292) from both
sides: `build_stdlib.rs`'s `test_binary_string_shared_selectors_stay_in_sync`
recomputes the set from `binary.bt`/`string.bt`, and
`beamtalk_tagged_map_routing_conformance_tests` checks this function against
it over every `Binary` instance selector.

Soundness depends on a codegen invariant, not just name-matching: a selector
`string.bt` doesn't locally define is never duplicated into
`'bt@stdlib@string'`'s compiled `dispatch/3`/`has_method/1` — it's compiled
as a runtime delegation to `'bt@stdlib@binary'`'s implementation instead. So
routing one of these selectors through `'bt@stdlib@string'` would call the
exact same code as routing it through `'bt@stdlib@binary'` directly — which
is what `module_for_value/2` does, skipping that redundant
delegation hop — for any binary, valid UTF-8 or not. The sync test only
needs to track selector *names* because the two modules already share the
method *body*. If that delegation model ever changes (e.g. inherited
primitives get inlined/duplicated per subclass for a future perf win), this
list's safety would need re-deriving from semantics again, not just names.

`module_for_value/2` is the only caller.
""".
-spec is_string_binary_shared_selector(atom()) -> boolean().
is_string_binary_shared_selector('byteAt:') -> true;
is_string_binary_shared_selector('part:size:') -> true;
is_string_binary_shared_selector('concat:') -> true;
is_string_binary_shared_selector(toBytes) -> true;
is_string_binary_shared_selector(asStringUnchecked) -> true;
is_string_binary_shared_selector(asStringLossy) -> true;
is_string_binary_shared_selector(asBase64) -> true;
is_string_binary_shared_selector(asBase64Url) -> true;
is_string_binary_shared_selector(asBase64UrlUnpadded) -> true;
is_string_binary_shared_selector(asHex) -> true;
is_string_binary_shared_selector(asJson) -> true;
is_string_binary_shared_selector(bitSize) -> true;
is_string_binary_shared_selector(_) -> false.

-doc "Map a runtime value to its stdlib dispatch module.".
-spec module_for_value(term()) -> atom() | undefined.
module_for_value(X) when is_integer(X) -> 'bt@stdlib@integer';
module_for_value({beamtalk_string, _}) ->
    'bt@stdlib@string';
module_for_value(X) when is_binary(X) ->
    %% Keep dynamic dispatch consistent with class_of/1 — class is
    %% construction type (BT-4170), so a bare binary is always a Binary.
    %% Callers that already know the selector should prefer
    %% module_for_value/2, which skips the string-delegation hop for
    %% selectors where String and Binary agree.
    'bt@stdlib@binary';
module_for_value(X) when is_bitstring(X) ->
    %% ADR 0141: an unaligned bitstring (the is_binary arm is above).
    'bt@stdlib@bitstring';
module_for_value(true) ->
    'bt@stdlib@true';
module_for_value(false) ->
    'bt@stdlib@false';
module_for_value(nil) ->
    'bt@stdlib@undefined_object';
module_for_value(X) when is_atom(X) -> 'bt@stdlib@symbol';
module_for_value(X) when is_function(X) -> 'bt@stdlib@block';
module_for_value({beamtalk_future, Pid}) when is_pid(Pid) ->
    %% BT-6887: a future handle (FFI-only, BT-5909) is a `Future`, not a
    %% 2-tuple.
    beamtalk_future_class_bt;
module_for_value(X) when is_tuple(X) -> 'bt@stdlib@tuple';
module_for_value(X) when is_float(X) -> 'bt@stdlib@float';
module_for_value(X) when is_list(X) -> 'bt@stdlib@list';
module_for_value(X) when is_pid(X) -> 'bt@stdlib@pid';
module_for_value(X) when is_port(X) -> 'bt@stdlib@port';
module_for_value(X) when is_reference(X) -> 'bt@stdlib@reference';
module_for_value(X) when is_map(X) ->
    case tagged_map_dispatch(X) of
        {module, Mod} -> Mod;
        {value, _Class, _Module} -> undefined
    end;
module_for_value(_) ->
    undefined.

-doc """
Resolve how a map is dispatched: `{module, Mod}` to call `Mod:dispatch/3`
(or `Mod:has_method/1`) directly, or `{value, Class, Module}` for a Value
class that goes through `value_type_send/5`.

Only the two genuine exceptions are hardcoded — a class in `?PROXY_ROUTES`
('ErlangModule') dispatches to a hand-written native proxy module, not a
compiled `.bt` class, and an untagged map (no '$beamtalk_class') is
Dictionary by convention, not by class name. Every other tagged-map class
resolves through `tagged_class_dispatch/1`.
""".
-spec tagged_map_dispatch(map()) -> {module, atom()} | {value, atom(), atom()}.
tagged_map_dispatch(X) ->
    case beamtalk_tagged_map:class_of(X) of
        undefined ->
            {module, 'bt@stdlib@dictionary'};
        Class when is_map_key(Class, ?PROXY_ROUTES) ->
            {module, map_get(Class, ?PROXY_ROUTES)};
        Class ->
            case tagged_class_dispatch(Class) of
                {exception, Mod} -> {module, Mod};
                {stdlib, Mod} -> {module, Mod};
                {value, Module} -> {value, Class, Module}
            end
    end.

-ifdef(TEST).
-spec proxy_routes() -> #{atom() => module()}.
proxy_routes() -> ?PROXY_ROUTES.
-endif.

-doc """
How instances of the tagged-map class `Class` are dispatched:

* `{exception, Mod}` — `Class` is `Exception` or a subclass; dispatched by
  its own compiled module, so methods it defines or overrides (and those of
  every user class between it and `Exception`) are understood by the
  exceptions it signals (BT-6571). The module chains unhandled selectors up
  to `bt@stdlib@exception`. A module-less (builder-built) exception class
  has no `dispatch/3`, so it falls back to `bt@stdlib@exception`.
* `{stdlib, Mod}` — a stdlib class with its own `bt@stdlib@…` module.
* `{value, Module}` — any other Value class (package, workspace, module-less
  builder class); `Module` is `class_name_to_module/1`'s answer.

This runs on **every** dynamic send to a Value instance (BT-4064). Deriving it
costs a superclass-chain walk plus two CamelCase → snake_case module-name
conversions (~1 µs), so the answer for a class with a
`beamtalk_class_metadata` row is memoised in `beamtalk_class_derived_cache`,
which is invalidated by every metadata write (class load, hot reload /
redefinition, removal). After the first send a hit is one counter read and
one ETS read, with no `string`, `beamtalk_module_name` or `code_server` call.

What is cached, and why that is safe:

* Only answers for a **registered** class (one with a metadata row). An
  unregistered class's answer comes from the code path
  (`class_name_to_module_cold/2`), which the cache does not track.
* Only answers whose module is **loaded** at compute time. A compiled class
  writes its metadata row from its module's `on_load`, i.e. while the module
  may not yet count as loaded; an answer derived in that window could rank
  the modules differently from the one derived once loading completes, so it
  is not kept.
* Code loading is not tracked by the cache's invalidation. The rule this
  relies on: every load of a class's module also writes the class's metadata
  row (`on_load` registration), so a newly loaded module that would change
  the answer comes with an invalidation. Unloading is checked instead: a hit
  whose module has since been purged (class still registered) is re-derived
  and the entry repaired (`fetch/3`'s validity check).

On top of that, a cacheable answer is memoised in the calling process's
dictionary as `{Gen, Resolved}`, tagged with the cache generation read before
the fetch, as `beamtalk_default_method:is_default/2` does (BT-4416). A hit
costs a generation read, a `get/1` and the purge check rather than the ETS
read that copies the entry, ~70% of an untyped Value send (BT-4623). Every
metadata write bumps the generation, so a module move, a reparenting into or
out of `Exception` (directly or via an ancestor) or a removal turns every
per-process memo into a miss. An answer `Compute` declines to cache is not
memoised: `Compute` leaves a `nocache` marker under the memo key, which is
erased after the fetch.

A memo hit for a `{value, Module}` answer is also read directly by
`send_value_memoised/4` (BT-4984), under the same generation test.
""".
-spec tagged_class_dispatch(atom()) -> {exception, atom()} | {stdlib, atom()} | {value, atom()}.
tagged_class_dispatch(Class) ->
    Gen = ?DERIVED_CACHE_GENERATION,
    MemoKey = ?TAGGED_CLASS_MEMO_KEY(Class),
    case get(MemoKey) of
        {Gen, Resolved} when Gen =/= undefined ->
            case resolved_module_loaded(Class, Resolved) of
                true -> Resolved;
                false -> fetch_tagged_class_dispatch(Class, Gen, MemoKey)
            end;
        _ ->
            fetch_tagged_class_dispatch(Class, Gen, MemoKey)
    end.

%% The memo miss of tagged_class_dispatch/1: fetch through the derived cache,
%% then memoise the answer unless Compute ran and declined to cache it.
-spec fetch_tagged_class_dispatch(atom(), integer() | undefined, term()) ->
    {exception, atom()} | {stdlib, atom()} | {value, atom()}.
fetch_tagged_class_dispatch(Class, Gen, MemoKey) ->
    Resolved = beamtalk_class_derived_cache:fetch(
        {tagged_class_dispatch, Class},
        fun() ->
            case resolve_tagged_class_dispatch(Class) of
                {nocache, _} = NoCache ->
                    put(MemoKey, nocache),
                    NoCache;
                Cache ->
                    Cache
            end
        end,
        fun(R) -> resolved_module_loaded(Class, R) end
    ),
    case get(MemoKey) =/= nocache andalso Gen =/= undefined of
        true -> put(MemoKey, {Gen, Resolved});
        false -> erase(MemoKey)
    end,
    Resolved.

-doc "Uncached derivation behind `tagged_class_dispatch/1`.".
-spec resolve_tagged_class_dispatch(atom()) ->
    {cache | nocache, {exception, atom()} | {stdlib, atom()} | {value, atom()}}.
resolve_tagged_class_dispatch(Class) ->
    %% Read before deriving, like the cache's generation (see
    %% tagged_class_dispatch/1 for what is cacheable).
    Registered = beamtalk_class_metadata:lookup_module(Class) =/= not_found,
    {Settled, Resolved} =
        case beamtalk_exception_handler:is_exception_class(Class) of
            true ->
                exception_dispatch(Class);
            false ->
                case stdlib_module_for_tagged_class(Class) of
                    undefined -> {true, {value, class_name_to_module(Class)}};
                    Mod -> {true, {stdlib, Mod}}
                end
        end,
    Cacheable =
        case Settled andalso Registered andalso resolved_module_loaded(Class, Resolved) of
            true -> cache;
            false -> nocache
        end,
    {Cacheable, Resolved}.

-doc """
The dispatch module of an exception class (BT-6571): the class's own module
(stdlib `bt@stdlib@…` or compiled package/workspace class) when it exports
`dispatch/3`, else `bt@stdlib@exception`.

The first element says whether the answer is settled enough to cache. A
fallback is settled only for a module-less class (its registered "module" is
its own name and never gains a `dispatch/3`); a real module without
`dispatch/3` may be mid-`on_load` (the class registers itself from there,
before the module counts as loaded), so that fallback is not kept.
""".
-spec exception_dispatch(atom()) -> {boolean(), {exception, atom()}}.
exception_dispatch(Class) ->
    Own =
        case stdlib_module_for_tagged_class(Class) of
            undefined -> class_name_to_module(Class);
            StdlibMod -> StdlibMod
        end,
    case erlang:function_exported(Own, dispatch, 3) of
        true -> {true, {exception, Own}};
        false -> {Own =:= Class, {exception, 'bt@stdlib@exception'}}
    end.

-doc """
Whether a (possibly cached) `tagged_class_dispatch/1` answer still names a
loaded module. A module-less class's "module" is its own class name, which
is never loaded and needs no check.
""".
-spec resolved_module_loaded(atom(), {exception, atom()} | {stdlib, atom()} | {value, atom()}) ->
    boolean().
resolved_module_loaded(Class, {value, Class}) -> true;
resolved_module_loaded(_Class, {_, Module}) -> erlang:module_loaded(Module).

-doc """
Derive a tagged-map class's stdlib dispatch module from its class name,
verifying the module actually exists rather than trusting the
naming convention blindly — a class name that doesn't correspond to a
loaded `bt@stdlib@…` module (e.g. a typo, or a class removed from stdlib)
falls back to `undefined`, matching `module_for_value/1`'s prior behaviour
for anything outside its hand-written table.

This sits on the dynamic-send hot path for every tagged-map Value instance,
so it must not reach `code_server` for a class that is already known
(BT-4053). Resolution order:

1. `erlang:module_loaded/1` on the `bt@stdlib@…` candidate — a BIF, no
   message send. Every loaded stdlib class answers here.
2. The class's registered module from `beamtalk_class_metadata` (one ETS
   read). A registered class whose module is *not* the stdlib candidate — a
   package class (`bt@catalina@handler_result`), a workspace class
   (`bt@point`) or a module-less builder class — has no stdlib dispatch
   module, so the answer is `undefined` without probing the code path.
   That row is written by `beamtalk_class_registrar` at registration and on every
   hot reload, and removed with the class, so this is
   not a cache that can go stale on redefinition.
3. Only for a class with no metadata row (unregistered, or a stdlib module
   on disk that has not been loaded yet) fall back to `code:ensure_loaded/1`,
   a `code_server` round trip.
""".
-spec stdlib_module_for_tagged_class(atom()) -> atom() | undefined.
stdlib_module_for_tagged_class(ClassName) ->
    Candidate = beamtalk_module_name:to_stdlib_module_atom(ClassName),
    case erlang:module_loaded(Candidate) of
        true ->
            Candidate;
        false ->
            case beamtalk_class_metadata:lookup_module(ClassName) of
                {ok, Candidate} -> loaded_module_or_undefined(Candidate);
                {ok, _OtherModule} -> undefined;
                not_found -> loaded_module_or_undefined(Candidate)
            end
    end.

-doc "`Module` if it is loaded or loadable from the code path, else `undefined`.".
-spec loaded_module_or_undefined(atom()) -> atom() | undefined.
loaded_module_or_undefined(Module) ->
    case code:ensure_loaded(Module) of
        {module, _} -> Module;
        {error, _} -> undefined
    end.

-doc """
Send a message to a value type instance whose class resolved to `Module`
(`class_name_to_module/1`'s answer, via `tagged_class_dispatch/1`).
""".
-spec value_type_send(map(), atom(), atom(), atom(), list()) -> term().
value_type_send(Self, Class, Module, Selector, Args) ->
    case is_ivar_method(Selector) of
        {true, Hint} ->
            beamtalk_error:raise(beamtalk_error:new(immutable_value, Class, Selector, Hint));
        false ->
            ok
    end,
    %% class_name_to_module/1 has already loaded Module if it is loadable.
    case erlang:function_exported(Module, dispatch, 3) of
        true ->
            Module:dispatch(Selector, Args, Self);
        false ->
            Arity = length(Args) + 1,
            case
                not beamtalk_reflection:is_predefined_function(Selector) andalso
                    erlang:function_exported(Module, Selector, Arity)
            of
                true ->
                    erlang:apply(Module, Selector, [Self | Args]);
                false ->
                    %% Module-less (builder-built) class — dispatch
                    %% fun-backed instance methods stored in the class gen_server.
                    %% These follow the value-type calling convention
                    %% `fun(Self, Arg1..ArgN) -> Result`, identical to the
                    %% compiled `Module:Selector(Self, Args)` form above, so
                    %% behaviour is unchanged once the class is flushed.
                    case runtime_instance_method(Class, Selector) of
                        {ok, Fun} ->
                            erlang:apply(Fun, [Self | Args]);
                        none ->
                            module_less_inherited_send(Self, Class, Class, Selector, Args)
                    end
            end
    end.

-doc """
A `super` send from a `ClassBuilder` instance-method block (BT-6693): the send
is resolved as a plain one is (`module_less_inherited_send/5`), but starting at
the superclass of `Class`, the built class.
""".
-spec builder_super_send(atom(), list(), map(), atom()) -> term().
builder_super_send(Selector, Args, Self, Class) ->
    case beamtalk_class_metadata:lookup_superclass(Class) of
        {ok, Super} when Super =/= none, Super =/= nil ->
            module_less_inherited_send(Self, Class, Super, Selector, Args);
        {ok, _NoSuperclass} ->
            %% As `beamtalk_dispatch:super_walk/5`. `ClassBuilder` rejects a
            %% nil superclass, so no built class reaches this today.
            beamtalk_error:raise(beamtalk_error:new(does_not_understand, Class, Selector));
        not_found ->
            %% A removed class: as a compiled `super` send answers.
            beamtalk_error:raise(beamtalk_error:new(class_not_found, Class, Selector))
    end.

-doc """
A send to a module-less (builder-built) instance of `Class` that no fun of its
own answers (BT-6663), resolved from `Start` as a compiled subclass would.

A method a class writes over `Object`'s (`printString`, `hash`, ...) wins;
otherwise the Object protocol answers, and only then the rest of the chain.
`displayString` defaults to `printString`, so an overridden `printString` is what
it answers too. The chain walk (`beamtalk_dispatch:lookup/5`) runs the
superclass module's current code, so hot reload of the superclass is picked up.
""".
-spec module_less_inherited_send(map(), atom(), atom(), atom(), list()) -> term().
module_less_inherited_send(Self, Class, Start, Selector, Args) ->
    case beamtalk_dispatch:overrides_object(Start, Selector) of
        true ->
            module_less_chain_send(Self, Class, Start, Selector, Args);
        false when Selector =:= 'displayString', Args =:= [] ->
            %% `self printString`: the receiver's class, which a `super` send
            %% may hold a subclass of `Class`.
            case beamtalk_dispatch:overrides_object(class_of(Self), 'printString') of
                true -> send_map(Self, 'printString', []);
                false -> module_less_object_send(Self, Class, Start, Selector, Args)
            end;
        false ->
            module_less_object_send(Self, Class, Start, Selector, Args)
    end.

-spec module_less_object_send(map(), atom(), atom(), atom(), list()) -> term().
module_less_object_send(Self, Class, Start, Selector, Args) ->
    case beamtalk_object_ops:try_dispatch(Selector, Args, Self) of
        {ok, Result} -> Result;
        false -> module_less_chain_send(Self, Class, Start, Selector, Args)
    end.

%% A chain miss is the `does_not_understand` for the receiver's class. A plain
%% send (`Start` is `Class`) goes to a `doesNotUnderstand:args:` override first
%% (`lookup/5`); a `super` send never does (BT-6727), so it walks with `super/5`.
-spec module_less_chain_send(map(), atom(), atom(), atom(), list()) -> term().
module_less_chain_send(Self, Class, Start, Selector, Args) ->
    Outcome =
        case Start of
            Class -> beamtalk_dispatch:lookup(Selector, Args, Self, Self, Class);
            _ -> beamtalk_dispatch:super(Selector, Args, Self, Self, Class)
        end,
    case Outcome of
        {reply, Result, _State} ->
            Result;
        {error, #beamtalk_error{}} ->
            %% A walk miss (no definer, or an unregistered class).
            beamtalk_error:raise(
                beamtalk_error:new(
                    does_not_understand,
                    Class,
                    Selector,
                    <<"Value type does not understand this message">>
                )
            );
        {error, Error} ->
            beamtalk_exception_handler:reraise(Error)
    end.

-doc """
Look up a fun-backed instance method on a module-less class.

Builder-built classes register instance methods as funs in the class
gen_server's `instance_methods` map rather than as compiled module functions.
Resolves the selector against the class — and its superclass chain, via
`beamtalk_object_class:method/2` — returning the stored block fun if present.
Returns `none` when the class is unregistered or the selector is not a runtime
fun (so callers fall through to the Object protocol / does_not_understand).

The common (external) path goes through `beamtalk_object_class:method/2`, which
issues a `gen_server:call`. That is unsafe when dispatch runs *inside* the class
gen_server itself — e.g. a fun-backed class method does `Inst := self new`
followed by `Inst someMethod`, all while the class process is mid-`handle_call`.
Calling `self()` there would deadlock.

Rather than reporting `none` in that case (which would make self-dispatch
silently diverge from external dispatch, a pre/post-flush hazard), the
`Pid =:= self()` branch resolves deadlock-free. It consults the local
instance-method record the class published in its row, then walks the
superclass chain — superclasses are *other* processes, so the normal
`gen_server:call` resolution is safe for them.
""".
-spec runtime_instance_method(atom(), atom()) -> {ok, fun()} | none.
runtime_instance_method(Class, Selector) ->
    case beamtalk_class_registry:whereis_class(Class) of
        Pid when is_pid(Pid), Pid =/= self() ->
            runtime_instance_method_external(Class, Selector);
        Pid when is_pid(Pid) ->
            %% Dispatch is running inside this class gen_server: resolve without a
            %% deadlocking call to self().
            runtime_instance_method_self(Class, Selector);
        _ ->
            none
    end.

-doc """
Deadlock-free resolution of a fun-backed instance method from inside the class
gen_server.

Reads the local class's instance-method record from its row (published at
registration and on every hot reload). On a miss, walks the superclass chain — those
are distinct processes, so the ordinary `gen_server:call`-based resolution is
safe.
""".
-spec runtime_instance_method_self(atom(), atom()) -> {ok, fun()} | none.
runtime_instance_method_self(Class, Selector) ->
    case beamtalk_class_metadata:lookup_method_record(Class, instance, Selector) of
        {ok, #{info := #{block := Fun}}} when is_function(Fun) ->
            {ok, Fun};
        _ ->
            runtime_instance_method_in_super(Class, Selector)
    end.

-doc "Resolve a fun-backed instance method on the superclass chain.".
-spec runtime_instance_method_in_super(atom(), atom()) -> {ok, fun()} | none.
runtime_instance_method_in_super(Class, Selector) ->
    case beamtalk_class_metadata:lookup_superclass(Class) of
        {ok, Super} when is_atom(Super), Super =/= none, Super =/= nil ->
            case beamtalk_class_registry:whereis_class(Super) of
                SuperPid when is_pid(SuperPid), SuperPid =/= self() ->
                    runtime_instance_method_external(Super, Selector);
                _ ->
                    none
            end;
        _ ->
            none
    end.

-doc """
Resolve a fun-backed instance method on `Class` (whose class process is not the
caller) and its superclass chain.

Dispatch only needs the method's block, so this reads the published method
records through `beamtalk_method_resolver:instance_method_info/2` (cached; no
`CompiledMethod` construction, no `beamtalk_xref` lookup -- BT-4071). Only a
class whose reflection is not yet published falls back to the authoritative
`beamtalk_method_resolver:resolve_named/2`. A class that was renamed since the caller found it
is followed to its new name.
""".
-spec runtime_instance_method_external(atom(), atom()) -> {ok, fun()} | none.
runtime_instance_method_external(Class, Selector) ->
    case beamtalk_method_resolver:instance_method_info(Class, Selector) of
        {ok, #{block := Fun}} when is_function(Fun) ->
            {ok, Fun};
        {ok, _CompiledInfo} ->
            none;
        not_found ->
            none;
        unpublished ->
            case beamtalk_method_resolver:resolve_named(Class, Selector) of
                {ok, Method} ->
                    method_fun_from_resolved(Method);
                class_not_found ->
                    %% The caller found the class, and its row went since.
                    case beamtalk_class_registry:current_name(Class) of
                        {ok, Now} -> runtime_instance_method(Now, Selector);
                        not_found -> none
                    end
            end
    end.

-doc "Extract a block fun from a resolved method map, or `none`.".
-spec method_fun_from_resolved(term()) -> {ok, fun()} | none.
method_fun_from_resolved(#{'__method_info__' := #{block := Fun}}) when is_function(Fun) ->
    {ok, Fun};
method_fun_from_resolved(_) ->
    none.

-doc """
Check if a selector is a mutation method on a value type.

`fieldAt:put:` is blocked — value types are immutable, and the `with*:` methods
return new instances rather than mutating in place.

`fieldAt:` is intentionally NOT blocked here: user-defined value objects store
their slots in the underlying map and support read-only reflection.

The hint is the same text the compiled paths emit (the `fieldAt:put:`
intrinsic and every Value `dispatch/3` arm, from the Rust
`errors::VALUE_IMMUTABLE_SLOT_HINT`). Both sides are pinned to
`test/fixtures/value_immutable_slot_hint_conformance.json` (BT-4273).
""".
-spec is_ivar_method(atom()) -> {true, binary()} | false.
is_ivar_method(?IMMUTABLE_SLOT_SELECTOR) ->
    {true, <<"Cannot modify slot on value type — use withSlot: to create a new instance"/utf8>>};
is_ivar_method(_) ->
    false.

-doc """
Check if a value type responds to a selector. `Module` is the class's
resolved module (see `value_type_send/5`).
""".
-spec value_type_responds_to(atom(), atom(), atom()) -> boolean().
value_type_responds_to(Class, Module, Selector) ->
    %% class_name_to_module/1 has already loaded Module if it is loadable.
    case erlang:function_exported(Module, has_method, 1) of
        true ->
            Module:has_method(Selector);
        false ->
            Exports =
                case erlang:function_exported(Module, module_info, 1) of
                    true -> Module:module_info(exports);
                    false -> []
                end,
            (not beamtalk_reflection:is_predefined_function(Selector) andalso
                lists:any(fun({Name, _Arity}) -> Name =:= Selector end, Exports)) orelse
                %% Module-less classes report their fun-backed instance
                %% methods (and inherited ones) as understood.
                runtime_instance_method(Class, Selector) =/= none orelse
                %% ... and those a compiled superclass defines (BT-6663).
                beamtalk_dispatch:responds_to(Selector, Class) orelse
                beamtalk_object_ops:has_method(Selector)
    end.

-doc """
Convert a CamelCase class name atom to a module name atom (ADR 0016).

Resolves, in order (BT-4053 — this runs on every dynamic send to a Value
instance, so the common case must not touch `code_server`):

1. The static naming convention (`bt@{snake_case}`), if that module is
   already loaded — `erlang:module_loaded/1`, a BIF.
2. The class's registered module from `beamtalk_class_metadata` — one ETS
   read. This is how package-qualified (`bt@{package}@{snake_case}`) and
   stdlib (`bt@stdlib@{snake_case}`) classes resolve. The row is maintained
   by `beamtalk_class_registrar` (written at registration, replaced on
   hot reload or redefinition, deleted with the class), so there is no separate cache to invalidate.
3. Cold path, for a class with no metadata row: `code:ensure_loaded/1` on
   the static name, then the class registry, then the static name as a
   last resort (the caller's `function_exported/3` checks then fail and it
   falls through to the Object protocol / `does_not_understand`).

The returned module is loaded if it is loadable at all, so callers need no
`code:ensure_loaded/1` of their own. A module-less (builder-built) class
registers its own class name as its module (`beamtalk_class_facts:new/2`'s
default); that is never a real module, so it is returned without a load
attempt.
""".
-spec class_name_to_module(atom()) -> atom().
class_name_to_module(Class) when is_atom(Class) ->
    StaticModule = static_class_module_name(Class),
    case erlang:module_loaded(StaticModule) of
        true ->
            StaticModule;
        false ->
            case beamtalk_class_metadata:lookup_module(Class) of
                {ok, Module} -> ensure_registered_module_loaded(Class, Module);
                not_found -> class_name_to_module_cold(Class, StaticModule)
            end
    end.

-doc "Cold path of `class_name_to_module/1` for a class with no metadata row.".
-spec class_name_to_module_cold(atom(), atom()) -> atom().
class_name_to_module_cold(Class, StaticModule) ->
    case code:ensure_loaded(StaticModule) of
        {module, _} ->
            StaticModule;
        {error, _} ->
            %% Fall back to class registry for package-qualified modules
            case beamtalk_class_registry:whereis_class(Class) of
                undefined ->
                    StaticModule;
                ClassPid ->
                    ensure_registered_module_loaded(
                        Class, beamtalk_object_class:module_name_safe(ClassPid)
                    )
            end
    end.

-doc """
Return a registered class's module, loading it first only if it is a real,
not-yet-loaded module. Loaded modules (the normal case: a compiled class
registers itself from its module's `on_load`) and module-less classes (whose
registered "module" is the class name itself) never reach `code_server`.
""".
-spec ensure_registered_module_loaded(atom(), atom()) -> atom().
ensure_registered_module_loaded(Class, Module) ->
    _ = ensure_class_module_loaded(Class, Module),
    Module.

-doc """
Ensure a class's registered `Module` is loaded; true when it is loaded after.

A module-less (builder-built) class registers its own name as its "module",
so there is no `.beam` to find and `code:ensure_loaded/1` would be a
guaranteed `code_server` miss. Loaded modules never reach `code_server`
either. Shared by dispatch, instantiation and method lookup (BT-4056).

`Class` may be a thunk so hot-path callers that only hold a class pid pay for
the class-name lookup only when the module is not loaded (see
`beamtalk_object_class_read:class_name_or_undefined/1`, a non-raising ETS read).
""".
-spec ensure_class_module_loaded(atom() | fun(() -> atom()), atom()) -> boolean().
ensure_class_module_loaded(Class, Module) ->
    case erlang:module_loaded(Module) of
        true ->
            true;
        false when is_function(Class, 0) ->
            ensure_class_module_loaded(Class(), Module);
        false when Module =:= Class ->
            false;
        false ->
            case code:ensure_loaded(Module) of
                {module, Module} -> true;
                _ -> false
            end
    end.

-doc """
Static module name from class name (bt@{snake_case}).

Delegates the CamelCase→snake_case conversion to
`beamtalk_module_name:to_module_atom/1`, the single Erlang-side authority
for the `ClassName ⇄ bt@[pkg@]snake_case` convention (ADR 0016).
""".
-spec static_class_module_name(atom()) -> atom().
static_class_module_name(Class) ->
    beamtalk_module_name:to_module_atom(Class).

-doc """
Whether a binary holds valid UTF-8 text.

Since BT-4170 this is a *validator*, not a dispatch signal: class is
construction type (`{beamtalk_string, Bin}` vs bare `binary()`), so
dispatch never scans bytes. Native text boundaries (Json/Yaml/HTTP/File,
`coerce_charlist_result/1`, `asString`) still call this (or
`beamtalk_binary:check_utf8/1`, which also reports the failing offset) to
decide whether bytes may be constructed into a `String`.

Cost is a single O(byte_size) validating scan with no copy — `characters_to_binary/3`
hands back the *same* binary when it is already valid UTF-8, and bails at the
first bad byte when it is not. Measured on OTP 28: ~32 ns for a short string,
~415 ns for 1 KB, ~0.4 ns/byte thereafter.
""".
-spec is_utf8(binary()) -> boolean().
is_utf8(Bin) when is_binary(Bin) ->
    is_binary(unicode:characters_to_binary(Bin, utf8, utf8)).

-doc """
Ensure a binary is valid UTF-8, so `json:encode/1` can never reject it.

Returns the binary unchanged if valid. Otherwise it answers the `Binary
printString` hex rendering (`<<FF FE>>`), pure ASCII. (An earlier `~p`
rendering printed the offending bytes as latin1 characters, so the "fixed"
text was still invalid UTF-8; BT-5018.)

BT-4170: a tagged `String` unwraps first (validating the bytes — only
`asStringUnchecked` can smuggle invalid bytes into one, and the hex fallback
below contains even that).
""".
-spec ensure_utf8(binary() | beamtalk_string:t()) -> binary().
ensure_utf8({beamtalk_string, Bin}) when is_binary(Bin) ->
    ensure_utf8(Bin);
ensure_utf8(Bin) when is_binary(Bin) ->
    case is_utf8(Bin) of
        true -> Bin;
        false -> binary_hex_print_string(Bin)
    end.

-doc """
Render a non-UTF-8 binary the way `Binary printString` does — `<<AB CD>>`.

Kept here rather than delegating to `beamtalk_binary:print_string/1` because
beamtalk_runtime must not depend on beamtalk_stdlib.
""".
-spec binary_hex_print_string(binary()) -> binary().
binary_hex_print_string(Bin) ->
    Hex = binary:encode_hex(Bin, uppercase),
    Spaced = lists:join(<<" ">>, [Pair || <<Pair:2/binary>> <= Hex]),
    iolist_to_binary([<<"<<">>, Spaced, <<">>">>]).

-doc """
Render an unaligned `Bitstring` in Erlang notation (ADR 0141), e.g.
`<<2:3>>` or `<<234,2:3>>` — what `io_lib:format("~w")` prints. `~w`,
not `~p`: `~p` breaks a long bitstring across lines. Both `printString`
and `displayString` answer this form: a Bitstring has no text reading.
""".
-spec bitstring_print_string(bitstring()) -> binary().
bitstring_print_string(X) ->
    beamtalk_error:format_text("~w", [X]).

-doc """
Escape string content per the ADR 0138 shared escape mapping: `\\` doubles,
`"` doubles (`""`), `{` becomes `\\{`, and CR/LF/TAB/NUL become
`\\r`/`\\n`/`\\t`/`\\0`. Bare `}` passes through as-is. The caller adds the
surrounding quotes.

Single-pass over codepoints, so emitted backslashes are never re-processed —
equivalent to the Beamtalk leg's ordered `replaceAll:` chain (`String
printString`) and the Rust leg's `string_content` (`unparse/leaf.rs`). The
input must be valid UTF-8 (the `print_string/1` binary clause guarantees this
via `is_utf8/1`). Spellings are pinned byte-for-byte by
`stdlib/test/fixtures/string_escape_corpus.json` (see
`beamtalk_primitive_tests:escape_corpus_conformance_test/0`).
""".
-spec escape_string_content(binary()) -> binary().
escape_string_content(Bin) ->
    <<<<(escape_string_char(C))/binary>> || <<C/utf8>> <= Bin>>.

-doc "Map one codepoint to its ADR 0138 printString spelling.".
-spec escape_string_char(non_neg_integer()) -> binary().
escape_string_char($") -> <<"\"\"">>;
escape_string_char(${) -> <<"\\{">>;
escape_string_char($\\) -> <<"\\\\">>;
escape_string_char($\r) -> <<"\\r">>;
escape_string_char($\n) -> <<"\\n">>;
escape_string_char($\t) -> <<"\\t">>;
escape_string_char(0) -> <<"\\0">>;
escape_string_char(C) -> <<C/utf8>>.

-doc """
The class name a generated `element(2, ClassSelf)` carries.

A class object's second element is already the class name (ADR 0158 D2), so this
is the identity on an atom. It stays exported because generated Core Erlang calls
it at the inherited-self-dispatch and instantiation-intrinsic sites
(ADR 0109 amendment).
""".
-spec class_name_from_tag(atom()) -> atom().
class_name_from_tag(Name) when is_atom(Name) ->
    Name.
