%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_spec_reader_tests).

-moduledoc """
Tests for beamtalk_spec_reader (ADR 0075, Phase 1).

Tests spec extraction from `.beam` files, Erlang→Beamtalk type mapping,
multi-clause spec handling, and batch processing.
""".

-include_lib("eunit/include/eunit.hrl").

%%% ---------------------------------------------------------------
%%% read_specs/1 — reading specs from real OTP .beam files
%%% ---------------------------------------------------------------

%% Reading specs from lists.beam succeeds and returns non-empty results.
read_specs_lists_test() ->
    BeamFile = code:which(lists),
    ?assertNotEqual(non_existing, BeamFile),
    {ok, Specs} = beamtalk_spec_reader:read_specs(BeamFile),
    ?assert(is_list(Specs)),
    ?assert(length(Specs) > 0),
    %% Verify reverse/1 is present with correct structure
    ReverseSpecs = [
        S
     || S <- Specs,
        maps:get(name, S) =:= <<"reverse">>,
        maps:get(arity, S) =:= 1
    ],
    ?assert(length(ReverseSpecs) > 0),
    [ReverseSpec | _] = ReverseSpecs,
    ?assertEqual(1, length(maps:get(params, ReverseSpec))),
    ?assertEqual(<<"List">>, maps:get(return_type, ReverseSpec)).

%% BT-4457: zstd:compress/2 accepts a context as well as a parameter map.
%% Skipped on OTP < 28, where `zstd' does not exist.
read_specs_zstd_compress_accepts_context_test() ->
    case code:which(zstd) of
        non_existing ->
            ok;
        BeamFile ->
            {ok, Specs} = beamtalk_spec_reader:read_specs(BeamFile),
            [Spec] = [
                S
             || S <- Specs,
                maps:get(name, S) =:= <<"compress">>,
                maps:get(arity, S) =:= 2
            ],
            [_Data, Opts] = maps:get(params, Spec),
            ?assertEqual(<<"Dynamic">>, maps:get(type, Opts))
    end.

%% BT-4457: a clause whose param is a union containing an unresolvable
%% (opaque) member must also widen the merged position to Dynamic.
multi_clause_union_with_dynamic_member_widens_to_dynamic_test() ->
    Forms = [
        {attribute, 1, export, [{f, 1}]},
        {attribute, 1, opaque, {ctx, {type, 1, tuple, any}, []}},
        {attribute, 1, spec,
            {{f, 1}, [
                {type, 2, 'fun', [
                    {type, 2, product, [{type, 2, map, any}]},
                    {type, 2, ok, []}
                ]},
                {type, 3, 'fun', [
                    {type, 3, product, [
                        {type, 3, union, [{type, 3, binary, []}, {user_type, 3, ctx, []}]}
                    ]},
                    {type, 3, ok, []}
                ]}
            ]}}
    ],
    [Spec] = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    [Param] = maps:get(params, Spec),
    ?assertEqual(<<"Dynamic">>, maps:get(type, Param)).

%% Reading specs from maps.beam succeeds and returns non-empty results.
read_specs_maps_test() ->
    BeamFile = code:which(maps),
    ?assertNotEqual(non_existing, BeamFile),
    {ok, Specs} = beamtalk_spec_reader:read_specs(BeamFile),
    ?assert(is_list(Specs)),
    ?assert(length(Specs) > 0),
    %% Verify keys/1 is present
    KeysSpecs = [
        S
     || S <- Specs,
        maps:get(name, S) =:= <<"keys">>,
        maps:get(arity, S) =:= 1
    ],
    ?assert(length(KeysSpecs) > 0).

%% Verify that lists:seq/2 has meaningful parameter names from spec variables.
read_specs_param_names_test() ->
    BeamFile = code:which(lists),
    {ok, Specs} = beamtalk_spec_reader:read_specs(BeamFile),
    SeqSpecs = [
        S
     || S <- Specs,
        maps:get(name, S) =:= <<"seq">>,
        maps:get(arity, S) =:= 2
    ],
    ?assert(length(SeqSpecs) > 0),
    [SeqSpec | _] = SeqSpecs,
    Params = maps:get(params, SeqSpec),
    ?assertEqual(2, length(Params)),
    %% Both params should have Integer type (from spec constraints)
    lists:foreach(
        fun(P) ->
            ?assertEqual(<<"Integer">>, maps:get(type, P))
        end,
        Params
    ).

%% Reading specs from a nonexistent file returns an error.
read_specs_nonexistent_file_test() ->
    Result = beamtalk_spec_reader:read_specs("/nonexistent/path/fake.beam"),
    ?assertMatch({error, {beam_lib, _}}, Result).

%% `:erlang` BIFs (whereis/1, is_process_alive/1, spawn/3, self/0, etc.)
%% live in `erts-<vsn>/ebin/erlang.beam` even though `code:which(erlang)` is
%% `preloaded`. Verify the spec reader extracts them when handed the file path
%% directly — the Rust discovery side finds it via the `erts`
%% app entry in `discover_otp_beam_files`.
read_specs_erlang_bifs_test() ->
    case find_erlang_beam() of
        not_found ->
            %% Unusual OTP layout — skip rather than fail.
            ok;
        BeamFile ->
            {ok, Specs} = beamtalk_spec_reader:read_specs(BeamFile),
            Required = [
                {<<"whereis">>, 1},
                {<<"is_process_alive">>, 1},
                {<<"spawn">>, 1},
                {<<"spawn">>, 3},
                {<<"register">>, 2},
                {<<"unregister">>, 1},
                {<<"self">>, 0},
                {<<"node">>, 0},
                {<<"monotonic_time">>, 0},
                {<<"system_time">>, 0}
            ],
            SpecKeys = [{maps:get(name, S), maps:get(arity, S)} || S <- Specs],
            Missing = [K || K <- Required, not lists:member(K, SpecKeys)],
            ?assertEqual([], Missing),
            %% whereis/1 must return a known type (not just Dynamic) so typed
            %% callers in beamtalk-watcher can drop the `@expect type` pragma.
            [WhereisSpec | _] = [
                S
             || S <- Specs,
                maps:get(name, S) =:= <<"whereis">>,
                maps:get(arity, S) =:= 1
            ],
            [WhereisParam] = maps:get(params, WhereisSpec),
            ?assertEqual(<<"Symbol">>, maps:get(type, WhereisParam))
    end.

%% Locate erlang.beam on disk. `code:which(erlang)` returns `preloaded` because
%% the BIF module is loaded into the VM at boot, but the .beam file with
%% abstract code still ships in `<erts>/ebin/`.
%%
%% Use `code:lib_dir(erts)` rather than globbing — OTP layouts differ
%% (upstream/kerl/brew put `erts-<vsn>` under the OTP root; Debian also
%% mirrors it under `lib/`). `code:lib_dir/1` is Erlang's canonical resolution.
find_erlang_beam() ->
    case code:lib_dir(erts) of
        {error, _} ->
            not_found;
        Dir ->
            Path = filename:join([Dir, "ebin", "erlang.beam"]),
            case filelib:is_regular(Path) of
                true -> Path;
                false -> not_found
            end
    end.

%%% ---------------------------------------------------------------
%%% map_type/1 — Erlang type to Beamtalk type mapping
%%% ---------------------------------------------------------------

%% One row per case: {Name, Expected, ErlangType}. The row name is the EUnit
%% test title, so a failure names the case.
map_type_basic_cases() ->
    Sym = {type, 0, atom, []},
    PosInt = {type, 0, pos_integer, []},
    StringTag = {type, 0, tuple, [{atom, 0, beamtalk_string}, {type, 0, binary, []}]},
    [
        {"integer", <<"Integer">>, {type, 0, integer, []}},
        {"float", <<"Float">>, {type, 0, float, []}},
        {"number", <<"Number">>, {type, 0, number, []}},
        {"binary", <<"String | Binary">>, {type, 0, binary, []}},
        {"boolean", <<"Boolean">>, {type, 0, boolean, []}},
        {"atom", <<"Symbol">>, Sym},
        {"list", <<"List">>, {type, 0, list, []}},
        %% An informative list element type is carried as `List(T)`.
        {"list with element type", <<"List(Integer)">>, {type, 0, list, [{type, 0, integer, []}]}},
        %% An uninformative element type (Dynamic from term()) collapses to
        %% bare `List` — no spurious `List(Dynamic)`.
        {"list of term collapses to List", <<"List">>, {type, 0, list, [{type, 0, term, []}]}},
        %% Bare tuple() element is uninformative — `[tuple()]` stays `List`.
        {"list of bare tuple() collapses to List", <<"List">>,
            {type, 0, list, [{type, 0, tuple, any}]}},
        %% nonempty_list carries its element type too.
        {"nonempty_list with element type", <<"List(Symbol)">>, {type, 0, nonempty_list, [Sym]}},
        %% Untyped tuple() (unknown arity) stays bare Tuple.
        {"untyped tuple", <<"Tuple">>, {type, 0, tuple, any}},
        %% A typed tuple carries positional element types as `Tuple(T1, ..., Tn)`.
        {"typed tuple is positional", <<"Tuple(Symbol, Integer, Symbol)">>,
            {type, 0, tuple, [Sym, PosInt, Sym]}},
        %% BT-4510: `{beamtalk_string, binary()}` (`beamtalk_string:t()`) is a
        %% String's representation, so it maps to String, not Tuple — in a union
        %% too, so `{ok, beamtalk_string:t()}` reads as `Result(String, …)`.
        {"string-tag tuple is String", <<"String">>, StringTag},
        {"string-tag tuple inside a union reads as Result(String, ...)",
            <<"Result(String, Exception) | Symbol">>,
            {type, 0, union, [{type, 0, tuple, [{atom, 0, ok}, StringTag]}, {atom, 0, not_found}]}},
        %% Any other 2-tuple headed by an atom stays a Tuple.
        {"atom-headed 2-tuple stays Tuple", <<"Tuple(Symbol, String | Binary)">>,
            {type, 0, tuple, [{atom, 0, other_tag}, {type, 0, binary, []}]}},
        %% A tuple whose every element is uninformative collapses to bare Tuple.
        {"all-uninformative tuple collapses to Tuple", <<"Tuple">>,
            {type, 0, tuple, [{type, 0, term, []}, {type, 0, any, []}]}},
        %% A list of typed tuples carries both layers —
        %% `[{atom(), pos_integer(), atom()}]` → `List(Tuple(Symbol, Integer, Symbol))`.
        {"list of typed tuples", <<"List(Tuple(Symbol, Integer, Symbol))">>,
            {type, 0, list, [{type, 0, tuple, [Sym, PosInt, Sym]}]}},
        {"map", <<"Dictionary">>, {type, 0, map, any}},
        {"pid", <<"Pid">>, {type, 0, pid, []}},
        {"fun", <<"Block">>, {type, 0, 'fun', []}},
        {"true", <<"True">>, {atom, 0, true}},
        {"false", <<"False">>, {atom, 0, false}},
        {"nil", <<"Nil">>, {atom, 0, nil}},
        {"term", <<"Dynamic">>, {type, 0, term, []}},
        {"any", <<"Dynamic">>, {type, 0, any, []}}
    ].

map_type_basic_test_() ->
    [
        {"map_type: " ++ Name, ?_assertEqual(Expected, beamtalk_spec_reader:map_type(Input))}
     || {Name, Expected, Input} <- map_type_basic_cases()
    ].

%% BT-6909: text has a different type on each side of the FFI boundary. A
%% parameter accepts a String (it is unwrapped on the way in); a returned
%% binary stays a raw `Binary`, and only a top-level charlist is converted to a
%% `String`. Each row: {Erlang type, as a parameter, as a result}.
text_type_by_position_test_() ->
    Rows = [
        {"binary()", <<"String | Binary">>, <<"Binary">>},
        {"unicode:unicode_binary()", <<"String | Binary">>, <<"Binary">>},
        {"unicode:chardata()", <<"Dynamic | String | Binary">>, <<"Dynamic | Binary">>},
        {"string()", <<"String | List">>, <<"String | List">>},
        {"[char()]", <<"String | List">>, <<"String | List">>},
        {"{ok, string()} | {error, atom()}", <<"Result(String | List, Exception)">>,
            <<"Result(String | List, Exception)">>},
        {"{ok, binary()} | {error, atom()}", <<"Result(String | Binary, Exception)">>,
            <<"Result(Binary, Exception)">>},
        {"[binary()]", <<"List(String | Binary)">>, <<"List(Binary)">>},
        {"[string()]", <<"List(String | List)">>, <<"List(List)">>},
        {"{atom(), string()}", <<"Tuple(Symbol, String | List)">>, <<"Tuple(Symbol, List)">>},
        {"#{a := binary(), b := string()}", <<"#{#a => String | Binary, #b => String | List}">>,
            <<"#{#a => Binary, #b => List}">>},
        %% A type that names the tag is a String on both sides.
        {"{beamtalk_string, binary()} | binary()", <<"String | Binary">>, <<"String | Binary">>},
        {"[{beamtalk_string, binary()}]", <<"List(String)">>, <<"List(String)">>}
    ],
    [
        {Erlang, fun() ->
            Type = parse_type_text(Erlang),
            ?assertEqual(Param, beamtalk_spec_reader:map_type(Type)),
            ?assertEqual(Result, beamtalk_spec_reader:map_return_type(Type))
        end}
     || {Erlang, Param, Result} <- Rows
    ].

map_type_non_neg_integer_test() ->
    ?assertEqual(<<"Integer">>, beamtalk_spec_reader:map_type({type, 0, non_neg_integer, []})).

map_type_pos_integer_test() ->
    ?assertEqual(<<"Integer">>, beamtalk_spec_reader:map_type({type, 0, pos_integer, []})).

map_type_no_return_test() ->
    ?assertEqual(<<"Dynamic">>, beamtalk_spec_reader:map_type({type, 0, no_return, []})).

map_type_var_test() ->
    ?assertEqual(<<"Dynamic">>, beamtalk_spec_reader:map_type({var, 0, 'T'})).

map_type_atom_literal_test() ->
    ?assertEqual(<<"Symbol">>, beamtalk_spec_reader:map_type({atom, 0, ok})).

map_type_iodata_test() ->
    ?assertEqual(<<"Dynamic">>, beamtalk_spec_reader:map_type({type, 0, iodata, []})).

map_type_iolist_test() ->
    ?assertEqual(<<"Dynamic">>, beamtalk_spec_reader:map_type({type, 0, iolist, []})).

map_type_node_test() ->
    ?assertEqual(<<"Symbol">>, beamtalk_spec_reader:map_type({type, 0, node, []})).

map_type_module_test() ->
    ?assertEqual(<<"Symbol">>, beamtalk_spec_reader:map_type({type, 0, module, []})).

map_type_char_test() ->
    ?assertEqual(<<"Integer">>, beamtalk_spec_reader:map_type({type, 0, char, []})).

map_type_byte_test() ->
    ?assertEqual(<<"Integer">>, beamtalk_spec_reader:map_type({type, 0, byte, []})).

map_type_string_test() ->
    %% `string()` widens to `String | List` so binary-backed
    %% Beamtalk Strings type-check against classic charlist-typed params.
    ?assertEqual(<<"String | List">>, beamtalk_spec_reader:map_type({type, 0, string, []})).

map_type_nonempty_string_test() ->
    %% `nonempty_string()` (e.g. `os:env_var_name()`) gets the same
    %% widened mapping as `string()`.
    ?assertEqual(
        <<"String | List">>, beamtalk_spec_reader:map_type({type, 0, nonempty_string, []})
    ).

map_type_list_of_char_test() ->
    %% `[char()]` is the expanded form of `string()` (a charlist is
    %% literally a list of char codes) — it must get the same `String | List`
    %% mapping as `string()`, not fall through to the generic element-carrying
    %% `List(Integer)` clause.
    ?assertEqual(
        <<"String | List">>,
        beamtalk_spec_reader:map_type({type, 0, list, [{type, 0, char, []}]})
    ).

map_type_list_with_char_elements_test() ->
    %% `[char() | [char()]]`, one level of `io_lib:chars()`: as a parameter it
    %% takes a String too, as a list without `char()` does not.
    Char = {type, 0, char, []},
    Deep = fun(List) -> {type, 0, List, [{type, 0, union, [Char, {type, 0, list, []}]}]} end,
    ?assertEqual(
        <<"String | List(Integer | List)">>, beamtalk_spec_reader:map_type(Deep(list))
    ),
    ?assertEqual(
        <<"String | List(Integer | List)">>, beamtalk_spec_reader:map_type(Deep(nonempty_list))
    ),
    Other = {type, 0, list, [{type, 0, union, [{type, 0, integer, []}, {type, 0, atom, []}]}]},
    ?assertEqual(<<"List(Integer | Symbol)">>, beamtalk_spec_reader:map_type(Other)).

map_type_nonempty_list_of_char_test() ->
    %% `nonempty_list(char())` gets the same treatment.
    ?assertEqual(
        <<"String | List">>,
        beamtalk_spec_reader:map_type({type, 0, nonempty_list, [{type, 0, char, []}]})
    ).

map_type_list_of_integer_still_carries_element_type_test() ->
    %% Regression guard: only `list(char())` specifically is treated as a
    %% charlist. A plain `[integer()]` (not `char()`) must still carry its
    %% element type as `List(Integer)`, unaffected by the char-list special case.
    ?assertEqual(
        <<"List(Integer)">>,
        beamtalk_spec_reader:map_type({type, 0, list, [{type, 0, integer, []}]})
    ).

map_type_union_dedups_flattened_members_test() ->
    %% `atom() | string() | binary()` (this is literally `io:format/0`'s
    %% definition) must not duplicate `String` — `string()` and `binary()` both
    %% expand to compound unions that share the `String` member. Members must be
    %% deduped after flattening, not deduped as whole branch strings.
    ?assertEqual(
        <<"Symbol | String | List | Binary">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [
                {type, 0, atom, []},
                {type, 0, string, []},
                {type, 0, binary, []}
            ]}
        )
    ).

map_type_range_test() ->
    ?assertEqual(
        <<"Integer">>,
        beamtalk_spec_reader:map_type({type, 0, range, [{integer, 0, 1}, {integer, 0, 10}]})
    ).

map_type_remote_type_test() ->
    ?assertEqual(
        <<"Dynamic">>,
        beamtalk_spec_reader:map_type({remote_type, 0, [{atom, 0, sets}, {atom, 0, set}, []]})
    ).

map_type_user_type_test() ->
    ?assertEqual(<<"Dynamic">>, beamtalk_spec_reader:map_type({user_type, 0, my_type, []})).

map_type_annotated_test() ->
    ?assertEqual(
        <<"Integer">>,
        beamtalk_spec_reader:map_type(
            {ann_type, 0, [{var, 0, 'X'}, {type, 0, integer, []}]}
        )
    ).

map_type_integer_literal_test() ->
    ?assertEqual(<<"Integer">>, beamtalk_spec_reader:map_type({integer, 0, 42})).

map_type_neg_integer_test() ->
    ?assertEqual(<<"Integer">>, beamtalk_spec_reader:map_type({type, 0, neg_integer, []})).

%% nonempty_list carries an informative element type as `List(T)`.
map_type_nonempty_list_test() ->
    ?assertEqual(
        <<"List(Integer)">>,
        beamtalk_spec_reader:map_type({type, 0, nonempty_list, [{type, 0, integer, []}]})
    ).

%% Union types — non-ok/error unions map each branch
map_type_union_test() ->
    ?assertEqual(
        <<"Integer | Float">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [{type, 0, integer, []}, {type, 0, float, []}]}
        )
    ).

%% Union types — dedup identical mapped types
map_type_union_dedup_test() ->
    %% integer() | non_neg_integer() both map to Integer
    ?assertEqual(
        <<"Integer">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [{type, 0, integer, []}, {type, 0, non_neg_integer, []}]}
        )
    ).

%% A union of plain literal atoms maps to a Beamtalk singleton union
%% (`#text | #json`) instead of collapsing to bare `Symbol`.
map_type_singleton_union_test() ->
    ?assertEqual(
        <<"#text | #json">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [{atom, 0, text}, {atom, 0, json}]}
        )
    ).

%% A wider atom enumeration (e.g. the eight log levels) maps each branch to a
%% singleton. `error` is deliberately excluded here — a bare `error` atom is
%% classified as a Result error branch, not a plain enumeration member.
map_type_singleton_union_many_test() ->
    ?assertEqual(
        <<"#emergency | #alert | #critical | #warning | #notice | #info | #debug">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [
                {atom, 0, emergency},
                {atom, 0, alert},
                {atom, 0, critical},
                {atom, 0, warning},
                {atom, 0, notice},
                {atom, 0, info},
                {atom, 0, debug}
            ]}
        )
    ).

%% A large atom union (e.g. file:posix(), 47 error codes) exceeds the
%% singleton-union cap and falls back to bare `Symbol` rather than producing a
%% noisy 47-member singleton union.
map_type_singleton_union_too_wide_falls_back_test() ->
    Atoms = [list_to_atom("e" ++ integer_to_list(N)) || N <- lists:seq(1, 20)],
    Branches = [{atom, 0, A} || A <- Atoms],
    ?assertEqual(
        <<"Symbol">>,
        beamtalk_spec_reader:map_type({type, 0, union, Branches})
    ).

%% A pure-atom enumeration that *contains* the bare atom `error` (or
%% `ok`) but also has atoms beyond `ok`/`error` is a genuine enum, so the
%% singleton-union path wins over ADR-0076 ok/error Result recognition. This
%% gives `logLevel/0`'s `... | error | ...` spec its narrow singleton union via
%% FFI inference.
map_type_singleton_union_with_error_atom_is_singleton_test() ->
    ?assertEqual(
        <<"#emergency | #error | #info | #debug">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [
                {atom, 0, emergency},
                {atom, 0, error},
                {atom, 0, info},
                {atom, 0, debug}
            ]}
        )
    ).

%% A union whose only atoms are `ok`/`error` stays a Result — ADR-0076
%% bare ok/error semantics are preserved (`has_non_result_atom/1` is false).
map_type_bare_ok_error_stays_result_test() ->
    ?assertEqual(
        <<"Result(Nil, Exception)">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [{atom, 0, ok}, {atom, 0, error}]}
        )
    ).

%% Tuple-form Result recognition is unaffected by the enum precedence —
%% a `{ok, T} | {error, E}` union with an extra plain atom is still a Result,
%% because a tuple branch makes `singleton_union_members/1` reject the union.
map_type_result_tuples_with_atom_stays_result_test() ->
    ?assertEqual(
        <<"Result(Integer, Exception) | Symbol">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [
                {type, 0, tuple, [{atom, 0, ok}, {type, 0, integer, []}]},
                {type, 0, tuple, [{atom, 0, error}, {type, 0, atom, []}]},
                {atom, 0, pending}
            ]}
        )
    ).

%% `undefined` is NOT mapped to `Nil`. The runtime does not
%% coerce Erlang `undefined` -> Beamtalk `nil` at the FFI boundary
%% (`beamtalk_erlang_proxy:coerce_result/1` passes it through), so the honest
%% type for a `value | undefined` enum is the singleton union `#value |
%% #undefined`, not `... | Nil`. A consumer must exact-match `#undefined`.
map_type_undefined_in_atom_union_is_singleton_not_nil_test() ->
    ?assertEqual(
        <<"#found | #undefined">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [{atom, 0, found}, {atom, 0, undefined}]}
        )
    ).

%% A lone `undefined` atom maps to `Symbol` (the runtime
%% value is the atom `undefined`, a Beamtalk Symbol), never `Nil`.
map_type_lone_undefined_is_symbol_test() ->
    ?assertEqual(
        <<"Symbol">>,
        beamtalk_spec_reader:map_type({atom, 0, undefined})
    ).

%% Duplicate atoms are deduped; a union that collapses to a single member is
%% rejected as a singleton union and falls back to `Symbol`.
map_type_singleton_union_dedup_to_single_test() ->
    ?assertEqual(
        <<"Symbol">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [{atom, 0, text}, {atom, 0, text}]}
        )
    ).

%% A mixed atom/non-atom union keeps the existing behaviour: the atom maps to
%% `Symbol`, deduped against the other members.
map_type_singleton_union_mixed_falls_back_test() ->
    ?assertEqual(
        <<"Symbol | Integer">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [{atom, 0, text}, {type, 0, integer, []}]}
        )
    ).

%% Boolean/Nil literal atoms are not treated as singletons — they keep their
%% True/False/Nil mappings even when unioned with other atoms.
map_type_singleton_union_excludes_boolean_test() ->
    ?assertEqual(
        <<"True | Symbol">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [{atom, 0, true}, {atom, 0, custom}]}
        )
    ).

%%% ---------------------------------------------------------------
%%% Union types — ok/error Result recognition (ADR 0076 Phase 2)
%%% ---------------------------------------------------------------

%% {ok, binary()} | {error, posix()} → Result(String | Binary, Exception)
map_type_result_ok_error_test() ->
    ?assertEqual(
        <<"Result(String | Binary, Exception)">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [
                {type, 0, tuple, [{atom, 0, ok}, {type, 0, binary, []}]},
                {type, 0, tuple, [{atom, 0, error}, {type, 0, atom, []}]}
            ]}
        )
    ).

%% {ok, pid()} | {error, term()} → Result(Pid, Exception)
map_type_result_pid_dynamic_test() ->
    ?assertEqual(
        <<"Result(Pid, Exception)">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [
                {type, 0, tuple, [{atom, 0, ok}, {type, 0, pid, []}]},
                {type, 0, tuple, [{atom, 0, error}, {type, 0, term, []}]}
            ]}
        )
    ).

%% BT-4023: the error side of an FFI Result is an Exception class whatever the
%% spec's reason type is — a narrow atom enumeration, a single atom, or term().
%% The FFI boundary wraps every error reason in an Exception (ADR 0101), so the
%% reason's own type never reaches the Result's error type argument. The one
%% refinement: a `#beamtalk_error{}` reason is typed `Error`.
map_type_result_error_side_is_always_exception_test_() ->
    Ok = {type, 0, tuple, [{atom, 0, ok}, {type, 0, binary, []}]},
    Err = fun(R) -> {type, 0, tuple, [{atom, 0, error}, R]} end,
    BtError = {type, 0, record, [{atom, 0, beamtalk_error}]},
    Cases = [
        {"atom()", {atom, 0, ok}, Err({type, 0, atom, []}), <<"Result(Nil, Exception)">>},
        {"term()", Ok, Err({type, 0, term, []}), <<"Result(String | Binary, Exception)">>},
        {"singleton", {atom, 0, ok}, Err({atom, 0, already_exists}), <<"Result(Nil, Exception)">>},
        {"enum", {atom, 0, ok}, Err({type, 0, union, [{atom, 0, closed}, {atom, 0, timeout}]}),
            <<"Result(Nil, Exception)">>},
        %% `#beamtalk_error{}` wraps to its kind's class, always an Error subclass.
        {"#beamtalk_error{}", Ok, Err(BtError), <<"Result(String | Binary, Error)">>}
    ],
    [
        {Name,
            ?_assertEqual(
                Expected,
                beamtalk_spec_reader:map_type({type, 0, union, [OkB, ErrB]})
            )}
     || {Name, OkB, ErrB, Expected} <- Cases
    ] ++
        [
            %% A `#beamtalk_error{}` branch alongside a raw-reason branch could
            %% wrap to any Exception class, so it stays `Exception`.
            {"#beamtalk_error{} | atom()",
                ?_assertEqual(
                    <<"Result(String | Binary, Exception)">>,
                    beamtalk_spec_reader:map_type(
                        {type, 0, union, [Ok, Err(BtError), Err({type, 0, atom, []})]}
                    )
                )}
        ].

%% ok | {error, E} → Result(Nil, Exception) (bare ok in union)
map_type_result_bare_ok_test() ->
    ?assertEqual(
        <<"Result(Nil, Exception)">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [
                {atom, 0, ok},
                {type, 0, tuple, [{atom, 0, error}, {type, 0, atom, []}]}
            ]}
        )
    ).

%% {ok, T} without error branch → Result(T, Exception)
map_type_result_ok_only_test() ->
    %% {ok, T} | other — ok branch present, no error branch
    ?assertEqual(
        <<"Result(String | Binary, Exception) | Integer">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [
                {type, 0, tuple, [{atom, 0, ok}, {type, 0, binary, []}]},
                {type, 0, integer, []}
            ]}
        )
    ).

%% {ok, T} as the sole branch in a union with no error branch
map_type_result_ok_only_pure_test() ->
    ?assertEqual(
        <<"Result(String | Binary, Exception)">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [
                {type, 0, tuple, [{atom, 0, ok}, {type, 0, binary, []}]}
            ]}
        )
    ).

%% {error, E} without ok branch → Result(Dynamic, Exception)
map_type_result_error_only_test() ->
    %% {error, E} | other — error branch present, no ok branch
    ?assertEqual(
        <<"Result(Dynamic, Exception) | Integer">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [
                {type, 0, tuple, [{atom, 0, error}, {type, 0, atom, []}]},
                {type, 0, integer, []}
            ]}
        )
    ).

%% {error, E} as the sole branch in a union with no ok branch
map_type_result_error_only_pure_test() ->
    ?assertEqual(
        <<"Result(Dynamic, Exception)">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [
                {type, 0, tuple, [{atom, 0, error}, {type, 0, atom, []}]}
            ]}
        )
    ).

%% {ok, T} | {error, E} | Other → Result(T, Exception) | Other
map_type_result_three_branch_test() ->
    ?assertEqual(
        <<"Result(String | Binary, Exception) | Integer">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [
                {type, 0, tuple, [{atom, 0, ok}, {type, 0, binary, []}]},
                {type, 0, tuple, [{atom, 0, error}, {type, 0, atom, []}]},
                {type, 0, integer, []}
            ]}
        )
    ).

%% term()/any() return type (no ok/error structure) → Dynamic (unchanged)
map_type_result_term_unchanged_test() ->
    ?assertEqual(<<"Dynamic">>, beamtalk_spec_reader:map_type({type, 0, term, []})),
    ?assertEqual(<<"Dynamic">>, beamtalk_spec_reader:map_type({type, 0, any, []})).

%% Bare error atom in union
map_type_result_bare_error_test() ->
    ?assertEqual(
        <<"Result(String | Binary, Exception)">>,
        beamtalk_spec_reader:map_type(
            {type, 0, union, [
                {type, 0, tuple, [{atom, 0, ok}, {type, 0, binary, []}]},
                {atom, 0, error}
            ]}
        )
    ).

%%% ---------------------------------------------------------------
%%% Real OTP module verification (ADR 0076 Phase 2)
%%% ---------------------------------------------------------------

%% file:read_file/1 → Result(Binary, Exception) return type
verify_file_read_file_result_test() ->
    BeamFile = code:which(file),
    ?assertNotEqual(non_existing, BeamFile),
    {ok, Specs} = beamtalk_spec_reader:read_specs(BeamFile),
    ReadFileSpecs = [
        S
     || S <- Specs,
        maps:get(name, S) =:= <<"read_file">>,
        maps:get(arity, S) =:= 1
    ],
    ?assert(length(ReadFileSpecs) > 0),
    [Spec | _] = ReadFileSpecs,
    RetType = maps:get(return_type, Spec),
    %% The ok type is Binary: a returned binary() is never a tagged String.
    ?assertEqual(<<"Result(Binary, Exception)">>, RetType).

%% os:putenv/2 params — `VarName :: env_var_name()` resolves to
%% `nonempty_string()` and `Value :: env_var_value()` resolves to `string()`
%% (both local user_types in os.erl). Both must map to `String | List`, not
%% `List` only — `os:putenv/2` accepts binaries fine at runtime on modern OTP.
verify_os_putenv_params_test() ->
    BeamFile = code:which(os),
    ?assertNotEqual(non_existing, BeamFile),
    {ok, Specs} = beamtalk_spec_reader:read_specs(BeamFile),
    PutenvSpecs = [
        S
     || S <- Specs,
        maps:get(name, S) =:= <<"putenv">>,
        maps:get(arity, S) =:= 2
    ],
    ?assert(length(PutenvSpecs) > 0),
    [Spec | _] = PutenvSpecs,
    Params = maps:get(params, Spec),
    ?assertEqual(2, length(Params)),
    lists:foreach(
        fun(P) ->
            ?assertEqual(<<"String | List">>, maps:get(type, P))
        end,
        Params
    ).

%% `io_lib:format/2`'s `Format` param resolves (via the remote type
%% `io:format()`) to the literal union `atom() | string() | binary()`.
%% `string()` and `binary()` both expand to compound unions sharing the
%% `String` member, so this is a real-world reproduction of the
%% flattened-member dedup bug: without the fix this would resolve to
%% `Symbol | String | List | String | Binary` (duplicated `String`).
verify_io_lib_format_param_dedups_test() ->
    BeamFile = code:which(io_lib),
    ?assertNotEqual(non_existing, BeamFile),
    {ok, Specs} = beamtalk_spec_reader:read_specs(BeamFile),
    FormatSpecs = [
        S
     || S <- Specs,
        maps:get(name, S) =:= <<"format">>,
        maps:get(arity, S) =:= 2
    ],
    ?assert(length(FormatSpecs) > 0),
    [Spec | _] = FormatSpecs,
    [FormatParam, _DataParam] = maps:get(params, Spec),
    ?assertEqual(<<"Symbol | String | List | Binary">>, maps:get(type, FormatParam)).

%% timer:send_after/2 → Result return type
verify_timer_send_after_result_test() ->
    BeamFile = code:which(timer),
    ?assertNotEqual(non_existing, BeamFile),
    {ok, Specs} = beamtalk_spec_reader:read_specs(BeamFile),
    SendAfterSpecs = [
        S
     || S <- Specs,
        maps:get(name, S) =:= <<"send_after">>,
        maps:get(arity, S) =:= 2
    ],
    ?assert(length(SendAfterSpecs) > 0),
    [Spec | _] = SendAfterSpecs,
    RetType = maps:get(return_type, Spec),
    %% The formatter always emits `Result(<OkType>, Exception)` (BT-4023).
    %% Anything else — e.g. `ResultFoo` — should fail.
    ?assertMatch(<<"Result(", _/binary>>, RetType),
    ?assertEqual(<<", Exception)">>, binary:part(RetType, byte_size(RetType), -12)).

%% application:start/1 → Result(Nil, ...) (bare ok in union)
verify_application_start_result_test() ->
    BeamFile = code:which(application),
    ?assertNotEqual(non_existing, BeamFile),
    {ok, Specs} = beamtalk_spec_reader:read_specs(BeamFile),
    StartSpecs = [
        S
     || S <- Specs,
        maps:get(name, S) =:= <<"start">>,
        maps:get(arity, S) =:= 1
    ],
    ?assert(length(StartSpecs) > 0),
    [Spec | _] = StartSpecs,
    RetType = maps:get(return_type, Spec),
    %% The error side of an FFI Result is always Exception (BT-4023).
    ?assertEqual(<<"Result(Nil, Exception)">>, RetType).

%%% ---------------------------------------------------------------
%%% Bounded fun with ok/error union (constraint resolution into Result)
%%% ---------------------------------------------------------------

%% Simulate: -spec read_file(Filename) -> {ok, Binary} | {error, Reason}
%%           when Filename :: binary(), Binary :: binary(), Reason :: atom().
%% This tests constraint resolution inside union branches.
bounded_fun_result_with_constraints_test() ->
    Forms = [
        {attribute, 1, export, [{read_file, 1}]},
        {attribute, 1, spec,
            {{read_file, 1}, [
                {type, 2, bounded_fun, [
                    {type, 2, 'fun', [
                        {type, 2, product, [{var, 2, 'Filename'}]},
                        {type, 2, union, [
                            {type, 2, tuple, [{atom, 2, ok}, {var, 2, 'Binary'}]},
                            {type, 2, tuple, [{atom, 2, error}, {var, 2, 'Reason'}]}
                        ]}
                    ]},
                    [
                        {type, 3, constraint, [
                            {atom, 3, is_subtype},
                            [{var, 3, 'Filename'}, {type, 3, binary, []}]
                        ]},
                        {type, 4, constraint, [
                            {atom, 4, is_subtype},
                            [{var, 4, 'Binary'}, {type, 4, binary, []}]
                        ]},
                        {type, 5, constraint, [
                            {atom, 5, is_subtype},
                            [{var, 5, 'Reason'}, {type, 5, atom, []}]
                        ]}
                    ]
                ]}
            ]}}
    ],
    Result = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    [Spec] = Result,
    ?assertEqual(<<"read_file">>, maps:get(name, Spec)),
    %% The union's type variables (Binary, Reason) must be resolved via constraints
    %% before Result recognition, yielding Result(Binary, Exception)
    ?assertEqual(<<"Result(Binary, Exception)">>, maps:get(return_type, Spec)).

%%% ---------------------------------------------------------------
%%% map_return_type/1 — lone (non-union) ok/error return specs (ADR 0121, BT-3498)
%%% ---------------------------------------------------------------

%% A lone `-> ok.` return spec infers Result(Nil, Exception): OkTypes = [nil],
%% so resolve_ok_type/1 = "Nil"; the error side is always Exception (BT-4023).
map_return_type_bare_ok_test() ->
    ?assertEqual(
        <<"Result(Nil, Exception)">>,
        beamtalk_spec_reader:map_return_type({atom, 0, ok})
    ).

%% A lone `-> error.` return spec infers Result(Dynamic, Exception): OkTypes = [],
%% so resolve_ok_type/1 = "Dynamic"; the runtime wraps the bare `error`'s nil
%% reason in an Exception, so the error side is Exception (BT-4023).
map_return_type_bare_error_test() ->
    ?assertEqual(
        <<"Result(Dynamic, Exception)">>,
        beamtalk_spec_reader:map_return_type({atom, 0, error})
    ).

%% A union return spec still dispatches through map_union/2 exactly as
%% map_type/1 already does — map_return_type/1 changes nothing about union
%% handling, only the lone-atom case.
map_return_type_union_test() ->
    ?assertEqual(
        <<"Result(Nil, Exception)">>,
        beamtalk_spec_reader:map_return_type(
            {type, 0, union, [
                {atom, 0, ok}, {type, 0, tuple, [{atom, 0, error}, {type, 0, atom, []}]}
            ]}
        )
    ).

%% Any other return type falls through unchanged to map_type/1.
map_return_type_other_test() ->
    ?assertEqual(<<"Integer">>, beamtalk_spec_reader:map_return_type({type, 0, integer, []})).

%% beamtalk_actor_ffi:unregister/1's actual spec shape — a bare, non-union
%% `-> ok.` return — now infers Result(Nil, Exception) end-to-end via
%% extract_specs_from_forms/1, not just via the map_return_type/1 unit.
extract_specs_bare_ok_return_test() ->
    Forms = [
        {attribute, 1, export, [{unregister, 1}]},
        {attribute, 1, spec,
            {{unregister, 1}, [
                {type, 2, 'fun', [
                    {type, 2, product, [{type, 2, term, []}]},
                    {atom, 2, ok}
                ]}
            ]}}
    ],
    [Spec] = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    ?assertEqual(<<"unregister">>, maps:get(name, Spec)),
    ?assertEqual(<<"Result(Nil, Exception)">>, maps:get(return_type, Spec)).

%% A lone, non-union bare-atom return spec on a bounded_fun clause (`when`
%% clause present for an unrelated param constraint) also gets Result
%% recognition via resolve_return_type_with_constraints/2's catch-all —
%% simulates `-spec f(X) -> ok when X :: binary().`.
bounded_fun_bare_ok_return_test() ->
    Forms = [
        {attribute, 1, export, [{f, 1}]},
        {attribute, 1, spec,
            {{f, 1}, [
                {type, 2, bounded_fun, [
                    {type, 2, 'fun', [
                        {type, 2, product, [{var, 2, 'X'}]},
                        {atom, 2, ok}
                    ]},
                    [
                        {type, 3, constraint, [
                            {atom, 3, is_subtype},
                            [{var, 3, 'X'}, {type, 3, binary, []}]
                        ]}
                    ]
                ]}
            ]}}
    ],
    [Spec] = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    ?assertEqual(<<"Result(Nil, Exception)">>, maps:get(return_type, Spec)).

%% A return type that is itself a constrained type variable resolving to a
%% lone `ok`/`error` atom also gets ADR-0121 Result recognition — simulates
%% `-spec f(X) -> T when T :: ok, X :: binary().`. This closes the gap the
%% PR #3900 review flagged: resolve_return_type_with_constraints/2's `{var,
%% ...}` clause must resolve through map_return_type/1, not delegate to
%% resolve_type_with_constraints/2 (which would call map_type/1 and produce
%% Symbol instead).
bounded_fun_constrained_var_bare_ok_return_test() ->
    Forms = [
        {attribute, 1, export, [{f, 1}]},
        {attribute, 1, spec,
            {{f, 1}, [
                {type, 2, bounded_fun, [
                    {type, 2, 'fun', [
                        {type, 2, product, [{var, 2, 'X'}]},
                        {var, 2, 'T'}
                    ]},
                    [
                        {type, 3, constraint, [
                            {atom, 3, is_subtype},
                            [{var, 3, 'T'}, {atom, 3, ok}]
                        ]},
                        {type, 4, constraint, [
                            {atom, 4, is_subtype},
                            [{var, 4, 'X'}, {type, 4, binary, []}]
                        ]}
                    ]
                ]}
            ]}}
    ],
    [Spec] = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    ?assertEqual(<<"Result(Nil, Exception)">>, maps:get(return_type, Spec)).

%% Critical regression guard: `resolve_type_with_constraints/2` is shared
%% between return-type resolution (redirected to `resolve_return_type_with_
%% constraints/2` by ADR 0121) and PARAM-type resolution
%% (`extract_param_names_with_constraints/2`'s catch-all clause, used for a
%% param type that is neither `{ann_type, ...}` nor a bare `{var, ...}` — a
%% literal type written directly, e.g. `-spec f(ok, Y) -> ... when Y :: ...`).
%% ADR 0121 deliberately leaves `resolve_type_with_constraints/2` itself
%% untouched so this shared param path keeps calling `map_type/1`, not
%% `map_return_type/1` — ADR-0076 Result recognition is a return-position-only
%% rule. A literal `ok` param type in a bounded_fun clause must stay Symbol.
bounded_fun_literal_ok_param_stays_symbol_test() ->
    Forms = [
        {attribute, 1, export, [{f, 2}]},
        {attribute, 1, spec,
            {{f, 2}, [
                {type, 2, bounded_fun, [
                    {type, 2, 'fun', [
                        {type, 2, product, [{atom, 2, ok}, {var, 2, 'Y'}]},
                        {type, 2, integer, []}
                    ]},
                    [
                        {type, 3, constraint, [
                            {atom, 3, is_subtype},
                            [{var, 3, 'Y'}, {type, 3, binary, []}]
                        ]}
                    ]
                ]}
            ]}}
    ],
    [Spec] = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    [Param1, _Param2] = maps:get(params, Spec),
    ?assertEqual(<<"Symbol">>, maps:get(type, Param1)).

%% An *annotated* bare atom in return position (e.g. `-spec f() -> Result ::
%% ok.`) must still get ADR-0121 Result recognition. Before this fix,
%% map_type/1's own {ann_type, ...} clause unwrapped the annotation and
%% recursed back into map_type/1 (not map_return_type/1), so the annotation
%% bypassed Result recognition entirely and mapped to Symbol. BT-3507.
map_return_type_annotated_bare_ok_test() ->
    ?assertEqual(
        <<"Result(Nil, Exception)">>,
        beamtalk_spec_reader:map_return_type(
            {ann_type, 0, [{var, 0, 'Result'}, {atom, 0, ok}]}
        )
    ).

map_return_type_annotated_bare_error_test() ->
    ?assertEqual(
        <<"Result(Dynamic, Exception)">>,
        beamtalk_spec_reader:map_return_type(
            {ann_type, 0, [{var, 0, 'Result'}, {atom, 0, error}]}
        )
    ).

%% Same shape end-to-end via extract_specs_from_forms/1, simulating
%% `-spec f() -> Result :: ok.`.
extract_specs_annotated_bare_ok_return_test() ->
    Forms = [
        {attribute, 1, export, [{f, 0}]},
        {attribute, 1, spec,
            {{f, 0}, [
                {type, 2, 'fun', [
                    {type, 2, product, []},
                    {ann_type, 2, [{var, 2, 'Result'}, {atom, 2, ok}]}
                ]}
            ]}}
    ],
    [Spec] = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    ?assertEqual(<<"f">>, maps:get(name, Spec)),
    ?assertEqual(<<"Result(Nil, Exception)">>, maps:get(return_type, Spec)).

%%% ---------------------------------------------------------------
%%% extract_param_names/1 — parameter name extraction
%%% ---------------------------------------------------------------

extract_param_names_annotated_test() ->
    ArgTypes = [
        {ann_type, 0, [{var, 0, 'From'}, {type, 0, integer, []}]},
        {ann_type, 0, [{var, 0, 'To'}, {type, 0, integer, []}]}
    ],
    Result = beamtalk_spec_reader:extract_param_names(ArgTypes),
    ?assertEqual(2, length(Result)),
    [P1, P2] = Result,
    ?assertEqual(<<"from">>, maps:get(name, P1)),
    ?assertEqual(<<"Integer">>, maps:get(type, P1)),
    ?assertEqual(<<"to">>, maps:get(name, P2)),
    ?assertEqual(<<"Integer">>, maps:get(type, P2)).

extract_param_names_bare_var_test() ->
    ArgTypes = [{var, 0, 'T'}],
    Result = beamtalk_spec_reader:extract_param_names(ArgTypes),
    ?assertEqual(1, length(Result)),
    [P1] = Result,
    ?assertEqual(<<"t">>, maps:get(name, P1)),
    ?assertEqual(<<"Dynamic">>, maps:get(type, P1)).

extract_param_names_no_var_test() ->
    ArgTypes = [{type, 0, integer, []}],
    Result = beamtalk_spec_reader:extract_param_names(ArgTypes),
    ?assertEqual(1, length(Result)),
    [P1] = Result,
    ?assertEqual(<<"arg">>, maps:get(name, P1)),
    ?assertEqual(<<"Integer">>, maps:get(type, P1)).

%%% ---------------------------------------------------------------
%%% extract_specs_from_forms/1 — processing abstract forms
%%% ---------------------------------------------------------------

extract_specs_from_forms_simple_test() ->
    Forms = [
        {attribute, 1, module, test_mod},
        {attribute, 2, export, [{foo, 1}]},
        {attribute, 2, spec,
            {{foo, 1}, [
                {type, 3, 'fun', [
                    {type, 3, product, [{type, 3, integer, []}]},
                    {type, 3, boolean, []}
                ]}
            ]}},
        {eof, 4}
    ],
    Result = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    ?assertEqual(1, length(Result)),
    [Spec] = Result,
    ?assertEqual(<<"foo">>, maps:get(name, Spec)),
    ?assertEqual(1, maps:get(arity, Spec)),
    ?assertEqual(<<"Boolean">>, maps:get(return_type, Spec)),
    [Param] = maps:get(params, Spec),
    ?assertEqual(<<"Integer">>, maps:get(type, Param)).

extract_specs_from_forms_bounded_fun_test() ->
    %% Simulate: -spec bar(X) -> X when X :: integer().
    Forms = [
        {attribute, 1, export, [{bar, 1}]},
        {attribute, 1, spec,
            {{bar, 1}, [
                {type, 2, bounded_fun, [
                    {type, 2, 'fun', [
                        {type, 2, product, [{var, 2, 'X'}]},
                        {var, 2, 'X'}
                    ]},
                    [
                        {type, 2, constraint, [
                            {atom, 2, is_subtype},
                            [{var, 2, 'X'}, {type, 2, integer, []}]
                        ]}
                    ]
                ]}
            ]}}
    ],
    Result = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    ?assertEqual(1, length(Result)),
    [Spec] = Result,
    ?assertEqual(<<"bar">>, maps:get(name, Spec)),
    ?assertEqual(<<"Integer">>, maps:get(return_type, Spec)),
    [Param] = maps:get(params, Spec),
    ?assertEqual(<<"x">>, maps:get(name, Param)),
    ?assertEqual(<<"Integer">>, maps:get(type, Param)).

extract_specs_skips_non_spec_forms_test() ->
    Forms = [
        {attribute, 1, module, test_mod},
        {attribute, 2, export, [{foo, 1}]},
        {function, 3, foo, 1, [{clause, 3, [{var, 3, '_X'}], [], [{atom, 3, ok}]}]},
        {eof, 4}
    ],
    Result = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    ?assertEqual([], Result).

%%% ---------------------------------------------------------------
%%% Multi-clause specs — union of return types
%%% ---------------------------------------------------------------

%% Multi-clause spec: two clauses with different return types produce a union.
multi_clause_different_returns_test() ->
    %% -spec baz(integer()) -> boolean()
    %%         ; (float()) -> atom().
    Forms = [
        {attribute, 1, export, [{baz, 1}]},
        {attribute, 1, spec,
            {{baz, 1}, [
                {type, 2, 'fun', [
                    {type, 2, product, [{type, 2, integer, []}]},
                    {type, 2, boolean, []}
                ]},
                {type, 3, 'fun', [
                    {type, 3, product, [{type, 3, float, []}]},
                    {type, 3, atom, []}
                ]}
            ]}}
    ],
    Result = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    ?assertEqual(1, length(Result)),
    [Spec] = Result,
    ?assertEqual(<<"baz">>, maps:get(name, Spec)),
    ?assertEqual(1, maps:get(arity, Spec)),
    %% Return type is union of both clauses
    ?assertEqual(<<"Boolean | Symbol">>, maps:get(return_type, Spec)),
    %% Param types are the union across clauses (BT-4457)
    [Param] = maps:get(params, Spec),
    ?assertEqual(<<"Integer | Float">>, maps:get(type, Param)).

%% BT-4457: an overloaded spec whose later clause takes an opaque type
%% (zstd:compress/2 -> `compress_parameters() | context()`) must not narrow
%% the parameter to the first clause's type.
multi_clause_opaque_param_widens_to_dynamic_test() ->
    Forms = [
        {attribute, 1, export, [{compress, 2}]},
        {attribute, 1, opaque, {context, {type, 1, tuple, any}, []}},
        {attribute, 1, spec,
            {{compress, 2}, [
                {type, 2, 'fun', [
                    {type, 2, product, [{type, 2, iodata, []}, {type, 2, map, any}]},
                    {type, 2, iodata, []}
                ]},
                {type, 3, 'fun', [
                    {type, 3, product, [{type, 3, iodata, []}, {user_type, 3, context, []}]},
                    {type, 3, iodata, []}
                ]}
            ]}}
    ],
    [Spec] = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    [_Data, Opts] = maps:get(params, Spec),
    ?assertEqual(<<"Dynamic">>, maps:get(type, Opts)).

%% Multi-clause spec: same return types collapse to a single type.
multi_clause_same_returns_test() ->
    %% -spec qux(integer()) -> boolean()
    %%         ; (float()) -> boolean().
    Forms = [
        {attribute, 1, export, [{qux, 1}]},
        {attribute, 1, spec,
            {{qux, 1}, [
                {type, 2, 'fun', [
                    {type, 2, product, [{type, 2, integer, []}]},
                    {type, 2, boolean, []}
                ]},
                {type, 3, 'fun', [
                    {type, 3, product, [{type, 3, float, []}]},
                    {type, 3, boolean, []}
                ]}
            ]}}
    ],
    Result = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    [Spec] = Result,
    %% Duplicate return types are deduped
    ?assertEqual(<<"Boolean">>, maps:get(return_type, Spec)).

%% Multi-clause with bounded_fun and plain fun clauses.
multi_clause_mixed_bounded_test() ->
    %% -spec mixed(X) -> X when X :: integer()
    %%           ; (binary()) -> boolean().
    Forms = [
        {attribute, 1, export, [{mixed, 1}]},
        {attribute, 1, spec,
            {{mixed, 1}, [
                {type, 2, bounded_fun, [
                    {type, 2, 'fun', [
                        {type, 2, product, [{var, 2, 'X'}]},
                        {var, 2, 'X'}
                    ]},
                    [
                        {type, 2, constraint, [
                            {atom, 2, is_subtype},
                            [{var, 2, 'X'}, {type, 2, integer, []}]
                        ]}
                    ]
                ]},
                {type, 3, 'fun', [
                    {type, 3, product, [{type, 3, binary, []}]},
                    {type, 3, boolean, []}
                ]}
            ]}}
    ],
    Result = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    [Spec] = Result,
    ?assertEqual(<<"Integer | Boolean">>, maps:get(return_type, Spec)),
    %% Params from first (bounded) clause
    [Param] = maps:get(params, Spec),
    ?assertEqual(<<"x">>, maps:get(name, Param)).

%% All unrecognizable clauses fall back to positional params + Dynamic.
multi_clause_all_unrecognized_test() ->
    Forms = [
        {attribute, 1, export, [{weird, 2}]},
        {attribute, 1, spec,
            {{weird, 2}, [
                {unknown_clause_form, 2},
                {another_unknown, 3}
            ]}}
    ],
    Result = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    [Spec] = Result,
    ?assertEqual(<<"weird">>, maps:get(name, Spec)),
    ?assertEqual(2, maps:get(arity, Spec)),
    ?assertEqual(<<"Dynamic">>, maps:get(return_type, Spec)),
    Params = maps:get(params, Spec),
    ?assertEqual(2, length(Params)),
    [P1, P2] = Params,
    ?assertEqual(<<"arg1">>, maps:get(name, P1)),
    ?assertEqual(<<"arg2">>, maps:get(name, P2)).

%% Zero-arity function spec.
zero_arity_spec_test() ->
    Forms = [
        {attribute, 1, export, [{now, 0}]},
        {attribute, 1, spec,
            {{now, 0}, [
                {type, 2, 'fun', [
                    {type, 2, product, []},
                    {type, 2, integer, []}
                ]}
            ]}}
    ],
    Result = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    [Spec] = Result,
    ?assertEqual(<<"now">>, maps:get(name, Spec)),
    ?assertEqual(0, maps:get(arity, Spec)),
    ?assertEqual(<<"Integer">>, maps:get(return_type, Spec)),
    ?assertEqual([], maps:get(params, Spec)).

%%% ---------------------------------------------------------------
%%% merge_return_types/1
%%% ---------------------------------------------------------------

merge_return_types_empty_test() ->
    ?assertEqual(<<"Dynamic">>, beamtalk_spec_reader:merge_return_types([])).

merge_return_types_single_test() ->
    ?assertEqual(<<"Integer">>, beamtalk_spec_reader:merge_return_types([<<"Integer">>])).

merge_return_types_multiple_distinct_test() ->
    ?assertEqual(
        <<"Integer | Boolean">>,
        beamtalk_spec_reader:merge_return_types([<<"Integer">>, <<"Boolean">>])
    ).

merge_return_types_dedup_test() ->
    ?assertEqual(
        <<"Integer">>,
        beamtalk_spec_reader:merge_return_types([<<"Integer">>, <<"Integer">>])
    ).

merge_return_types_dedup_preserves_order_test() ->
    ?assertEqual(
        <<"Integer | Boolean">>,
        beamtalk_spec_reader:merge_return_types([<<"Integer">>, <<"Boolean">>, <<"Integer">>])
    ).

merge_return_types_three_types_test() ->
    ?assertEqual(
        <<"Integer | Boolean | String">>,
        beamtalk_spec_reader:merge_return_types([<<"Integer">>, <<"Boolean">>, <<"String">>])
    ).

%%% ---------------------------------------------------------------
%%% read_specs_batch/1 — batch processing
%%% ---------------------------------------------------------------

%% Batch processing multiple OTP modules succeeds.
read_specs_batch_multiple_test() ->
    ListsBeam = code:which(lists),
    MapsBeam = code:which(maps),
    ?assertNotEqual(non_existing, ListsBeam),
    ?assertNotEqual(non_existing, MapsBeam),
    Results = beamtalk_spec_reader:read_specs_batch([ListsBeam, MapsBeam]),
    ?assertEqual(2, length(Results)),
    %% Check structure of each result
    lists:foreach(
        fun({ModName, {ok, Specs}}) ->
            ?assert(is_binary(ModName)),
            ?assert(is_list(Specs)),
            ?assert(length(Specs) > 0)
        end,
        Results
    ).

%% Batch processing with a nonexistent file returns error for that file.
read_specs_batch_with_error_test() ->
    ListsBeam = code:which(lists),
    ?assertNotEqual(non_existing, ListsBeam),
    Results = beamtalk_spec_reader:read_specs_batch([
        ListsBeam, "/nonexistent/fake.beam"
    ]),
    ?assertEqual(2, length(Results)),
    %% First should succeed
    {<<"lists">>, {ok, ListsSpecs}} = lists:nth(1, Results),
    ?assert(length(ListsSpecs) > 0),
    %% Second should fail
    {<<"fake">>, {error, _}} = lists:nth(2, Results).

%% Batch processing empty list returns empty list.
read_specs_batch_empty_test() ->
    Results = beamtalk_spec_reader:read_specs_batch([]),
    ?assertEqual([], Results).

%% Batch result module names are correct binaries.
read_specs_batch_module_names_test() ->
    ListsBeam = code:which(lists),
    Results = beamtalk_spec_reader:read_specs_batch([ListsBeam]),
    [{ModName, _}] = Results,
    ?assertEqual(<<"lists">>, ModName).

%%% ---------------------------------------------------------------
%%% add_export_only_entries/2 — exports without specs (BT-4574)
%%% ---------------------------------------------------------------

%% With no specs at all, every export becomes an export-only entry.
add_export_only_entries_no_specs_test() ->
    ListsBeam = code:which(lists),
    Entries = beamtalk_spec_reader:add_export_only_entries(ListsBeam, []),
    ?assert(
        lists:member(#{name => <<"reverse">>, arity => 1, export_only => true}, Entries)
    ),
    ?assert(lists:all(fun(#{export_only := true}) -> true end, Entries)),
    ?assertEqual(length(lists:module_info(exports)), length(Entries)).

%% A spec'd export keeps its spec entry and gets no export-only duplicate;
%% an export without a spec (`module_info/0') is appended.
add_export_only_entries_skips_specced_test() ->
    ListsBeam = code:which(lists),
    {ok, Specs} = beamtalk_spec_reader:read_specs(ListsBeam),
    Entries = beamtalk_spec_reader:add_export_only_entries(ListsBeam, Specs),
    ?assertEqual(Specs, lists:sublist(Entries, length(Specs))),
    ExportOnly = [{N, A} || #{name := N, arity := A, export_only := true} <- Entries],
    ?assertNot(lists:member({<<"reverse">>, 1}, ExportOnly)),
    ?assert(lists:member({<<"module_info">>, 0}, ExportOnly)).

%% An unreadable `.beam' leaves the specs unchanged.
add_export_only_entries_missing_beam_test() ->
    Specs = [#{name => <<"f">>, arity => 0, params => [], return_type => <<"Integer">>}],
    ?assertEqual(
        Specs,
        beamtalk_spec_reader:add_export_only_entries("missing_bt4574.beam", Specs)
    ).

%% Parallel batch processing must produce exactly the same results,
%% in the same order, as a sequential `read_specs/1' map — across a batch large
%% enough to span multiple worker chunks and to exercise the shared remote-type
%% memo (several of these modules reference remote types like `sets:set()').
read_specs_batch_matches_sequential_test() ->
    Mods = [lists, maps, sets, dict, queue, gb_trees, gb_sets, array, ordsets, proplists],
    Beams = [code:which(M) || M <- Mods],
    [?assertNotEqual(non_existing, B) || B <- Beams],
    Sequential = [
        begin
            ModName = list_to_binary(atom_to_list(M)),
            {ModName, beamtalk_spec_reader:read_specs(B)}
        end
     || {M, B} <- lists:zip(Mods, Beams)
    ],
    Parallel = beamtalk_spec_reader:read_specs_batch(Beams),
    ?assertEqual(Sequential, Parallel).

%%% ---------------------------------------------------------------
%%% Remote spec form (module:function/arity)
%%% ---------------------------------------------------------------

extract_specs_remote_spec_test() ->
    %% Remote spec: {attribute, _, spec, {{Module, Name, Arity}, Clauses}}
    Forms = [
        {attribute, 1, export, [{remote_fn, 1}]},
        {attribute, 1, spec,
            {{other_mod, remote_fn, 1}, [
                {type, 2, 'fun', [
                    {type, 2, product, [{type, 2, integer, []}]},
                    {type, 2, atom, []}
                ]}
            ]}}
    ],
    Result = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    ?assertEqual(1, length(Result)),
    [Spec] = Result,
    ?assertEqual(<<"remote_fn">>, maps:get(name, Spec)),
    ?assertEqual(1, maps:get(arity, Spec)),
    ?assertEqual(<<"Symbol">>, maps:get(return_type, Spec)).

%%% ---------------------------------------------------------------
%%% Export filtering — only exported functions appear in specs
%%% ---------------------------------------------------------------

%% Specs for internal (non-exported) functions are excluded.
extract_specs_filters_unexported_test() ->
    Forms = [
        {attribute, 1, module, test_mod},
        {attribute, 2, export, [{public_fn, 1}]},
        {attribute, 3, spec,
            {{public_fn, 1}, [
                {type, 4, 'fun', [
                    {type, 4, product, [{type, 4, integer, []}]},
                    {type, 4, boolean, []}
                ]}
            ]}},
        {attribute, 5, spec,
            {{internal_fn, 2}, [
                {type, 6, 'fun', [
                    {type, 6, product, [{type, 6, binary, []}, {type, 6, atom, []}]},
                    {type, 6, list, []}
                ]}
            ]}},
        {attribute, 7, spec,
            {{another_internal, 0}, [
                {type, 8, 'fun', [
                    {type, 8, product, []},
                    {type, 8, atom, []}
                ]}
            ]}},
        {eof, 9}
    ],
    Result = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    %% Only the exported function should appear
    ?assertEqual(1, length(Result)),
    [Spec] = Result,
    ?assertEqual(<<"public_fn">>, maps:get(name, Spec)),
    ?assertEqual(1, maps:get(arity, Spec)).

%% Multiple export attributes are combined.
extract_specs_multiple_export_attrs_test() ->
    Forms = [
        {attribute, 1, module, test_mod},
        {attribute, 2, export, [{foo, 1}]},
        {attribute, 3, export, [{bar, 0}]},
        {attribute, 4, spec,
            {{foo, 1}, [
                {type, 5, 'fun', [
                    {type, 5, product, [{type, 5, integer, []}]},
                    {type, 5, boolean, []}
                ]}
            ]}},
        {attribute, 6, spec,
            {{bar, 0}, [
                {type, 7, 'fun', [
                    {type, 7, product, []},
                    {type, 7, atom, []}
                ]}
            ]}},
        {attribute, 8, spec,
            {{internal, 1}, [
                {type, 9, 'fun', [
                    {type, 9, product, [{type, 9, atom, []}]},
                    {type, 9, binary, []}
                ]}
            ]}},
        {eof, 10}
    ],
    Result = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    ?assertEqual(2, length(Result)),
    %% By name, not in the order of the file.
    ?assertEqual([<<"bar">>, <<"foo">>], [maps:get(name, S) || S <- Result]).

%% No export attributes means no specs are returned.
extract_specs_no_exports_returns_empty_test() ->
    Forms = [
        {attribute, 1, module, test_mod},
        {attribute, 2, spec,
            {{hidden, 1}, [
                {type, 3, 'fun', [
                    {type, 3, product, [{type, 3, integer, []}]},
                    {type, 3, atom, []}
                ]}
            ]}},
        {eof, 4}
    ],
    Result = beamtalk_spec_reader:extract_specs_from_forms(Forms),
    ?assertEqual([], Result).

%%% ---------------------------------------------------------------
%%% Graceful fallback — .beam without debug_info
%%% ---------------------------------------------------------------

read_specs_no_debug_info_test() ->
    %% Compile a simple module without debug_info, then try to read specs.
    %% We compile to a temp directory.
    TmpDir = make_tmp_dir(),
    try
        Forms = [
            {attribute, erl_anno:new(1), module, test_no_debug},
            {attribute, erl_anno:new(1), export, [{hello, 0}]},
            {function, erl_anno:new(1), hello, 0, [
                {clause, erl_anno:new(1), [], [], [{atom, erl_anno:new(1), world}]}
            ]},
            {eof, erl_anno:new(1)}
        ],
        %% Compile WITHOUT debug_info
        {test_no_debug, BeamBin} = beamtalk_test_module:compile(Forms),
        BeamFile = filename:join(TmpDir, "test_no_debug.beam"),
        ok = file:write_file(BeamFile, BeamBin),
        Result = beamtalk_spec_reader:read_specs(BeamFile),
        ?assertEqual({error, no_debug_info}, Result)
    after
        cleanup_tmp_dir(TmpDir)
    end.

%%% ---------------------------------------------------------------
%%% Edge cases from ADR 0075
%%% ---------------------------------------------------------------

%% opaque types map to Dynamic
map_type_opaque_via_user_type_test() ->
    %% Opaque types appear as user_type in abstract code
    ?assertEqual(<<"Dynamic">>, beamtalk_spec_reader:map_type({user_type, 0, opaque_type, []})).

%% Typed map (#{key := Type}) maps to a closed map shape (ADR 0147)
map_type_typed_map_test() ->
    ?assertEqual(
        <<"#{#key => Integer}">>,
        beamtalk_spec_reader:map_type(
            {type, 0, map, [
                {type, 0, map_field_exact, [{atom, 0, key}, {type, 0, integer, []}]}
            ]}
        )
    ).

%% Unknown/unrecognized type forms map to Dynamic
map_type_unknown_form_test() ->
    ?assertEqual(<<"Dynamic">>, beamtalk_spec_reader:map_type({unknown_form, 0, something})).

%%% ---------------------------------------------------------------
%%% Type resolution — user_type and remote_type
%%% ---------------------------------------------------------------

%% Local user_type resolution: a type alias resolves to its definition.
%% Uses process dictionary directly to simulate what read_specs does.
%% White-box: plants the `beamtalk_type_registry` / `beamtalk_opaque_set` / `beamtalk_type_depth` process-dictionary state `read_specs` sets up, to resolve a type without reading a beam.
resolve_user_type_local_test() ->
    %% -type my_int() :: integer().
    %% user_type my_int should resolve to Integer
    Registry = #{{my_int, 0} => {type, 1, integer, []}},
    OpaqueSet = sets:new(),
    put(beamtalk_type_registry, Registry),
    put(beamtalk_opaque_set, OpaqueSet),
    put(beamtalk_type_depth, 0),
    try
        ?assertEqual(
            <<"Integer">>,
            beamtalk_spec_reader:map_type({user_type, 0, my_int, []})
        )
    after
        erase(beamtalk_type_registry),
        erase(beamtalk_opaque_set),
        erase(beamtalk_type_depth)
    end.

%% beamtalk_object() maps to Object (the BT root class), not Tuple.
%% This is a special case — beamtalk_object() is defined as tuple() in
%% beamtalk.hrl, but it represents "any Beamtalk object" in the type system.
resolve_user_type_beamtalk_object_test() ->
    %% Should resolve to Object regardless of type registry contents
    ?assertEqual(
        <<"Object">>,
        beamtalk_spec_reader:map_type({user_type, 0, beamtalk_object, []})
    ).

%% Chained user_type resolution: type aliases referencing other type aliases.
%% White-box: plants the `beamtalk_type_registry` / `beamtalk_opaque_set` / `beamtalk_type_depth` process-dictionary state `read_specs` sets up, to resolve a type without reading a beam.
resolve_user_type_chained_test() ->
    %% -type base() :: atom().
    %% -type alias() :: base().
    Registry = #{
        {base, 0} => {type, 1, atom, []},
        {alias, 0} => {user_type, 1, base, []}
    },
    OpaqueSet = sets:new(),
    put(beamtalk_type_registry, Registry),
    put(beamtalk_opaque_set, OpaqueSet),
    put(beamtalk_type_depth, 0),
    try
        ?assertEqual(
            <<"Symbol">>,
            beamtalk_spec_reader:map_type({user_type, 0, alias, []})
        )
    after
        erase(beamtalk_type_registry),
        erase(beamtalk_opaque_set),
        erase(beamtalk_type_depth)
    end.

%% User_type referencing a union resolves correctly.
%% White-box: plants the `beamtalk_type_registry` / `beamtalk_opaque_set` / `beamtalk_type_depth` process-dictionary state `read_specs` sets up, to resolve a type without reading a beam.
resolve_user_type_union_test() ->
    %% -type my_result() :: {ok, binary()} | {error, atom()}.
    Registry = #{
        {my_result, 0} =>
            {type, 1, union, [
                {type, 1, tuple, [{atom, 1, ok}, {type, 1, binary, []}]},
                {type, 1, tuple, [{atom, 1, error}, {type, 1, atom, []}]}
            ]}
    },
    OpaqueSet = sets:new(),
    put(beamtalk_type_registry, Registry),
    put(beamtalk_opaque_set, OpaqueSet),
    put(beamtalk_type_depth, 0),
    try
        ?assertEqual(
            <<"Result(String | Binary, Exception)">>,
            beamtalk_spec_reader:map_type({user_type, 0, my_result, []})
        )
    after
        erase(beamtalk_type_registry),
        erase(beamtalk_opaque_set),
        erase(beamtalk_type_depth)
    end.

%% Opaque types remain Dynamic even when definition is available.
%% White-box: plants the `beamtalk_type_registry` / `beamtalk_opaque_set` / `beamtalk_type_depth` process-dictionary state `read_specs` sets up, to resolve a type without reading a beam.
resolve_opaque_stays_dynamic_test() ->
    %% -opaque my_opaque() :: integer().
    Registry = #{{my_opaque, 0} => {type, 1, integer, []}},
    OpaqueSet = sets:from_list([{my_opaque, 0}]),
    put(beamtalk_type_registry, Registry),
    put(beamtalk_opaque_set, OpaqueSet),
    put(beamtalk_type_depth, 0),
    try
        ?assertEqual(
            <<"Dynamic">>,
            beamtalk_spec_reader:map_type({user_type, 0, my_opaque, []})
        )
    after
        erase(beamtalk_type_registry),
        erase(beamtalk_opaque_set),
        erase(beamtalk_type_depth)
    end.

%% Recursive type hits depth limit and returns Dynamic.
%% White-box: plants the `beamtalk_type_registry` / `beamtalk_opaque_set` state and reads back `beamtalk_type_depth` to pin the recursion depth limit; no public accessor.
resolve_recursive_type_depth_limit_test() ->
    %% -type tree() :: {node, tree(), tree()} | leaf.
    Registry = #{
        {tree, 0} =>
            {type, 1, union, [
                {type, 1, tuple, [
                    {atom, 1, node},
                    {user_type, 1, tree, []},
                    {user_type, 1, tree, []}
                ]},
                {atom, 1, leaf}
            ]}
    },
    OpaqueSet = sets:new(),
    put(beamtalk_type_registry, Registry),
    put(beamtalk_opaque_set, OpaqueSet),
    put(beamtalk_type_depth, 0),
    try
        %% Should not crash; resolves to some type with depth limiting
        Result = beamtalk_spec_reader:map_type({user_type, 0, tree, []}),
        ?assert(is_binary(Result)),
        %% Depth counter should be restored to 0 after resolution
        ?assertEqual(0, get(beamtalk_type_depth))
    after
        erase(beamtalk_type_registry),
        erase(beamtalk_opaque_set),
        erase(beamtalk_type_depth)
    end.

%% Remote type resolution: file:posix() resolves to Symbol (it's atom()).
resolve_remote_type_posix_test() ->
    %% Use read_specs on file.beam — posix() should resolve to Symbol (atom)
    BeamFile = code:which(file),
    ?assertNotEqual(non_existing, BeamFile),
    {ok, Specs} = beamtalk_spec_reader:read_specs(BeamFile),
    ReadFileSpecs = [
        S
     || S <- Specs,
        maps:get(name, S) =:= <<"read_file">>,
        maps:get(arity, S) =:= 1
    ],
    ?assert(length(ReadFileSpecs) > 0),
    [Spec | _] = ReadFileSpecs,
    %% posix() in error branch should resolve to Symbol (since posix() = atom())
    ?assertEqual(<<"Result(Binary, Exception)">>, maps:get(return_type, Spec)).

%% Remote type resolution: disk_log error types resolve.
resolve_remote_type_disk_log_test() ->
    BeamFile = code:which(disk_log),
    case BeamFile of
        non_existing ->
            ok;
        _ ->
            {ok, Specs} = beamtalk_spec_reader:read_specs(BeamFile),
            NextFileSpecs = [
                S
             || S <- Specs,
                maps:get(name, S) =:= <<"next_file">>,
                maps:get(arity, S) =:= 1
            ],
            ?assert(length(NextFileSpecs) > 0),
            [Spec | _] = NextFileSpecs,
            RetType = maps:get(return_type, Spec),
            %% Should be Result(Nil, Symbol | Tuple...) instead of Result(Nil, Dynamic).
            %% The error tuples carry their positional element types
            %% (`{error, Reason}` shapes), so the Tuple branches are parametric.
            %% The `string()`-typed element widens to `String | List`.
            ?assertEqual(
                <<"Result(Nil, Exception)">>,
                RetType
            )
    end.

%% Remote type references into preloaded modules (`erlang`, `init`,
%% `erts_internal`, ...) resolve via `code:get_object_code/1` — preloaded
%% modules do have a `.beam` on disk, `code:which/1` just doesn't return it.
%%
%% `erlang:timestamp()` is defined as `{non_neg_integer(), non_neg_integer(),
%% non_neg_integer()}`. The positional element types are carried,
%% so it maps to `Tuple(Integer, Integer, Integer)`.
resolve_remote_type_erlang_preloaded_test() ->
    case code:get_object_code(erlang) of
        error ->
            ok;
        {_, Bin, _} ->
            case beam_lib:chunks(Bin, [abstract_code]) of
                {ok, {_, [{abstract_code, {raw_abstract_v1, _}}]}} ->
                    ?assertEqual(
                        <<"Tuple(Integer, Integer, Integer)">>,
                        beamtalk_spec_reader:map_type(
                            {remote_type, 0, [{atom, 0, erlang}, {atom, 0, timestamp}, []]}
                        )
                    );
                _ ->
                    %% Abstract code stripped — can't exercise the happy path.
                    ok
            end
    end.

%% Also verify that a Result-shaped union type in a preloaded module
%% resolves correctly. `prim_file:prim_file_name_error()` is
%% defined as `error | ignore | warning` — the bare `error` atom should be
%% classified as a Result error branch (with Nil reason), and the remaining
%% `ignore | warning` atoms fall through to the Symbol union.
resolve_remote_type_prim_file_preloaded_test() ->
    case code:get_object_code(prim_file) of
        error ->
            ok;
        {_, Bin, _} ->
            case beam_lib:chunks(Bin, [abstract_code]) of
                {ok, {_, [{abstract_code, {raw_abstract_v1, _}}]}} ->
                    %% `prim_file:prim_file_name_error()` is the pure-atom
                    %% enum `error | ignore | warning`. Although it contains the bare
                    %% atom `error`, the enum precedence rule narrows it to a
                    %% singleton union.
                    ?assertEqual(
                        <<"#error | #ignore | #warning">>,
                        beamtalk_spec_reader:map_type(
                            {remote_type, 0, [
                                {atom, 0, prim_file},
                                {atom, 0, prim_file_name_error},
                                []
                            ]}
                        )
                    );
                _ ->
                    ok
            end
    end.

%% map_type/1 without context still returns Dynamic for user_type.
map_type_user_type_no_context_test() ->
    %% When called outside read_specs, no type registry is set
    ?assertEqual(<<"Dynamic">>, beamtalk_spec_reader:map_type({user_type, 0, foo, []})).

%% map_type/1 without context still returns Dynamic for remote_type.
%% (remote_type resolution requires depth context; without it, should not crash)
map_type_remote_type_no_context_resolves_test() ->
    %% When called outside read_specs for a known OTP type, it may still resolve
    %% since resolve_remote_type handles missing depth gracefully
    Result = beamtalk_spec_reader:map_type(
        {remote_type, 0, [{atom, 0, file}, {atom, 0, posix}, []]}
    ),
    ?assert(is_binary(Result)).

%%% ---------------------------------------------------------------
%%% Helpers
%%% ---------------------------------------------------------------

make_tmp_dir() ->
    TmpDir = filename:join(
        binary_to_list(element(2, beamtalk_file:'tempDirectory'())),
        "bt_spec_reader_test_" ++ beamtalk_test_unique:id()
    ),
    ok = filelib:ensure_dir(filename:join(TmpDir, "x")),
    TmpDir.

cleanup_tmp_dir(TmpDir) ->
    lists:foreach(
        fun(F) -> file:delete(F) end,
        filelib:wildcard(filename:join(TmpDir, "*"))
    ),
    file:del_dir(TmpDir).

%%% ---------------------------------------------------------------
%%% read_raw_specs/1 — reading raw spec forms from .beam files
%%% ---------------------------------------------------------------

%% Raw specs from lists.beam includes reverse/1.
read_raw_specs_lists_test() ->
    BeamFile = code:which(lists),
    ?assertNotEqual(non_existing, BeamFile),
    {ok, RawSpecs} = beamtalk_spec_reader:read_raw_specs(BeamFile),
    ?assert(is_list(RawSpecs)),
    ?assert(length(RawSpecs) > 0),
    %% Each entry is {Name, Arity, Form}
    [{N1, A1, _F1} | _] = RawSpecs,
    ?assert(is_atom(N1)),
    ?assert(is_integer(A1)),
    %% reverse/1 should be present
    ReverseRaw = [{N, A, F} || {N, A, F} <- RawSpecs, N =:= reverse, A =:= 1],
    ?assert(length(ReverseRaw) > 0).

%% Raw specs only includes exported functions.
read_raw_specs_filters_unexported_test() ->
    BeamFile = code:which(lists),
    ?assertNotEqual(non_existing, BeamFile),
    {ok, RawSpecs} = beamtalk_spec_reader:read_raw_specs(BeamFile),
    Exports = lists:module_info(exports),
    ExportSet = sets:from_list(Exports),
    lists:foreach(
        fun({Name, Arity, _Form}) ->
            ?assert(sets:is_element({Name, Arity}, ExportSet))
        end,
        RawSpecs
    ).

%% Raw specs from a nonexistent file returns error.
read_raw_specs_nonexistent_test() ->
    Result = beamtalk_spec_reader:read_raw_specs("/nonexistent/path.beam"),
    ?assertMatch({error, _}, Result).

%%% ---------------------------------------------------------------
%%% format_erlang_spec/1 — pretty-printing raw spec forms
%%% ---------------------------------------------------------------

%% Formatting a raw spec produces a valid -spec string.
format_erlang_spec_test() ->
    BeamFile = code:which(lists),
    {ok, RawSpecs} = beamtalk_spec_reader:read_raw_specs(BeamFile),
    ReverseRaw = [{N, A, F} || {N, A, F} <- RawSpecs, N =:= reverse, A =:= 1],
    [{_, _, Form}] = ReverseRaw,
    Formatted = beamtalk_spec_reader:format_erlang_spec(Form),
    ?assert(is_binary(Formatted)),
    %% Should start with -spec
    ?assertMatch(<<"-spec ", _/binary>>, Formatted),
    %% Should contain the function name
    ?assertNotEqual(nomatch, binary:match(Formatted, <<"reverse">>)).

%% Formatting a spec for a bounded_fun (with when constraints) works.
format_erlang_spec_bounded_test() ->
    BeamFile = code:which(maps),
    {ok, RawSpecs} = beamtalk_spec_reader:read_raw_specs(BeamFile),
    %% maps:get/2 typically has a `when` constraint
    GetRaw = [{N, A, F} || {N, A, F} <- RawSpecs, N =:= get, A =:= 2],
    case GetRaw of
        [{_, _, Form} | _] ->
            Formatted = beamtalk_spec_reader:format_erlang_spec(Form),
            ?assert(is_binary(Formatted)),
            ?assertMatch(<<"-spec ", _/binary>>, Formatted);
        [] ->
            %% maps:get/2 may not have a spec in all OTP versions
            ok
    end.

%%% ---------------------------------------------------------------
%%% read_types/1 — reading type definitions from .beam files
%%% ---------------------------------------------------------------

%% Reading types from disk_log.beam returns type definitions.
read_types_disk_log_test() ->
    BeamFile = code:which(disk_log),
    case BeamFile of
        non_existing ->
            %% disk_log may not be available in all environments
            ok;
        _ ->
            {ok, Types} = beamtalk_spec_reader:read_types(BeamFile),
            ?assert(is_list(Types)),
            ?assert(length(Types) > 0),
            %% Each entry is {Name, Arity, Form}
            [{TN, TA, _TF} | _] = Types,
            ?assert(is_atom(TN)),
            ?assert(is_integer(TA))
    end.

%% Reading types from gen_server.beam returns type definitions.
read_types_gen_server_test() ->
    BeamFile = code:which(gen_server),
    ?assertNotEqual(non_existing, BeamFile),
    {ok, Types} = beamtalk_spec_reader:read_types(BeamFile),
    ?assert(is_list(Types)),
    ?assert(length(Types) > 0).

%% Reading types from a preloaded module (erlang): no .beam on disk, so a beam_lib error.
read_types_preloaded_test() ->
    case code:which(erlang) of
        preloaded ->
            %% A preloaded module has no .beam on disk: a structured error,
            %% never a crash.
            ?assertMatch({error, {beam_lib, _}}, beamtalk_spec_reader:read_types(preloaded));
        BeamFile ->
            %% Some environments keep erlang.beam on disk: either its types
            %% are read or it carries no debug info.
            case beamtalk_spec_reader:read_types(BeamFile) of
                {ok, Types} -> ?assert(is_list(Types) andalso Types =/= []);
                {error, no_debug_info} -> ok
            end
    end.

%% Reading types from a nonexistent file returns error.
read_types_nonexistent_test() ->
    Result = beamtalk_spec_reader:read_types("/nonexistent/path.beam"),
    ?assertMatch({error, _}, Result).

%%% ---------------------------------------------------------------
%%% format_erlang_type/1 — pretty-printing type definitions
%%% ---------------------------------------------------------------

%% Formatting a type from gen_server produces a valid -type string.
format_erlang_type_test() ->
    BeamFile = code:which(gen_server),
    {ok, Types} = beamtalk_spec_reader:read_types(BeamFile),
    ?assert(length(Types) > 0),
    [{_, _, Form} | _] = Types,
    Formatted = beamtalk_spec_reader:format_erlang_type(Form),
    ?assert(is_binary(Formatted)),
    %% Should start with -type
    ?assertMatch(<<"-type ", _/binary>>, Formatted).

%%% ---------------------------------------------------------------
%%% parallel_map/3 — internal concurrency helper (TEST export)
%%% ---------------------------------------------------------------

%% parallel_map/3 with N =< 1 takes the lists:map fast path (no spawn).
parallel_map_single_scheduler_test() ->
    Result = beamtalk_spec_reader:parallel_map(fun(X) -> X * 2 end, [1, 2, 3], 1),
    ?assertEqual([2, 4, 6], Result).

%%% ---------------------------------------------------------------
%%% read_raw_specs/1 — module-qualified spec form {_Mod, Name, Arity}
%%% ---------------------------------------------------------------

%% A BEAM compiled with a module-qualified spec attribute causes read_raw_specs/1
%% to match the {_Mod, Name, Arity} clause (lines 225-228 in beamtalk_spec_reader.erl).
read_raw_specs_module_qualified_spec_test() ->
    %% Build a minimal module whose only spec uses the qualified form
    %% -spec modqual_spec_test:foo(integer()) -> integer().
    Forms = [
        {attribute, 1, module, modqual_spec_test},
        {attribute, 2, export, [{foo, 1}]},
        {attribute, 3, spec,
            {
                {modqual_spec_test, foo, 1},
                [
                    {type, 3, 'fun', [
                        {type, 3, product, [{type, 3, integer, []}]},
                        {type, 3, integer, []}
                    ]}
                ]
            }},
        {function, 4, foo, 1, [
            {clause, 4, [{var, 4, 'X'}], [], [{var, 4, 'X'}]}
        ]},
        {eof, 5}
    ],
    {modqual_spec_test, BeamBin} = beamtalk_test_module:compile(Forms, [debug_info]),
    TmpDir = make_tmp_dir(),
    BeamFile = filename:join(TmpDir, "modqual_spec_test.beam"),
    ok = file:write_file(BeamFile, BeamBin),
    try
        {ok, RawSpecs} = beamtalk_spec_reader:read_raw_specs(BeamFile),
        FooSpecs = [{N, A, F} || {N, A, F} <- RawSpecs, N =:= foo, A =:= 1],
        ?assert(length(FooSpecs) > 0)
    after
        cleanup_tmp_dir(TmpDir)
    end.

%%% ---------------------------------------------------------------
%%% Map shapes (ADR 0147 § FFI mapping, BT-4734)
%%% ---------------------------------------------------------------

%% Every row of the shared fixture (also read by the Rust side in
%% `native_types.rs`) maps the Erlang type text to exactly the emitted string.
ffi_map_shape_conformance_test_() ->
    #{<<"cases">> := Cases} = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_compiler",
        "test",
        "fixtures",
        "ffi_map_shape_conformance.json"
    ]),
    [
        {binary_to_list(Name), fun() ->
            Type = parse_type_text(binary_to_list(Erlang)),
            ?assertEqual(Emitted, beamtalk_spec_reader:map_type(Type))
        end}
     || #{<<"name">> := Name, <<"erlang">> := Erlang, <<"emitted">> := Emitted} <- Cases
    ].

%% Parse Erlang type text (`#{a := integer()}`) into its abstract form.
parse_type_text(Text) ->
    {ok, Tokens, _} = erl_scan:string("-type t() :: " ++ Text ++ "."),
    {ok, {attribute, _, type, {t, Type, []}}} = erl_parse:parse_form(Tokens),
    Type.

%% A map type reached through a named `-type` keeps its shape.
%% White-box: plants the `beamtalk_type_registry` / `beamtalk_opaque_set` / `beamtalk_type_depth` process-dictionary state `read_specs` sets up, to resolve a type without reading a beam.
map_type_shape_through_named_type_test() ->
    Registry = #{{point, 0} => parse_type_text("#{x := integer(), y => integer()}")},
    put(beamtalk_type_registry, Registry),
    put(beamtalk_opaque_set, sets:new()),
    put(beamtalk_type_depth, 0),
    try
        ?assertEqual(
            <<"#{#x => Integer, ?#y => Integer}">>,
            beamtalk_spec_reader:map_type({user_type, 0, point, []})
        )
    after
        erase(beamtalk_type_registry),
        erase(beamtalk_opaque_set),
        erase(beamtalk_type_depth)
    end.

%% `uri_string:parse/1` reads as the closed seven-key shape or the error tuple.
uri_string_parse_is_a_shape_test() ->
    {ok, Specs} = beamtalk_spec_reader:read_specs(code:which(uri_string)),
    [#{return_type := Return}] = [
        S
     || #{name := <<"parse">>, arity := 1} = S <- Specs
    ],
    ?assertMatch(<<"#{?#fragment => ", _/binary>>, Return),
    ?assertNotEqual(nomatch, binary:match(Return, <<"?#port => Integer | Symbol">>)),
    ?assertNotEqual(nomatch, binary:match(Return, <<"?#userinfo =>">>)),
    ?assertEqual(nomatch, binary:match(Return, <<"...">>)).

%%% ---------------------------------------------------------------
%%% BT-4717: OTP opaque handle types map to named opaque classes
%%% ---------------------------------------------------------------

%% `reference()` is a Reference, not Dynamic.
map_type_reference_test() ->
    ?assertEqual(<<"Reference">>, beamtalk_spec_reader:map_type({type, 0, reference, []})).

%% Remote references to the well-known handle types.
map_type_remote_well_known_opaque_test_() ->
    Remote = fun(Mod, Type) ->
        beamtalk_spec_reader:map_type({remote_type, 0, [{atom, 0, Mod}, {atom, 0, Type}, []]})
    end,
    [
        ?_assertEqual(<<"ZlibStream">>, Remote(zlib, zstream)),
        ?_assertEqual(<<"IoDevice | Pid">>, Remote(file, io_device)),
        ?_assertEqual(<<"EtsTid">>, Remote(ets, tid)),
        %% An unknown remote type still falls back to Dynamic.
        ?_assertEqual(<<"Dynamic">>, Remote(no_such_module_bt4717, handle))
    ].

%% A module's own local reference (`-spec open() -> zstream().` inside zlib)
%% resolves through the table keyed by the module being read.
%% White-box: plants the `beamtalk_spec_module` process-dictionary key that names the module being read, which `map_type/1` resolves local types against.
map_type_local_well_known_opaque_test() ->
    put(beamtalk_spec_module, zlib),
    try
        ?assertEqual(
            <<"ZlibStream">>, beamtalk_spec_reader:map_type({user_type, 0, zstream, []})
        ),
        %% The same type name in a different module is not special.
        put(beamtalk_spec_module, other_mod),
        ?assertEqual(<<"Dynamic">>, beamtalk_spec_reader:map_type({user_type, 0, zstream, []}))
    after
        erase(beamtalk_spec_module)
    end.

%% End to end against the real OTP beams: the calls named in BT-4717 no longer
%% come out as Dynamic.
otp_handle_specs_are_named_types_test_() ->
    Spec = fun(Mod, Name, Arity) ->
        {_, Bin, _} = code:get_object_code(Mod),
        {ok, Specs} = beamtalk_spec_reader:read_specs(Bin),
        NameBin = atom_to_binary(Name, utf8),
        [S | _] = [S || #{name := N, arity := A} = S <- Specs, N =:= NameBin, A =:= Arity],
        S
    end,
    [
        ?_assertEqual(<<"ZlibStream">>, maps:get(return_type, Spec(zlib, open, 0))),
        ?_assertMatch(
            [#{type := <<"ZlibStream">>}],
            maps:get(params, Spec(zlib, close, 1))
        ),
        ?_assertMatch(
            [#{type := <<"IoDevice | Pid">>}],
            maps:get(params, Spec(file, close, 1))
        ),
        %% ets:new/2 answers `table()` = `atom() | tid()`.
        ?_assertEqual(<<"Symbol | EtsTid">>, maps:get(return_type, Spec(ets, new, 2))),
        ?_assertEqual(<<"Reference">>, maps:get(return_type, Spec(erlang, monitor, 2)))
    ].

%%% Process-tied calls (BT-7199)

%% The compiler's half is `given_up_by_matches_the_spec_reader` (`class_process_ffi_validators.rs`).
given_up_by_conformance_test() ->
    Shared = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_compiler",
        "test",
        "fixtures",
        "process_calls_conformance.json"
    ]),
    Text = fun
        ({M, F, any}) -> <<(atom_to_binary(M))/binary, ":", (atom_to_binary(F))/binary>>;
        ({M, F, A}) -> iolist_to_binary(io_lib:format("~ts:~ts/~b", [M, F, A]))
    end,
    Mine =
        #{
            Text({M, F, any}) => [Text(Ender) || Ender <- Enders]
         || {M, F} := Enders <- beamtalk_spec_reader:given_up_by()
        },
    ?assertEqual(Shared, Mine).

process_calls_follow_the_module_and_skip_funs_test() ->
    Forms = forms_of(
        "-module(m).\n"
        "direct() -> ets:new(t, []).\n"
        "through(X) -> Y = helper(X), {ok, Y}.\n"
        "helper(X) -> case X of a -> direct(); _ -> link(X) end.\n"
        "loop(X) -> loop(X).\n"
        "in_fun() -> fun() -> ets:new(t, []) end.\n"
        "temporary() -> T = ets:new(t, []), ets:delete(T).\n"
        "qualified() -> m:direct().\n"
        "own_name(X) -> register(X).\n"
        "register(X) -> X.\n"
        "pure(X) -> ets:lookup(t, X).\n"
    ),
    ?assertEqual(
        #{
            {<<"direct">>, 0} => [<<"ets:new/2">>],
            {<<"qualified">>, 0} => [<<"ets:new/2">>],
            {<<"through">>, 1} => [<<"erlang:link/1">>, <<"ets:new/2">>],
            {<<"helper">>, 1} => [<<"erlang:link/1">>, <<"ets:new/2">>]
        },
        beamtalk_spec_reader:process_calls_of_forms(Forms)
    ).

%% A function that ends what it creates hides nothing of its caller (BT-7211).
process_calls_judge_each_function_on_its_own_test() ->
    Forms = forms_of(
        "-module(m).\n"
        "keeps(X) -> temporary(), ets:new(X, []).\n"
        "temporary() -> T = ets:new(t, []), ets:delete(T).\n"
        "ends_through_helper(X) -> T = ets:new(X, []), close(T).\n"
        "close(T) -> ets:delete(T).\n"
        "deletes_a_key(X) -> T = ets:new(X, []), ets:delete(T, k), T.\n"
        "ping(X) -> ets:new(X, []), pong(X).\n"
        "pong(X) -> ets:delete(X), ping(X).\n"
        "calls_ping(X) -> ping(X).\n"
        "odd(X) -> ets:new(X, []), even(X).\n"
        "even(X) -> odd(X).\n"
        "calls_even(X) -> even(X).\n"
    ),
    ?assertEqual(
        #{
            {<<"keeps">>, 1} => [<<"ets:new/2">>],
            {<<"close">>, 1} => [<<"ets:delete/1">>],
            {<<"deletes_a_key">>, 1} => [<<"ets:new/2">>],
            {<<"odd">>, 1} => [<<"ets:new/2">>],
            {<<"even">>, 1} => [<<"ets:new/2">>],
            {<<"calls_even">>, 1} => [<<"ets:new/2">>]
        },
        beamtalk_spec_reader:process_calls_of_forms(Forms)
    ).

%% A module of one's own is read; an OTP module that makes a table (`digraph`) is not.
process_calls_are_added_to_the_entries_test() ->
    Entry = #{name => <<"new">>, arity => 0, export_only => true},
    Forms = forms_of("-module(makes_table). -export([new/0]). new() -> ets:new(t, [])."),
    {makes_table, BeamBin} = beamtalk_test_module:compile(Forms, [debug_info]),
    TmpDir = make_tmp_dir(),
    try
        BeamFile = filename:join(TmpDir, "makes_table.beam"),
        ok = file:write_file(BeamFile, BeamBin),
        ?assertEqual(
            [Entry#{process_calls => [<<"ets:new/2">>]}],
            beamtalk_spec_reader:add_process_calls(BeamFile, [Entry])
        ),
        ?assertEqual(
            [Entry], beamtalk_spec_reader:add_process_calls(code:which(digraph), [Entry])
        )
    after
        cleanup_tmp_dir(TmpDir)
    end.

forms_of(Source) ->
    {ok, Tokens, _} = erl_scan:string(Source),
    {Forms, []} = lists:foldl(
        fun
            ({dot, _} = Dot, {Done, Form}) ->
                {ok, Parsed} = erl_parse:parse_form(lists:reverse([Dot | Form])),
                {[Parsed | Done], []};
            (Token, {Done, Form}) ->
                {Done, [Token | Form]}
        end,
        {[], []},
        Tokens
    ),
    lists:reverse(Forms).
