%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_tagged_map_routing_conformance_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
BT-4200, reshaped by BT-4292: Erlang half of the representation routing
fixture `test/fixtures/tagged_map_routing_conformance.json`.

The compiler reads every representation fact from a table generated from
that fixture (`crates/beamtalk-codegen/src/core_erlang/routing/table.rs`):
the type-pattern guards, the classes a class-tag guard must never target,
the reserved tuple tags. This module checks the runtime really behaves as
each row says, through the dynamic path:

- every row with a sample dispatches to its `target_module` (observed with
  call tracing, not inferred), and `target_module:dispatch/3` answers every
  probe send exactly as `beamtalk_message_dispatch:send/3` does — the
  routing-level differential a guarded direct call relies on;
- every special selector is really answered outside `target_module`, and the
  runtime's own special-selector sets equal the fixture's;
- every `dynamic_only` reason that can be observed still holds;
- the reserved tuple tags are never `Tuple`s, a `'__class_mod__'` map is
  never a `Dictionary`, and the fixed-module routes, record classes and the
  exception family are routed as the fixture says.

Changing the runtime or the fixture alone fails a test here or in the Rust
drift test `routing_table_is_generated_from_fixture`.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").

%% A selector no class defines.
-define(NO_SUCH, bt4292NoSuchSelector).

%% Stands in for a compiled actor module behind a `'__class_mod__'` key.
-export([class_name/0]).

fixture() ->
    beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "tagged_map_routing_conformance.json"
    ]).

-define(SAMPLE_ACTORS, bt_routing_conformance_sample_actors).

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    %% BT-5963: every `Counter` actor a sample spawns is recorded here and
    %% stopped in `cleanup/1`, so none outlives the module (a leaked actor shows
    %% up in `beamtalk_actor_scan` and breaks later "empty" tests).
    _ = ets:new(?SAMPLE_ACTORS, [named_table, public, set]),
    ok.

cleanup(_) ->
    lists:foreach(
        fun([Pid]) -> beamtalk_test_proc:shutdown(Pid) end,
        ets:match(?SAMPLE_ACTORS, {'$1'})
    ),
    ets:delete(?SAMPLE_ACTORS),
    ok.

routing_conformance_test_() ->
    {setup, fun setup/0, fun cleanup/1, [
        {"raw-term classes are never tagged maps", fun raw_terms_are_not_maps/0},
        {"untagged maps dispatch to Dictionary", fun untagged_map_is_dictionary/0},
        {"a '__class_mod__' map is not a Dictionary", fun class_mod_map_is_not_dictionary/0},
        {"proxy-routed tagged classes dispatch to the native proxy", fun proxy_routed/0},
        {"every proxy route of the runtime is in the fixture", fun proxy_routes_exhaustive/0},
        {"record classes' values are #beamtalk_object{} records", fun record_classes/0},
        {"the exception root and its subclasses dispatch to the exception module",
            fun exception_family_routed/0},
        {"every sample reaches its target module", fun samples_reach_target_module/0},
        {"a pinned class-module row's live class module is its target module",
            fun pinned_class_modules_are_live_class_modules/0},
        {"target_module:dispatch/3 answers like the dynamic send",
            fun target_dispatch_matches_dynamic_send/0},
        {"String special selectors equal the runtime's shared-selector set",
            fun string_special_selectors_match_runtime/0},
        {"String special selectors bypass the String module",
            fun string_special_selectors_bypass_target/0},
        {"the Pid row has no special selectors (BT-5909)", fun pid_has_no_special_selectors/0},
        {"supervisor special selectors skip the hierarchy walk",
            fun supervisor_special_selectors_skip_lookup/0},
        {"observable dynamic_only reasons still hold", fun dynamic_only_reasons_hold/0},
        {"reserved tuple tags are never Tuples", fun reserved_tuples_are_not_tuples/0},
        {"isKindOfBuiltin treats only String among reserved tuples as a plain value",
            fun reserved_tuples_are_not_plain_values/0},
        {"isKindOfBuiltin answers the test for plain values only",
            fun is_kind_of_builtin_answers_test_for_plain_values/0},
        {"every row's type-test guard agrees with Object>>isKindOf: for every sample",
            fun guards_agree_with_is_kind_of/0},
        {"a deliberately broken guard is caught by the agreement check",
            fun broken_guard_is_caught/0},
        {"a map pattern's guard knows every private key that the runtime writes",
            fun private_keys_are_all_keys_that_no_class_declares/0},
        {"a map pattern's guard names every builtin collection",
            fun private_keys_name_every_collection/0},
        {"the values that tell a private key are the runtime's own",
            fun private_values_are_as_the_runtime_builds_them/0},
        {"rewritten selectors are rewritten before classification",
            fun rewritten_selectors_are_rewritten/0}
    ]}.

%%% ============================================================================
%%% Fixture access
%%% ============================================================================

rows() ->
    #{<<"rows">> := Rows} = fixture(),
    Rows.

rows_of(Representation) ->
    [Row || #{<<"representation">> := R} = Row <- rows(), R =:= Representation].

row(Class) ->
    [Row] = [R || #{<<"class">> := C} = R <- rows(), C =:= Class],
    Row.

class_atom(#{<<"class">> := Class}) -> binary_to_atom(Class, utf8).

atoms(Bins) -> [binary_to_atom(B, utf8) || B <- Bins].

special_selectors(Row) -> atoms(maps:get(<<"special_selectors">>, Row)).

%% Rows with a sample and a target module, as {Row, Sample, TargetModule}.
routed_samples() ->
    [
        {Row, eval(binary_to_list(Sample)), binary_to_atom(Target, utf8)}
     || #{<<"sample">> := Sample, <<"target_module">> := Target} = Row <- rows(),
        Sample =/= null,
        Target =/= null
    ].

%% Every module a fixture row names as a target: the modules a send could be
%% misrouted to.
target_modules() ->
    lists:usort([
        binary_to_atom(T, utf8)
     || #{<<"target_module">> := T} <- rows(), T =/= null
    ]).

%%% ============================================================================
%%% Representation
%%% ============================================================================

raw_terms_are_not_maps() ->
    lists:foreach(
        fun
            (#{<<"sample">> := null}) ->
                ok;
            (#{<<"class">> := ClassBin, <<"sample">> := Expr}) ->
                Value = eval(binary_to_list(Expr)),
                ?assertNot(is_map(Value), ClassBin),
                ?assertEqual(binary_to_atom(ClassBin, utf8), beamtalk_primitive:class_of(Value))
        end,
        rows_of(<<"raw_term">>)
    ).

untagged_map_is_dictionary() ->
    ?assertEqual([<<"Dictionary">>], [C || #{<<"class">> := C} <- rows_of(<<"untagged_map">>)]),
    ?assertEqual({module, 'bt@stdlib@dictionary'}, beamtalk_primitive:tagged_map_dispatch(#{})),
    ?assertEqual('Dictionary', beamtalk_primitive:class_of(#{a => 1})).

%% BT-4292: `beamtalk_tagged_map:class_of/1` reads a class from
%% `'__class_mod__'` when there is no `'$beamtalk_class'` tag, so the
%% `untagged_map` guard must reject such a map.
class_mod_map_is_not_dictionary() ->
    Map = #{'__class_mod__' => ?MODULE, total => 1},
    ?assertEqual(class_name(), beamtalk_primitive:class_of(Map)).

%% A compiled actor module's `class_name/0`, which
%% `beamtalk_tagged_map:class_of/1` calls through `'__class_mod__'`.
class_name() -> 'Bt4292ClassModProbe'.

proxy_routed() ->
    lists:foreach(
        fun(#{<<"target_module">> := Target} = Row) ->
            Map = #{'$beamtalk_class' => class_atom(Row)},
            ?assertEqual(
                {module, binary_to_atom(Target, utf8)},
                beamtalk_primitive:tagged_map_dispatch(Map)
            )
        end,
        rows_of(<<"proxy_routed">>)
    ).

%% BT-4206: the other direction — every class the runtime routes to a fixed
%% native module is one the fixture (and so the compiler's exclusion set)
%% names, so a new route cannot be added on the runtime side alone.
proxy_routes_exhaustive() ->
    ?assertEqual(
        lists:sort([
            {class_atom(Row), binary_to_atom(T, utf8)}
         || #{<<"target_module">> := T} = Row <- rows_of(<<"proxy_routed">>)
        ]),
        lists:sort(maps:to_list(beamtalk_primitive:proxy_routes()))
    ).

%% BT-4206 / ADR 0158 D2: a `record` class's values are class and metaclass
%% object tuples, never tagged maps: the class object of each is
%% `{'$beamtalk_class', Name}` and its class is its metaclass object.
record_classes() ->
    Rows = rows_of(<<"record">>),
    ?assertNotEqual([], Rows),
    lists:foreach(
        fun(#{<<"class">> := ClassBin} = Row) ->
            ClassObj = beamtalk_class_registry:resolve_class_object(class_atom(Row)),
            ?assertMatch({?BT_CLASS_OBJECT_TAG, _}, ClassObj, ClassBin),
            ?assertNot(is_map(ClassObj), ClassBin),
            ?assert(beamtalk_class_object:is_class(ClassObj), ClassBin),
            ?assertEqual(
                beamtalk_class_object:to_meta(ClassObj),
                beamtalk_primitive:class_of_object(ClassObj)
            )
        end,
        Rows
    ),
    %% The Rust and Erlang sides agree on the two tuple tags (the fixture pins
    %% the Rust side to `sentinel_tags::CLASS_OBJECT` / `METACLASS_OBJECT`).
    FixtureTags = [T || #{<<"tag">> := T} <- reserved_tuples()],
    ?assert(lists:member(atom_to_binary(?BT_CLASS_OBJECT_TAG, utf8), FixtureTags)),
    ?assert(lists:member(atom_to_binary(?BT_METACLASS_OBJECT_TAG, utf8), FixtureTags)).

exception_family_routed() ->
    #{<<"exception_root">> := RootBin} = fixture(),
    Root = binary_to_atom(RootBin, utf8),
    %% BT-6571: each is dispatched by its own module, which chains up to
    %% bt@stdlib@exception, so a subclass's own methods are understood.
    lists:foreach(
        fun({Class, Module}) ->
            ?assert(beamtalk_exception_handler:is_exception_class(Class)),
            ?assertEqual(
                {module, Module},
                beamtalk_primitive:tagged_map_dispatch(#{'$beamtalk_class' => Class})
            )
        end,
        [
            {Root, 'bt@stdlib@exception'},
            {'Error', 'bt@stdlib@error'},
            {'RuntimeError', 'bt@stdlib@runtime_error'}
        ]
    ).

reserved_tuples_are_not_tuples() ->
    #{<<"reserved_tuple_tags">> := Tags} = fixture(),
    lists:foreach(
        fun(#{<<"tag">> := TagBin, <<"size">> := Size}) ->
            Tag = binary_to_atom(TagBin, utf8),
            Sample = reserved_sample(Tag, Size),
            ?assertEqual(Size, tuple_size(Sample)),
            ?assertNotEqual('Tuple', beamtalk_primitive:class_of(Sample), TagBin)
        end,
        Tags
    ).

%% BT-7449: a map pattern reads only the fields that a class declares. The compiler
%% writes that test only for a pattern with a private key, so the fixture has to name
%% each one. The keys come from the runtime's code: the maps there that are built with
%% a class name, and the updates in the same modules, which may add a key to one.
private_keys_are_all_keys_that_no_class_declares() ->
    Modules = [written(Beam) || Beam <- runtime_beams()],
    Fixture = maps:remove('Bag', private_keys()),
    Built = maps:groups_from_list(
        fun({Class, _}) -> Class end,
        fun({_, Keys}) -> Keys end,
        lists:append([Maps || {_, Maps, _} <- Modules])
    ),
    %% The scan sees the runtime at all.
    ?assertMatch(#{'Queue' := [[queue]]}, Built),
    Unnamed = [
        {Class, Missing}
     || {Class, KeyLists} <- maps:to_list(Built),
        Missing <- [lists:usort(lists:append(KeyLists)) -- known_keys(Class, Fixture)],
        Missing =/= []
    ],
    ?assertEqual([], Unnamed),
    %% An update names no class, so its key has to be one of a class that the module
    %% builds, or stand in `other_updates/0`.
    ?assertEqual(
        lists:sort(other_updates()),
        lists:sort([
            {Module, Key}
         || {Module, Maps, Updated} <- Modules,
            Maps =/= [],
            Known <- [lists:append([known_keys(Class, Fixture) || {Class, _} <- Maps])],
            Key <- Updated,
            not lists:member(Key, Known)
        ])
    ),
    %% And the fixture names no key that nothing writes.
    maps:foreach(
        fun(Class, {Private, Declared}) ->
            Written = lists:append([
                lists:append([Updated | [Keys || {C, Keys} <- Maps, C =:= Class]])
             || {_, Maps, Updated} <- Modules, lists:keymember(Class, 1, Maps)
            ]),
            ?assertEqual({Class, []}, {Class, Private -- Written}),
            ?assertEqual({Class, declared(Class)}, {Class, Declared})
        end,
        Fixture
    ).

%% The keys that a value of `Class` may have. A map whose class is known only at run
%% time has to tell its private keys by a value (`private_values`).
known_keys('$variable', _Fixture) ->
    lists:append([Private || {_, _, Private} <- maps:values(private_values())]);
known_keys(Class, Fixture) ->
    {Private, _} = maps:get(Class, Fixture, {[], []}),
    Private ++ declared(Class).

%% Updates in those modules of a map that is no value of a class: the details of an
%% error, a log's metadata, a report. The proxy updates the `error` of an exception,
%% which it doesn't build; that key is private already.
other_updates() ->
    [
        {beamtalk_erlang_proxy, error},
        {beamtalk_exception_handler, pretty_printer},
        {beamtalk_exception_handler, reason},
        {beamtalk_exception_handler, segment},
        {beamtalk_exception_handler, signalled_class},
        {beamtalk_exception_handler, stacktrace},
        {beamtalk_file, absolute},
        {beamtalk_file, actualMode},
        {beamtalk_file, entries},
        {beamtalk_file, invalidNames},
        {beamtalk_file, offset},
        {beamtalk_file, reason},
        {beamtalk_file, target},
        {beamtalk_process_navigation, waitsFor},
        {beamtalk_property, case_mark},
        {beamtalk_property, has_value},
        {beamtalk_property, ms},
        {beamtalk_property, outcome},
        {beamtalk_session_primitives, connections},
        {beamtalk_stack_frame, block},
        {beamtalk_stack_frame, class},
        {beamtalk_stack_frame, class_side},
        {beamtalk_stack_frame, selector},
        {beamtalk_supervisor_children, domain},
        {beamtalk_supervisor_children, supervisor}
    ].

%% `Bag` is a compiled class that declares its `counts`. They are private all the same.
private_keys_name_every_collection() ->
    Fixture = private_keys(),
    ?assertEqual({[counts], []}, maps:get('Bag', Fixture)),
    ?assertEqual([counts], declared('Bag')),
    ?assertEqual(
        [],
        [
            Class
         || Class <- beamtalk_class_registry:all_class_names(),
            beamtalk_tagged_map:is_builtin_collection(#{'$beamtalk_class' => Class}),
            Class =/= 'Dictionary',
            not is_map_key(Class, Fixture)
        ]
    ).

private_values_are_as_the_runtime_builds_them() ->
    Exception = beamtalk_exception_handler:wrap(beamtalk_error:new(type_error, 'Integer')),
    Announcer = beamtalk_announcements:newAnnouncer(
        beamtalk_class_registry:resolve_class_object('Announcer')
    ),
    lists:foreach(
        fun({Key, Value}) ->
            {Tag, Size, _} = maps:get(Key, private_values()),
            ?assert(is_record(maps:get(Key, Value), Tag, Size), Key)
        end,
        [{error, Exception}, {ref, Announcer}]
    ).

%% `#{Class => {Private, Declared}}` of the fixture.
private_keys() ->
    #{<<"private_keys">> := Classes} = fixture(),
    #{
        binary_to_atom(Class, utf8) => {lists:sort(atoms(Private)), lists:sort(atoms(Declared))}
     || #{<<"class">> := Class, <<"private">> := Private, <<"declared">> := Declared} <- Classes
    }.

%% `#{Key => {Tag, Size, Private}}` of the fixture.
private_values() ->
    #{<<"private_values">> := Values} = fixture(),
    #{
        binary_to_atom(Key, utf8) => {binary_to_atom(Tag, utf8), Size, atoms(Private)}
     || #{
            <<"key">> := Key,
            <<"tag">> := Tag,
            <<"size">> := Size,
            <<"private">> := Private
        } <- Values
    }.

declared(Class) ->
    lists:sort(beamtalk_class_instantiation:declared_fields(Class, #{})).

%% The native modules. Read from disk: `code:which/1` has no path for a module that is
%% compiled for coverage.
runtime_beams() ->
    lists:append([
        filelib:wildcard(filename:join([code:lib_dir(App), "ebin", "beamtalk_*.beam"]))
     || App <- [beamtalk_runtime, beamtalk_stdlib, beamtalk_workspace]
    ]).

%% `{Module, [{Class, Keys}], UpdatedKeys}`: each map that the module builds with a
%% class name, and the keys of its map updates. A key with `$` in front is a mark of
%% the runtime, not a name to read.
written(Beam) ->
    {ok, {Module, [{abstract_code, {raw_abstract_v1, Forms}}]}} =
        beam_lib:chunks(Beam, [abstract_code]),
    Maps = maps_in(Forms),
    {
        Module,
        [
            {class_in(Pairs), keys_in(Pairs)}
         || {_, Pairs} <- Maps, lists:keymember('$beamtalk_class', 1, Pairs)
        ],
        lists:usort(lists:append([keys_in(Pairs) || {update, Pairs} <- Maps]))
    }.

maps_in({map, _, Fields}) ->
    [{new, pairs(Fields)} | maps_in(Fields)];
maps_in({map, _, Base, Fields}) ->
    [{update, pairs(Fields)} | maps_in(Base) ++ maps_in(Fields)];
maps_in({call, _, {remote, _, {atom, _, maps}, {atom, _, put}}, [Key, Value, Base]}) ->
    [{update, pairs([{map_field_assoc, 0, Key, Value}])} | maps_in([Key, Value, Base])];
maps_in(Tuple) when is_tuple(Tuple) ->
    maps_in(tuple_to_list(Tuple));
maps_in([First | Rest]) ->
    maps_in(First) ++ maps_in(Rest);
maps_in(_) ->
    [].

%% `=>` only: a type and a pattern have `:=`, and an update with it adds no key.
pairs(Fields) ->
    [{Key, Value} || {map_field_assoc, _, {atom, _, Key}, Value} <- Fields].

class_in(Pairs) ->
    case lists:keyfind('$beamtalk_class', 1, Pairs) of
        {_, {atom, _, Class}} -> Class;
        {_, _} -> '$variable'
    end.

keys_in(Pairs) ->
    [
        Key
     || {Key, _} <- Pairs, hd(atom_to_list(Key)) =/= $$, Key =/= '__class_mod__'
    ].

%% BT-4473: `beamtalk_behaviour_intrinsics:isKindOfBuiltin/3` answers the
%% compiler's representation test only for a plain value; every other reserved
%% shape (an actor or class object, a supervisor handle) must send,
%% and so must a tagged map. A new reserved tag in the fixture fails here until
%% `plain_value/1` decides it.
reserved_tuples_are_not_plain_values() ->
    #{<<"reserved_tuple_tags">> := Tags} = fixture(),
    lists:foreach(
        fun(#{<<"tag">> := TagBin}) ->
            Tag = binary_to_atom(TagBin, utf8),
            ?assertEqual(
                Tag =:= beamtalk_string,
                beamtalk_behaviour_intrinsics:plain_value(reserved_sample(Tag)),
                TagBin
            )
        end,
        Tags
    ),
    ?assertNot(beamtalk_behaviour_intrinsics:plain_value(#{'$beamtalk_class' => 'Point'})),
    %% Whatever the runtime treats as tagged is not plain.
    ?assertNot(beamtalk_behaviour_intrinsics:plain_value(#{'__class_mod__' => 1, foo => 1})),
    %% A reserved head of any size is not plain (`class_of/1` does not route
    %% it to `Tuple`).
    ?assertNot(beamtalk_behaviour_intrinsics:plain_value({beamtalk_object, 1, 2})),
    ?assert(beamtalk_behaviour_intrinsics:plain_value({a, 1})),
    ?assert(beamtalk_behaviour_intrinsics:plain_value(#{a => 1})).

%% BT-4473: a plain value gets the compiler's test answer, which agrees with the
%% send for every routed sample; a non-plain value (a class object) still sends.
is_kind_of_builtin_answers_test_for_plain_values() ->
    lists:foreach(
        fun({#{<<"class">> := ClassBin}, Sample, _Target}) ->
            Class = binary_to_atom(ClassBin, utf8),
            K = beamtalk_class_registry:resolve_class_object(Class),
            Sent = beamtalk_message_dispatch:send(Sample, 'isKindOf:', [K]),
            ?assertEqual(
                Sent,
                beamtalk_behaviour_intrinsics:isKindOfBuiltin(Sample, K, Sent),
                ClassBin
            ),
            ?assertEqual(
                not Sent,
                beamtalk_behaviour_intrinsics:isKindOfBuiltin(Sample, K, not Sent),
                ClassBin
            )
        end,
        routed_samples()
    ),
    IntegerClass = beamtalk_class_registry:resolve_class_object('Integer'),
    ?assertEqual(
        false,
        beamtalk_behaviour_intrinsics:isKindOfBuiltin(IntegerClass, IntegerClass, true)
    ).

%% BT-4495: the lowering of `x isKindOf: C` to C's routing-fixture type test is
%% sound only if the guard equals `Object>>isKindOf:` for every value. Check
%% it here, against the dynamic send (never the lowered literal or
%% `isKindOfBuiltin/3`).
guards_agree_with_is_kind_of() ->
    ?assertEqual([], guard_disagreements(rows())).

%% The check has teeth: each broken guard below must be reported.
broken_guard_is_caught() ->
    Broken = fun(Class, Guard) ->
        [Row] = [R#{<<"guard">> := Guard} || R <- rows(), maps:get(<<"class">>, R) =:= Class],
        guard_disagreements([Row])
    end,
    ?assertNotEqual(
        [], Broken(<<"Integer">>, #{<<"kind">> => <<"bif">>, <<"bif">> => <<"is_float">>})
    ),
    ?assertNotEqual(
        [], Broken(<<"Binary">>, #{<<"kind">> => <<"bif">>, <<"bif">> => <<"is_binary">>})
    ),
    ?assertNotEqual(
        [], Broken(<<"Symbol">>, #{<<"kind">> => <<"bif">>, <<"bif">> => <<"is_atom">>})
    ),
    ?assertNotEqual(
        [], Broken(<<"Tuple">>, #{<<"kind">> => <<"bif">>, <<"bif">> => <<"is_tuple">>})
    ).

%% {Class, Sample, Guard answer, send answer} for every guarded row and sample
%% where the two differ.
guard_disagreements(Rows) ->
    Samples = agreement_samples(),
    [
        {ClassBin, Sample, Guarded, Sent}
     || #{<<"class">> := ClassBin, <<"guard">> := Guard} <- Rows,
        Guard =/= null,
        Sample <- Samples,
        begin
            K = beamtalk_class_registry:resolve_class_object(binary_to_atom(ClassBin, utf8)),
            Sent = beamtalk_message_dispatch:send(Sample, 'isKindOf:', [K]),
            Guarded = guard_holds(Guard, Sample),
            Guarded =/= Sent
        end
    ].

%% Every routed sample, plus values the fixture has no row for: empty
%% containers, every reserved tuple head, a class object.
agreement_samples() ->
    Reserved = [
        reserved_sample(binary_to_atom(T, utf8))
     || #{<<"tag">> := T} <- reserved_tuples()
    ],
    [S || {_Row, S, _Target} <- routed_samples()] ++
        Reserved ++
        [
            {},
            [],
            <<>>,
            <<"abc">>,
            true,
            false,
            nil,
            #{},
            'a',
            {a, 1},
            {a, b, c, d},
            beamtalk_class_registry:resolve_class_object('Integer')
        ].

reserved_tuples() ->
    #{<<"reserved_tuple_tags">> := Tags} = fixture(),
    Tags.

%% Interprets a fixture guard (see `_fields.guard` in the fixture).
guard_holds(#{<<"kind">> := <<"bif">>, <<"bif">> := Bif}, V) ->
    erlang:apply(erlang, binary_to_atom(Bif, utf8), [V]);
guard_holds(#{<<"kind">> := <<"string_tag">>}, V) ->
    is_string_tag(V);
guard_holds(#{<<"kind">> := <<"binary_or_string_tag">>}, V) ->
    is_binary(V) orelse is_string_tag(V);
guard_holds(#{<<"kind">> := <<"unaligned_bitstring">>}, V) ->
    is_bitstring(V) andalso not is_binary(V);
guard_holds(#{<<"kind">> := <<"symbol">>}, V) ->
    is_atom(V) andalso V =/= true andalso V =/= false andalso V =/= nil;
guard_holds(#{<<"kind">> := <<"exact_atom">>, <<"atom">> := A}, V) ->
    V =:= binary_to_atom(A, utf8);
guard_holds(#{<<"kind">> := <<"untagged_map">>}, V) ->
    is_map(V) andalso not maps:is_key('$beamtalk_class', V) andalso
        not maps:is_key('__class_mod__', V);
guard_holds(#{<<"kind">> := <<"unreserved_tuple">>}, V) ->
    is_tuple(V) andalso
        (tuple_size(V) =:= 0 orelse
            not lists:any(fun(T) -> element(1, V) =:= T end, reserved_heads())).

is_string_tag({beamtalk_string, _}) -> true;
is_string_tag(_) -> false.

reserved_heads() ->
    atoms([T || #{<<"tag">> := T} <- reserved_tuples()]).

reserved_sample(Tag, _Size) ->
    reserved_sample(Tag).

reserved_sample(beamtalk_string) ->
    {beamtalk_string, <<"s">>};
reserved_sample(beamtalk_object) ->
    %% An actor instance: a live process, so the probe sends it answers.
    ok = beamtalk_test_class:ensure_counter_loaded(),
    {ok, Pid} = test_counter:start_link(0),
    true = ets:insert(?SAMPLE_ACTORS, {Pid}),
    #beamtalk_object{class = 'Counter', class_mod = test_counter, pid = Pid};
reserved_sample(?BT_CLASS_OBJECT_TAG) ->
    beamtalk_class_registry:resolve_class_object('Integer');
reserved_sample(?BT_METACLASS_OBJECT_TAG) ->
    beamtalk_class_object:new_meta('Integer');
reserved_sample(beamtalk_supervisor) ->
    {beamtalk_supervisor, 'Supervisor', 'bt@stdlib@supervisor', beamtalk_test_proc:dead_pid()}.

%%% ============================================================================
%%% Routing: target module, special selectors, dynamic_only
%%% ============================================================================

samples_reach_target_module() ->
    lists:foreach(
        fun({#{<<"class">> := ClassBin}, Sample, Target}) ->
            Calls = traced_calls(
                [{M, dispatch, 3} || M <- target_modules()],
                fun() -> beamtalk_message_dispatch:send(Sample, printString, []) end
            ),
            ?assertMatch([{Target, dispatch, [printString, [], Sample]} | _], Calls, ClassBin)
        end,
        routed_samples()
    ).

%% BT-4411: a class literal naming a row whose `target_module` is the class's
%% own module bakes that module into the class object instead of reading it
%% with `module_name_safe/1`. That is sound only while the live class's
%% module is the fixture's: check it for every such row, so the baked object
%% is `=:=` to the one the run-time lookup builds. A `proxy_routed` row's
%% target is the native proxy, not its class module, and is never baked.
pinned_class_modules_are_live_class_modules() ->
    Rows = [
        {binary_to_atom(C, utf8), binary_to_atom(T, utf8)}
     || #{<<"class">> := C, <<"target_module">> := T, <<"representation">> := R} <- rows(),
        T =/= null,
        R =/= <<"proxy_routed">>
    ],
    ?assertNotEqual([], Rows),
    lists:foreach(
        fun({Class, Target}) ->
            ?assert(beamtalk_class_registry:class_exists(Class), Class),
            ?assertEqual(Target, beamtalk_object_class:module_name_safe(Class), Class)
        end,
        Rows
    ).

%% The routing-level differential send: for a value the row's guard accepts
%% (its sample), `target_module:dispatch/3` — what a guarded direct call runs
%% — gives the same result or the same error shape as the dynamic send, for
%% every probe outside the row's special selectors.
target_dispatch_matches_dynamic_send() ->
    lists:foreach(
        fun({#{<<"class">> := ClassBin} = Row, Sample, Target}) ->
            case maps:get(<<"dynamic_only">>, Row) of
                null ->
                    Special = special_selectors(Row),
                    lists:foreach(
                        fun({Selector, Args}) ->
                            ?assertEqual(
                                outcome(fun() ->
                                    beamtalk_message_dispatch:send(Sample, Selector, Args)
                                end),
                                outcome(fun() -> Target:dispatch(Selector, Args, Sample) end),
                                {ClassBin, Selector}
                            )
                        end,
                        [P || {Sel, _} = P <- probes(), not lists:member(Sel, Special)]
                    );
                _ ->
                    ok
            end
        end,
        routed_samples()
    ).

probes() ->
    [
        {printString, []},
        {class, []},
        {?NO_SUCH, []},
        {'bt4292NoSuch:selector:', [1, 2]},
        {'perform:', [printString]},
        {'perform:', [?NO_SUCH]},
        {'perform:withArguments:', [printString, []]},
        {'respondsTo:', [printString]},
        {'doesNotUnderstand:args:', [?NO_SUCH, []]}
    ].

string_special_selectors_match_runtime() ->
    Special = lists:sort(special_selectors(row(<<"String">>))),
    {ok, BinarySelectors} = beamtalk_class_metadata:lookup_instance_methods('Binary'),
    ?assertEqual(
        Special,
        lists:sort([
            S
         || S <- lists:usort(BinarySelectors ++ Special),
            beamtalk_primitive:is_string_binary_shared_selector(S)
        ])
    ).

string_special_selectors_bypass_target() ->
    Row = row(<<"String">>),
    Sample = eval(binary_to_list(maps:get(<<"sample">>, Row))),
    lists:foreach(
        fun(Selector) ->
            Args = lists:duplicate(arity(Selector), 0),
            Calls = traced_calls(
                [{M, dispatch, 3} || M <- target_modules()],
                fun() -> beamtalk_message_dispatch:send(Sample, Selector, Args) end
            ),
            ?assertMatch([{'bt@stdlib@binary', dispatch, [Selector | _]} | _], Calls, Selector)
        end,
        special_selectors(Row)
    ).

%% `Pid` has no selector that bypasses `bt@stdlib@pid`.
pid_has_no_special_selectors() ->
    ?assertEqual([], special_selectors(row(<<"Pid">>))).

supervisor_special_selectors_skip_lookup() ->
    lists:foreach(
        fun(#{<<"class">> := ClassBin} = Row) ->
            Handle =
                {beamtalk_supervisor, class_atom(Row), 'bt@stdlib@supervisor',
                    beamtalk_test_proc:dead_pid()},
            ?assertEqual(class_atom(Row), beamtalk_primitive:class_of(Handle)),
            lists:foreach(
                fun(Selector) ->
                    Calls = traced_calls(
                        [{beamtalk_dispatch, lookup, 5}],
                        fun() ->
                            beamtalk_message_dispatch:send(
                                Handle, Selector, lists:duplicate(arity(Selector), 0)
                            )
                        end
                    ),
                    ?assertEqual([], Calls, {ClassBin, Selector})
                end,
                special_selectors(Row)
            ),
            %% Any other selector takes the hierarchy walk (ADR 0059).
            ?assertMatch(
                [{beamtalk_dispatch, lookup, _} | _],
                traced_calls(
                    [{beamtalk_dispatch, lookup, 5}],
                    fun() -> beamtalk_message_dispatch:send(Handle, ?NO_SUCH, []) end
                ),
                ClassBin
            )
        end,
        rows_of(<<"supervisor_tuple">>)
    ).

%% The `dynamic_only` reasons a test can observe: Bitstring's rewrapped DNU
%% and Boolean's two modules. The others are representation facts checked
%% above (Class/Metaclass records, the proxy route, supervisor handles) or a
%% codegen fact (Character).
dynamic_only_reasons_hold() ->
    Bits = eval(binary_to_list(maps:get(<<"sample">>, row(<<"Bitstring">>)))),
    BitsModule = binary_to_atom(maps:get(<<"target_module">>, row(<<"Bitstring">>)), utf8),
    ?assertNotEqual(null, maps:get(<<"dynamic_only">>, row(<<"Bitstring">>))),
    ?assertNotEqual(
        outcome(fun() -> BitsModule:dispatch(?NO_SUCH, [], Bits) end),
        outcome(fun() -> beamtalk_message_dispatch:send(Bits, ?NO_SUCH, []) end)
    ),
    Boolean = row(<<"Boolean">>),
    ?assertEqual(null, maps:get(<<"target_module">>, Boolean)),
    ?assertNotEqual(
        maps:get(<<"target_module">>, row(<<"True">>)),
        maps:get(<<"target_module">>, row(<<"False">>))
    ).

rewritten_selectors_are_rewritten() ->
    #{<<"rewritten_selectors">> := Rewritten} = fixture(),
    ?assertEqual(['perform:withArguments:timeout:'], atoms(Rewritten)),
    Calls = traced_calls(
        [{'bt@stdlib@integer', dispatch, 3}],
        fun() ->
            beamtalk_message_dispatch:send(
                1, 'perform:withArguments:timeout:', [printString, [], 1000]
            )
        end
    ),
    ?assertMatch([{'bt@stdlib@integer', dispatch, [printString, [], 1]} | _], Calls).

%%% ============================================================================
%%% Helpers
%%% ============================================================================

%% The calls to `MFAs` made while `Fun` runs, in order, as
%% `{Module, Function, Args}`. `Fun` runs in a fresh process (a process
%% tracing itself receives no trace messages); its result or exception is
%% discarded.
traced_calls(MFAs, Fun) ->
    lists:foreach(fun({M, _, _}) -> {module, M} = code:ensure_loaded(M) end, MFAs),
    flush_trace(),
    Parent = self(),
    Worker = spawn(fun() ->
        receive
            go -> ok
        end,
        _ = outcome(Fun),
        Parent ! {traced_done, self()}
    end),
    _ = [erlang:trace_pattern(MFA, true, [global]) || MFA <- MFAs],
    1 = erlang:trace(Worker, true, [call]),
    Worker ! go,
    receive
        {traced_done, Worker} -> ok
    end,
    _ = [erlang:trace_pattern(MFA, false, [global]) || MFA <- MFAs],
    %% Trace messages are delivered asynchronously: wait for all of them.
    Ref = erlang:trace_delivered(Worker),
    receive
        {trace_delivered, Worker, Ref} -> ok
    end,
    collect_trace([]).

collect_trace(Acc) ->
    receive
        {trace, _, call, MFA} -> collect_trace([MFA | Acc])
    after 0 -> lists:reverse(Acc)
    end.

flush_trace() ->
    receive
        {trace, _, call, _} -> flush_trace()
    after 0 -> ok
    end.

%% The observable outcome of `Fun`: its value, or the structured shape of the
%% error it raised.
outcome(Fun) ->
    try
        {returned, Fun()}
    catch
        %% BT-4900: kept hand-written - value-returning outcome helper (also catches non-Beamtalk raises)
        error:#{error := #beamtalk_error{} = E} -> {raised, error_shape(E)};
        error:#beamtalk_error{} = E -> {raised, error_shape(E)};
        Class:Reason -> {raised, Class, Reason}
    end.

error_shape(#beamtalk_error{kind = K, class = C, selector = S, message = M, hint = H}) ->
    {K, C, S, M, H}.

arity(Selector) ->
    length([C || C <- atom_to_list(Selector), C =:= $:]).

eval(Source) ->
    {ok, Tokens, _} = erl_scan:string(Source ++ "."),
    {ok, Exprs} = erl_parse:parse_exprs(Tokens),
    {value, Value, _} = erl_eval:exprs(Exprs, []),
    Value.
