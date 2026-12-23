%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_class_row_atomic_tests).

-moduledoc """
BT-5938 (ADR 0158 D1): every class-row writer publishes the row with one
whole-row insert, so a concurrent reader never sees a mix of the old and new
facts.

Each test runs reader processes that check an invariant tying two facts of the
row together while a writer cycles through its writes. Before BT-5938 each of
these writers updated the row in several steps (`insert/5` with `undefined`
reflection fields, then `put_reflection`, `put_flags`, `set_runtime_class_methods` (since removed),
...), and the invariants below fail on that code.

* installing an instance fun -- a published instance selector always has its method record.
* installing a class-side fun / `remove_class_method` -- the runtime-fun gate is open
  exactly when the class's runtime selector is in the row's selector set.
* `set_doc` / `set_method_doc` -- the row never loses another fact (flags,
  selectors) while its doc changes.
* `rename_class` -- a row for the new name is never visible with its
  reflection, flags or constructor facts still unset.
""".
-include_lib("eunit/include/eunit.hrl").

-define(CYCLES, 150).
-define(READERS, 4).

setup() ->
    beamtalk_test_boot:registry(),
    meck:new(beamtalk_compiler_server, [non_strict, no_link]),
    meck:expect(beamtalk_compiler_server, register_class, fun(_, _) -> ok end),
    meck:expect(beamtalk_compiler_server, find_all_sends_in_source, fun(_) -> {ok, []} end),
    ok.

teardown(_) ->
    meck:unload(beamtalk_compiler_server),
    lists:foreach(fun beamtalk_test_class:stop_graceful/1, [N || N <- all_names()]),
    ok.

info(Name) ->
    #{
        name => Name,
        module => row_atomic_mod,
        superclass => none,
        is_sealed => true,
        is_typed => true,
        fields => [x],
        doc => <<"doc">>,
        shape_version => 2,
        instance_methods => #{x => #{arity => 0}},
        method_source => #{x => <<"x => self.x">>},
        method_docs => #{x => <<"The x.">>},
        class_methods => #{make => #{arity => 0}, dyn => #{arity => 0}},
        class_method_return_types => #{dyn => 'Integer', make => 'Integer'},
        method_return_types => #{x => 'Integer'}
    }.

atomic_test_() ->
    {setup, fun setup/0, fun teardown/1, [
        {timeout, 60, fun install_fun_has_its_record/0},
        {timeout, 60, fun class_method_gate_matches_selectors/0},
        {timeout, 60, fun docs_keep_the_rest_of_the_row/0},
        {timeout, 60, fun rename_publishes_a_whole_row/0}
    ]}.

%% Run `Check/0` in reader processes while `Writer/0` runs; every violation a
%% reader saw is returned (empty when the row was always consistent).
with_readers(Check, Writer) ->
    Parent = self(),
    Readers = [
        spawn_link(fun() -> reader_loop(Check, Parent, []) end)
     || _ <- lists:seq(1, ?READERS)
    ],
    Writer(),
    lists:append([
        begin
            R ! stop,
            receive
                {reader_done, R, Bad} -> Bad
            after 5000 -> [{reader_timeout, R}]
            end
        end
     || R <- Readers
    ]).

reader_loop(Check, Parent, Bad) ->
    receive
        stop -> Parent ! {reader_done, self(), lists:usort(Bad)}
    after 0 ->
        case Check() of
            ok -> reader_loop(Check, Parent, Bad);
            Violation -> reader_loop(Check, Parent, [Violation | Bad])
        end
    end.

install_fun_has_its_record() ->
    Name = 'RowAtomicPm',
    {ok, Pid} = beamtalk_object_class:start_link(Name, info(Name)),
    Check = fun() ->
        case beamtalk_class_metadata:lookup_instance_methods(Name) of
            {ok, Sels} ->
                case
                    [
                        S
                     || S <- Sels,
                        beamtalk_class_metadata:lookup_method_record(Name, instance, S) =:=
                            not_found
                    ]
                of
                    [] -> ok;
                    Missing -> {selector_without_record, Missing}
                end;
            not_found ->
                ok
        end
    end,
    Bad = with_readers(Check, fun() ->
        lists:foreach(
            fun(I) ->
                Sel = list_to_atom("m" ++ integer_to_list(I)),
                ok = beamtalk_test_class_row:install_instance_fun(
                    Pid, Sel, fun() -> I end, <<"m => 1">>
                )
            end,
            lists:seq(1, ?CYCLES)
        )
    end),
    ?assertEqual([], Bad),
    ok = beamtalk_test_class:stop_graceful(Name),
    _ = Pid,
    ok.

class_method_gate_matches_selectors() ->
    Name = 'RowAtomicCm',
    {ok, Pid} = beamtalk_object_class:start_link(Name, info(Name)),
    Check = fun() ->
        {ok, #{has_runtime_class_methods := Gate, selectors := Sels}} =
            beamtalk_class_metadata:snapshot(Name),
        Listed = lists:member(extra, Sels),
        case Gate =:= Listed of
            true -> ok;
            false -> {gate_vs_selectors, Gate, Listed}
        end
    end,
    Bad = with_readers(Check, fun() ->
        lists:foreach(
            fun(_) ->
                ok = beamtalk_test_class_row:install_class_fun(Pid, extra, fun(_Self) -> 1 end),
                removed = beamtalk_object_class:remove_class_method(Pid, extra)
            end,
            lists:seq(1, ?CYCLES)
        )
    end),
    ?assertEqual([], Bad),
    ok = beamtalk_test_class:stop_graceful(Name),
    _ = Pid,
    ok.

docs_keep_the_rest_of_the_row() ->
    Name = 'RowAtomicDoc',
    {ok, Pid} = beamtalk_object_class:start_link(Name, info(Name)),
    Check = fun() ->
        Complete =
            beamtalk_class_metadata:lookup_flag(Name, is_sealed) =:= {ok, true} andalso
                beamtalk_class_metadata:lookup_instance_variables(Name) =:= {ok, [x]} andalso
                beamtalk_class_metadata:lookup_instance_methods(Name) =:= {ok, [x]} andalso
                beamtalk_class_metadata:lookup_class_method_return_type(Name, make) =:=
                    {ok, 'Integer'},
        case Complete of
            true -> ok;
            false -> row_lost_a_fact
        end
    end,
    Bad = with_readers(Check, fun() ->
        lists:foreach(
            fun(I) ->
                Doc = list_to_binary("doc " ++ integer_to_list(I)),
                ok = beamtalk_class_registrar:set_doc(Name, Doc),
                ok = beamtalk_class_registrar:set_method_doc(Name, x, Doc)
            end,
            lists:seq(1, ?CYCLES)
        )
    end),
    ?assertEqual([], Bad),
    ?assertEqual(
        {ok, <<"doc ", (integer_to_binary(?CYCLES))/binary>>},
        beamtalk_class_metadata:lookup_class_doc(Name)
    ),
    ok = beamtalk_test_class:stop_graceful(Name),
    _ = Pid,
    ok.

rename_publishes_a_whole_row() ->
    Old = 'RowAtomicRn',
    {ok, Pid} = beamtalk_object_class:start_link(Old, info(Old)),
    Names = [list_to_atom("RowAtomicR" ++ integer_to_list(I)) || I <- lists:seq(1, 40)],
    Check = fun() ->
        Torn = [
            {N, Unset}
         || N <- Names,
            {ok, Row} <- [beamtalk_class_metadata:snapshot(N)],
            Unset <- [
                [
                    F
                 || F <- [
                        module,
                        selectors,
                        superclass,
                        instance_methods,
                        instance_variables,
                        method_return_types,
                        class_method_return_types,
                        is_sealed,
                        is_typed,
                        is_internal,
                        shape_version,
                        field_defaults
                    ],
                    maps:get(F, Row) =:= undefined
                ]
            ],
            Unset =/= []
        ],
        case Torn of
            [] -> ok;
            _ -> {renamed_row_incomplete, Torn}
        end
    end,
    Bad = with_readers(Check, fun() ->
        lists:foldl(
            fun(New, Prev) ->
                {ok, Pid} = beamtalk_object_class:rename(Prev, New),
                New
            end,
            Old,
            Names
        )
    end),
    ?assertEqual([], Bad),
    ok = beamtalk_test_class:stop_graceful(lists:last(Names)),
    _ = Pid,
    ok.

all_names() ->
    [
        'RowAtomicPm',
        'RowAtomicCm',
        'RowAtomicDoc',
        'RowAtomicRn'
        | [list_to_atom("RowAtomicR" ++ integer_to_list(I)) || I <- lists:seq(1, 40)]
    ].
