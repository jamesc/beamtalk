%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_xref_rebuild_tests).

-moduledoc """
`beamtalk_xref` rebuilds its index when it restarts (BT-6346).

D11 of the SystemNavigation design deletes the read-time miss policy, so a
crashed xref must come back complete, not empty and refilled as classes happen
to reload. The rows are replayed from the stored xref inputs (`beamtalk_class_xref_inputs`, ADR 0158) in `init/1`.

These tests boot the real stdlib (so the "before" is the natural publish path),
add a user class with every kind of row (a send, an FFI site, a class
reference, a synthetic accessor, a state variable), kill `beamtalk_xref`, and
compare every read.
""".

-include_lib("eunit/include/eunit.hrl").

-define(USER_CLASS, 'BT6346UserClass').

%%====================================================================
%% Tests
%%====================================================================

rebuild_test_() ->
    {setup, fun setup/0, fun cleanup/1, fun(_) ->
        [
            fun answers_survive_a_kill/0,
            fun nothing_is_indexed_through_a_fallback/0,
            fun a_purged_method_stays_purged/0,
            fun a_reload_is_not_dropped_as_stale/0
        ]
    end}.

setup() ->
    %% Start the runtime from scratch so the index is the one the publish path
    %% built, not whatever an earlier suite in this VM left (some clear it).
    %% Stopping the app does not remove the classes when an earlier suite made the
    %% class table (`beamtalk_test_boot:registry/0`), so they are removed here (BT-7088).
    _ = application:stop(beamtalk_runtime),
    ok = beamtalk_test_class_teardown:remove_classes(),
    ok = beamtalk_test_boot:boot_real_stdlib('Integer'),
    Class = beamtalk_test_class:start_or_get(?USER_CLASS, user_class_info()),
    ?assert(beamtalk_class_registry:class_exists(?USER_CLASS)),
    Class.

%% The tests kill `beamtalk_xref` four times, which spends most of the runtime
%% supervisor's restart budget (`intensity` 5 in 10 s). Stop the app so the next
%% module starts with a fresh supervisor: a module that kills a supervised child
%% (`beamtalk_trace_flag_tests`) would otherwise push it over the limit and find
%% the supervisor gone, with its child never restarted (BT-6509).
cleanup(Pid) ->
    beamtalk_test_class:stop(Pid),
    _ = application:stop(beamtalk_runtime),
    ok.

%% Every read answers as it did before the kill, and nothing is left unindexed.
answers_survive_a_kill() ->
    Before = answers(),
    ?assertMatch(
        #{defined := [_ | _], sends := [_ | _], references := [_ | _]}, Before
    ),
    ?assertEqual([], beamtalk_xref:loaded_unindexed_classes()),
    kill_and_wait(),
    ?assertEqual([], beamtalk_xref:loaded_unindexed_classes()),
    After = answers(),
    assert_same(Before, After),
    %% Neither the publish path nor the rebuild may store a repeated site.
    ?assertMatch([_], proplists:get_value(helper, maps:get(senders, Before))),
    [
        ?assertEqual({Table, []}, {Table, Rows -- lists:usort(Rows)})
     || Table <- [beamtalk_xref_senders, beamtalk_xref_references],
        Rows <- [ets:tab2list(Table)]
    ].

%% The rebuild is what answers: no query hands the BT side a class to
%% source-scan, and no `xref_miss` is logged.
nothing_is_indexed_through_a_fallback() ->
    kill_and_wait(),
    beamtalk_test_log:with_capture(warning, fun() ->
        Selectors = [Sel || {Sel, _Site} <- ets:tab2list(beamtalk_xref_senders)],
        lists:foreach(
            fun(Sel) ->
                ?assertMatch([_ | _], beamtalk_xref:sendersOf(Sel))
            end,
            lists:usort(Selectors)
        ),
        %% allSends/0 and referencesTo/1 have no fallback partition (BT-6296,
        %% BT-6294): they read the index only, so the rebuilt index must answer
        %% with real rows.
        ?assertMatch([_ | _], beamtalk_xref:allSends()),
        ?assertMatch([_ | _], beamtalk_xref:referencesTo(?USER_CLASS)),
        ?assertEqual([], beamtalk_xref:loaded_unindexed_classes()),
        ?assertEqual(
            [],
            [
                R
             || #{msg := {report, #{event := xref_miss} = R}} <- beamtalk_test_log:drain()
            ]
        )
    end).

%% A method purged from the index is purged from the rows it is rebuilt from.
a_purged_method_stays_purged() ->
    ?assertMatch([_ | _], beamtalk_xref:implementors_of(classMethod)),
    ok = beamtalk_class_publish:purge_xref_method(?USER_CLASS, true, classMethod),
    ?assertNot(lists:member({?USER_CLASS, true}, beamtalk_xref:implementors_of(classMethod))),
    Before = answers(),
    kill_and_wait(),
    assert_same(Before, answers()),
    ?assertNot(lists:member({?USER_CLASS, true}, beamtalk_xref:implementors_of(classMethod))).

%% A rebuilt class is live under the generation filter, and a later write to it
%% (the next generation) replaces the rebuilt rows instead of stacking on them.
a_reload_is_not_dropped_as_stale() ->
    kill_and_wait(),
    ?assertMatch([_ | _], beamtalk_xref:senders_of(helper)),
    ok = beamtalk_xref:register_class(?USER_CLASS, [
        #{
            class_side => false,
            selector => reloaded,
            line => 3,
            sends => [#{selector => helper, line => 4}],
            references => [],
            source_status => indexed,
            provenance => class_body
        }
    ]),
    ok = beamtalk_test_wait:sync(beamtalk_xref),
    ?assertEqual([{?USER_CLASS, false}], beamtalk_xref:implementors_of(reloaded)),
    ?assertEqual([], beamtalk_xref:implementors_of(instanceMethod)),
    ?assertEqual(
        [reloaded],
        [
            maps:get(method, S)
         || S <- beamtalk_xref:senders_of(helper), maps:get(owner, S) =:= ?USER_CLASS
        ]
    ).

%%====================================================================
%% Helpers
%%====================================================================

%% Compare answer by answer, so a failure names the read that differs.
assert_same(Before, After) ->
    ?assertEqual(maps:keys(Before), maps:keys(After)),
    maps:foreach(
        fun(Key, Expected) -> ?assertEqual({Key, Expected}, {Key, maps:get(Key, After)}) end,
        Before
    ).

%% Kill `beamtalk_xref`, then wait until the supervisor's replacement has
%% finished `init/1` (the rebuild runs there, so `xref_class_gen` appears last).
kill_and_wait() ->
    Old = whereis(beamtalk_xref),
    ?assert(is_pid(Old)),
    exit(Old, kill),
    ok = beamtalk_test_wait:until(fun() ->
        case whereis(beamtalk_xref) of
            New when is_pid(New), New =/= Old -> ets:whereis(xref_class_gen) =/= undefined;
            _ -> false
        end
    end),
    ok = beamtalk_test_wait:sync(beamtalk_xref).

%% Everything the BT layer reads, with the per-row generation removed (a rebuilt
%% row sits at generation 1; the generation is bookkeeping, not an answer) and
%% every list sorted (a `bag`'s order within a key is insertion order).
answers() ->
    SentRows = ets:tab2list(beamtalk_xref_senders),
    Sent = lists:usort([Sel || {Sel, _} <- SentRows]),
    Referenced = lists:usort([C || {C, _} <- ets:tab2list(beamtalk_xref_references)]),
    Natives = lists:usort([
        M
     || {_, #{recv_kind := erlang_ffi, target_module := M}} <- SentRows, is_atom(M)
    ]),
    Defined = beamtalk_xref:definedSelectors(),
    #{
        defined => norm(Defined),
        senders => [{S, norm(beamtalk_xref:senders_of(S))} || S <- Sent],
        senders_bt => [{S, norm(beamtalk_xref:sendersOf(S))} || S <- Sent],
        references => [{C, norm(beamtalk_xref:references_to(C))} || C <- Referenced],
        references_bt => [{C, norm(beamtalk_xref:referencesTo(C))} || C <- Referenced],
        implementors => [
            {S, norm(beamtalk_xref:implementorsOf(S))}
         || S <- lists:usort([maps:get(selector, R) || R <- Defined])
        ],
        sends => norm(beamtalk_xref:allSends()),
        sent_selectors => norm(beamtalk_xref:allSentSelectors()),
        ffi => [{M, norm(beamtalk_xref:callers_of_native_module(M))} || M <- Natives],
        state_vars => lists:sort([
            {{C, N}, beamtalk_xref:state_var_line(C, N)}
         || {{C, N}, _} <- ets:tab2list(beamtalk_xref_state_vars)
        ]),
        method_info => lists:sort([
            {K, norm(beamtalk_xref:method_info(C, Side, Sel))}
         || {{C, Side, Sel} = K, _} <- ets:tab2list(beamtalk_xref_methods)
        ])
    }.

norm(L) when is_list(L) -> lists:sort([norm(E) || E <- L]);
norm(M) when is_map(M) -> maps:map(fun(_, V) -> norm(V) end, maps:remove(gen, M));
norm(T) when is_tuple(T) -> list_to_tuple([norm(E) || E <- tuple_to_list(T)]);
norm(Other) -> Other.

%% A class with one of each row kind: a plain send, an FFI site, a class
%% reference, a synthetic accessor, a sourceless runtime fun, a class-side
%% method, and a state variable.
user_class_info() ->
    #{
        name => ?USER_CLASS,
        module => ?USER_CLASS,
        superclass => none,
        instance_methods => #{instanceMethod => #{}, name => #{}, helper => #{}},
        class_methods => #{classMethod => #{}},
        method_xref => [
            #{
                class_side => false,
                selector => instanceMethod,
                line => 12,
                sends => [
                    #{selector => helper, line => 13, recv_kind => self_recv},
                    #{selector => helper, line => 13, recv_kind => self_recv},
                    #{
                        selector => reverse,
                        line => 14,
                        recv_kind => erlang_ffi,
                        target_module => lists
                    }
                ],
                %% Listed twice: `x foo + x foo` on one line is one site (BT-6922).
                references => [
                    #{class => 'Counter', line => 15},
                    #{class => 'Counter', line => 15}
                ],
                source_status => indexed,
                provenance => class_body
            },
            #{
                class_side => false,
                selector => name,
                line => 3,
                sends => [],
                references => [],
                source_status => synthetic,
                provenance => class_body
            },
            #{
                class_side => false,
                selector => helper,
                line => 20,
                sends => [],
                references => [],
                source_status => unindexed_runtime_fun,
                provenance => class_builder
            },
            #{
                class_side => true,
                selector => classMethod,
                line => 30,
                sends => [#{selector => new, line => 31, recv_kind => other}],
                references => [#{class => ?USER_CLASS, line => 31}],
                source_status => indexed,
                provenance => class_body
            }
        ],
        state_var_xref => [#{name => name, line => 2}]
    }.
