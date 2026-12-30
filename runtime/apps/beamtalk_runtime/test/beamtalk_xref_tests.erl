%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_xref_tests).

-moduledoc """
EUnit tests for `beamtalk_xref` (ADR 0087 Phase 1).

Covers: insert via register_class/2, query via the four read APIs,
purge via purge_class/1, per-class generation increments, purge_method/3
isolation, and concurrent reader during a write.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%%====================================================================
%% Setup / teardown
%%====================================================================

setup() ->
    %% Use an already-running supervised server when one exists (the runtime
    %% app starts xref under the supervisor); otherwise stand a fresh one up
    %% for tests that run outside the application.
    {_, Pid} = beamtalk_test_boot:ensure_server(beamtalk_xref),
    %% Start each test from a clean slate. This protects against bleed-through
    %% when EUnit groups multiple test_ generators under one fixture and from
    %% a stale supervised process surviving an earlier failure.
    clear_all_tables(),
    Pid.

cleanup(_Pid) ->
    %% Don't stop the server — supervised in the runtime app. Clear all rows
    %% so the next test starts empty even if it picks up the same gen_server.
    clear_all_tables(),
    ok.

clear_all_tables() ->
    %% The tables are `protected` (owned by the gen_server, only the owner can
    %% write), so route the clears through the owning process. Phase 1 doesn't
    %% expose a public clear API yet (lands with the Phase 4 sweep); for tests
    %% we ride sys:replace_state to mutate from inside the gen_server.
    try
        %% White-box: the tables are `protected`, so the reset runs inside the owner; no public clear exists, and none should be added only for tests.
        sys:replace_state(beamtalk_xref, fun(S) ->
            ets:delete_all_objects(beamtalk_xref_methods),
            ets:delete_all_objects(beamtalk_xref_senders),
            ets:delete_all_objects(beamtalk_xref_references),
            ets:delete_all_objects(xref_class_gen),
            ets:delete_all_objects(beamtalk_xref_state_vars),
            ets:delete_all_objects(beamtalk_xref_site_keys),
            S
        end)
    catch
        _:_ -> ok
    end,
    ok.

%%====================================================================
%% Fixtures
%%====================================================================

counter_xref() ->
    %% Hand-rolled method_xref payload mimicking what codegen will emit in
    %% Phase 2 — gives the read APIs something to match against.
    [
        #{
            class_side => false,
            selector => 'increment',
            line => 14,
            sends => [
                #{selector => '+', line => 17, recv_kind => self_recv}
            ],
            references => [
                #{class => 'Integer', line => 16}
            ],
            source_status => indexed,
            provenance => class_body
        },
        #{
            class_side => false,
            selector => 'value',
            line => 22,
            sends => [],
            references => [],
            source_status => indexed,
            provenance => class_body
        },
        #{
            class_side => true,
            selector => 'new',
            line => 8,
            sends => [
                #{selector => 'basicNew', line => 9, recv_kind => super_recv}
            ],
            references => [],
            source_status => indexed,
            provenance => class_body
        }
    ].

point_xref() ->
    [
        #{
            class_side => false,
            selector => 'distanceTo:',
            line => 30,
            sends => [
                #{selector => '+', line => 32, recv_kind => self_recv},
                #{selector => 'sqrt', line => 33, recv_kind => other}
            ],
            references => [
                #{class => 'Integer', line => 31}
            ]
        }
    ].

%% ADR 0087 Phase 6: a value class's `method_xref` payload as codegen
%% now emits it — the hand-written method plus the compiler-generated
%% auto-accessors for the `value` slot. The synthetic getter / setter carry
%% `source_status => synthetic` and a `synthetic_origin` line pointing at the
%% generating slot declaration, and ride the same write path as the indexed row.
value_class_with_synthetic_xref() ->
    [
        #{
            class_side => false,
            selector => 'doubled',
            line => 5,
            sends => [#{selector => '+', line => 6, recv_kind => self_recv}],
            references => [],
            source_status => indexed,
            provenance => class_body
        },
        #{
            class_side => false,
            selector => 'value',
            line => 2,
            sends => [],
            references => [#{class => 'Integer', line => 2}],
            source_status => synthetic,
            synthetic_origin => 2,
            provenance => class_body
        },
        #{
            class_side => false,
            selector => 'withValue:',
            line => 2,
            sends => [],
            references => [#{class => 'Integer', line => 2}],
            source_status => synthetic,
            synthetic_origin => 2,
            provenance => class_body
        }
    ].

%%====================================================================
%% register_class / read APIs
%%====================================================================

register_and_read_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        ?_test(begin
            ok = beamtalk_xref:register_class('Counter', counter_xref()),

            %% defined_selectors
            Instance = lists:sort(beamtalk_xref:defined_selectors('Counter', false)),
            ?assertEqual(['increment', 'value'], Instance),
            ?assertEqual(['new'], beamtalk_xref:defined_selectors('Counter', true)),
            ?assertEqual([], beamtalk_xref:defined_selectors('NoSuchClass', false)),

            %% implementors_of
            ?assertEqual([{'Counter', false}], beamtalk_xref:implementors_of('increment')),
            ?assertEqual([{'Counter', true}], beamtalk_xref:implementors_of('new')),
            ?assertEqual([], beamtalk_xref:implementors_of('noSuchSelector')),

            %% senders_of
            PlusSites = beamtalk_xref:senders_of('+'),
            ?assertEqual(1, length(PlusSites)),
            [PlusSite] = PlusSites,
            ?assertEqual('Counter', maps:get(owner, PlusSite)),
            ?assertEqual('increment', maps:get(method, PlusSite)),
            ?assertEqual(false, maps:get(class_side, PlusSite)),
            ?assertEqual(self_recv, maps:get(recv_kind, PlusSite)),
            ?assertEqual(17, maps:get(line, PlusSite)),
            ?assertEqual(1, maps:get(gen, PlusSite)),
            %% `counter_xref/0`'s `+` send carries no `recv_type`
            %% key at all (a pre-ADR-0115 shape) — `insert_one_method`
            %% must default it to `dynamic`, exactly like `recv_kind`
            %% already defaults to `other` for legacy rows.
            ?assertEqual(dynamic, maps:get(recv_type, PlusSite)),

            BasicNewSites = beamtalk_xref:senders_of('basicNew'),
            ?assertEqual(1, length(BasicNewSites)),
            [BasicNewSite] = BasicNewSites,
            ?assertEqual(true, maps:get(class_side, BasicNewSite)),
            ?assertEqual(super_recv, maps:get(recv_kind, BasicNewSite)),

            %% references_to
            IntRefs = beamtalk_xref:references_to('Integer'),
            ?assertEqual(1, length(IntRefs)),
            [IntRef] = IntRefs,
            ?assertEqual('Counter', maps:get(owner, IntRef)),
            ?assertEqual('increment', maps:get(method, IntRef)),
            ?assertEqual([], beamtalk_xref:references_to('NoSuchClass'))
        end)
    ]}.

%% BT-6922: `senders` and `references` are `duplicate_bag`s, which keep equal rows, so the
%% writer drops a site that a method's xref lists twice (`x foo + x foo` on one line).
repeated_sites_are_one_row_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        ?_test(begin
            ?assertEqual(duplicate_bag, ets:info(beamtalk_xref_senders, type)),
            ?assertEqual(duplicate_bag, ets:info(beamtalk_xref_references, type)),
            assert_repeats_answered_once(1),
            %% A second registration leaves the older rows until its sweep has run.
            assert_repeats_answered_once(2)
        end)
    ]}.

assert_repeats_answered_once(Gen) ->
    Entry = #{
        class_side => false,
        selector => 'twice',
        line => 1,
        sends => [
            #{selector => 'foo', line => 3, recv_kind => other},
            #{selector => 'bar', line => 3, recv_kind => other},
            #{selector => 'foo', line => 3, recv_kind => other},
            %% Not repeats: another line, and another receiver on the first line.
            #{selector => 'foo', line => 2, recv_kind => other},
            #{selector => 'foo', line => 3, recv_kind => self_recv}
        ],
        references => [
            #{class => 'Integer', line => 3},
            #{class => 'Integer', line => 3},
            #{class => 'Integer', line => 2}
        ]
    },
    %% The same method listed twice adds no site either.
    ok = beamtalk_xref:register_class('Repeats', [Entry, Entry]),
    Sites = beamtalk_xref:senders_of('foo'),
    %% Source order, as before.
    ?assertEqual(
        [{3, other}, {2, other}, {3, self_recv}],
        [{Line, Recv} || #{line := Line, recv_kind := Recv} <- Sites]
    ),
    ?assertEqual([Gen], lists:usort([G || #{gen := G} <- Sites])),
    ?assertEqual(4, length(beamtalk_xref:allSends())),
    ?assertEqual([3, 2], [Line || #{line := Line} <- beamtalk_xref:references_to('Integer')]),
    ?assertEqual(1, length(beamtalk_xref:implementors_of('twice'))),
    %% After the sweep the tables hold this generation's rows and no others.
    ok = beamtalk_test_wait:sync(beamtalk_xref),
    ?assertEqual(4, ets:info(beamtalk_xref_senders, size)),
    ?assertEqual(2, ets:info(beamtalk_xref_references, size)).

%% BT-6701: a first registration has no older rows, so it must not queue the sweep, which
%% scans the whole index and holds up the next call; loading N classes was quadratic.
%% A re-registration leaves the previous generation's rows, so it still sweeps them.
sweep_only_after_a_reregistration_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        ?_test(begin
            ?assertEqual(0, sweeps_during(fun register_counter/0)),
            ?assertEqual(1, sweeps_during(fun register_counter/0)),
            ?assertEqual([2], [maps:get(gen, S) || S <- beamtalk_xref:senders_of('+')]),
            %% One row per method: the first generation's rows are gone.
            ?assertEqual(
                length(counter_xref()), length(ets:tab2list(beamtalk_xref_methods))
            ),
            ok = beamtalk_xref:purge_class('Counter'),
            ?assertEqual(0, sweeps_during(fun register_counter/0))
        end)
    ]}.

register_counter() ->
    ok = beamtalk_xref:register_class('Counter', counter_xref()).

%% How many sweeps `beamtalk_xref` received from `Fun`, all handled on return.
sweeps_during(Fun) ->
    Xref = whereis(beamtalk_xref),
    1 = erlang:trace(Xref, true, ['receive', {tracer, self()}]),
    try
        Fun(),
        ok = beamtalk_test_wait:sync(beamtalk_xref)
    after
        erlang:trace(Xref, false, ['receive'])
    end,
    Ref = erlang:trace_delivered(Xref),
    ?awaitMessage({trace_delivered, Xref, Ref}, 1000),
    count_sweeps(Xref, 0).

count_sweeps(Xref, N) ->
    receive
        {trace, Xref, 'receive', {'$gen_cast', {sweep, _, _}}} -> count_sweeps(Xref, N + 1);
        {trace, Xref, 'receive', _} -> count_sweeps(Xref, N)
    after 0 -> N
    end.

%%====================================================================
%% ADR 0115 Phase 2: recv_type propagation
%%====================================================================

%% A compile-time-populated `sends` entry (mimicking `build_method_xref_entry`'s
%% Core Erlang output) carrying explicit `recv_type` values, covering a
%% resolved class name, a class-object (`'Foo class'`) shape, and an explicit
%% `dynamic` — the write path's three outcomes.
typed_xref() ->
    [
        #{
            class_side => false,
            selector => 'run:',
            line => 3,
            sends => [
                #{selector => 'ping', line => 4, recv_kind => other, recv_type => 'Widget'},
                #{selector => 'new', line => 5, recv_kind => other, recv_type => 'Widget class'},
                #{selector => 'foo', line => 6, recv_kind => other, recv_type => dynamic}
            ],
            references => [],
            source_status => indexed,
            provenance => class_body
        }
    ].

recv_type_propagates_through_senders_of_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        ?_test(begin
            ok = beamtalk_xref:register_class('Runner', typed_xref()),

            [PingSite] = beamtalk_xref:senders_of('ping'),
            ?assertEqual('Widget', maps:get(recv_type, PingSite)),

            [NewSite] = beamtalk_xref:senders_of('new'),
            ?assertEqual('Widget class', maps:get(recv_type, NewSite)),

            [FooSite] = beamtalk_xref:senders_of('foo'),
            ?assertEqual(dynamic, maps:get(recv_type, FooSite))
        end),
        ?_test(begin
            ok = beamtalk_xref:register_class('Counter', counter_xref()),
            ok = beamtalk_xref:register_class('Point', point_xref()),

            %% Both classes contribute to senders_of('+').
            PlusSites = beamtalk_xref:senders_of('+'),
            ?assertEqual(2, length(PlusSites)),
            Owners = lists:sort([maps:get(owner, S) || S <- PlusSites]),
            ?assertEqual(['Counter', 'Point'], Owners),

            %% Both classes reference Integer.
            IntRefs = beamtalk_xref:references_to('Integer'),
            ?assertEqual(2, length(IntRefs)),

            %% implementors_of is class-specific.
            ?assertEqual([{'Point', false}], beamtalk_xref:implementors_of('distanceTo:'))
        end),
        %%====================================================================
        %% ADR 0087 Phase 6: synthetic auto-accessor parity
        %%====================================================================
        ?_test(begin
            ok = beamtalk_xref:register_class(
                'Boxed', value_class_with_synthetic_xref()
            ),

            %% Parity exception: the synthetic `value` getter IS an
            %% implementor of `#value` — non-empty where a source-scan query
            %% returned empty pre-index (the auto-accessor has no source).
            ?assertEqual([{'Boxed', false}], beamtalk_xref:implementors_of('value')),
            ?assertEqual(
                [{'Boxed', false}], beamtalk_xref:implementors_of('withValue:')
            ),

            %% Synthetic accessors are defined selectors like any other.
            Defined = lists:sort(beamtalk_xref:defined_selectors('Boxed', false)),
            ?assertEqual(['doubled', 'value', 'withValue:'], Defined),

            %% The synthetic rows are tagged `synthetic` (the filterable
            %% parity marker), distinct from the hand-written `indexed` row.
            ValueInfo = beamtalk_xref:method_info('Boxed', false, 'value'),
            ?assertEqual(synthetic, maps:get(source_status, ValueInfo)),
            SetterInfo = beamtalk_xref:method_info('Boxed', false, 'withValue:'),
            ?assertEqual(synthetic, maps:get(source_status, SetterInfo)),
            DoubledInfo = beamtalk_xref:method_info('Boxed', false, 'doubled'),
            ?assertEqual(indexed, maps:get(source_status, DoubledInfo)),

            %% The synthetic getter's `line` is the derived origin (the slot
            %% declaration line) so LSP / System Browser can navigate to it.
            ?assertEqual(2, maps:get(line, ValueInfo)),

            %% The slot type reference (`Integer`) rides along: the synthetic
            %% accessor contributes a reference exactly like a hand-written
            %% typed accessor would.
            IntRefs = beamtalk_xref:references_to('Integer'),
            IntMethods = lists:sort([maps:get(method, R) || R <- IntRefs]),
            ?assertEqual(['value', 'withValue:'], IntMethods),

            %% Synthetic accessors delegate to runtime map primitives, so they
            %% contribute no senders — `value` / `withValue:` send nothing.
            %% Assert both the getter and the setter to catch a regression
            %% where synthetic setters start recording sends.
            ?assertEqual([], beamtalk_xref:senders_of('value')),
            ?assertEqual([], beamtalk_xref:senders_of('withValue:'))
        end),
        %%====================================================================
        %% purge_class
        %%====================================================================
        ?_test(begin
            ok = beamtalk_xref:register_class('Counter', counter_xref()),
            ok = beamtalk_xref:register_class('Point', point_xref()),

            ?assertEqual(2, length(beamtalk_xref:senders_of('+'))),

            ok = beamtalk_xref:purge_class('Counter'),

            %% Counter rows are gone, Point rows remain.
            ?assertEqual([], beamtalk_xref:defined_selectors('Counter', false)),
            ?assertEqual([], beamtalk_xref:defined_selectors('Counter', true)),
            ?assertEqual([], beamtalk_xref:implementors_of('increment')),
            ?assertEqual([], beamtalk_xref:implementors_of('new')),

            PlusSites = beamtalk_xref:senders_of('+'),
            ?assertEqual(1, length(PlusSites)),
            [Site] = PlusSites,
            ?assertEqual('Point', maps:get(owner, Site)),

            IntRefs = beamtalk_xref:references_to('Integer'),
            ?assertEqual(1, length(IntRefs)),
            [IntRef] = IntRefs,
            ?assertEqual('Point', maps:get(owner, IntRef)),

            %% Purging an unknown class is a no-op.
            ok = beamtalk_xref:purge_class('NoSuchClass')
        end),
        %%====================================================================
        %% State-var (instance-variable) declaration-line index
        %%====================================================================
        ?_test(begin
            %% Unregistered class/name -> undefined.
            ?assertEqual(undefined, beamtalk_xref:state_var_line('Counter', value)),

            ok = beamtalk_xref:register_state_vars('Counter', [
                #{name => value, line => 5}
            ]),
            ?assertEqual(5, beamtalk_xref:state_var_line('Counter', value)),
            %% A name never registered for this class -> undefined, even
            %% though the class itself has rows.
            ?assertEqual(undefined, beamtalk_xref:state_var_line('Counter', missing)),
            %% A different class entirely -> undefined.
            ?assertEqual(undefined, beamtalk_xref:state_var_line('Point', value)),

            %% Re-registering replaces the class's rows outright — no
            %% generation/bag semantics, unlike register_class/2 (see the
            %% module doc: instance variables are never hot-patched one at
            %% a time, only via a whole-class reload).
            ok = beamtalk_xref:register_state_vars('Counter', [
                #{name => total, line => 9}
            ]),
            ?assertEqual(undefined, beamtalk_xref:state_var_line('Counter', value)),
            ?assertEqual(9, beamtalk_xref:state_var_line('Counter', total)),

            %% Registering an empty list clears the class's rows.
            ok = beamtalk_xref:register_state_vars('Counter', []),
            ?assertEqual(undefined, beamtalk_xref:state_var_line('Counter', total))
        end),
        %% register_state_vars/2 inserts the new rows
        %% before deleting any now-stale ones, rather than delete-then-insert, so a
        %% concurrent state_var_line/2 reader can never observe a retained field as
        %% momentarily absent (see that function's doc for the full rationale — the
        %% true race isn't unit-testable, but this pins the observable end state the
        %% insert-first/delete-stale-only ordering must still produce: a kept key's
        %% value is updated in place, a dropped key is gone, an added key appears).
        ?_test(begin
            ok = beamtalk_xref:register_state_vars('Counter', [
                #{name => value, line => 5},
                #{name => total, line => 9}
            ]),
            %% Re-register with `value` kept (new line), `total` dropped,
            %% `count` added.
            ok = beamtalk_xref:register_state_vars('Counter', [
                #{name => value, line => 6},
                #{name => count, line => 12}
            ]),
            ?assertEqual(6, beamtalk_xref:state_var_line('Counter', value)),
            ?assertEqual(12, beamtalk_xref:state_var_line('Counter', count)),
            ?assertEqual(undefined, beamtalk_xref:state_var_line('Counter', total))
        end),
        ?_test(begin
            ok = beamtalk_xref:register_state_vars('Counter', [
                #{name => value, line => 5}
            ]),
            ok = beamtalk_xref:register_state_vars('Point', [
                #{name => x, line => 3}
            ]),

            ok = beamtalk_xref:purge_class('Counter'),

            ?assertEqual(undefined, beamtalk_xref:state_var_line('Counter', value)),
            %% Point's rows are untouched by Counter's purge.
            ?assertEqual(3, beamtalk_xref:state_var_line('Point', x))
        end),
        %%====================================================================
        %% Generation counter
        %%====================================================================
        ?_test(begin
            ok = beamtalk_xref:register_class('Counter', counter_xref()),
            Gen1 = current_gen('Counter'),
            ?assertEqual(1, Gen1),

            %% Inspect the gen embedded in a senders row.
            [Site1] = beamtalk_xref:senders_of('basicNew'),
            ?assertEqual(1, maps:get(gen, Site1)),

            %% Re-register bumps the gen.
            ok = beamtalk_xref:register_class('Counter', counter_xref()),
            ?assertEqual(2, current_gen('Counter')),

            %% A fresh class starts at gen 1.
            ok = beamtalk_xref:register_class('Point', point_xref()),
            ?assertEqual(1, current_gen('Point'))
        end),
        %%====================================================================
        %% method_info reads — current generation wins on stale bag rows
        %%====================================================================
        ?_test(begin
            %% `?METHODS_TABLE` is a bag; `register_class` inserts under a
            %% new gen and publishes it before the async old-gen sweep
            %% runs, so a window exists where rows from two generations
            %% coexist. `method_info/3` must return the row carrying the
            %% class's *current* gen, never a stale one (Phase 4).
            ok = beamtalk_xref:register_class('Counter', counter_xref()),
            Info1 = beamtalk_xref:method_info('Counter', false, 'increment'),
            ?assertEqual(1, maps:get(gen, Info1)),
            ?assertEqual(14, maps:get(line, Info1)),

            %% Re-register the same selector at a different line. Before the
            %% async sweep lands, the old line-14 (gen 1) row can still sit
            %% in the bag beside the new line-42 (gen 2) row. `method_info/3`
            %% must return the gen-2 row regardless of ETS bag order.
            Counter2 = lists:map(
                fun
                    (#{selector := 'increment'} = E) ->
                        E#{line => 42};
                    (E) ->
                        E
                end,
                counter_xref()
            ),
            ok = beamtalk_xref:register_class('Counter', Counter2),
            Info2 = beamtalk_xref:method_info('Counter', false, 'increment'),
            ?assertEqual(2, maps:get(gen, Info2)),
            ?assertEqual(42, maps:get(line, Info2)),

            %% After the async sweep drains, only the current-gen row
            %% survives in the bag (memory hygiene, ADR 0087 §Atomicity
            %% step 4). Flush the gen_server mailbox so the sweep cast has
            %% certainly been processed before asserting.
            flush_xref(),
            %% White-box on purpose: the raw bag shows that stale-generation rows were swept; the public API hides them.
            Rows = ets:lookup(beamtalk_xref_methods, {'Counter', false, 'increment'}),
            ?assertEqual(1, length(Rows)),
            [{_, OnlyInfo}] = Rows,
            ?assertEqual(2, maps:get(gen, OnlyInfo)),
            ?assertEqual(42, maps:get(line, OnlyInfo)),

            %% Unknown method → undefined.
            ?assertEqual(
                undefined,
                beamtalk_xref:method_info('Counter', false, 'no_such_method')
            ),
            %% Unknown class → undefined.
            ?assertEqual(
                undefined,
                beamtalk_xref:method_info('NoSuchClass', false, 'increment')
            )
        end),
        %%====================================================================
        %% xref_gen_epoch recreated on demand (BT-4071)
        %%====================================================================
        %% A `beamtalk_xref` hot-upgraded in place keeps its old tables, so the epoch
        %% table may be missing: the first write must recreate it, owned by the xref
        %% gen_server (the only process allowed to write a `protected` table).
        ?_test(begin
            %% White-box on purpose: drops the epoch table from inside its owner to reproduce a hot-upgraded xref that kept its old tables (BT-4071).
            sys:replace_state(beamtalk_xref, fun(S) ->
                true = ets:delete(xref_gen_epoch),
                S
            end),
            ?assertEqual(undefined, ets:whereis(xref_gen_epoch)),
            ok = beamtalk_xref:register_class('Counter', counter_xref()),
            ?assertNotEqual(undefined, ets:whereis(xref_gen_epoch)),
            ?assertEqual(whereis(beamtalk_xref), ets:info(xref_gen_epoch, owner)),
            ?assertEqual(
                ['increment', 'value'],
                beamtalk_xref:defined_selectors('Counter', false)
            )
        end),
        %%====================================================================
        %% method_origin/3 — ADR 0127 §12 trait provenance
        %%====================================================================
        ?_test(begin
            %% A `class_body` row (every entry in counter_xref/0) has no
            %% origin — `nil`, the Beamtalk null value, not `undefined`.
            ok = beamtalk_xref:register_class('Counter', counter_xref()),
            ?assertEqual(nil, beamtalk_xref:method_origin('Counter', false, 'increment')),

            %% A `protocol`-provenance row (ADR 0127 §12: a flattened
            %% trait provision) carries its protocol name as `origin`.
            FlattenedXref = [
                #{
                    class_side => false,
                    selector => 'between:and:',
                    line => 3,
                    sends => [],
                    references => [],
                    source_status => indexed,
                    provenance => protocol,
                    origin => 'Comparable'
                }
            ],
            ok = beamtalk_xref:register_class('DateTime', FlattenedXref),
            ?assertEqual(
                'Comparable',
                beamtalk_xref:method_origin('DateTime', false, 'between:and:')
            ),

            %% Unregistered selector / class → nil, not undefined or a crash.
            ?assertEqual(nil, beamtalk_xref:method_origin('DateTime', false, 'nonexistent')),
            ?assertEqual(nil, beamtalk_xref:method_origin('NoSuchClass', false, 'foo'))
        end),
        %%====================================================================
        %% Generation filtering on the read path (Phase 4)
        %%====================================================================
        %% A re-register that drops a method/send/reference must not leave the
        %% dropped item visible through any list reader, even before the async
        %% old-gen sweep has run. Correctness comes from the reader's current-gen
        %% filter, not from the sweep — so this test deliberately does NOT flush.
        ?_test(begin
            %% Gen 1: increment sends '+' and references Integer; value and
            %% class-side new also present.
            ok = beamtalk_xref:register_class('Counter', counter_xref()),
            ?assertEqual(1, length(beamtalk_xref:senders_of('+'))),
            ?assertEqual(1, length(beamtalk_xref:references_to('Integer'))),
            ?assertEqual([{'Counter', false}], beamtalk_xref:implementors_of('value')),
            ?assert(lists:member('value', beamtalk_xref:defined_selectors('Counter', false))),

            %% Gen 2: re-register WITHOUT the `value` method, with
            %% `increment` now sending '-' (not '+') and referencing Float
            %% (not Integer). The gen-1 rows linger in the bag until the
            %% async sweep, but no reader may surface them.
            Gen2Xref = [
                #{
                    class_side => false,
                    selector => 'increment',
                    line => 14,
                    sends => [#{selector => '-', line => 17, recv_kind => self_recv}],
                    references => [#{class => 'Float', line => 16}],
                    source_status => indexed,
                    provenance => class_body
                },
                #{
                    class_side => true,
                    selector => 'new',
                    line => 8,
                    sends => [#{selector => 'basicNew', line => 9, recv_kind => super_recv}],
                    references => [],
                    source_status => indexed,
                    provenance => class_body
                }
            ],
            ok = beamtalk_xref:register_class('Counter', Gen2Xref),

            %% senders_of: the dropped '+' send is gone; the new '-' is live.
            ?assertEqual([], beamtalk_xref:senders_of('+')),
            MinusSites = beamtalk_xref:senders_of('-'),
            ?assertEqual(1, length(MinusSites)),
            [MinusSite] = MinusSites,
            ?assertEqual(2, maps:get(gen, MinusSite)),

            %% references_to: Integer dropped, Float live.
            ?assertEqual([], beamtalk_xref:references_to('Integer')),
            ?assertEqual(1, length(beamtalk_xref:references_to('Float'))),

            %% implementors_of: the removed `value` no longer reports Counter.
            ?assertEqual([], beamtalk_xref:implementors_of('value')),
            ?assertEqual([{'Counter', false}], beamtalk_xref:implementors_of('increment')),

            %% defined_selectors: `value` dropped, `increment` retained.
            InstSels = beamtalk_xref:defined_selectors('Counter', false),
            ?assertEqual(['increment'], InstSels),
            ?assertEqual(['new'], beamtalk_xref:defined_selectors('Counter', true))
        end),
        %% The async sweep eventually reclaims the stale-gen rows from every table.
        %% Filtering already hides them; this asserts the memory-hygiene step.
        ?_test(begin
            ok = beamtalk_xref:register_class('Counter', counter_xref()),
            ok = beamtalk_xref:register_class('Counter', counter_xref()),
            ok = beamtalk_xref:register_class('Counter', counter_xref()),

            %% Drain the sweep casts.
            flush_xref(),

            %% Only the current generation (3) survives in every table.
            MethodRows = ets:tab2list(beamtalk_xref_methods),
            CounterMethodGens = [
                maps:get(gen, Info)
             || {{'Counter', _, _}, Info} <- MethodRows
            ],
            ?assertEqual([3], lists:usort(CounterMethodGens)),

            SenderGens = [
                maps:get(gen, Site)
             || {_, Site} <- ets:tab2list(beamtalk_xref_senders),
                maps:get(owner, Site) =:= 'Counter'
            ],
            ?assertEqual([3], lists:usort(SenderGens)),

            RefGens = [
                maps:get(gen, Site)
             || {_, Site} <- ets:tab2list(beamtalk_xref_references),
                maps:get(owner, Site) =:= 'Counter'
            ],
            ?assertEqual([3], lists:usort(RefGens)),

            %% The view is still complete after the sweep.
            ?assertEqual(1, length(beamtalk_xref:senders_of('+'))),
            ?assert(lists:member('value', beamtalk_xref:defined_selectors('Counter', false)))
        end),
        %%====================================================================
        %% ffiSites/3 (BT-6297)
        %%====================================================================
        ?_test(begin
            Send = fun(Sel, Line, Mod) ->
                #{selector => Sel, line => Line, recv_kind => erlang_ffi, target_module => Mod}
            end,
            Rows = [
                #{
                    class_side => false,
                    selector => 'work:',
                    line => 1,
                    sends => [
                        Send('ffiProbeRev:', 2, 'ffi_probe_mod'),
                        Send('ffiProbeSeq:to:', 3, 'ffi_probe_mod'),
                        Send('ffiProbeUnary', 4, 'ffi_probe_mod'),
                        %% The module-name send `Erlang ffi_probe_mod` is not a call.
                        (Send('ffi_probe_mod', 4, 'ffi_probe_mod'))#{recv_type => 'Erlang class'},
                        %% Same selector, other module: excluded.
                        Send('ffiProbeRev:', 5, 'ffi_other_mod'),
                        %% Same selector, not an FFI send: excluded.
                        #{selector => 'ffiProbeRev:', line => 6, recv_kind => self_recv}
                    ],
                    references => [],
                    source_status => indexed,
                    provenance => class_body
                },
                #{
                    class_side => true,
                    selector => 'cwork',
                    line => 10,
                    sends => [Send('ffiProbeRev:', 11, 'ffi_probe_mod')],
                    references => [],
                    source_status => indexed,
                    provenance => class_body
                }
            ],
            ok = beamtalk_xref:register_class('FfiProbeOwner', Rows),
            Row = fun(Side, Method, Line) ->
                #{owner => 'FfiProbeOwner', class_side => Side, method => Method, line => Line}
            end,
            %% Function name = first keyword, any arity.
            ?assertEqual(
                lists:sort([Row(false, 'work:', 2), Row(true, 'cwork', 11)]),
                lists:sort(beamtalk_xref:ffiSites(<<"ffi_probe_mod">>, <<"ffiProbeRev">>, any))
            ),
            %% Arity = keyword count, unary = 0.
            ?assertEqual(
                [Row(false, 'work:', 3)],
                beamtalk_xref:ffiSites(<<"ffi_probe_mod">>, <<"ffiProbeSeq">>, 2)
            ),
            ?assertEqual(
                [],
                beamtalk_xref:ffiSites(<<"ffi_probe_mod">>, <<"ffiProbeSeq">>, 1)
            ),
            ?assertEqual(
                [Row(false, 'work:', 4)],
                beamtalk_xref:ffiSites(<<"ffi_probe_mod">>, <<"ffiProbeUnary">>, 0)
            ),
            ?assertEqual(
                [Row(false, 'work:', 4)],
                beamtalk_xref:ffiSites(ffi_probe_mod, ffiProbeUnary, any)
            ),
            %% `Erlang m` (the module-name send) is not a call of `m:m`.
            ?assertEqual([], beamtalk_xref:ffiSites(<<"ffi_probe_mod">>, <<"ffi_probe_mod">>, any)),
            %% A module that is no existing atom cannot have indexed sites.
            ?assertEqual(
                [],
                beamtalk_xref:ffiSites(<<"no_such_ffi_mod_zzqx_91">>, <<"ffiProbeRev">>, any)
            )
        end),
        %%====================================================================
        %% callers_of_native_module/1
        %%====================================================================
        ?_test(begin
            %% Two classes call into `lists`; one also calls into `maps`.
            AlphaRows = [
                #{
                    class_side => false,
                    selector => 'reverseIt',
                    line => 10,
                    sends => [
                        #{
                            selector => 'reverse:',
                            line => 11,
                            recv_kind => erlang_ffi,
                            target_module => 'lists'
                        }
                    ],
                    references => [],
                    source_status => indexed,
                    provenance => class_body
                },
                #{
                    class_side => true,
                    selector => 'sortIt',
                    line => 20,
                    sends => [
                        #{
                            selector => 'sort:',
                            line => 21,
                            recv_kind => erlang_ffi,
                            target_module => 'lists'
                        }
                    ],
                    references => [],
                    source_status => indexed,
                    provenance => class_body
                }
            ],
            BetaRows = [
                #{
                    class_side => false,
                    selector => 'mergeMaps',
                    line => 5,
                    sends => [
                        #{
                            selector => 'merge:',
                            line => 6,
                            recv_kind => erlang_ffi,
                            target_module => 'maps'
                        },
                        %% A non-FFI send to a same-named selector must NOT
                        %% appear as a native caller.
                        #{selector => 'reverse:', line => 7, recv_kind => self_recv}
                    ],
                    references => [],
                    source_status => indexed,
                    provenance => class_body
                }
            ],
            ok = beamtalk_xref:register_class('NativeCallerAlpha', AlphaRows),
            ok = beamtalk_xref:register_class('NativeCallerBeta', BetaRows),

            ListsCallers = beamtalk_xref:callers_of_native_module('lists'),
            %% Both Alpha methods call `lists`; Beta's self-recv `reverse:`
            %% is excluded.
            ?assertEqual(2, length(ListsCallers)),
            ?assert(
                lists:member(
                    #{
                        owner => 'NativeCallerAlpha',
                        class_side => false,
                        method => 'reverseIt',
                        line => 11
                    },
                    ListsCallers
                )
            ),
            ?assert(
                lists:member(
                    #{
                        owner => 'NativeCallerAlpha',
                        class_side => true,
                        method => 'sortIt',
                        line => 21
                    },
                    ListsCallers
                )
            ),
            ?assertNot(
                lists:any(
                    fun(R) -> maps:get(owner, R) =:= 'NativeCallerBeta' end,
                    ListsCallers
                )
            ),

            MapsCallers = beamtalk_xref:callers_of_native_module('maps'),
            ?assertEqual(
                [
                    #{
                        owner => 'NativeCallerBeta',
                        class_side => false,
                        method => 'mergeMaps',
                        line => 6
                    }
                ],
                MapsCallers
            ),

            %% A module with no Beamtalk callers yields the empty state.
            ?assertEqual([], beamtalk_xref:callers_of_native_module('no_such_native_mod'))
        end),
        ?_test(begin
            %% Multiple FFI calls into the same module from one method collapse
            %% to a single caller row anchored at the first (lowest) line.
            Rows = [
                #{
                    class_side => false,
                    selector => 'multiCall',
                    line => 30,
                    sends => [
                        #{
                            selector => 'foldl:',
                            line => 33,
                            recv_kind => erlang_ffi,
                            target_module => 'lists'
                        },
                        #{
                            selector => 'map:',
                            line => 31,
                            recv_kind => erlang_ffi,
                            target_module => 'lists'
                        }
                    ],
                    references => [],
                    source_status => indexed,
                    provenance => class_body
                }
            ],
            ok = beamtalk_xref:register_class('NativeCallerMulti', Rows),
            ?assertEqual(
                [
                    #{
                        owner => 'NativeCallerMulti',
                        class_side => false,
                        method => 'multiCall',
                        line => 31
                    }
                ],
                beamtalk_xref:callers_of_native_module('lists')
            )
        end),
        ?_test(begin
            %% Purging a calling class removes it from the callers index
            %% (stale-row drop honoured by the live-gen filter).
            Rows = [
                #{
                    class_side => false,
                    selector => 'callsLists',
                    line => 1,
                    sends => [
                        #{
                            selector => 'flatten:',
                            line => 2,
                            recv_kind => erlang_ffi,
                            target_module => 'lists'
                        }
                    ],
                    references => [],
                    source_status => indexed,
                    provenance => class_body
                }
            ],
            ok = beamtalk_xref:register_class('NativeCallerPurge', Rows),
            ?assertEqual(1, length(beamtalk_xref:callers_of_native_module('lists'))),
            ok = beamtalk_xref:purge_class('NativeCallerPurge'),
            ?assertEqual([], beamtalk_xref:callers_of_native_module('lists'))
        end),
        %%====================================================================
        %% Concurrent reader during write
        %%====================================================================
        {timeout, 30,
            ?_test(begin
                %% Seed the table so the reader always has something to
                %% observe — even before any writer's first call lands.
                ok = beamtalk_xref:register_class('Counter', counter_xref()),

                Parent = self(),
                Writers = 4,
                Iterations = 50,

                %% Spawn writers that repeatedly register_class — each call
                %% bumps the per-class gen and re-inserts rows.
                WriterPids = [
                    spawn_link(fun() ->
                        lists:foreach(
                            fun(_) ->
                                ok = beamtalk_xref:register_class('Counter', counter_xref())
                            end,
                            lists:seq(1, Iterations)
                        ),
                        Parent ! {writer_done, self()}
                    end)
                 || _ <- lists:seq(1, Writers)
                ],

                %% Reader runs concurrently and must see a non-empty,
                %% well-formed view at every observation. Phase 1
                %% guarantees `register_class` always leaves rows in the
                %% table (delete-then-reinsert under a single gen_server
                %% call would expose a gap; we instead just insert under
                %% a new gen — old rows stay until purge), so the reader
                %% never sees an empty Counter view between writes.
                ReaderPid = spawn_link(fun() -> reader_loop(Parent) end),

                lists:foreach(
                    fun(_) ->
                        ?awaitMessage({writer_done, _}, 10000)
                    end,
                    WriterPids
                ),

                %% Tell the reader the writers are done; it should also
                %% finish soon after.
                ReaderPid ! stop,
                begin
                    ?awaitMessage({reader_done, Count, Errors}, 10000),
                    ?assert(Count > 0),
                    ?assertEqual([], Errors)
                end,

                %% Final consistency check: the table is non-empty and gen
                %% is at least 1 (in fact >= Writers*Iterations + 1, but
                %% we don't assume that to keep the test robust).
                ?assert(current_gen('Counter') >= 1),
                ?assertNotEqual([], beamtalk_xref:defined_selectors('Counter', false))
            end)}
    ]}.

reader_loop(Parent) ->
    reader_loop(Parent, 0, []).

reader_loop(Parent, Count, Errors) ->
    receive
        stop ->
            Parent ! {reader_done, Count, lists:reverse(Errors)}
    after 0 ->
        NewErrors =
            case check_counter_view() of
                ok -> Errors;
                {error, Reason} -> [Reason | Errors]
            end,
        reader_loop(Parent, Count + 1, NewErrors)
    end.

check_counter_view() ->
    %% Snapshot the four read APIs and assert they agree internally.
    %% The Phase 1 invariant: once a class is registered, subsequent
    %% writers under that class never observe an empty view because each
    %% register_class call appends new rows under a higher gen before
    %% the supervisor sweep (Phase 4) runs.
    InstSels = beamtalk_xref:defined_selectors('Counter', false),
    ClassSels = beamtalk_xref:defined_selectors('Counter', true),
    Impl = beamtalk_xref:implementors_of('increment'),
    PlusSites = beamtalk_xref:senders_of('+'),
    IntRefs = beamtalk_xref:references_to('Integer'),

    HasIncrement = lists:member('increment', InstSels),
    HasValue = lists:member('value', InstSels),
    HasNew = lists:member('new', ClassSels),
    HasImpl = lists:member({'Counter', false}, Impl),
    HasPlusSite = lists:any(
        fun(S) -> maps:get(owner, S, undefined) =:= 'Counter' end,
        PlusSites
    ),
    HasIntRef = lists:any(
        fun(S) -> maps:get(owner, S, undefined) =:= 'Counter' end,
        IntRefs
    ),

    case
        HasIncrement andalso HasValue andalso HasNew andalso
            HasImpl andalso HasPlusSite andalso HasIntRef
    of
        true ->
            ok;
        false ->
            {error, #{
                instance_selectors => InstSels,
                class_selectors => ClassSels,
                implementors => Impl,
                plus_sites_count => length(PlusSites),
                int_refs_count => length(IntRefs)
            }}
    end.

%%====================================================================
%% purge_method isolation
%%====================================================================

purge_method_removes_one_method_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        ?_test(begin
            ok = beamtalk_xref:register_class('Counter', counter_xref()),

            %% Sanity: increment is present and sends '+'; sibling 'value' present.
            ?assert(
                lists:member('increment', beamtalk_xref:defined_selectors('Counter', false))
            ),
            ?assertEqual(1, length(beamtalk_xref:senders_of('+'))),
            ?assertEqual(1, length(beamtalk_xref:references_to('Integer'))),

            %% Purge just `increment`.
            ok = beamtalk_xref:purge_method('Counter', false, 'increment'),

            %% `increment` gone — method row, its '+' send, and its Integer ref.
            ?assertEqual([], beamtalk_xref:implementors_of('increment')),
            ?assertNot(
                lists:member('increment', beamtalk_xref:defined_selectors('Counter', false))
            ),
            ?assertEqual([], beamtalk_xref:senders_of('+')),
            ?assertEqual([], beamtalk_xref:references_to('Integer')),

            %% Siblings untouched: instance `value`, class-side `new` + its
            %% `basicNew` send all survive.
            ?assert(
                lists:member('value', beamtalk_xref:defined_selectors('Counter', false))
            ),
            ?assertEqual(['new'], beamtalk_xref:defined_selectors('Counter', true)),
            ?assertEqual(1, length(beamtalk_xref:senders_of('basicNew')))
        end),
        ?_test(begin
            ok = beamtalk_xref:register_class('Counter', counter_xref()),
            %% Purging an unknown method / class is a harmless no-op.
            ?assertEqual(ok, beamtalk_xref:purge_method('Counter', false, 'no_such_method')),
            ?assertEqual(ok, beamtalk_xref:purge_method('NoSuchClass', false, 'increment')),
            %% Existing rows intact.
            ?assert(
                lists:member('increment', beamtalk_xref:defined_selectors('Counter', false))
            )
        end)
    ]}.

%% BT-7464: the rows of a class are deleted by the keys that it wrote. Whatever the order of loads,
%% reloads and removals, the index has what the classes have now, and nothing else.
index_follows_every_change_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        {"one after the other", fun() ->
            Rand = rand:seed_s(exsss, 7464),
            {_, Classes, Last} = lists:foldl(
                fun(_, {R0, Classes0, _}) ->
                    {R1, Change} = random_change(R0),
                    ok = make_change(Change),
                    Classes1 = changed(Change, Classes0),
                    ?assertEqual({Change, indexed(Classes1)}, {Change, live_rows()}),
                    {R1, Classes1, Change}
                end,
                {Rand, #{}, none},
                lists:seq(1, 400)
            ),
            assert_no_stale_rows(Last, Classes)
        end},
        %% As two syncs do, each with classes of its own that share all selectors and references.
        {"two at once", fun() ->
            Self = self(),
            Workers = [
                spawn_link(fun() -> Self ! {self(), change_many(Mine, Seed)} end)
             || {Mine, Seed} <- [{[c1, c2], 1}, {[c3, c4], 2}]
            ],
            All = [
                receive
                    {W, Classes} -> Classes
                end
             || W <- Workers
            ],
            Classes = lists:foldl(fun maps:merge/2, #{}, All),
            ?assertEqual(indexed(Classes), live_rows()),
            assert_no_stale_rows(all, Classes)
        end}
    ]}.

change_many(Mine, Seed) ->
    {_, Classes} = lists:foldl(
        fun(_, {R0, Classes0}) ->
            {R1, Change} = random_change(R0, Mine),
            ok = make_change(Change),
            {R1, changed(Change, Classes0)}
        end,
        {rand:seed_s(exsss, Seed), #{}},
        lists:seq(1, 200)
    ),
    Classes.

random_change(R) -> random_change(R, [c1, c2, c3, c4]).

random_change(R0, Classes) ->
    {Class, R1} = pick(Classes, R0),
    {Kind, R2} = pick([register, register, reload, purge, purge_method], R1),
    case Kind of
        purge ->
            {R2, {purge, Class}};
        purge_method ->
            {Selector, R3} = pick([m1, m2, m3], R2),
            {ClassSide, R4} = pick([true, false], R3),
            {R4, {purge_method, Class, ClassSide, Selector}};
        _ ->
            {Entries, R3} = lists:foldl(
                fun({Selector, ClassSide}, {Acc, S0}) ->
                    {Has, S1} = pick([true, false], S0),
                    %% A class can name itself and the others.
                    {Sent, S2} = pick([s1, s2, s3], S1),
                    {Named, S3} = pick([c1, c2, c3, c4], S2),
                    Entry = #{
                        selector => Selector,
                        class_side => ClassSide,
                        line => 1,
                        sends => [#{selector => S, line => 2} || S <- [Sent, common]],
                        references => [#{class => Named, line => 3}]
                    },
                    {[Entry || Has] ++ Acc, S3}
                end,
                {[], R2},
                [{S, Side} || S <- [m1, m2, m3], Side <- [true, false]]
            ),
            {R3, {Kind, Class, Entries}}
    end.

pick(List, R0) ->
    {N, R1} = rand:uniform_s(length(List), R0),
    {lists:nth(N, List), R1}.

make_change({register, Class, Entries}) ->
    beamtalk_xref:register_class(Class, Entries);
make_change({reload, Class, Entries}) ->
    ok = beamtalk_xref:purge_class(Class),
    beamtalk_xref:register_class(Class, Entries);
make_change({purge, Class}) ->
    beamtalk_xref:purge_class(Class);
make_change({purge_method, Class, ClassSide, Selector}) ->
    beamtalk_xref:purge_method(Class, ClassSide, Selector).

changed({purge, Class}, Classes) ->
    maps:remove(Class, Classes);
changed({purge_method, Class, ClassSide, Selector}, Classes) ->
    Classes#{
        Class => [
            E
         || #{selector := S, class_side := Side} = E <- maps:get(Class, Classes, []),
            {S, Side} =/= {Selector, ClassSide}
        ]
    };
changed({_, Class, Entries}, Classes) ->
    Classes#{Class => Entries}.

indexed(Classes) ->
    Rows = fun(Field, Key) ->
        lists:sort([
            {maps:get(Key, Site), Class, Side, Selector}
         || {Class, Entries} <- maps:to_list(Classes),
            #{selector := Selector, class_side := Side} = Entry <- Entries,
            Site <- maps:get(Field, Entry)
        ])
    end,
    {Rows(sends, selector), Rows(references, class)}.

live_rows() ->
    Rows = fun(Keys, Read) ->
        lists:sort([
            {Key, Owner, Side, Method}
         || Key <- Keys, #{owner := Owner, class_side := Side, method := Method} <- Read(Key)
        ])
    end,
    {
        Rows([s1, s2, s3, common], fun beamtalk_xref:senders_of/1),
        Rows([c1, c2, c3, c4], fun beamtalk_xref:references_to/1)
    }.

%% Readers ignore the rows of an older generation, so a delete that misses some is only seen here.
assert_no_stale_rows(Change, Classes) ->
    ok = beamtalk_test_wait:sync(beamtalk_xref),
    {Sent, Named} = indexed(Classes),
    Methods = lists:append(maps:values(Classes)),
    ?assertEqual(
        {Change, length(Methods), length(Sent), length(Named)},
        {
            Change,
            ets:info(beamtalk_xref_methods, size),
            ets:info(beamtalk_xref_senders, size),
            ets:info(beamtalk_xref_references, size)
        }
    ).

%% BT-7464: a scan of these tables for each class made up a third of a big project's load.
deletes_scan_no_table_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        ?_test(begin
            Xref = whereis(beamtalk_xref),
            ok = register_counter(),
            1 = erlang:trace(Xref, true, [call, {tracer, self()}]),
            1 = erlang:trace_pattern({ets, select_delete, 2}, true, []),
            try
                ok = register_counter(),
                ok = beamtalk_xref:purge_method('Counter', false, 'increment'),
                ok = beamtalk_xref:purge_class('Counter'),
                ok = beamtalk_test_wait:sync(beamtalk_xref)
            after
                erlang:trace(Xref, false, [call]),
                erlang:trace_pattern({ets, select_delete, 2}, false, [])
            end,
            Ref = erlang:trace_delivered(Xref),
            ?awaitMessage({trace_delivered, Xref, Ref}, 1000),
            Keys = [
                Key
             || {Table, [{{Key, _}, _, _}]} <- select_deletes(Xref),
                %% Small: one row for each state variable.
                Table =/= beamtalk_xref_state_vars
            ],
            ?assert(lists:member('+', Keys)),
            ?assert(lists:member({'Counter', false, 'increment'}, Keys)),
            ?assertEqual([], [Key || Key <- Keys, has_wildcard(Key)])
        end)
    ]}.

has_wildcard(Key) when is_tuple(Key) -> lists:any(fun has_wildcard/1, tuple_to_list(Key));
has_wildcard(Key) -> Key =:= '_'.

select_deletes(Xref) ->
    receive
        {trace, Xref, call, {ets, select_delete, [Table, Spec]}} ->
            [{Table, Spec} | select_deletes(Xref)]
    after 0 -> []
    end.

%%====================================================================
%% build_method_entry/5 — runtime xref-entry construction
%%====================================================================

build_method_entry_sourceless_test_() ->
    [
        ?_test(begin
            %% A sourceless (`unindexed_runtime_fun`) entry carries empty sends
            %% and references, regardless of whether the compiler app is loaded.
            Entry = beamtalk_xref:build_method_entry(
                false, 'doubled', <<>>, unindexed_runtime_fun, class_builder
            ),
            ?assertEqual(false, maps:get(class_side, Entry)),
            ?assertEqual('doubled', maps:get(selector, Entry)),
            ?assertEqual([], maps:get(sends, Entry)),
            ?assertEqual([], maps:get(references, Entry)),
            ?assertEqual(unindexed_runtime_fun, maps:get(source_status, Entry)),
            ?assertEqual(class_builder, maps:get(provenance, Entry))
        end)
    ].

build_method_entry_indexed_shape_test_() ->
    [
        ?_test(begin
            %% An `indexed` entry always has the canonical shape. When the
            %% compiler app is present the sends are parsed from source; when it
            %% is absent the call degrades to empty sends rather than failing.
            Entry = beamtalk_xref:build_method_entry(
                true, 'increment', <<"increment => self count + 1">>, indexed, class_builder
            ),
            ?assertEqual(true, maps:get(class_side, Entry)),
            ?assertEqual('increment', maps:get(selector, Entry)),
            ?assertEqual(1, maps:get(line, Entry)),
            ?assertEqual(indexed, maps:get(source_status, Entry)),
            ?assertEqual(class_builder, maps:get(provenance, Entry)),
            ?assert(is_list(maps:get(sends, Entry))),
            ?assertEqual([], maps:get(references, Entry))
        end)
    ].

%% ADR 0115 Phase 2, Constraint 4: the runtime live-patch path has
%% no type-checker access, so every send it indexes carries `recv_type =>
%% dynamic` unconditionally — never a resolved name, regardless of how many
%% sends the source contains or what they look like. Degrades gracefully to
%% an empty `sends` list (no entries to check) when the compiler app is
%% absent, matching `build_method_entry_indexed_shape_test_`'s own note.
build_method_entry_sends_always_carry_dynamic_recv_type_test_() ->
    [
        ?_test(begin
            Entry = beamtalk_xref:build_method_entry(
                false,
                'run',
                <<"run => self ping. Widget new. anArg foo">>,
                indexed,
                class_body
            ),
            Sends = maps:get(sends, Entry),
            ?assert(is_list(Sends)),
            lists:foreach(
                fun(Send) -> ?assertEqual(dynamic, maps:get(recv_type, Send)) end,
                Sends
            )
        end)
    ].

%%====================================================================
%% loaded_unindexed_classes/0 (BT-6289, step 0 of the SystemNavigation
%% wrappers design)
%%====================================================================

%% The reader answers the classes the former `miss_partition/1` handed the BT side
%% as `fallback_classes` (deleted, BT-6294): loaded, method-bearing, absent from the index. A class
%% leaves the set when it is indexed and re-enters it when purged. The stdlib
%% and example invariants (`[]`) are asserted on a booted workspace in
%% `tests/repl-protocol/cases/system_navigation_characterisation.btscript`, not
%% here: this module clears the index, so a stdlib-boot invariant in a shared
%% EUnit VM would depend on module order. The ClassBuilder `methods:` miss is
%% pinned there too.
loaded_unindexed_classes_test_() ->
    {foreach, fun setup_app/0, fun cleanup_app/1, [
        ?_test(begin
            Class = first_method_bearing_class(),
            ?assertNotEqual(undefined, Class),
            StubRows = [
                #{
                    class_side => false,
                    selector => 'isMeta',
                    line => 1,
                    sends => [],
                    references => [],
                    source_status => unindexed_runtime_fun,
                    provenance => class_body
                }
            ],
            ok = beamtalk_xref:register_class(Class, StubRows),
            ?assertNot(lists:member(Class, beamtalk_xref:loaded_unindexed_classes())),
            ok = beamtalk_xref:purge_class(Class),
            try
                Unindexed = beamtalk_xref:loaded_unindexed_classes(),
                ?assert(lists:member(Class, Unindexed)),
                %% A purged class answers no rows to a read.
                ?assertNot(
                    lists:any(
                        fun(#{owner := O}) -> O =:= Class end,
                        beamtalk_xref:sendersOf('isMeta')
                    )
                )
            after
                ok = beamtalk_xref:register_class(Class, StubRows)
            end,
            ?assertNot(lists:member(Class, beamtalk_xref:loaded_unindexed_classes()))
        end)
    ]}.

%% BT-6292: the bootstrap stubs `Class` / `Metaclass` log no `class_loaded_unindexed`
%% warning. What this pins is the stubs' own ClassInfo (`class_info/0`): it carries
%% baked `method_xref` rows and the publish check is silent for it. If an earlier
%% fixture already started the runtime app, `setup_app/0` observes no fresh boot;
%% the ClassInfo assertions hold either way. Global index state is not asserted
%% (other fixtures here clear the index).
boot_logs_no_unindexed_warning_test_() ->
    {timeout, 60,
        ?_test(begin
            Capture = beamtalk_test_log:start_capture(warning),
            try
                ok = setup_app(),
                ok = beamtalk_metaclass_bt:register_class(),
                ok = beamtalk_class_bt:register_class(),
                Warned = [
                    C
                 || #{
                        level := warning,
                        msg := {report, #{event := class_loaded_unindexed, class := C}}
                    } <-
                        beamtalk_test_log:drain()
                ],
                ?assertEqual([], Warned),
                %% Pin the stubs' own ClassInfo: method-bearing, with baked rows, and
                %% the publish check stays silent for it (independent of whether the
                %% stub is already registered on this VM).
                lists:foreach(
                    fun(Info) ->
                        ?assertNotEqual([], maps:get(method_xref, Info, [])),
                        ok = beamtalk_class_publish:warn_if_unindexed('BT6292StubProbe', Info)
                    end,
                    [beamtalk_class_bt:class_info(), beamtalk_metaclass_bt:class_info()]
                ),
                ?assertEqual(
                    [],
                    [
                        R
                     || #{msg := {report, #{event := class_loaded_unindexed} = R}} <-
                            beamtalk_test_log:drain()
                    ]
                )
            after
                beamtalk_test_log:stop_capture(Capture)
            end
        end)}.

%%====================================================================
%% Index reads for purged classes (ADR 0087 Phase 3; no fallback since BT-6294)
%%====================================================================

%% A registry-loaded class that is artificially purged from the index answers
%% no rows and logs no `xref_miss` (no fallback exists any more, BT-6294; a miss
%% is `loaded_unindexed_classes/0`). Runs against the live runtime app so
%% `beamtalk_class_registry` reports the bootstrap stub classes as loaded.
miss_policy_fallback_test_() ->
    {foreach, fun setup_app/0, fun cleanup_app/1, [
        %%====================================================================
        %% Index reads for referencesTo: / implementorsOf: / selectorsMatching:
        %% (ADR 0087 Phase 5)
        %%====================================================================
        %% `referencesTo/1`, `implementorsOf/1` and `definedSelectors/0` have no
        %% partition: they return rows while indexed, none once purged, and log
        %% nothing.
        {timeout, 30,
            ?_test(begin
                Class = first_method_bearing_class(),
                ?assertNotEqual(undefined, Class),

                %% Stub rows: one instance-side method that references `Integer`,
                %% plus one class-side method. Gives every query something to
                %% match while indexed: a reference (referencesTo:), implementors
                %% on both sides (implementorsOf:), and named selectors
                %% (selectorsMatching:).
                StubRows = [
                    #{
                        class_side => false,
                        selector => 'navProbeInstance',
                        line => 1,
                        sends => [],
                        references => [#{class => 'Integer', line => 1}],
                        source_status => unindexed_runtime_fun,
                        provenance => class_body
                    },
                    #{
                        class_side => true,
                        selector => 'navProbeClassSide',
                        line => 1,
                        sends => [],
                        references => [],
                        source_status => unindexed_runtime_fun,
                        provenance => class_body
                    }
                ],
                ok = beamtalk_xref:register_class(Class, StubRows),

                %% --- While indexed: rows come from the index, no fallback. ---
                RefIndexed = beamtalk_xref:referencesTo('Integer'),
                ?assert(
                    lists:any(
                        fun(R) ->
                            maps:get(owner, R) =:= Class andalso
                                maps:get(method, R) =:= 'navProbeInstance'
                        end,
                        RefIndexed
                    )
                ),

                ImplInst = beamtalk_xref:implementorsOf('navProbeInstance'),
                ?assert(
                    lists:member(#{owner => Class, class_side => false}, ImplInst)
                ),
                ImplCls = beamtalk_xref:implementorsOf('navProbeClassSide'),
                ?assert(
                    lists:member(#{owner => Class, class_side => true}, ImplCls)
                ),

                SelRows = beamtalk_xref:definedSelectors(),
                ?assert(
                    lists:member(
                        #{owner => Class, class_side => false, selector => 'navProbeInstance'},
                        SelRows
                    )
                ),

                %% --- Artificially purge: now loaded-but-unindexed. ---
                ok = beamtalk_xref:purge_class(Class),

                HandlerId = beamtalk_test_log:start_capture(all),
                try
                    ?assertNot(
                        lists:any(
                            fun(#{owner := O}) -> O =:= Class end,
                            beamtalk_xref:referencesTo('Integer')
                        )
                    ),

                    %% A purged class has no rows, so neither read answers for it
                    %% and neither logs a miss (no fallback exists any more).
                    ?assertNot(
                        lists:member(
                            #{owner => Class, class_side => false},
                            beamtalk_xref:implementorsOf('navProbeInstance')
                        )
                    ),
                    ?assertNot(
                        lists:any(
                            fun(#{owner := O}) -> O =:= Class end,
                            beamtalk_xref:definedSelectors()
                        )
                    ),
                    ?assertEqual(
                        [],
                        collect_xref_misses(Class)
                    )
                after
                    beamtalk_test_log:stop_capture(HandlerId),
                    %% Restore so later tests in the same VM see a clean index.
                    ok = beamtalk_xref:register_class(Class, StubRows)
                end
            end)},
        %% A prior review finding: the `indexed`
        %% rows of sendersOf/1 must be filtered to the live generation so a
        %% re-register never exposes a stale sender row. Re-register a loaded class
        %% twice with a *different* send selector each generation and assert the
        %% partition only ever reflects the current generation.
        {timeout, 30,
            ?_test(begin
                Class = first_method_bearing_class(),
                ?assertNotEqual(undefined, Class),

                Gen1 = [
                    #{
                        class_side => false,
                        selector => 'someSel',
                        line => 1,
                        sends => [#{selector => 'genOneSend', line => 2, recv_kind => other}],
                        references => [],
                        source_status => indexed,
                        provenance => class_body
                    }
                ],
                ok = beamtalk_xref:register_class(Class, Gen1),
                try
                    %% Gen 1 send is visible in the indexed partition.
                    Idx1 = beamtalk_xref:sendersOf('genOneSend'),
                    ?assert(lists:any(fun(R) -> maps:get(owner, R) =:= Class end, Idx1)),

                    %% Re-register the class WITHOUT the gen-1 send (it now sends
                    %% `genTwoSend` instead). The gen-1 sender row lingers in the
                    %% bag until the async sweep, but the gen filter inside
                    %% senders_of/1 must keep it out of the indexed partition.
                    Gen2 = [
                        #{
                            class_side => false,
                            selector => 'someSel',
                            line => 1,
                            sends => [
                                #{selector => 'genTwoSend', line => 2, recv_kind => other}
                            ],
                            references => [],
                            source_status => indexed,
                            provenance => class_body
                        }
                    ],
                    ok = beamtalk_xref:register_class(Class, Gen2),

                    %% Stale gen-1 send no longer surfaces for this class...
                    Idx2 = beamtalk_xref:sendersOf('genOneSend'),
                    ?assertNot(lists:any(fun(R) -> maps:get(owner, R) =:= Class end, Idx2)),
                    %% ...and the current gen-2 send does.
                    Idx3 = beamtalk_xref:sendersOf('genTwoSend'),
                    ?assert(lists:any(fun(R) -> maps:get(owner, R) =:= Class end, Idx3))
                after
                    %% Drop the synthetic rows so sibling tests are unaffected.
                    ok = beamtalk_xref:purge_class(Class)
                end
            end)},
        %%====================================================================
        %% Composite-query aggregate readers: allSends/0 + allSentSelectors/0
        %% (ADR 0087 Phase 5)
        %%====================================================================
        %% The two composite queries (`unimplementedSelectors` / `unusedSelectors`) read
        %% the whole-universe aggregate readers. While a class is indexed its sends come
        %% from the index (carrying the sent selector, the containing-method site, and
        %% the FFI-facing recv tag); once artificially purged it answers no rows and logs
        %% no `xref_miss`. Erlang-FFI sends are
        %% dropped from the sent-selector set but kept (tagged) in the send-row stream.
        {timeout, 30,
            ?_test(begin
                Class = first_method_bearing_class(),
                ?assertNotEqual(undefined, Class),

                %% One instance method that sends a normal selector (self-recv),
                %% an erlang-ffi "send", and a super-recv send. The send-row
                %% stream must carry all three with mapped recv tags; the
                %% sent-selector set must include the normal + super ones but
                %% NOT the FFI one.
                StubRows = [
                    #{
                        class_side => false,
                        selector => 'navAggMethod',
                        line => 1,
                        sends => [
                            #{selector => 'navAggNormalSend', line => 2, recv_kind => self_recv},
                            #{selector => 'navAggFfiSend', line => 3, recv_kind => erlang_ffi},
                            #{selector => 'navAggSuperSend', line => 4, recv_kind => super_recv}
                        ],
                        references => [],
                        source_status => indexed,
                        provenance => class_body
                    }
                ],
                ok = beamtalk_xref:register_class(Class, StubRows),
                try
                    %% --- allSends/0: every send carried with site + recv. ---
                    SendRows = beamtalk_xref:allSends(),
                    OurSends = [
                        R
                     || R <- SendRows, maps:get(owner, R) =:= Class
                    ],
                    %% The normal send: sent selector + site fields + mapped recv.
                    ?assert(
                        lists:any(
                            fun(R) ->
                                maps:get(sent, R) =:= 'navAggNormalSend' andalso
                                    maps:get(method, R) =:= 'navAggMethod' andalso
                                    maps:get(class_side, R) =:= false andalso
                                    maps:get(line, R) =:= 2 andalso
                                    maps:get(recv, R) =:= self
                            end,
                            OurSends
                        )
                    ),
                    %% The FFI send is present and tagged #erlang_ffi (BT applies
                    %% the exclusion).
                    ?assert(
                        lists:any(
                            fun(R) ->
                                maps:get(sent, R) =:= 'navAggFfiSend' andalso
                                    maps:get(recv, R) =:= erlang_ffi
                            end,
                            OurSends
                        )
                    ),
                    %% The super send maps super_recv -> super.
                    ?assert(
                        lists:any(
                            fun(R) ->
                                maps:get(sent, R) =:= 'navAggSuperSend' andalso
                                    maps:get(recv, R) =:= super
                            end,
                            OurSends
                        )
                    ),

                    %% --- allSentSelectors/0: distinct set, FFI excluded. ---
                    SentSels = beamtalk_xref:allSentSelectors(),
                    ?assert(lists:member('navAggNormalSend', SentSels)),
                    ?assert(lists:member('navAggSuperSend', SentSels)),
                    %% The FFI send's "selector" is an Erlang function name, not a
                    %% Beamtalk selector — it must not appear in the sent set.
                    ?assertNot(lists:member('navAggFfiSend', SentSels)),

                    %% --- Purged: the index is the only source, so the rows are gone
                    %% from both readers (no source-scan fallback exists any more). ---
                    ok = beamtalk_xref:purge_class(Class),
                    ?assertEqual(
                        [],
                        [R || R <- beamtalk_xref:allSends(), maps:get(owner, R) =:= Class]
                    ),
                    ?assertNot(lists:member('navAggNormalSend', beamtalk_xref:allSentSelectors()))
                after
                    %% Drop the synthetic rows so sibling tests are unaffected.
                    ok = beamtalk_xref:purge_class(Class)
                end
            end)},
        %% The aggregate readers' indexed partitions must be gen-filtered: a re-register
        %% under a new generation must not leak a stale send row (mirrors the deferred
        %% CodeRabbit finding for sendersOf/1).
        {timeout, 30,
            ?_test(begin
                Class = first_method_bearing_class(),
                ?assertNotEqual(undefined, Class),

                Gen1 = [
                    #{
                        class_side => false,
                        selector => 'aggGenSel',
                        line => 1,
                        sends => [#{selector => 'aggGenOneSend', line => 2, recv_kind => other}],
                        references => [],
                        source_status => indexed,
                        provenance => class_body
                    }
                ],
                ok = beamtalk_xref:register_class(Class, Gen1),
                try
                    S1 = beamtalk_xref:allSends(),
                    ?assert(
                        lists:any(
                            fun(R) ->
                                maps:get(owner, R) =:= Class andalso
                                    maps:get(sent, R) =:= 'aggGenOneSend'
                            end,
                            S1
                        )
                    ),

                    Gen2 = [
                        #{
                            class_side => false,
                            selector => 'aggGenSel',
                            line => 1,
                            sends => [
                                #{selector => 'aggGenTwoSend', line => 2, recv_kind => other}
                            ],
                            references => [],
                            source_status => indexed,
                            provenance => class_body
                        }
                    ],
                    ok = beamtalk_xref:register_class(Class, Gen2),

                    S2 = beamtalk_xref:allSends(),
                    %% Stale gen-1 send is filtered out...
                    ?assertNot(
                        lists:any(
                            fun(R) ->
                                maps:get(owner, R) =:= Class andalso
                                    maps:get(sent, R) =:= 'aggGenOneSend'
                            end,
                            S2
                        )
                    ),
                    %% ...and the current gen-2 send is present.
                    ?assert(
                        lists:any(
                            fun(R) ->
                                maps:get(owner, R) =:= Class andalso
                                    maps:get(sent, R) =:= 'aggGenTwoSend'
                            end,
                            S2
                        )
                    ),

                    %% The sent-selector set agrees with the gen filter.
                    SentSels = beamtalk_xref:allSentSelectors(),
                    ?assertNot(lists:member('aggGenOneSend', SentSels)),
                    ?assert(lists:member('aggGenTwoSend', SentSels))
                after
                    ok = beamtalk_xref:purge_class(Class)
                end
            end)}
    ]}.

setup_app() ->
    %% The miss policy needs both a live class registry (to report a class as
    %% loaded) and a running xref server. Bring up the full runtime app; an
    %% earlier fixture in the same VM may have started xref bare, which
    %% `start_app/1` stops before the supervised start (BT-4934). End by
    %% guaranteeing the bootstrap stub classes are registered so at least one
    %% class is loaded.
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ensure_xref_running(),
    ensure_pg_running(),
    register_stub_classes(),
    ok = beamtalk_test_wait:until(fun() -> beamtalk_class_registry:live_class_entries() =/= [] end),
    ok.

ensure_xref_running() ->
    beamtalk_test_boot:ensure_server(beamtalk_xref),
    ok.

ensure_pg_running() ->
    _ = beamtalk_test_boot:registry(),
    ok.

%% Register the hand-coded bootstrap stub classes (the same calls
%% `beamtalk_bootstrap:init/1` makes). Idempotent — re-registering a live class
%% is a no-op at the registry level.
register_stub_classes() ->
    try
        beamtalk_class_bt:register_class()
    catch
        _:_ -> ok
    end,
    try
        beamtalk_metaclass_bt:register_class()
    catch
        _:_ -> ok
    end,
    ok.

cleanup_app(_) ->
    ok.

%% First loaded class that defines at least one method, or `undefined`.
first_method_bearing_class() ->
    Entries = beamtalk_class_registry:live_class_entries(),
    case [N || {N, _Mod} <- Entries, defines_methods(N)] of
        [] -> undefined;
        [First | _] -> First
    end.

defines_methods(Name) ->
    try
        beamtalk_object_class:methods(Name) =/= [] orelse
            beamtalk_object_class:local_class_methods(Name) =/= []
    catch
        _:_ -> false
    end.

%% Drain the capture mailbox and return the metadata maps of every xref_miss
%% warning whose `class` field matches `Class`.
collect_xref_misses(Class) ->
    [
        Report
     || #{level := warning, msg := {report, #{event := xref_miss, class := C} = Report}} <-
            beamtalk_test_log:drain(),
        C =:= Class
    ].

%%====================================================================
%% ADR 0115 Phase 3: senders_of/2 read path
%%====================================================================

%% A small synthetic class hierarchy, written directly into
%% `beamtalk_class_metadata` — pure ETS, no live class needed,
%% since `hierarchy_related_classes/1` only ever does ETS reads:
%%
%%   Bt3218SuperRoot
%%     -> Bt3218Root
%%          -> Bt3218Mid
%%               -> Bt3218Leaf
%%                    -> Bt3218GrandLeaf
%%          -> Bt3218Sibling      (a sibling branch of Mid — NOT related to it)
bt3218_hierarchy_classes() ->
    [
        {'Bt3218SuperRoot', none},
        {'Bt3218Root', 'Bt3218SuperRoot'},
        {'Bt3218Mid', 'Bt3218Root'},
        {'Bt3218Leaf', 'Bt3218Mid'},
        {'Bt3218GrandLeaf', 'Bt3218Leaf'},
        {'Bt3218Sibling', 'Bt3218Root'}
    ].

%% The xref server plus the BT-3218 class hierarchy.
bt3218_setup() ->
    Pid = setup(),
    bt3218_hierarchy_setup(),
    Pid.

bt3218_cleanup(Pid) ->
    bt3218_hierarchy_cleanup(),
    cleanup(Pid).

bt3218_hierarchy_setup() ->
    lists:foreach(
        fun({Name, Super}) ->
            ok = beamtalk_test_class_row:insert(Name, undefined, undefined, Super, undefined)
        end,
        bt3218_hierarchy_classes()
    ).

bt3218_hierarchy_cleanup() ->
    lists:foreach(
        fun({Name, _Super}) -> beamtalk_test_class_row:delete(Name) end,
        bt3218_hierarchy_classes()
    ).

%% EUnit: hierarchy-relatedness predicate against a fixture hierarchy — same
%% class, direct subclass, transitive subclass, direct/transitive ancestor,
%% unrelated sibling branch.
hierarchy_related_classes_relatedness_test_() ->
    {foreach, fun bt3218_setup/0, fun bt3218_cleanup/1, [
        ?_test(begin
            Related = beamtalk_xref:hierarchy_related_classes('Bt3218Mid'),
            %% Same class.
            ?assert(sets:is_element('Bt3218Mid', Related)),
            %% Direct subclass.
            ?assert(sets:is_element('Bt3218Leaf', Related)),
            %% Transitive subclass.
            ?assert(sets:is_element('Bt3218GrandLeaf', Related)),
            %% Direct ancestor.
            ?assert(sets:is_element('Bt3218Root', Related)),
            %% Transitive ancestor.
            ?assert(sets:is_element('Bt3218SuperRoot', Related)),
            %% Unrelated sibling branch.
            ?assertNot(sets:is_element('Bt3218Sibling', Related))
        end)
    ]}.

%% A protocol-conformance fixture: a class defining the required method
%% directly (conforms), a class defining nothing at all and with no
%% conforming ancestor (does not conform), and a class that only conforms via
%% an *inherited* method from its superclass (mirrors ADR 0115 Phase 3's own
%% phased-rollout note: "a class conforming via inheritance from Object's
%% default methods"). Registered classes (not the full stdlib), since
%% instance-side conformance (`classCanUnderstandFromName/2`) walks the class
%% rows, unlike the class-method/extension path.
bt3218_protocol_fixture_setup() ->
    ok = beamtalk_protocol_registry:init(),
    RootInfo = #{
        superclass => none,
        module => bt3218_xref_test_nonexistent_module,
        instance_methods => #{'bt3218ProtoMethod' => #{arity => 0}},
        class_methods => #{}
    },
    RootClass = beamtalk_test_class:start('Bt3218ProtoRoot', RootInfo),
    ConformsInfo = #{
        superclass => 'Bt3218ProtoRoot',
        module => bt3218_xref_test_nonexistent_module,
        instance_methods => #{},
        class_methods => #{}
    },
    ConformsClass = beamtalk_test_class:start('Bt3218ProtoInherits', ConformsInfo),
    NonConformsInfo = #{
        superclass => none,
        module => bt3218_xref_test_nonexistent_module,
        instance_methods => #{},
        class_methods => #{}
    },
    NonConformsClass = beamtalk_test_class:start(
        'Bt3218ProtoNonConforming', NonConformsInfo
    ),
    ok = beamtalk_protocol_registry:register_protocol(#{
        name => 'Bt3218TestProtocol',
        module => bt3218_test_protocol_mod,
        required_methods => [#{selector => 'bt3218ProtoMethod', arity => 0}],
        required_class_methods => [],
        type_params => []
    }),
    [RootClass, ConformsClass, NonConformsClass].

bt3218_protocol_fixture_cleanup(Classes) ->
    lists:foreach(fun beamtalk_test_class:stop/1, Classes),
    ok.

%% EUnit: protocol-conformance predicate against a fixture — a conforming
%% class, a non-conforming class, a class conforming via inherited default
%% methods.
protocol_conformance_predicate_test_() ->
    {foreach,
        fun() ->
            setup(),
            bt3218_protocol_fixture_setup()
        end,
        fun(Pids) ->
            bt3218_protocol_fixture_cleanup(Pids),
            cleanup(Pids)
        end,
        [
            {timeout, 30,
                ?_test(begin
                    %% Root itself defines the required method — conforms.
                    ?assert(
                        beamtalk_protocol_registry:conforms_to(
                            'Bt3218ProtoRoot', 'Bt3218TestProtocol'
                        )
                    ),
                    %% Inherits the method from Root — conforms via
                    %% inheritance.
                    ?assert(
                        beamtalk_protocol_registry:conforms_to(
                            'Bt3218ProtoInherits', 'Bt3218TestProtocol'
                        )
                    ),
                    %% Defines nothing and has no conforming ancestor —
                    %% does not conform.
                    ?assertNot(
                        beamtalk_protocol_registry:conforms_to(
                            'Bt3218ProtoNonConforming', 'Bt3218TestProtocol'
                        )
                    ),

                    %% Exercised through beamtalk_xref's own read path: a
                    %% protocol-typed site is included in senders_of/2 only
                    %% for classes that actually conform.
                    ok = beamtalk_xref:register_class('Bt3218ProtoSiteOwner', [
                        #{
                            class_side => false,
                            selector => 'probeConforms',
                            line => 1,
                            sends => [
                                #{
                                    selector => 'bt3218ProtoProbeSel',
                                    line => 2,
                                    recv_kind => other,
                                    recv_type => 'Bt3218TestProtocol'
                                }
                            ],
                            references => [],
                            source_status => indexed,
                            provenance => class_body
                        }
                    ]),
                    try
                        ?assertEqual(
                            1,
                            length(
                                beamtalk_xref:senders_of(
                                    'bt3218ProtoProbeSel', 'Bt3218ProtoInherits'
                                )
                            )
                        ),
                        ?assertEqual(
                            0,
                            length(
                                beamtalk_xref:senders_of(
                                    'bt3218ProtoProbeSel', 'Bt3218ProtoNonConforming'
                                )
                            )
                        )
                    after
                        ok = beamtalk_xref:purge_class('Bt3218ProtoSiteOwner')
                    end
                end)}
        ]}.

bt3218_relevance_test_() ->
    {foreach, fun bt3218_setup/0, fun bt3218_cleanup/1, [
        fun legacy_row_always_included/0,
        fun unresolvable_name_defaults_to_relevant/0,
        fun meta_class_object_receiver/0
    ]}.

%% EUnit: legacy row (no `recv_type` field) always included, regardless of
%% `ChangedClass`.
legacy_row_always_included() ->
    ok = beamtalk_xref:register_class('Bt3218LegacyOwner', [
        #{
            class_side => false,
            selector => 'legacyMethod',
            line => 1,
            sends => [
                #{selector => 'bt3218LegacySel', line => 2, recv_kind => other}
            ],
            references => [],
            source_status => indexed,
            provenance => class_body
        }
    ]),
    try
        %% Hierarchy-related ChangedClass.
        ?assertEqual(
            1,
            length(beamtalk_xref:senders_of('bt3218LegacySel', 'Bt3218Mid'))
        ),
        %% A totally unrelated / unresolvable ChangedClass.
        ?assertEqual(
            1,
            length(
                beamtalk_xref:senders_of(
                    'bt3218LegacySel', 'Bt3218NoSuchChangedClassAtAll'
                )
            )
        )
    after
        ok = beamtalk_xref:purge_class('Bt3218LegacyOwner')
    end.

%% EUnit: unresolvable-name defaults to relevant (Amendment 2) — both cases
%% from the spike's fixture table: a name unknown to both registries, and a
%% protocol not currently registered.
unresolvable_name_defaults_to_relevant() ->
    ok = beamtalk_xref:register_class('Bt3218UnresolvableOwner', [
        #{
            class_side => false,
            selector => 'mUnknownClass',
            line => 1,
            sends => [
                #{
                    selector => 'bt3218UnresolvableSel',
                    line => 2,
                    recv_kind => other,
                    %% A name unknown to both registries (native/
                    %% FFI type, alias display name, or simply
                    %% never registered).
                    recv_type => 'NoSuchBt3218ClassXYZ'
                }
            ],
            references => [],
            source_status => indexed,
            provenance => class_body
        },
        #{
            class_side => false,
            selector => 'mUnloadedProto',
            line => 3,
            sends => [
                #{
                    selector => 'bt3218UnresolvableSel',
                    line => 4,
                    recv_kind => other,
                    %% A protocol name not currently registered
                    %% (defining module not loaded yet).
                    recv_type => 'Bt3218UnloadedProto'
                }
            ],
            references => [],
            source_status => indexed,
            provenance => class_body
        }
    ]),
    try
        Sites = beamtalk_xref:senders_of('bt3218UnresolvableSel', 'Bt3218Mid'),
        Methods = lists:sort([maps:get(method, S) || S <- Sites]),
        ?assertEqual(['mUnknownClass', 'mUnloadedProto'], Methods)
    after
        ok = beamtalk_xref:purge_class('Bt3218UnresolvableOwner')
    end.

%% EUnit: the `Meta{C}` read-path case (Amendment 3) — a `'Counter class'`-
%% shaped site is relevant for a class-side change to `Counter` (or an
%% ancestor/descendant class-side method), and NOT relevant for an
%% instance-side change to the same class name.
meta_class_object_receiver() ->
    ok = beamtalk_xref:register_class('Bt3218MetaOwner', [
        #{
            class_side => false,
            selector => 'mMetaSelf',
            line => 1,
            sends => [
                #{
                    selector => 'bt3218MetaSel',
                    line => 2,
                    recv_kind => other,
                    recv_type => 'Bt3218Mid class'
                }
            ],
            references => [],
            source_status => indexed,
            provenance => class_body
        },
        #{
            class_side => false,
            selector => 'mMetaDescendant',
            line => 3,
            sends => [
                #{
                    selector => 'bt3218MetaSel',
                    line => 4,
                    recv_kind => other,
                    recv_type => 'Bt3218Leaf class'
                }
            ],
            references => [],
            source_status => indexed,
            provenance => class_body
        },
        #{
            class_side => false,
            selector => 'mPlainSelf',
            line => 5,
            sends => [
                #{
                    selector => 'bt3218MetaSel',
                    line => 6,
                    recv_kind => other,
                    recv_type => 'Bt3218Mid'
                }
            ],
            references => [],
            source_status => indexed,
            provenance => class_body
        }
    ]),
    try
        %% A class-side change to Mid ('Bt3218Mid class'): the
        %% Meta{C} sites (self, and a class-side descendant) are
        %% relevant; the plain instance-typed site is not.
        ClassSideSites = beamtalk_xref:senders_of(
            'bt3218MetaSel', 'Bt3218Mid class'
        ),
        ClassSideMethods = lists:sort([
            maps:get(method, S)
         || S <- ClassSideSites
        ]),
        ?assertEqual(['mMetaDescendant', 'mMetaSelf'], ClassSideMethods),

        %% An instance-side change to the SAME class name: the
        %% Meta{C} sites are now excluded (never collapse to the
        %% plain instance-side test) — only the plain site is
        %% relevant.
        InstanceSideSites = beamtalk_xref:senders_of(
            'bt3218MetaSel', 'Bt3218Mid'
        ),
        InstanceSideMethods = lists:sort([
            maps:get(method, S)
         || S <- InstanceSideSites
        ]),
        ?assertEqual(['mPlainSelf'], InstanceSideMethods)
    after
        ok = beamtalk_xref:purge_class('Bt3218MetaOwner')
    end.

%% EUnit: memoization call-count assertion (Amendment 1) — N sites sharing
%% the SAME protocol-typed `recv_type` must cost exactly one
%% `conforms_to/2`/`is_protocol/1` call each, not one per site. Asserted via
%% plain OTP call tracing (`erlang:trace/3` + `erlang:trace_pattern/3`) on a
%% dedicated worker process — no mocking library in this project's deps — so
%% this is a call-count reduction, not a timing measurement (timings are
%% noisy; this is a correctness-of-caching property).
memoization_call_count_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        {timeout, 30,
            ?_test(begin
                ok = beamtalk_protocol_registry:init(),
                ProtoName = 'Bt3218MemoProto',
                %% Empty required-method lists: conforms_to/2 is trivially
                %% true for any class name without needing a live class
                %% process, isolating the assertion to purely "how many
                %% times was conforms_to/2 (and is_protocol/1) actually
                %% invoked".
                ok = beamtalk_protocol_registry:register_protocol(#{
                    name => ProtoName,
                    module => bt3218_memo_proto_test_mod,
                    required_methods => [],
                    required_class_methods => [],
                    type_params => []
                }),
                N = 5,
                MethodXref = [
                    #{
                        class_side => false,
                        selector => list_to_atom("bt3218MemoMethod" ++ integer_to_list(I)),
                        line => I,
                        sends => [
                            #{
                                selector => 'bt3218MemoSel',
                                line => I,
                                recv_kind => other,
                                recv_type => ProtoName
                            }
                        ],
                        references => [],
                        source_status => indexed,
                        provenance => class_body
                    }
                 || I <- lists:seq(1, N)
                ],
                ok = beamtalk_xref:register_class('Bt3218MemoOwner', MethodXref),
                try
                    Self = self(),
                    Worker = spawn(fun() ->
                        receive
                            go -> ok
                        end,
                        Result = beamtalk_xref:senders_of(
                            'bt3218MemoSel', 'Bt3218MemoAnyChangedClass'
                        ),
                        Self ! {bt3218_memo_result, Result}
                    end),
                    1 = erlang:trace(Worker, true, [call, {tracer, Self}]),
                    1 = erlang:trace_pattern(
                        {beamtalk_protocol_registry, conforms_to, 2}, true, [global]
                    ),
                    1 = erlang:trace_pattern(
                        {beamtalk_protocol_registry, is_protocol, 1}, true, [global]
                    ),
                    Worker ! go,
                    Sites =
                        begin
                            ?awaitMessage({bt3218_memo_result, R}),
                            R
                        end,
                    _ = erlang:trace_pattern(
                        {beamtalk_protocol_registry, conforms_to, 2}, false, [global]
                    ),
                    _ = erlang:trace_pattern(
                        {beamtalk_protocol_registry, is_protocol, 1}, false, [global]
                    ),
                    %% The worker may already have exited by the time we
                    %% get here (it sends its result then terminates) —
                    %% disabling a dead pid's trace flags raises `badarg`
                    %% and is a no-op anyway (flags die with the process).
                    (try
                        erlang:trace(Worker, false, [call])
                    catch
                        error:badarg -> ok
                    end),

                    ?assertEqual(N, length(Sites)),

                    {ConformsCalls, IsProtocolCalls} = bt3218_drain_trace_counts(),
                    ?assertEqual(1, ConformsCalls),
                    ?assertEqual(1, IsProtocolCalls)
                after
                    ok = beamtalk_xref:purge_class('Bt3218MemoOwner')
                end
            end)}
    ]}.

bt3218_drain_trace_counts() ->
    bt3218_drain_trace_counts(0, 0).

bt3218_drain_trace_counts(Conforms, IsProtocol) ->
    receive
        {trace, _Pid, call, {beamtalk_protocol_registry, conforms_to, _Args}} ->
            bt3218_drain_trace_counts(Conforms + 1, IsProtocol);
        {trace, _Pid, call, {beamtalk_protocol_registry, is_protocol, _Args}} ->
            bt3218_drain_trace_counts(Conforms, IsProtocol + 1)
    after 200 ->
        {Conforms, IsProtocol}
    end.

%%====================================================================
%% ADR 0115 follow-up: composed Union/Intersection recv_type
%%====================================================================

composed_recv_type_test_() ->
    {foreach,
        fun() ->
            Pid = setup(),
            bt3218_hierarchy_setup(),
            ok = beamtalk_test_class_row:insert(
                'Bt3215Standalone', undefined, undefined, none, undefined
            ),
            Pid
        end,
        fun(Pid) ->
            beamtalk_test_class_row:delete('Bt3215Standalone'),
            bt3218_hierarchy_cleanup(),
            cleanup(Pid)
        end,
        [
            fun union_recv_type_relevant_iff_any_member_matches/0,
            fun intersection_recv_type_relevant_iff_all_members_match/0
        ]}.

%% EUnit: `{union, Names}` — relevant iff *any* member matches (OR-semantics).
%% `'Bt3218Sibling'` and `'Bt3218Leaf'` sit on different branches of the
%% `bt3218_hierarchy_setup/0` tree (Sibling is a direct child of Root; Leaf is
%% two levels down the Mid branch), so a `ChangedClass` can be related to
%% exactly one, the other, both, or neither.
union_recv_type_relevant_iff_any_member_matches() ->
    ok = beamtalk_xref:register_class('Bt3215UnionOwner', [
        #{
            class_side => false,
            selector => 'mUnion',
            line => 1,
            sends => [
                #{
                    selector => 'bt3215UnionSel',
                    line => 2,
                    recv_kind => other,
                    recv_type => {union, ['Bt3218Sibling', 'Bt3218Leaf']}
                }
            ],
            references => [],
            source_status => indexed,
            provenance => class_body
        }
    ]),
    try
        %% Only the second member (`Leaf`, an ancestor of
        %% GrandLeaf) matches — still relevant.
        ?assertEqual(
            1,
            length(
                beamtalk_xref:senders_of('bt3215UnionSel', 'Bt3218GrandLeaf')
            )
        ),
        %% Only the first member (`Sibling`, matching itself)
        %% matches — still relevant.
        ?assertEqual(
            1,
            length(
                beamtalk_xref:senders_of('bt3215UnionSel', 'Bt3218Sibling')
            )
        ),
        %% Both members match (SuperRoot is ancestor of, and
        %% therefore hierarchy-related to, everything).
        ?assertEqual(
            1,
            length(
                beamtalk_xref:senders_of('bt3215UnionSel', 'Bt3218SuperRoot')
            )
        ),
        %% Neither member matches — a standalone class related
        %% to nothing in the fixture hierarchy.
        ?assertEqual(
            0,
            length(
                beamtalk_xref:senders_of('bt3215UnionSel', 'Bt3215Standalone')
            )
        )
    after
        ok = beamtalk_xref:purge_class('Bt3215UnionOwner')
    end.

%% EUnit: `{intersection, Names}` — relevant iff *all* members match
%% (AND-semantics). `'Bt3218Root'` is an ancestor of every fixture class;
%% `'Bt3218Sibling'` is related only to itself, `Root`, and `SuperRoot`, so a
%% `ChangedClass` matching `Root` alone (without also matching `Sibling`) is
%% the case that distinguishes AND from OR.
intersection_recv_type_relevant_iff_all_members_match() ->
    ok = beamtalk_xref:register_class('Bt3215IntersectionOwner', [
        #{
            class_side => false,
            selector => 'mIntersection',
            line => 1,
            sends => [
                #{
                    selector => 'bt3215IntersectionSel',
                    line => 2,
                    recv_kind => other,
                    recv_type => {intersection, ['Bt3218Root', 'Bt3218Sibling']}
                }
            ],
            references => [],
            source_status => indexed,
            provenance => class_body
        }
    ]),
    try
        %% Both members match: Sibling is itself, and Root is
        %% its ancestor.
        ?assertEqual(
            1,
            length(
                beamtalk_xref:senders_of(
                    'bt3215IntersectionSel', 'Bt3218Sibling'
                )
            )
        ),
        %% Only `Root` matches (Mid is unrelated to Sibling's
        %% branch) — the intersection as a whole is NOT
        %% relevant, proving this is AND, not OR.
        ?assertEqual(
            0,
            length(
                beamtalk_xref:senders_of('bt3215IntersectionSel', 'Bt3218Mid')
            )
        ),
        %% Neither member matches.
        ?assertEqual(
            0,
            length(
                beamtalk_xref:senders_of(
                    'bt3215IntersectionSel', 'Bt3215Standalone'
                )
            )
        )
    after
        ok = beamtalk_xref:purge_class('Bt3215IntersectionOwner')
    end.

%% EUnit regression: the pre-existing single-name and `dynamic` `recv_type`
%% paths are unaffected by the `{union, _}`/`{intersection, _}` clauses added
%% to `is_relevant/5`.
single_name_and_dynamic_recv_type_unaffected_by_composed_types_test_() ->
    {foreach, fun bt3218_setup/0, fun bt3218_cleanup/1, [
        ?_test(begin
            ok = beamtalk_xref:register_class('Bt3215RegressionOwner', [
                #{
                    class_side => false,
                    selector => 'mPlainName',
                    line => 1,
                    sends => [
                        #{
                            selector => 'bt3215RegressionSel',
                            line => 2,
                            recv_kind => other,
                            recv_type => 'Bt3218Leaf'
                        }
                    ],
                    references => [],
                    source_status => indexed,
                    provenance => class_body
                },
                #{
                    class_side => false,
                    selector => 'mDynamic',
                    line => 3,
                    sends => [
                        #{
                            selector => 'bt3215RegressionSel',
                            line => 4,
                            recv_kind => other,
                            recv_type => dynamic
                        }
                    ],
                    references => [],
                    source_status => indexed,
                    provenance => class_body
                }
            ]),
            try
                %% Plain single-name: relevant for a related class...
                RelatedMethods = lists:sort([
                    maps:get(method, S)
                 || S <- beamtalk_xref:senders_of('bt3215RegressionSel', 'Bt3218Mid')
                ]),
                ?assertEqual(['mDynamic', 'mPlainName'], RelatedMethods),
                %% ...and NOT relevant for an unrelated one, while
                %% `dynamic` is always relevant regardless.
                UnrelatedMethods = lists:sort([
                    maps:get(method, S)
                 || S <- beamtalk_xref:senders_of('bt3215RegressionSel', 'Bt3218Sibling')
                ]),
                ?assertEqual(['mDynamic'], UnrelatedMethods)
            after
                ok = beamtalk_xref:purge_class('Bt3215RegressionOwner')
            end
        end)
    ]}.

%%====================================================================
%% Internal helpers
%%====================================================================

%% White-box on purpose: the per-class generation counter in `xref_class_gen` is what
%% the tests pin; the public API exposes only the rows of the current generation.
current_gen(Class) ->
    case ets:lookup(xref_class_gen, Class) of
        [] -> 0;
        [{_, Gen}] -> Gen
    end.

%% Barrier that guarantees every async sweep cast enqueued by a prior write
%% has been processed. `beamtalk_test_wait:sync/1` is a synchronous call into the
%% gen_server, so it cannot be handled until the gen_server has drained all
%% earlier mailbox messages (the sweep casts) ahead of it.
flush_xref() ->
    ok = beamtalk_test_wait:sync(beamtalk_xref).
