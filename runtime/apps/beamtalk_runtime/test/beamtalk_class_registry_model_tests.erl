%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%% **DDD Context:** Object System Context

-module(beamtalk_class_registry_model_tests).

-moduledoc """
The class registry model (ADR 0162, decision 2; BT-6425): a state-machine model
of what the class registry and the class row answer while a class is defined,
redefined, renamed, removed and sent to, and while the registrar and its constructor
owner are killed (ADR 0167 stage 2, BT-6711).

It is a `proper_statem` callback module that builds every generator through
`beamtalk_test_model` and so includes no PropEr header.

## State

A map from class name to the class's own instance selectors, for every class that
exists, plus bookkeeping the postconditions need (such as `handles`: the
class objects a `resolve` returned, each with the name it holds).
The pool is small on purpose: five names (two with a backing stub module, three
without) and three selectors. Collisions are where the bugs are.

## Commands

| Command | Runtime call |
|---|---|
| `define/2`, `redefine/2` | `beamtalk_class_registrar:register/2`, as a module's load and `ClassBuilder` do; `update_class/2` |
| `remove/1` | the runtime's removal order: the removal mark, a stop of the constructor owners, then `beamtalk_class_registrar:remove/1` |
| `lookup/1`, `responds/2`, `method_at/2` | readers that take the class **name** and resolve it themselves (`class_exists/1`, `classCanUnderstandFromName/2`, `>>`): one command each |
| `rename/2` | `beamtalk_object_class:rename/2`: the class at one name takes another; the old name then answers `undefined`, a held class object fails as the old name does, and a read already under way follows the move (BT-6486, BT-6712) |
| `resolve/1`, then `class_methods/1`, `class_local_methods/1`, `class_includes/2` | readers that take a class **object**, which stands for its name: resolve, then use, with a removal allowed between the two (BT-6432) |
| `send/3` | a message sent to the class by the normal dispatch path, `dynamic` (`beamtalk_message_dispatch:send/3`) or `static` (a compiled class-literal send: the static-call map, else `static_call_target/4`, else dynamic); BT-6441 |
| `restore_rename/2` | `beamtalk_class_registrar:restore_rename/2`: the old name of an earlier rename leads to the class at the new one again, unless a class has the old name (BT-7189) |
| `send_held/2`, `construct_held/1` | a message, and a constructor, sent to a class object from an earlier `resolve`, with a removal, redefinition or rename allowed between the two: answered by the class that has the object's name now, also after a rename (ADR 0167 §2, BT-6712) |
| `patch/2` | an ADR 0084 live patch: a runtime fun shadows a compiled class-side method of a backed class (`beamtalk_test_class_row:install_class_fun/3`) |
| `row/1` | reads of the class's row, 50 in a row (`beamtalk_class_metadata:snapshot/1`): `{row, Sels, Doc}`, or `torn` when its columns do not come from one write |
| `set_doc/1` | `beamtalk_class_registrar:set_doc/2`, an edit of the row that is not a definition |
| `kill_registrar/0` | kills the registrar, whatever it is doing; its supervisor starts the next one |
| `define_interrupted/3`, `rename_interrupted/3` | the write, with the registrar killed right before or right after the new row is there |
| `construct/1`, then `read_made/1` | a constructor that makes an ETS table, sent by the normal dispatch path, so it runs in the class's constructor owner; then a read of that table |
| `kill_owner/1` | kills the constructor owner of the class |

## The registrar (ADR 0167 §1, BT-6711)

Every write of a class is one request to `beamtalk_class_registrar`. The model checks:

* **No torn row.** The pool's definitions say the same thing in several columns of the row
  (selectors of both sides, fields, doc, `info/2`), and `row/1` compares them. One insert per
  write means that no reader sees two definitions mixed.
* **A write in flight when the registrar dies completes or answers a structured error.** A command
  whose write answered `registrar_down` looks at whether the write has taken effect (`has_effect/1`)
  and makes it again if not, as the registrar's module doc tells a caller to. Any other answer
  or exit fails the case.
* **The next registrar repairs what the last one left.** `define_interrupted/3` and
  `rename_interrupted/3` can leave a rename half done. The
  commands that follow must see the finished state, and `nothing_left/0` fails a case that leaves
  a class, a rename record, an owner or a table behind once every class is removed.

## The constructor owner (ADR 0167 §4, BT-6711)

`construct/1` answers `{made, Table, Key}` (or that the owner was killed under it), never a value made
outside an owner. `read_made/1` must find the table with its key for as long as the class it was made
by exists, under whatever name, **also after `kill_owner/1`**: the owner has given it the ETS heir.
Once the class is removed the table is gone.

A removal refuses new constructors from its first step (`beamtalk_class_removal:mark/1`), and the
class's row goes some steps later. So a constructor that overlaps it finds no class while the readers
still answer for the class. `construct/1` and `construct_held/1` answer `being_removed` then, which
only the parallel property accepts (`constructor_during_a_removal_finds_no_class_test_/0`).

## What is not checked

A registrar killed after the row of a define or a removal leaves the compiler server,
the xref index and the `ClassAdded` / `ClassRemoved` announcement untold until the write is made
again (the module doc of `beamtalk_class_registrar`).

No point kills the registrar between the row and the last step of the same publish
(`beamtalk_class_metadata:publish/3`): a redefinition cut short there leaves the records of methods
the class no longer has, and `method_at/2` finds one (BT-7070, lock `whole_publish`).

A kill at the writes of the flag that says a class exists (BT-7069) is in
`beamtalk_class_registrar_tests`. A mock of `beamtalk_class_exists_flag` here slows each write of the
registrar, and with it the moment a rename holds a class under both names, until the parallel
property sees it in most runs.

## A class is there under both names while it is renamed (BT-7073)

A rename writes the row of the new name before it drops the old one, so a reader that overlaps it
may find the class under both names, and never under neither. The parallel property places a
rename at two instants (`midway/3`, `finish/3`), with both names there in between, and nothing that
writes a class through the registrar may come in between. Once the rename has answered, an
interrupted one too, only the new name is there: a reader called after that must not find the old
one.

## A held class object is sent to (ADR 0167 §2, BT-6712)

A class object is its tag and name. `send_held/2` and `construct_held/1` take one that an earlier
`resolve` answered and expect what a send to a class of that name gets (`sent_name/2`): the class
that has the name now, else `class_not_found`. A send does not follow a rename, so after
`D renameTo: #E` an object held as `D` fails until a class `D` is defined again. (The functions
behind the held readers do follow the record: `held_name/2`.)

## A send to a class that moves on

Finding the class and sending to it are two steps. From the second on the message is on its way to
that class, and the class answers with the definition it has when it gets there. So a send to `D`
that overlaps `D renameTo: #E` *and* a redefinition of `E` may be answered by the new `E`, an answer
`D` never had. It was so before class objects lost their pid (the same case fails on the build
before BT-6712). `send/3`, `construct/1`, `send_held/2` and `construct_held/1` answer `moved_on`
then, which only the parallel property accepts: the name had a class of its own at the start, and
the rename record leads from it to another name *and* another definition at the end. After a rename
alone the answer is judged as any other.

The model catches these mutations (each run to a failing property): a new registrar that repairs
nothing and a constructor's table without the heir (both properties, within 250 cases); two row
inserts instead of one and a doc edit made outside the registrar (the parallel property, within some
thousand cases).

## Superclass edges (BT-6437)

The classes form one chain, `BT0162RegB -> BT0162RegC -> BT0162RegA` (`?EDGES`), so
`responds/2` (`classCanUnderstandFromName/2`), `method_at/2` (`>>`) and `class_methods/1`
(`allMethods`) each read across up to three classes, one step per class. The sequential
form checks them against the state exactly. A read that spans classes is linearizable per
step, not a snapshot (ADR 0162, BT-6426): while a parallel run is judged
(`beamtalk_test_model:concurrent/0`) a `true` also passes when some class on the chain held
the selector at any point of the case, and a `false` when every class on the chain lacked it
at some point (`hist` in the state). A walk that skips an ancestor fails the exact check.

## Dispatch is a reader (BT-6441)

The `persistent_term` shadow flags, the static-call maps and the derived cache have no model of
their own (ADR 0162, "Not modelled"): they are caches of the class row, and a stale one shows as a
wrong answer to a send. `send/3` makes that visible. Its postcondition is the class's
answer now: the method the class currently holds (a backed class's compiled `class_<sel>/1`, an
unbacked class's runtime fun, or a `patch/2` fun that shadows the compiled one), else
`does_not_understand`, else `class_not_found`. A removed, replaced or shadowed method must not
run once the call that removed it has returned. The same linearizability rule as the other readers
applies.

The model catches these mutations of `beamtalk_class_shadow_flags` (each run to a failing sequential
and parallel property): the static-call map is never erased (`erase_static_calls/1`); the derived
flag and static map are never erased by a write (`erase_direct_flag/1`); the `runtime_fun` raw
flag is never raised (`set/3`). Skipping `invalidate/1` alone is **not** caught: `set/3` and
`delete/1` erase the same keys, so a reload's `invalidate/1` is redundant for every
answer the model can observe.

## Rename (BT-6486)

`rename/2` moves a class between two names of the **free** pool, `BT0162RegD` and `BT0162RegE`:
no module, no superclass edge, so a rename changes nothing but the name. It needs a class
and a target that holds no class. A held class object keeps
the name it was resolved under and follows the rename record (`renames` in the state, the model
of `beamtalk_class_renames`): its held name first, when a class holds it, else the record, hop
by hop, and nothing when the chain ends at no class. A `define` of the old name that overlaps
the rename answers after it (BT-6520): the registrar runs one change at a time. A `define` of a name drops the record
that leaves it; a `remove` drops the records that lead to it (`forget_renames_to/1`). A `restore_rename` writes a record without
a rename: a held object follows it as it follows one from a rename (BT-7189). The
old name answers `undefined`, `false` and `[]` until another class takes it.

## A held class object follows its name (BT-6439)

A class object stands for its class name (BT-6432), not for a process or a generation.
After `resolve`, `remove` and a `define` of the same name with other selectors, the old
object reads the **new** class; between the remove and the define it answers `[]` or
`false`; it never exits. This is deliberate (it matches Erlang registered names and the
by-name remote references of ADR 0126, and differs from Pharo and Squeak, which keep an
obsolete class alive for its holders). Identity by process or by generation would be a
contract change: it must fail `held_object_follows_name_test_/0` and the postconditions of
`held/5`. The generated cases, sequential and parallel, cover the sequence too.
""".

-include("beamtalk.hrl").
-include_lib("eunit/include/eunit.hrl").

-export([
    initial_state/0,
    command/1,
    precondition/2,
    next_state/3,
    postcondition/3,
    reset/0,
    around_case/1,
    real_time_order/0,
    midway/3,
    finish/3,
    pull_request_enabled/0,
    setup/0,
    teardown/1
]).
-export([
    send/3,
    patch/2,
    define/2,
    redefine/2,
    rename/2,
    restore_rename/2,
    remove/1,
    lookup/1,
    responds/2,
    method_at/2,
    resolve/1,
    class_methods/1,
    class_local_methods/1,
    class_includes/2,
    send_held/2,
    construct_held/1,
    row/1,
    set_doc/1,
    kill_registrar/0,
    define_interrupted/3,
    rename_interrupted/3,
    construct/1,
    kill_owner/1,
    read_made/1
]).
%% The constructor of the stub modules, and the supervisor of the fixture's registrar.
-export([make/0, init/1]).

-define(M, beamtalk_test_model).
-define(NAMES, ['BT0162RegA', 'BT0162RegB', 'BT0162RegC', 'BT0162RegD', 'BT0162RegE']).
%% The free pool (BT-6486): no module and no superclass edge, so a rename changes only the name.
-define(FREE, ['BT0162RegD', 'BT0162RegE']).
-define(SELS, [alpha, beta, gamma]).
%% The two backed classes and the selectors their module compiles in.
-define(MODS, #{'BT0162RegA' => bt0162_reg_a, 'BT0162RegB' => bt0162_reg_b}).
-define(COMPILED, #{'BT0162RegA' => [alpha], 'BT0162RegB' => [beta, gamma]}).
%% The superclass edges (BT-6437), fixed for the whole run: B inherits from C and C from A,
%% a three-level chain B -> C -> A. C has no module, so `define`/`redefine` change what the
%% middle of the chain holds; A and B are backed, so they always hold their compiled
%% selectors, and a removal takes them out.
-define(EDGES, #{'BT0162RegB' => 'BT0162RegC', 'BT0162RegC' => 'BT0162RegA'}).
%% How often one `row/1` reads the row.
-define(ROW_READS, 50).
%% The constructor every pool class has. It is process-bound, so it runs in the class's
%% constructor owner (ADR 0167 §4), and makes a table of this name.
-define(CONSTRUCTOR, 'startLink:').
-define(MADE, bt0162_made).
%% What the hooks in `setup/1` have seen, and the registrar kills that are armed.
-define(EFFECTS, bt0162_effects).
%% A static call site's key names the class's module and the compiled class function.
-define(STATIC_NO_MODULE, bt0162_reg_none).

%%% ===========================================================================
%%% EUnit
%%% ===========================================================================

%% BT-6508 (seed `101,102,103`, case 787; ADR 0162 decision 6, a fixture bug): nothing in
%% a test node created the removal marks (`beamtalk_class_removal`) the way
%% `beamtalk_runtime_app` does, so the first process that marked a class owned them. In a
%% parallel case that was a branch running `remove`, and when it exited every removal
%% generation went back to 0, so a read that had seen the old generation saw a removal
%% (`changed_since/2`) that never was. `beamtalk_test_boot:registry/0` now gives the marks an
%% owner that outlives the test. First in the module, so that in a fresh node no other test
%% has made the marks yet.
removal_marks_outlive_the_first_remover_test() ->
    Stop = beamtalk_test_boot:registry(),
    try
        Name = 'BT0162RegMarks',
        Before = beamtalk_class_removal:generation(Name),
        {Remover, Ref} = spawn_monitor(fun() ->
            ok = beamtalk_class_removal:mark(Name),
            ok = beamtalk_class_removal:unmark(Name)
        end),
        receive
            {'DOWN', Ref, process, Remover, normal} -> ok
        end,
        ?assertEqual(Before + 1, beamtalk_class_removal:generation(Name))
    after
        Stop()
    end.

%% 100 sequential cases, each from its own seed (decision 4). It runs in every EUnit job:
%% `pull_request_enabled/0` below turns it on (stage 1, phase 3).
sequential_test_() ->
    {setup, fun setup/0, fun teardown/1, fun() ->
        beamtalk_test_model:check(sequential, ?MODULE)
    end}.

%% A held class object follows its name across a remove and a define (BT-6439): the
%% contract, written out as one sequence. The generated cases reach the same sequence
%% (`resolve`, `remove`, `define`, then a held reader), sequentially and overlapping, and
%% judge it by `held/5`; this one fails by name if the contract changes.
held_object_follows_name_test_() ->
    {setup, fun setup/0, fun teardown/1, fun() ->
        around_case(fun held_object_follows_name/0)
    end}.

held_object_follows_name() ->
    %% The unbacked name, so that a definition decides the selectors.
    Name = 'BT0162RegC',
    ok = define(Name, [alpha]),
    Held = resolve(Name),
    ?assertNotEqual(undefined, Held),
    ?assertEqual({ok, [alpha]}, class_methods(Held)),
    ok = remove(Name),
    %% Between the remove and the define: nothing holds the name: the read raises
    %% the structured `class_not_found` (BT-6466), never a raw exit.
    ?assertEqual(class_not_found, class_methods(Held)),
    ?assertEqual(class_not_found, class_local_methods(Held)),
    ?assertEqual(class_not_found, class_includes(Held, alpha)),
    ok = define(Name, [beta, gamma]),
    %% The same object now reads the new class, not the removed one.
    ?assertEqual({ok, [beta, gamma]}, class_methods(Held)),
    ?assertEqual({ok, [beta, gamma]}, class_local_methods(Held)),
    ?assertEqual({ok, false}, class_includes(Held, alpha)),
    ?assertEqual({ok, true}, class_includes(Held, beta)).

%% BT-6712: a send and a constructor do not follow the rename: an object held across it finds no
%% class until a new one has the old name. What was made before moved with the renamed class.
held_object_is_sent_to_across_a_rename_test_() ->
    a_case(fun() ->
        ok = define('BT0162RegD', [alpha]),
        Held = resolve('BT0162RegD'),
        Answered = {ran, fun_, free, [alpha]},
        ?assertEqual(Answered, send_held(Held, alpha)),
        Made = construct_held(Held),
        ok = rename('BT0162RegD', 'BT0162RegE'),
        ?assertEqual(class_not_found, send_held(Held, alpha)),
        ?assertEqual(class_not_found, construct_held(Held)),
        ?assertEqual(kept, read_made(Made)),
        ok = define('BT0162RegD', [beta]),
        ?assertEqual({ran, fun_, free, [beta]}, send_held(Held, beta)),
        ?assertEqual(does_not_understand, send_held(Held, alpha)),
        ok = remove('BT0162RegD'),
        ?assertEqual(class_not_found, send_held(Held, beta)),
        ?assertEqual(kept, read_made(Made)),
        ok = remove('BT0162RegE'),
        ?assertEqual(class_not_found, construct_held(Held)),
        ?assertEqual(gone, read_made(Made))
    end).

%% BT-6491: a held read of a removed class answers `class_not_found`, through `held_all/3`
%% as through `held/5`: define, resolve, remove, then `class_methods` of the held object.
held_all_removed_class_test_() ->
    {setup, fun setup/0, fun teardown/1, fun() ->
        around_case(fun() ->
            Name = 'BT0162RegC',
            ok = define(Name, [alpha, beta]),
            Held = resolve(Name),
            ?assertNotEqual(undefined, Held),
            ok = remove(Name),
            ?assertEqual(class_not_found, class_methods(Held))
        end)
    end}.

%% A removal racing a held read (BT-6466): the read answers the class's data or
%% `class_not_found`, never a raw `{normal, ...}` / `noproc` exit. Many readers hold the
%% object while the class is removed; each one must land on one of the two answers.
held_read_racing_removal_test_() ->
    {setup, fun setup/0, fun teardown/1, fun() ->
        around_case(fun held_read_racing_removal/0)
    end}.

held_read_racing_removal() ->
    Name = 'BT0162RegC',
    ok = define(Name, [alpha]),
    Held = resolve(Name),
    ?assertNotEqual(undefined, Held),
    Parent = self(),
    Reads = [
        fun() -> class_local_methods(Held) end,
        fun() -> class_methods(Held) end,
        fun() -> class_includes(Held, alpha) end
    ],
    Expected = [{ok, [alpha]}, {ok, [alpha]}, {ok, true}],
    %% Each reader reads until it has seen the class gone, and starts only when told, so
    %% its reads overlap the removal.
    Readers = [
        spawn_link(fun() ->
            receive
                go -> ok
            end,
            Parent ! {answers, self(), read_until_gone(Read, 0)}
        end)
     || Read <- Reads
    ],
    [R ! go || R <- Readers],
    ok = remove(Name),
    lists:foreach(
        fun({Pid, Data}) ->
            receive
                {answers, Pid, Answers} ->
                    [
                        ?assertMatch(X when X =:= Data orelse X =:= class_not_found, A)
                     || A <- Answers
                    ],
                    ?assertEqual(class_not_found, lists:last(Answers))
            after 4000 -> ?assert(false)
            end
        end,
        lists:zip(Readers, Expected)
    ).

read_until_gone(_Read, 100000) ->
    error(never_observed_class_not_found);
read_until_gone(Read, N) ->
    case Read() of
        class_not_found -> [class_not_found];
        Answer -> [Answer | read_until_gone(Read, N + 1)]
    end.

%% A removal that lands while a class is sent to (BT-6472): each send answers the
%% class's method or the structured `class_not_found`, never a raw `{normal, ...}` exit, and
%% the sends end on `class_not_found` once the class is gone.
send_racing_removal_test_() ->
    {setup, fun setup/0, fun teardown/1, fun() ->
        around_case(fun send_racing_removal/0)
    end}.

send_racing_removal() ->
    Name = 'BT0162RegB',
    ok = define(Name, [beta, gamma]),
    Expected = send(Name, beta, dynamic),
    Parent = self(),
    Senders = [
        spawn_link(fun() ->
            receive
                go -> ok
            end,
            Parent ! {answers, self(), read_until_gone(fun() -> send(Name, beta, dynamic) end, 0)}
        end)
     || _ <- [1, 2, 3]
    ],
    [S ! go || S <- Senders],
    ok = remove(Name),
    lists:foreach(
        fun(Pid) ->
            receive
                {answers, Pid, Answers} ->
                    [
                        ?assertMatch(X when X =:= Expected orelse X =:= class_not_found, A)
                     || A <- Answers
                    ],
                    ?assertEqual(class_not_found, lists:last(Answers))
            after 4000 -> ?assert(false)
            end
        end,
        Senders
    ).

%% BT-6499 (seed `7,8,9`, case 1860): a send and a read agree while a removal is in flight. The class
%% is there until the removal has dropped its row, and is gone after.
send_during_a_removal_in_flight_test_() ->
    a_case(fun() ->
        Name = 'BT0162RegB',
        ok = define(Name, [beta, gamma]),
        Held = resolve(Name),
        Ran = send(Name, beta, dynamic),
        ok = beamtalk_class_removal:mark(Name),
        try
            ?assertEqual(Ran, send(Name, beta, dynamic)),
            ?assertEqual({ok, [beta, gamma]}, class_local_methods(Held)),
            ok = beamtalk_class_registrar:remove(Name),
            ?assertEqual(class_not_found, send(Name, beta, dynamic)),
            ?assertEqual(class_not_found, class_local_methods(Held))
        after
            beamtalk_class_removal:unmark(Name)
        end
    end).

%% A held read after the removal (the seed `1797,695669,103190034` counterexample).
held_all_after_remove_test_() ->
    a_case(fun() ->
        ok = define('BT0162RegB', [alpha, beta, gamma]),
        Held = resolve('BT0162RegB'),
        ok = remove('BT0162RegB'),
        ?assertEqual(class_not_found, class_methods(Held))
    end).

%% BT-6512: a define takes effect when its row is there. A class object held under the name of
%% a renamed class reads the renamed class until then, and the new one from then on. The
%% define is held just before the row and just after it.
held_read_during_a_define_after_a_rename_test_() ->
    [
        a_case(fun() ->
            ok = define('BT0162RegE', [alpha, beta]),
            Held = resolve('BT0162RegE'),
            ?assertNotEqual(undefined, Held),
            ok = rename('BT0162RegE', 'BT0162RegD'),
            Parent = self(),
            ok = park(Point, 'BT0162RegE'),
            Definer = spawn_link(fun() ->
                Parent ! {defined, self(), define('BT0162RegE', [alpha])}
            end),
            Parked = await_parked('BT0162RegE'),
            %% Released either way, so a failed read leaves the registrar free for the teardown.
            During =
                try
                    [class_includes(Held, alpha), class_includes(Held, beta)]
                after
                    Parked ! {release, 'BT0162RegE'}
                end,
            ?assertEqual([{ok, true}, {ok, HasBeta}], During),
            ?assertEqual(ok, await_answer(defined, Definer)),
            ?assertEqual({ok, true}, class_includes(Held, alpha)),
            ?assertEqual({ok, false}, class_includes(Held, beta))
        end)
     || {Point, HasBeta} <- [{publish_class, true}, {register_xref, false}]
    ].

%% BT-6512, BT-6520: a define of a name whose class a rename is moving, made after the rename
%% has released the old name and before it has published the new name's row. The define waits
%% for the rename, so the renamed class is there under its new name when the define answers.
%% A class object held under the old name then reads the new class. Shrunk from the parallel
%% soak, seed `101,102,103`, case 1800.
define_of_the_old_name_inside_a_rename_test_() ->
    a_case(fun() ->
        ok = define('BT0162RegE', [alpha, beta]),
        Held = resolve('BT0162RegE'),
        Parent = self(),
        ok = park(publish_class, 'BT0162RegD'),
        Renamer = spawn_link(fun() ->
            Parent ! {renamed, self(), rename('BT0162RegE', 'BT0162RegD')}
        end),
        Rename = await_parked('BT0162RegD'),
        Definer = spawn_link(fun() ->
            Parent ! {defined, self(), define('BT0162RegE', [alpha])}
        end),
        try
            ok = beamtalk_test_wait:until(fun() ->
                beamtalk_test_class_row:awaits_registrar(Definer)
            end)
        after
            Rename ! {release, 'BT0162RegD'}
        end,
        ?assertEqual(ok, await_answer(renamed, Renamer)),
        ?assertEqual(ok, await_answer(defined, Definer)),
        ?assert(lookup('BT0162RegD')),
        ?assert(lookup('BT0162RegE')),
        ?assertEqual({ok, false}, class_includes(Held, beta)),
        ?assertEqual([true, false], [responds('BT0162RegE', S) || S <- [alpha, beta]]),
        ?assertEqual([true, true], [responds('BT0162RegD', S) || S <- [alpha, beta]])
    end).

await_parked(Name) ->
    receive
        {parked, Name, Pid} -> Pid
    after 4000 -> error({not_parked, Name})
    end.

await_answer(Tag, From) ->
    receive
        {Tag, From, Answer} -> Answer
    after 4000 -> error({no_answer, Tag})
    end.

%% A rename and a rename back leave no rename record that leads from a name to itself
%% (BT-6512 review): the second rename's own registration drops the record of the first, so
%% the rename does not move it onto itself. A held object follows the class back.
rename_back_records_no_self_loop_test_() ->
    a_case(fun() ->
        ok = define('BT0162RegE', [alpha]),
        Held = resolve('BT0162RegE'),
        ok = rename('BT0162RegE', 'BT0162RegD'),
        ok = rename('BT0162RegD', 'BT0162RegE'),
        %% White-box: no `{X, X, _}` row in the runtime-owned rename table.
        ?assertEqual([], ets:select(beamtalk_class_renames, [{{'$1', '$1', '_'}, [], ['$_']}])),
        ?assertEqual({ok, true}, class_includes(Held, alpha))
    end).

%% BT-6513: every read through a held class object agrees while a removal is in flight. The
%% remover holds its mark (before it stops the class or deletes the row). The class is not gone
%% until the removal returns (BT-6499), so every reader answers from the row; after the removal,
%% every reader answers `class_not_found`. `classMethods` used to raise at the mark while
%% `includesSelector:` read the row, so the second answered `{ok, true}` after the first had
%% said the class was gone. Shrunk from the parallel soak, seed `7,8,9`, case 1878.
held_reads_agree_during_a_removal_test_() ->
    a_case(fun() ->
        ok = define('BT0162RegC', [alpha, beta, gamma]),
        Held = resolve('BT0162RegC'),
        ?assertNotEqual(undefined, Held),
        Parent = self(),
        Remover = spawn_link(fun() ->
            ok = beamtalk_class_removal:mark('BT0162RegC'),
            Parent ! {marked, self()},
            %% sleep: bounded, under EUnit's 5 s case timeout, so a failed case still ends.
            receive
                go -> ok
            after 4000 -> ok
            end,
            Parent ! {removed, self(), remove('BT0162RegC')}
        end),
        receive
            {marked, Remover} -> ok
        after 4000 -> error(not_marked)
        end,
        During =
            try
                [
                    class_methods(Held),
                    class_includes(Held, beta),
                    class_local_methods(Held)
                ]
            after
                Remover ! go
            end,
        ?assertEqual([{ok, [alpha, beta, gamma]}, {ok, true}, {ok, [alpha, beta, gamma]}], During),
        ?assertEqual(ok, await_answer(removed, Remover)),
        ?assertEqual(
            [class_not_found, class_not_found, class_not_found],
            [class_methods(Held), class_includes(Held, beta), class_local_methods(Held)]
        )
    end).

%% BT-6503: a held read resolves the object's name, then reads the row by that name. A rename
%% that moves the class off the resolved name between the two leaves a read of a name no
%% class holds, which answered `class_not_found`: the answer of neither before the rename nor
%% after it. Each case parks the renames at that point: the reader's removal-generation read,
%% which comes after the resolve and before the row read. One rename (shrunk from the parallel
%% soak, seed `101,102,103`, case 1562), and a rename back (the issue's sequence, seed
%% `1797,691339,5754373`): the held object stands for `E` after the first rename, and the
%% rename back moves the class off `E`.
held_read_when_a_rename_moves_the_class_off_the_resolved_name_test_() ->
    [
        {Title,
            a_case([beamtalk_class_removal], fun() ->
                ok = define('BT0162RegE', [alpha, beta]),
                Held = resolve('BT0162RegE'),
                ?assertNotEqual(undefined, Held),
                ok = lists:foreach(fun({Old, New}) -> ok = rename(Old, New) end, Before),
                ?assertEqual(
                    [{ok, true}, {ok, false}],
                    with_rename_after_resolve(Resolved, Moved, fun() ->
                        [class_includes(Held, alpha), class_includes(Held, gamma)]
                    end)
                ),
                ?assertEqual({ok, [alpha, beta]}, class_methods(Held))
            end)}
     || {Title, Before, Resolved, Moved} <- [
            {"one rename", [], 'BT0162RegE', 'BT0162RegD'},
            {"a rename back", [{'BT0162RegE', 'BT0162RegD'}], 'BT0162RegD', 'BT0162RegE'}
        ]
    ].

%% Run `Read` in this process with a rename of `Resolved` to `Moved` made inside its first read
%% of `Resolved`'s removal generation: after the read resolved the name, before it read the row.
%% The rename is the runtime's own (`beamtalk_object_class:rename/2`), made once.
with_rename_after_resolve(Resolved, Moved, Read) ->
    with_rename_inside(beamtalk_class_removal, generation, Resolved, Moved, Read).

%% Run `Read` in this process with a rename of `Resolved` to `Moved` made inside its first call
%% of `Mod:Fun(Resolved)` (an arity-1 function the read calls by name), made once. The case
%% mocks `Mod` (`a_case/2`).
with_rename_inside(Mod, Fun, Resolved, Moved, Read) ->
    with_rename_inside(before_call, Mod, Fun, Resolved, Moved, Read).

%% `with_rename_inside/5`, with the rename made `before_call` (the call answers after the
%% rename) or `after_call` (the call answers before the rename, and the rename finishes before
%% the read goes on).
with_rename_inside(When, Mod, Fun, Resolved, Moved, Read) ->
    with_rename_inside(When, Mod, Fun, Resolved, Resolved, Moved, Read).

%% `with_rename_inside/6`, with the rename made at the first call for the class `Asked`.
with_rename_inside(When, Mod, Fun, Asked, Resolved, Moved, Read) ->
    Reader = self(),
    Armed = atomics:new(1, []),
    try
        ok = meck:expect(Mod, Fun, fun(Name) ->
            Arm =
                Name =:= Asked andalso self() =:= Reader andalso
                    atomics:compare_exchange(Armed, 1, 0, 1) =:= ok,
            Rename = fun() -> {ok, _} = beamtalk_object_class:rename(Resolved, Moved) end,
            case Arm andalso When =:= before_call of
                true -> Rename();
                false -> ok
            end,
            Answer = meck:passthrough([Name]),
            case Arm andalso When =:= after_call of
                true -> Rename();
                false -> ok
            end,
            Answer
        end),
        Answer = Read(),
        ?assertEqual(1, atomics:get(Armed, 1)),
        Answer
    after
        unmock(Mod, Fun, 1)
    end.

%% Run `Read` in this process with a rename of `Resolved` to `Moved` made right after the
%% first resolve of the held name `Held` (`beamtalk_class_registry:current_name/1`), which
%% answers the name it resolved before the rename: the read has the name and has read nothing
%% by it. Made once. The case mocks `beamtalk_class_registry` (`a_case/2`).
with_rename_after_resolving(Held, Resolved, Moved, Read) ->
    with_rename_inside(
        after_call, beamtalk_class_registry, current_name, Held, Resolved, Moved, Read
    ).

%% BT-6519: every read through a class object follows a rename that moves the class off the
%% name it resolved, as `classIncludesSelector:` does above (BT-6503). The rename is made
%% where every one of these reads has resolved the name and not yet read the row
%% (`with_rename_after_resolving/4`). Each read runs twice: once with a rename
%% `E` to `D` inside it, then with the rename back inside it (the held object stands for `D`,
%% and the rename moves the class off `D`). Before the fix, `classFieldNames` answered `[]`,
%% the superclass reads answered no superclass and `compiled_includes_selector/2` answered
%% `false`: the answers for a name no class holds.
held_reads_follow_a_rename_after_the_resolve_test_() ->
    [
        {Title,
            a_case([beamtalk_class_registry], fun() ->
                {Held, Meta} = define_renamed_reads_class(),
                ?assertEqual({ok, Expected}, held_read(fun() -> Read(Held, Meta) end)),
                ?assertEqual(
                    [{ok, Expected}, {ok, Expected}],
                    [
                        with_rename_after_resolving(
                            'BT0162RegE',
                            Resolved,
                            Moved,
                            fun() -> held_read(fun() -> Read(Held, Meta) end) end
                        )
                     || {Resolved, Moved} <- [
                            {'BT0162RegE', 'BT0162RegD'}, {'BT0162RegD', 'BT0162RegE'}
                        ]
                    ]
                )
            end)}
     || {Title, Read, Expected} <- renamed_reads()
    ].

%% The class the rename cases read (BT-6519): `E`, a subclass of `C`, with fields, instance
%% methods and a class method, and the held class and metaclass objects for it.
define_renamed_reads_class() ->
    {ok, _} = beamtalk_class_registrar:register('BT0162RegC', #{
        superclass => none, instance_methods => #{gamma => #{arity => 0}}
    }),
    {ok, _} = beamtalk_class_registrar:register('BT0162RegE', #{
        superclass => 'BT0162RegC',
        fields => [x, y],
        instance_methods => #{alpha => #{arity => 0}, beta => #{arity => 0}},
        class_methods => #{make => #{block => fun(_ClassSelf) -> made end, arity => 1}}
    }),
    Held = resolve('BT0162RegE'),
    ?assertNotEqual(undefined, Held),
    Meta = beamtalk_class_object:new_meta(
        'BT0162RegE'
    ),
    {Held, Meta}.

%% `{Title, Read, Expected}` for each read through a class object the rename cases cover:
%% `Read(Held, Meta)` answers `Expected` before the rename and after it.
renamed_reads() ->
    [
        {"classFieldNames", fun(H, _M) -> beamtalk_behaviour_intrinsics:classFieldNames(H) end, [
            x, y
        ]},
        {"superclass",
            fun(H, _M) -> class_names([beamtalk_behaviour_intrinsics:classSuperclass(H)]) end, [
                'BT0162RegC'
            ]},
        {"allSuperclasses",
            fun(H, _M) ->
                class_names(beamtalk_behaviour_intrinsics:classAllSuperclasses(H))
            end,
            ['BT0162RegC']},
        {"metaclass superclass",
            fun(_H, M) ->
                class_names([beamtalk_behaviour_intrinsics:metaclassSuperclass(M)])
            end,
            ['BT0162RegC']},
        {"metaclass allSuperclasses",
            fun(_H, M) ->
                lists:sublist(
                    class_names(beamtalk_behaviour_intrinsics:classAllSuperclasses(M)), 1
                )
            end,
            ['BT0162RegC']},
        {"compiled_includes_selector",
            fun(H, _M) ->
                beamtalk_behaviour_intrinsics:compiled_includes_selector(H, alpha)
            end,
            true},
        {"classMethods",
            fun(H, _M) -> lists:usort(beamtalk_behaviour_intrinsics:classMethods(H)) end, [
                alpha, beta, gamma
            ]},
        {"allFieldNames", fun(H, _M) -> beamtalk_behaviour_intrinsics:classAllFieldNames(H) end, [
            x, y
        ]},
        {"allFieldKinds", fun(H, _M) -> beamtalk_behaviour_intrinsics:classAllFieldKinds(H) end, #{
            x => eager, y => eager
        }},
        {"metaclass classMethods",
            fun(_H, M) -> beamtalk_behaviour_intrinsics:metaclassClassMethods(M) end, [make]},
        {"classLocalMethods",
            fun(H, _M) -> lists:usort(beamtalk_behaviour_intrinsics:classLocalMethods(H)) end, [
                alpha, beta
            ]}
    ].

%% BT-6519, from review: the window inside a rename after it has published the row of the new
%% name, and before it drops the old one. Every read answers as before the rename.
held_reads_during_an_in_flight_rename_test_() ->
    a_case([beamtalk_class_registry], fun() ->
        {Held, Meta} = define_renamed_reads_class(),
        Answers = during_rename(fun() ->
            [
                {Title, held_read(fun() -> Read(Held, Meta) end)}
             || {Title, Read, _} <- renamed_reads()
            ]
        end),
        ?assertEqual(
            [{Title, {ok, Expected}} || {Title, _, Expected} <- renamed_reads()], Answers
        )
    end).

%% `Read()` made while `E` is being renamed to `D`: the registrar is parked between the
%% publish of `D`'s row and the drop of `E`'s (in `forget_renames_from/1`). The rename is then
%% let finish. The case mocks `beamtalk_class_registry` (`a_case/2`).
during_rename(Read) ->
    Test = self(),
    try
        ok = meck:expect(beamtalk_class_registry, forget_renames_from, fun(Name) ->
            case Name of
                'BT0162RegD' ->
                    Test ! {parked, self()},
                    receive
                        release -> ok
                    after 5000 -> erlang:error(not_released)
                    end;
                _ ->
                    ok
            end,
            meck:passthrough([Name])
        end),
        Renamer = spawn_link(fun() ->
            Test ! {renamed, beamtalk_object_class:rename('BT0162RegE', 'BT0162RegD')}
        end),
        Parked =
            receive
                {parked, Registrar} -> Registrar
            after 5000 -> erlang:error(rename_not_parked)
            end,
        Answer =
            try
                Read()
            after
                Parked ! release
            end,
        receive
            {renamed, Renamed} -> ?assertEqual({ok, 'BT0162RegD'}, Renamed)
        after 5000 -> erlang:error({rename_not_finished, Renamer})
        end,
        Answer
    after
        unmock(beamtalk_class_registry, forget_renames_from, 1)
    end.

%% BT-6533: a hierarchy walk resolves each ancestor by name and follows a rename of it. The
%% ancestor here is the superclass `E` of the read class `C`, renamed to `D`. Every walking
%% read of `C` that runs inside the rename (`during_rename/1`) answers as before it, and once
%% the rename has finished it answers the same chain under `D`.
walks_follow_a_rename_of_an_ancestor_test_() ->
    a_case([beamtalk_class_registry], fun() ->
        {Held, Meta} = define_ancestor_walks_classes(),
        Before = ancestor_walks(Held, Meta),
        ?assertEqual(ancestor_walks_answer('BT0162RegE'), Before),
        During = during_rename(fun() -> ancestor_walks(Held, Meta) end),
        ?assertEqual(Before, During),
        ?assertEqual(ancestor_walks_answer('BT0162RegD'), ancestor_walks(Held, Meta)),
        %% A walk from a name its caller gives answers for the class that holds that name, and
        %% no class holds `E` now: only an ancestor named in a row is followed (the registry
        %% model's `responds`, from the soak, seed `7,8,9`, case 760).
        ?assertEqual(
            {false, true},
            {
                beamtalk_behaviour_intrinsics:classCanUnderstandFromName('BT0162RegE', gamma),
                beamtalk_behaviour_intrinsics:classCanUnderstandFromName('BT0162RegD', gamma)
            }
        )
    end).

%% BT-6533, from review: the walk has resolved the ancestor `E` and a rename of
%% `E` to `D` then runs to the end, dropping `E`'s row, before the walk reads the level. The
%% rename is made inside the walk's `class_exists/1` of `E`, after it has answered.
%% A level read by the name the walk resolved finds no row there, and `allMethods` answered
%% `C`'s selectors without `E`'s. Each read answers the full chain, with the ancestor under
%% `D`, the name it holds by then (BT-6714). The class is renamed back to `E` after each read.
walks_follow_a_rename_of_an_ancestor_after_its_resolve_test_() ->
    a_case([beamtalk_class_registry], fun() ->
        {Held, Meta} = define_ancestor_walks_classes(),
        Expected = ancestor_walks_answer('BT0162RegD'),
        Answers = lists:map(
            fun({Title, Read}) ->
                Answer = with_rename_inside(
                    after_call,
                    beamtalk_class_registry,
                    class_exists,
                    'BT0162RegE',
                    'BT0162RegD',
                    fun() -> held_read(Read) end
                ),
                {ok, _} = beamtalk_object_class:rename('BT0162RegD', 'BT0162RegE'),
                {Title, Answer}
            end,
            ancestor_reads(Held, Meta)
        ),
        ?assertEqual(Expected, Answers)
    end).

%% The classes the ancestor walk cases read (BT-6533): `E` (field `z`, instance method `gamma`,
%% class method `make`) and its subclass `C` (fields `x`, `y`, method `alpha`), and the held
%% class and metaclass objects of `C`.
define_ancestor_walks_classes() ->
    {ok, _} = beamtalk_class_registrar:register('BT0162RegE', #{
        superclass => none,
        fields => [z],
        instance_methods => #{gamma => #{arity => 0}},
        class_methods => #{make => #{block => fun(_ClassSelf) -> made end, arity => 1}}
    }),
    {ok, _} = beamtalk_class_registrar:register('BT0162RegC', #{
        superclass => 'BT0162RegE',
        fields => [x, y],
        instance_methods => #{alpha => #{arity => 0}}
    }),
    Held = resolve('BT0162RegC'),
    ?assertNotEqual(undefined, Held),
    {Held, beamtalk_class_object:new_meta('BT0162RegC')}.

%% The walking reads of `walks_follow_a_rename_of_an_ancestor_test_/0`, each through the held
%% class object of `C` (or its metaclass object), and `respondsTo:`'s walk by name.
ancestor_walks(Held, Meta) ->
    [{Title, held_read(Read)} || {Title, Read} <- ancestor_reads(Held, Meta)].

%% `{Title, Read}` for each read `ancestor_walks/2` runs.
ancestor_reads(Held, Meta) ->
    [
        {"allFieldNames", fun() -> beamtalk_behaviour_intrinsics:classAllFieldNames(Held) end},
        {"allFieldKinds", fun() -> beamtalk_behaviour_intrinsics:classAllFieldKinds(Held) end},
        {"allMethods", fun() ->
            lists:usort(beamtalk_behaviour_intrinsics:classMethods(Held))
        end},
        {"metaclass allMethods", fun() ->
            lists:usort(beamtalk_behaviour_intrinsics:metaclassClassMethods(Meta))
        end},
        {"allSuperclasses", fun() ->
            class_names(beamtalk_behaviour_intrinsics:classAllSuperclasses(Held))
        end},
        {"metaclass allSuperclasses", fun() ->
            lists:sublist(
                class_names(beamtalk_behaviour_intrinsics:classAllSuperclasses(Meta)), 1
            )
        end},
        {"respondsTo: an inherited selector", fun() ->
            beamtalk_behaviour_intrinsics:classCanUnderstandFromName('BT0162RegC', gamma)
        end}
    ].

%% What `ancestor_walks/2` answers when the superclass of `C` is named `Super`.
ancestor_walks_answer(Super) ->
    [
        {"allFieldNames", {ok, [z, x, y]}},
        {"allFieldKinds", {ok, #{x => eager, y => eager, z => eager}}},
        {"allMethods", {ok, [alpha, gamma]}},
        {"metaclass allMethods", {ok, [make]}},
        {"allSuperclasses", {ok, [Super]}},
        {"metaclass allSuperclasses", {ok, [Super]}},
        {"respondsTo: an inherited selector", {ok, true}}
    ].

%% Reads made while a rename is in flight (`during_rename/1`). The held object stands for the old name,
%% whose row is still there, so the read answers without waiting.
held_reads_started_during_an_in_flight_rename_test_() ->
    [
        {Title,
            a_case([beamtalk_class_registry], fun() ->
                Held = define_class_facts(),
                try
                    ?assertEqual({ok, Expected}, held_read(fun() -> Read(Held) end)),
                    ?assertEqual(
                        {ok, Expected},
                        during_rename(fun() -> held_read(fun() -> Read(Held) end) end)
                    )
                after
                    remove_fact_classes()
                end
            end)}
     || {Title, Read, Expected} <- [
            {"classShapeVersion", fun(H) -> beamtalk_behaviour_intrinsics:classShapeVersion(H) end,
                3},
            {"classDocForMethod",
                fun(H) -> beamtalk_behaviour_intrinsics:classDocForMethod(H, alpha) end,
                beamtalk_primitive:string_from_binary(<<"alpha doc">>)}
        ]
    ].

%% The same two reads, with the rename made and finished after the held name is resolved
%% and before the row is read (BT-6714): the read answers for the new name.
held_reads_follow_a_rename_after_the_look_up_test_() ->
    [
        {Title,
            a_case([beamtalk_class_registry], fun() ->
                Held = define_class_facts(),
                try
                    ?assertEqual(
                        {ok, Expected},
                        rename_after(beamtalk_class_registry, current_name, fun() ->
                            held_read(fun() -> Read(Held) end)
                        end)
                    )
                after
                    remove_fact_classes()
                end
            end)}
     || {Title, Read, Expected} <- [
            {"classShapeVersion", fun(H) -> beamtalk_behaviour_intrinsics:classShapeVersion(H) end,
                3},
            {"classDocForMethod",
                fun(H) -> beamtalk_behaviour_intrinsics:classDocForMethod(H, alpha) end,
                beamtalk_primitive:string_from_binary(<<"alpha doc">>)}
        ]
    ].

%% BT-6714: the other walks by name. The ancestor `E` is renamed to `D` after the walk has
%% found it (`Mod:Fun('BT0162RegE')` has answered) and before the walk reads its row. The walk
%% goes on under `D`.
name_walks_follow_a_rename_of_an_ancestor_test_() ->
    [
        {Title,
            a_case([Mod], fun() ->
                _ = define_ancestor_walks_classes(),
                ?assertEqual(Expected, rename_after(Mod, Fun, Read))
            end)}
     || {Title, Mod, Fun, Read, Expected} <- [
            {"a send: the method lookup", beamtalk_class_metadata, is_published,
                fun() ->
                    {error, Error} = beamtalk_dispatch:lookup(noSuch, [], #{}, #{}, 'BT0162RegC'),
                    Error#beamtalk_error.kind
                end,
                does_not_understand},
            {"Foo >> sel", beamtalk_class_registry, class_exists,
                fun() ->
                    #{'__selector__' := Selector} =
                        beamtalk_method_resolver:resolve('BT0162RegC', gamma),
                    Selector
                end,
                gamma},
            {"help: the defining class", beamtalk_class_registry, class_exists,
                fun() -> beamtalk_hierarchy_docs:find_defining_class('BT0162RegC', gamma) end,
                'BT0162RegD'},
            {"help: the defining class of a class method", beamtalk_class_registry, class_exists,
                fun() -> beamtalk_hierarchy_docs:find_defining_class_method('BT0162RegC', make) end,
                'BT0162RegD'},
            {"help: the methods", beamtalk_class_registry, class_exists,
                fun() ->
                    #{alpha := {Own, _}, gamma := {Inherited, _}} =
                        beamtalk_hierarchy_docs:collect_flattened_methods('BT0162RegC'),
                    {Own, Inherited}
                end,
                {'BT0162RegC', 'BT0162RegD'}},
            {"help: the class methods", beamtalk_class_registry, class_exists,
                fun() -> beamtalk_hierarchy_docs:collect_flattened_class_methods('BT0162RegC') end,
                #{make => 'BT0162RegD'}}
        ]
    ].

%% BT-6714: a method that a ClassBuilder class holds as a fun is found by name, also when the class
%% that holds it is renamed after the walk from a subclass has read its name and before it reads its
%% row.
runtime_fun_follows_a_rename_after_the_look_up_test_() ->
    [
        {Title,
            a_case([Mod], fun() ->
                Method = fun(_Self) -> called end,
                {ok, _} = beamtalk_class_registrar:register('BT0162RegE', #{
                    superclass => none,
                    instance_methods => #{gamma => #{arity => 0, block => Method}}
                }),
                {ok, _} = beamtalk_class_registrar:register('BT0162RegC', #{
                    superclass => 'BT0162RegE', instance_methods => #{}
                }),
                Read = fun() ->
                    case How of
                        look_up ->
                            {ok, Found} = beamtalk_primitive:runtime_instance_method(Asked, gamma),
                            Found(self);
                        send ->
                            beamtalk_primitive:send(#{'$beamtalk_class' => Asked}, gamma, [])
                    end
                end,
                ?assertEqual(
                    called,
                    with_rename_inside(
                        after_call, Mod, Fun, Asked, 'BT0162RegE', 'BT0162RegD', Read
                    )
                )
            end)}
     || {Title, How, Asked, Mod, Fun} <- [
            {"the look-up in a subclass", look_up, 'BT0162RegC', beamtalk_class_metadata,
                lookup_superclass},
            {"a send to an instance of a subclass", send, 'BT0162RegC', beamtalk_class_metadata,
                lookup_superclass}
        ]
    ].

%% BT-6714: an ancestor that a removal took after the walk found it ends the walk there, as one
%% that is not registered does. The row of `E` is hidden once `class_exists/1` has answered for
%% it (a removal itself is refused while `E` has the subclass `C`).
name_walks_end_at_a_removed_ancestor_test_() ->
    [
        {Title,
            a_case([beamtalk_class_registry, beamtalk_class_metadata], fun() ->
                _ = define_ancestor_walks_classes(),
                Gone = atomics:new(1, []),
                ok = meck:expect(beamtalk_class_registry, class_exists, fun(Name) ->
                    Answer = meck:passthrough([Name]),
                    Name =:= 'BT0162RegE' andalso atomics:put(Gone, 1, 1),
                    Answer
                end),
                ok = meck:expect(beamtalk_class_metadata, is_published, fun(Name) ->
                    not (Name =:= 'BT0162RegE' andalso atomics:get(Gone, 1) =:= 1) andalso
                        meck:passthrough([Name])
                end),
                Answer = Read(),
                unmock(beamtalk_class_metadata, is_published, 1),
                ?assertEqual({1, Expected}, {atomics:get(Gone, 1), Answer})
            end)}
     || {Title, Read, Expected} <- [
            {"help: the defining class",
                fun() -> beamtalk_hierarchy_docs:find_defining_class('BT0162RegC', gamma) end,
                'BT0162RegC'},
            {"help: the methods",
                fun() ->
                    maps:keys(beamtalk_hierarchy_docs:collect_flattened_methods('BT0162RegC'))
                end,
                [alpha]}
        ]
    ].

%% `Read()` with `E` renamed to `D` right after its first `Mod:Fun('BT0162RegE')` has answered.
rename_after(Mod, Fun, Read) ->
    with_rename_inside(after_call, Mod, Fun, 'BT0162RegE', 'BT0162RegD', Read).

%% The class names of class and metaclass objects, in order.
class_names(Objs) -> [element(2, Obj) || Obj <- Objs].

%% BT-6534: the reads BT-6519 routed through `held_by_name/2` that the cases above leave out
%% (`classDoc`, `classSourceFile`, `classFieldKinds`, the protocol reads and the subclass reads)
%% follow a rename that moves the class off the name they resolved, as those above do. Each
%% rename is made where the read has resolved the name and not yet read anything by it: a read
%% that names the class by the old name from there answers for a name no class holds (`nil`,
%% `#{}`, `[]`, `false`).
%% Each read runs twice, as in `held_reads_follow_a_rename_after_the_resolve_test_/0`.
held_reads_of_class_facts_follow_a_rename_after_the_resolve_test_() ->
    [
        {Title,
            a_case([beamtalk_class_registry], fun() ->
                Held = define_class_facts(),
                try
                    ?assertEqual({ok, Expected}, held_read(fun() -> Read(Held) end)),
                    %% The answer inside the rename is the answer of a read that began after
                    %% it (`After`), and that is the class's own answer: a rename moves the
                    %% rows that name the class too, the superclass of `F` and the `uses:`
                    %% list (BT-6544).
                    lists:foreach(
                        fun({Resolved, Moved}) ->
                            %% The conformance cache is flushed before each read: a cached
                            %% answer for the old name would hide a read of it.
                            Fresh = fun() ->
                                _ = beamtalk_protocol_registry:invalidate_conforms_cache(),
                                held_read(fun() -> Read(Held) end)
                            end,
                            Inside = with_rename_after_resolving(
                                'BT0162RegE', Resolved, Moved, Fresh
                            ),
                            After = Fresh(),
                            ?assertEqual(
                                {Resolved, Moved, {ok, Expected}}, {Resolved, Moved, After}
                            ),
                            ?assertEqual({Resolved, Moved, After}, {Resolved, Moved, Inside})
                        end,
                        [{'BT0162RegE', 'BT0162RegD'}, {'BT0162RegD', 'BT0162RegE'}]
                    )
                after
                    remove_fact_classes()
                end
            end)}
     || {Title, Read, Expected} <- class_fact_reads()
    ].

-define(FACTS_PROTOCOL, 'BT0162RegProto').
-define(FACTS_PROTOCOL_MODULE, bt0162_reg_proto).
-define(FACT_SUBCLASSES, ['BT0162RegF', 'BT0162RegG']).
%% The class's module carries a `beamtalk_source` attribute, so `classSourceFile` has an
%% answer that a read of a name no class holds (`nil`) does not give.
-define(FACTS_SOURCE_MODULE, bt0162_reg_source).
-define(FACTS_SOURCE, <<"/bt0162/reg/e.bt">>).

%% `E` with a doc, a documented method, a source file (the class's module, below), fields of
%% both kinds, a shape version, a `uses:` list, and a subclass `F` with its own subclass `G`.
%% The protocol asks for `alpha`, which `E` has. `F` and `G` are outside `?NAMES`, so the
%% model never draws them: `remove_fact_classes/0` removes them.
define_class_facts() ->
    ok = load_source_module(),
    ok = beamtalk_protocol_registry:init(),
    ok = beamtalk_protocol_registry:register_protocol(#{
        name => ?FACTS_PROTOCOL,
        module => ?FACTS_PROTOCOL_MODULE,
        required_methods => [#{selector => alpha, arity => 0}],
        provided_methods => []
    }),
    {ok, _} = beamtalk_class_registrar:register('BT0162RegE', #{
        superclass => none,
        fields => [x, y],
        instance_methods => #{alpha => #{arity => 0}},
        doc => <<"E doc">>,
        method_docs => #{alpha => <<"alpha doc">>},
        shape_version => 3,
        uses => [?FACTS_PROTOCOL],
        module => ?FACTS_SOURCE_MODULE
    }),
    {ok, _} = beamtalk_class_registrar:register('BT0162RegF', #{
        superclass => 'BT0162RegE', instance_methods => #{}
    }),
    {ok, _} = beamtalk_class_registrar:register('BT0162RegG', #{
        superclass => 'BT0162RegF', instance_methods => #{}
    }),
    Held = resolve('BT0162RegE'),
    ?assertNotEqual(undefined, Held),
    Held.

remove_fact_classes() ->
    lists:foreach(fun reset_class/1, [?FACTS_PROTOCOL | ?FACT_SUBCLASSES]),
    ok = beamtalk_protocol_registry:unregister_protocol(?FACTS_PROTOCOL_MODULE),
    beamtalk_test_module:unload(?FACTS_SOURCE_MODULE).

%% `{Title, Read, Expected}`.
class_fact_reads() ->
    Name = fun(Objs) -> class_names(Objs) end,
    [
        {"classDoc", fun(H) -> beamtalk_behaviour_intrinsics:classDoc(H) end,
            beamtalk_primitive:string_from_binary(<<"E doc">>)},
        {"classSourceFile", fun(H) -> beamtalk_behaviour_intrinsics:classSourceFile(H) end,
            source_file_answer()},
        {"classFieldKinds", fun(H) -> beamtalk_behaviour_intrinsics:classFieldKinds(H) end, #{
            x => eager, y => eager
        }},
        {"classConformsTo",
            fun(H) -> beamtalk_behaviour_intrinsics:classConformsTo(H, ?FACTS_PROTOCOL) end, true},
        %% Other test modules register protocols on the node too: the case asks about its own.
        {"classProtocols",
            fun(H) ->
                lists:member(?FACTS_PROTOCOL, beamtalk_behaviour_intrinsics:classProtocols(H))
            end,
            true},
        {"classUsedProtocols", fun(H) -> beamtalk_behaviour_intrinsics:classUsedProtocols(H) end, [
            ?FACTS_PROTOCOL
        ]},
        {"classSubclasses", fun(H) -> Name(beamtalk_behaviour_intrinsics:classSubclasses(H)) end, [
            'BT0162RegF'
        ]},
        {"classAllSubclasses",
            fun(H) -> lists:sort(Name(beamtalk_behaviour_intrinsics:classAllSubclasses(H))) end, [
                'BT0162RegF', 'BT0162RegG'
            ]}
    ].

source_file_answer() ->
    beamtalk_primitive:string_from_binary(?FACTS_SOURCE).

load_source_module() ->
    Meta = #{
        module_abi => beamtalk_module_abi:abi(),
        superclass => none,
        fields => [x, y],
        field_kinds => #{x => eager, y => eager},
        method_info => #{alpha => #{arity => 0}},
        class_method_info => #{},
        process_bound_class_selectors => [new, spawn]
    },
    Source = [
        io_lib:format("-module(~p).~n-export(['__beamtalk_meta'/0]).~n", [?FACTS_SOURCE_MODULE]),
        io_lib:format("-beamtalk_source(~0p).~n", [[?FACTS_SOURCE]]),
        io_lib:format("'__beamtalk_meta'() -> ~0p.~n", [Meta])
    ],
    ok = beamtalk_test_module:load(?FACTS_SOURCE_MODULE, Source).

%% A removal that raises after its mark has removed nothing (BT-6518): the row was never
%% dropped, so a read that overlapped it answers the class. The removal here is the runtime's
%% own (`classRemoveFromSystemByName/1`), made to raise after `mark/1`, in the stop
%% of the constructor owners. It runs, start to finish, inside the read: after the read has read the removal
%% generation and before it reads the row. The read used to count the removal's unmark as a
%% finished removal and raise `class_not_found` for a class that was still there.
held_read_survives_a_removal_that_raised_after_its_mark_test_() ->
    a_case([beamtalk_constructor_owner, beamtalk_object_class_read], fun() ->
        ok = define('BT0162RegC', [alpha, beta, gamma]),
        Held = resolve('BT0162RegC'),
        ?assertNotEqual(undefined, Held),
        try
            ok = meck:expect(beamtalk_constructor_owner, stop_all, fun(_) ->
                error(injected_after_mark)
            end),
            ok = meck:expect(beamtalk_object_class_read, lookup_named_selectors, fun(K, N) ->
                case erlang:erase(fail_a_removal) of
                    true -> ok = removal_that_raises(N);
                    undefined -> ok
                end,
                meck:passthrough([K, N])
            end),
            erlang:put(fail_a_removal, true),
            ?assertEqual({ok, [alpha, beta, gamma]}, class_methods(Held)),
            ?assertEqual(undefined, erlang:get(fail_a_removal)),
            ?assertEqual({ok, true}, class_includes(Held, beta))
        after
            unmock(beamtalk_object_class_read, lookup_named_selectors, 2),
            unmock(beamtalk_constructor_owner, stop_all, 1)
        end
    end).

%% Run the runtime's removal of `Name` in another process (a removal's own process is never
%% held up by its own mark) and wait for it to raise the injected error.
removal_that_raises(Name) ->
    {Pid, Ref} = spawn_monitor(fun() ->
        exit(
            try beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Name) of
                Answer -> {answered, Answer}
            catch
                error:injected_after_mark -> raised
            end
        )
    end),
    receive
        {'DOWN', Ref, process, Pid, raised} -> ok;
        {'DOWN', Ref, process, Pid, Other} -> error({removal, Other})
    after 4000 -> error(removal_never_ended)
    end.

%% BT-6517: the class side and the instance side of one held class object agree while a
%% removal is in flight, also when the class side has no selectors. The class has instance
%% methods and no class-side methods, so its class-side row is empty. The remover holds its
%% mark; until the removal drops the row, both sides answer the class, and after it both
%% answer `class_not_found`. The empty class side used to answer `class_not_found` from the
%% mark while the instance side still answered the class.
held_class_side_and_instance_side_agree_during_a_removal_test_() ->
    a_case(fun() ->
        {ok, _} = beamtalk_class_registrar:register('BT0162RegC', #{
            superclass => none, instance_methods => #{alpha => #{arity => 0}}
        }),
        Held = resolve('BT0162RegC'),
        ?assertNotEqual(undefined, Held),
        Meta = beamtalk_class_object:new_meta('BT0162RegC'),
        Reads = fun() ->
            [
                class_local_methods(Meta),
                class_methods(Meta),
                class_includes(Meta, alpha),
                class_local_methods(Held),
                class_includes(Held, alpha)
            ]
        end,
        ?assertEqual([{ok, []}, {ok, []}, {ok, false}, {ok, [alpha]}, {ok, true}], Reads()),
        Parent = self(),
        Remover = spawn_link(fun() ->
            ok = beamtalk_class_removal:mark('BT0162RegC'),
            Parent ! {marked, self()},
            %% sleep: bounded, under EUnit's 5 s case timeout, so a failed case still ends.
            receive
                go -> ok
            after 4000 -> ok
            end,
            Parent ! {removed, self(), remove('BT0162RegC')}
        end),
        receive
            {marked, Remover} -> ok
        after 4000 -> error(not_marked)
        end,
        During =
            try
                Reads()
            after
                Remover ! go
            end,
        ?assertEqual([{ok, []}, {ok, []}, {ok, false}, {ok, [alpha]}, {ok, true}], During),
        ?assertEqual(ok, await_answer(removed, Remover)),
        ?assertEqual(lists:duplicate(5, class_not_found), Reads())
    end).

%% A rename whose registrar is killed took effect as a whole or not at all: killed before the row
%% of the new name is there, it has changed nothing and can be made again; killed after it, the
%% next registrar has finished it. The model expected the second answer for both. Shrunk from the
%% sequential soak, seed `11,22,33`, case 1051, and the parallel one, case 74.
rename_with_a_killed_registrar_is_whole_or_nothing_test_() ->
    [
        {
            atom_to_list(Point),
            a_case(fun() ->
                ok = define('BT0162RegD', [alpha]),
                ?assertEqual(
                    registrar_down, rename_interrupted('BT0162RegD', 'BT0162RegE', Point)
                ),
                There = [lookup(Name) || Name <- ?FREE],
                ?assertEqual(Expected, There),
                [Holder] = [Name || {Name, true} <- lists:zip(?FREE, There)],
                ?assert(responds(Holder, alpha)),
                ?assertEqual(ok, redefine(Holder, [beta])),
                ?assertEqual(Again, rename('BT0162RegD', 'BT0162RegE')),
                ?assert(responds('BT0162RegE', beta))
            end)
        }
     || {Point, Expected, Again} <- [
            {before_row, [true, false], ok}, {after_row, [false, true], not_renamed}
        ]
    ].

%% While a class is renamed a reader finds it under both names; when the rename has answered, only
%% under the new one.
renamed_class_has_both_names_until_the_rename_answers_test_() ->
    a_case([beamtalk_class_registry], fun() ->
        ok = define('BT0162RegE', [alpha]),
        ?assertEqual([true, true], during_rename(fun() -> [lookup(N) || N <- ?FREE] end)),
        ?assertEqual([true, false], [lookup(N) || N <- ['BT0162RegD', 'BT0162RegE']])
    end).

%% Shrunk from the parallel soak, seed `77,88,99`, case 7635 (BT-7073): the registrar is killed
%% between the two rows, and the reader finds both names until the next registrar has finished.
reader_of_both_names_during_an_interrupted_rename_test_() ->
    Prefix = [
        {define, ['BT0162RegC', [alpha, beta, gamma]]},
        {define, ['BT0162RegD', [alpha]]},
        {rename, ['BT0162RegD', 'BT0162RegE']},
        {resolve, ['BT0162RegC']}
    ],
    Reader = [
        {construct_held, [{var, 4}]}, {resolve, ['BT0162RegD']}, {resolve, ['BT0162RegE']}
    ],
    Renamer = [{rename_interrupted, ['BT0162RegE', 'BT0162RegD', after_row]}],
    judged_ok({commands(1, Prefix), [commands(5, Reader), commands(8, Renamer)]}).

commands(First, Calls) ->
    [
        {set, {var, N}, {call, ?MODULE, F, A}}
     || {N, {F, A}} <- lists:enumerate(First, Calls)
    ].

%% Shrunk from the parallel soak, seed `77,88,99`, case 12418 (BT-7070): the registrar was killed
%% right after a reader had seen the row of a redefinition, before its publish had ended.
redefinition_seen_before_a_kill_took_effect_test_() ->
    Prefix = [{define, ['BT0162RegE', [beta, gamma]]}],
    Kills = [
        {rename, ['BT0162RegE', 'BT0162RegD']},
        {row, ['BT0162RegD']},
        {kill_registrar, []},
        {rename, ['BT0162RegD', 'BT0162RegE']}
    ],
    Writer = [{redefine, ['BT0162RegD', [beta]]}],
    judged_ok({commands(1, Prefix), [commands(2, Kills), commands(6, Writer)]}).

judged_ok(Case) ->
    {setup, fun setup/0, fun teardown/1, fun() ->
        {Result, _} = ?M:run_parallel(?MODULE, Case),
        ?assertEqual(ok, Result)
    end}.

%% What the parallel property says of a reader beside a rename of `D` to `E`, which runs from 10
%% to 20: `{Command, Answer, Called, Returned}` in turn.
judged_readers_of_a_rename_test_() ->
    [
        {Title, fun() -> ?assertEqual(Expected, judge_beside_rename(Rename, Reads)) end}
     || {_, _} = Rename <- [
            {{rename, ['BT0162RegD', 'BT0162RegE']}, ok},
            {{rename_interrupted, ['BT0162RegD', 'BT0162RegE', after_row]}, registrar_down}
        ],
        {Title, Expected, Reads} <- [
            {"both names during the rename", ok, [found(e, 11, 12), found(d, 13, 14)]},
            {"the old name, then the new one", ok, [found(d, 11, 12), found(e, 13, 14)]},
            {"only the new name after it", ok, [missing(d, 21, 22), found(e, 23, 24)]},
            {"both names after it", no_possible_interleaving, [
                missing(d, 21, 22), found(d, 23, 24)
            ]},
            {"the old name after it", no_real_time_order, [found(d, 21, 22)]},
            {"the old name stays", no_real_time_order, [found(e, 11, 12), found(d, 21, 22)]},
            {"neither name, new one first", no_possible_interleaving, [
                found(e, 11, 12), missing(e, 13, 14)
            ]},
            {"neither name, old one first", no_possible_interleaving, [
                missing(d, 11, 12), missing(e, 13, 14)
            ]},
            {"both names before it", no_real_time_order, [found(e, 1, 2), found(d, 3, 4)]},
            {"a write between the two names", no_possible_interleaving, [
                found(e, 11, 12),
                {{redefine, ['BT0162RegD', [beta]]}, ok, 13, 14},
                found(d, 15, 16)
            ]},
            {"a patch, which its caller writes, between the two names", ok, [
                found(e, 11, 12),
                {{patch, ['BT0162RegA', alpha]}, ok, 13, 14},
                found(d, 15, 16)
            ]}
        ]
    ].

%% Without a rename beside it a reader finds one name.
judged_reader_without_a_rename_finds_one_name_test() ->
    ?assertEqual(
        no_possible_interleaving, judge_beside([], [found(d, 11, 12), found(e, 13, 14)])
    ).

found(Name, Called, Returned) -> {{lookup, [free(Name)]}, true, Called, Returned}.
missing(Name, Called, Returned) -> {{lookup, [free(Name)]}, false, Called, Returned}.

free(d) -> 'BT0162RegD';
free(e) -> 'BT0162RegE'.

judge_beside_rename({Rename, Answer}, Reads) ->
    judge_beside([{Rename, Answer, 10, 20}], Reads).

judge_beside(Writes, Reads) ->
    Defined = lists:foldl(
        fun(Name, S) -> next_state(S, ok, {call, ?MODULE, define, [Name, [alpha]]}) end,
        initial_state(),
        ['BT0162RegA', 'BT0162RegD']
    ),
    Run = fun(First, Ops) ->
        [
            {{set, {var, N}, {call, ?MODULE, F, A}}, R, Called, Returned, Called, Returned}
         || {N, {{F, A}, R, Called, Returned}} <- lists:enumerate(First, Ops)
        ]
    end,
    {Result, _} = ?M:judge(?MODULE, Defined, [], [Run(1, Writes), Run(100, Reads)]),
    Result.

%% A removal refuses constructors before it drops the row. Shrunk from the parallel soak, seed
%% `11,22,33`, case 2142.
constructor_during_a_removal_finds_no_class_test_() ->
    a_case(fun() ->
        ok = define('BT0162RegA', [gamma]),
        ok = beamtalk_class_removal:mark('BT0162RegA'),
        ?assertEqual(being_removed, construct('BT0162RegA')),
        ?assert(lookup('BT0162RegA')),
        ok = beamtalk_class_removal:unmark('BT0162RegA'),
        ?assert(is_made(construct('BT0162RegA')))
    end).

%% A define ends the rename away from its name for good, also when the new class is removed at
%% once: a class object held under the name does not go back to the renamed class.
held_object_does_not_follow_a_rename_past_a_define_test_() ->
    a_case(fun() ->
        ok = define('BT0162RegE', [alpha, beta]),
        Held = resolve('BT0162RegE'),
        ok = rename('BT0162RegE', 'BT0162RegD'),
        ok = define('BT0162RegE', [alpha]),
        ok = remove('BT0162RegE'),
        ?assertEqual(class_not_found, class_includes(Held, beta))
    end).

a_case(Fun) -> a_case([], Fun).

%% `a_case/1` with `Mods` mocked, passing through, for the whole case. Installing and
%% removing a mock of `beamtalk_class_registry` recompiles 2,100 lines each time (0.7 s in all),
%% so it is done here, outside the 5 s limit of a case, and never in one (BT-6810). A case
%% sets its expectations and takes them back with `unmock/3`. The mocks are removed also when
%% the case was killed at its limit: one left behind fails every later case that mocks it.
a_case(Mods, Fun) ->
    {setup,
        fun() ->
            Fixture = setup(),
            lists:foreach(fun(Mod) -> ok = meck:new(Mod, [passthrough, no_link]) end, Mods),
            Fixture
        end,
        fun(Fixture) ->
            lists:foreach(fun meck:unload/1, Mods),
            teardown(Fixture)
        end,
        fun() -> around_case(Fun) end}.

%% `Mod:Fun/Arity` runs the original again.
unmock(Mod, Fun, Arity) ->
    ok = meck:expect(Mod, Fun, Arity, meck:passthrough()).

%% The fixture's mock of `beamtalk_class_publish` keeps no call history (BT-6507): a soak
%% runs 20,000 cases per property on one fixture, and a history that grows with every
%% define made each case slower than the one before, until the soak outran its limit.
fixture_mock_keeps_no_history_test_() ->
    a_case(fun() ->
        ok = define('BT0162RegC', [alpha]),
        ok = redefine('BT0162RegC', [alpha, beta]),
        ?assertEqual([], meck:history(beamtalk_class_publish))
    end).

%% Only when BT_MODEL_CASES is set (the nightly run and `just test-models-soak`).
soak_test_() ->
    beamtalk_test_model:soak(?MODULE, fun setup/0, fun teardown/1).

%% The parallel property also checks real-time order (BT-6436).
real_time_order() -> true.

%% The sequential property runs on pull requests (ADR 0162, decision 4, stage 1 phase 3).
%% The parallel property never does.
pull_request_enabled() -> true.

%%% ===========================================================================
%%% Fixture
%%% ===========================================================================

setup() ->
    beamtalk_test_boot:registry(),
    ?EFFECTS = ets:new(?EFFECTS, [named_table, public, set]),
    StopOwners = beamtalk_test_boot:constructor_owners(),
    Registrar = supervise_registrar(),
    maps:foreach(
        fun(Name, Mod) ->
            stub_module(Name, Mod)
        end,
        ?MODS
    ),
    %% `no_history` (BT-6507): nothing reads the mock's call history, and the fixture lives
    %% for a whole soak property. With history, every define appends to the mock process's
    %% heap, so a case got slower the more cases had run before it: 1.6 ms a case at the
    %% start and 9.7 ms after 8,000 (116 MB of history), and 20,000 cases per property
    %% outran the soak's 900 s per-module limit.
    ok = meck:new(beamtalk_class_publish, [passthrough, no_history]),
    ok = meck:expect(beamtalk_class_publish, register_xref, fun(N, X) ->
        ok = take_park(register_xref, N),
        meck:passthrough([N, X])
    end),
    ok = meck:expect(beamtalk_class_publish, publish_class, fun(Mode, View, Meta, C, X) ->
        ok = take_park(publish_class, maps:get(name, View)),
        Write = write_of(View),
        ok = take_registrar_kill(Write, before_row),
        ok = whole_publish(fun() ->
            ok = meck:passthrough([Mode, View, Meta, C, X]),
            note_effect(Write)
        end),
        take_registrar_kill(Write, after_row)
    end),
    ok = meck:expect(beamtalk_class_publish, publish_reflection, fun(View) ->
        whole_publish(fun() ->
            ok = meck:passthrough([View]),
            note_effect({doc, maps:get(doc, View)})
        end)
    end),
    %% A static send installs a call target only once the runtime is ready (BT-3676); a node
    %% that has not started the runtime is not, so the fixture marks it and puts it back.
    Ready = beamtalk_class_shadow_flags:is_ready(),
    ok = beamtalk_class_shadow_flags:mark_ready(),
    reset(),
    #{
        registrar => Registrar,
        ready => Ready,
        stop_owners => StopOwners
    }.

%% The registrar runs under a supervisor of the fixture's own, which restarts it however often
%% it is killed: `beamtalk_runtime_sup` allows five restarts in ten seconds, and would take the
%% runtime down with it. As in a running system, `beamtalk_runtime_sup` is a registered name
%% while the registrar is missing, so a request made then is refused, and is not run by its
%% caller beside the next registrar.
supervise_registrar() ->
    Was =
        case {whereis(beamtalk_runtime_sup), whereis(beamtalk_class_registrar)} of
            {undefined, undefined} ->
                none;
            {undefined, Bare} ->
                ok = beamtalk_test_proc:stop(Bare),
                bare;
            {_Runtime, _} ->
                ok = supervisor:terminate_child(beamtalk_runtime_sup, beamtalk_class_registrar),
                child
        end,
    {ok, Sup} =
        case Was of
            child -> supervisor:start_link(?MODULE, registrar);
            _ -> supervisor:start_link({local, beamtalk_runtime_sup}, ?MODULE, registrar)
        end,
    ok = persistent_term:put({?MODULE, registrar_supervisor}, Sup),
    {Was, Sup}.

init(registrar) ->
    {ok,
        {#{strategy => one_for_one, intensity => 1000000, period => 1}, [
            #{
                id => beamtalk_class_registrar,
                start => {beamtalk_class_registrar, start_link, []}
            }
        ]}}.

%% The registrar that was there before is there again.
release_registrar({Was, Sup}) ->
    ok = beamtalk_test_proc:stop(Sup),
    case Was of
        none ->
            ok;
        bare ->
            _ = beamtalk_test_boot:ensure_server(beamtalk_class_registrar, [], #{unlink => true}),
            ok;
        child ->
            {ok, _} = supervisor:restart_child(beamtalk_runtime_sup, beamtalk_class_registrar),
            ok
    end.

%% A backed class's module: its meta, and a compiled `class_<sel>/1` per selector.
stub_module(Name, Mod) ->
    Sels = maps:get(Name, ?COMPILED),
    Meta = #{
        module_abi => beamtalk_module_abi:abi(),
        superclass => maps:get(Name, ?EDGES, nil),
        fields => [],
        method_info => maps:from_list([{S, #{arity => 0}} || S <- Sels]),
        class_method_info => maps:from_list([
            {?CONSTRUCTOR, #{arity => 1}} | [{S, #{arity => 0}} || S <- Sels]
        ]),
        process_bound_class_selectors => [new, spawn, ?CONSTRUCTOR]
    },
    Source = [
        io_lib:format("-module(~p).~n-export(['__beamtalk_meta'/0~s]).~n", [
            Mod, [io_lib:format(", 'class_~s'/1", [S]) || S <- Sels]
        ]),
        io_lib:format("-export(['class_~s'/2]).~n'class_~s'(_ClassSelf, _) -> ~p:make().~n", [
            ?CONSTRUCTOR, ?CONSTRUCTOR, ?MODULE
        ]),
        io_lib:format("'__beamtalk_meta'() -> ~0p.~n", [Meta]),
        [
            io_lib:format("'class_~s'(_ClassSelf) -> {ran, compiled, ~p, ~p}.~n", [S, Name, S])
         || S <- Sels
        ]
    ],
    ok = beamtalk_test_module:load(Mod, Source).

teardown(#{registrar := Registrar, ready := Ready, stop_owners := StopOwners}) ->
    reset(),
    case Ready of
        true -> ok;
        false -> _ = persistent_term:erase(beamtalk_class_shadow_ready)
    end,
    ok = meck:unload(beamtalk_class_publish),
    maps:foreach(fun(_, Mod) -> beamtalk_test_module:unload(Mod) end, ?MODS),
    ok = release_registrar(Registrar),
    ok = StopOwners(),
    true = ets:delete(?EFFECTS),
    ok.

%% Per case, by name (decision 2): no class of the pool, and nothing that one left.
reset() ->
    %% A case killed at its deadline (BT-6489) may have left a park armed.
    lists:foreach(fun disarm_parks/1, ?NAMES),
    true = ets:delete_all_objects(?EFFECTS),
    ok = await_registrar(),
    lists:foreach(fun reset_class/1, ?NAMES),
    nothing_left().

%% With every class of the pool gone, so is what they left behind: a constructor owner, a table
%% one of its constructors made, or the mark of a rename.
nothing_left() ->
    Left = fun() ->
        #{
            owners => [N || N <- ?NAMES, beamtalk_constructor_owner:owners(N) =/= []],
            tables => [T || T <- ets:all(), ets:info(T, name) =:= ?MADE],
            renames => beamtalk_class_registry:unfinished_renames(),
            classes => [N || N <- ?NAMES, beamtalk_class_registry:class_exists(N)],
            flags => [N || N <- ?NAMES, beamtalk_class_exists_flag:is_set(N)]
        }
    end,
    None = #{owners => [], tables => [], renames => [], classes => [], flags => []},
    try
        %% A removal tells an owner that a constructor started meanwhile to stop, and does not
        %% wait for it.
        beamtalk_test_wait:until(fun() -> Left() =:= None end)
    catch
        error:{wait_timeout, _} ->
            #{tables := Tables} = Found = Left(),
            Known = known_owners(Tables),
            %% The next case is not to fail for the same table.
            lists:foreach(fun beamtalk_ets_heir:drop/1, Tables),
            erlang:error({left_behind, Found, Known})
    end.

%% For the counterexample: who owns each table, and what the owners' registry says.
known_owners(Tables) ->
    #{
        table_owners => [{T, ets:info(T, owner), ets:info(T, heir)} || T <- Tables],
        ets_heir => whereis(beamtalk_ets_heir),
        %% There is none before the first constructor owner.
        registry => [
            Row
         || T <- [ets:whereis(beamtalk_constructor_owners)],
            T =/= undefined,
            Row <- ets:tab2list(T)
        ]
    }.

reset_class(Name) ->
    _ = beamtalk_class_registrar:remove(Name),
    ok.

%% Decision 2: `beamtalk_test_log:quietly/1` per case. The helper calls this around the
%% commands of one case, after `reset/0`. Reset again afterwards, so that a case answers for
%% what it leaves behind itself (`nothing_left/0`), and can be shrunk and replayed.
around_case(Fun) ->
    beamtalk_test_log:quietly(fun() ->
        Result = Fun(),
        ok = reset(),
        Result
    end).

%%% ===========================================================================
%%% Model
%%% ===========================================================================

backed(Name) -> maps:is_key(Name, ?MODS).

%% A module-backed class takes its selectors from its module (`update_class/2` and
%% `register/2` read `__beamtalk_meta/0`, not the `instance_methods` of the `ClassInfo`),
%% so a definition does not change them. Phase 0 measured this (ADR 0162 evidence).
sels_of(Name, Sels) ->
    maps:get(Name, ?COMPILED, Sels).

%% The free names are two of five: the chain and its backed classes keep most of the draws.
name() ->
    ?M:frequency([
        {6, ?M:elements(?NAMES -- ?FREE)},
        {4, free_name()}
    ]).
free_name() -> ?M:elements(?FREE).
sel() -> ?M:elements(?SELS).
sels() -> ?M:bind(?M:list(sel()), fun lists:usort/1).
via() -> ?M:elements([dynamic, static]).

initial_state() ->
    #{
        classes => #{},
        handles => [],
        hist => #{},
        renames => #{},
        patched => #{},
        docs => #{},
        made => [],
        renaming => none
    }.

command(S = #{handles := Handles, made := Made}) ->
    There = there(S),
    Readers = [
        {3, ?M:call(?MODULE, lookup, [There])},
        {2, ?M:call(?MODULE, responds, [There, sel()])},
        {2, ?M:call(?MODULE, method_at, [There, sel()])},
        {3, ?M:call(?MODULE, resolve, [There])},
        {3, ?M:call(?MODULE, send, [There, sel(), via()])},
        {2, ?M:call(?MODULE, patch, [There, sel()])},
        {3, ?M:call(?MODULE, row, [There])}
    ],
    MadeReaders =
        case Made of
            [] -> [];
            _ -> [{6, ?M:call(?MODULE, read_made, [?M:elements([T || {T, _} <- Made])])}]
        end,
    HeldReaders =
        case Handles of
            [] ->
                [];
            _ ->
                H = ?M:elements([Handle || {Handle, _} <- Handles]),
                [
                    {3, ?M:call(?MODULE, class_methods, [H])},
                    {3, ?M:call(?MODULE, class_local_methods, [H])},
                    {3, ?M:call(?MODULE, class_includes, [H, sel()])},
                    {4, ?M:call(?MODULE, send_held, [H, sel()])},
                    {2, ?M:call(?MODULE, construct_held, [H])}
                ]
        end,
    %% Only what the precondition allows: drawn from any two names, one rename in a hundred
    %% cases would pass it.
    Renames = [
        Command
     || O <- ?FREE,
        N <- ?FREE,
        precondition(S, {call, ?MODULE, rename, [O, N]}),
        Command <- [
            {3, ?M:call(?MODULE, rename, [O, N])},
            {3, ?M:call(?MODULE, rename_interrupted, [O, N, point()])}
        ]
    ],
    ?M:frequency(
        [
            {4, ?M:call(?MODULE, define, [name(), sels()])},
            {2, ?M:call(?MODULE, define_interrupted, [name(), sels(), point()])},
            {2, ?M:call(?MODULE, redefine, [There, sels()])},
            {2, ?M:call(?MODULE, remove, [There])},
            {1, ?M:call(?MODULE, set_doc, [There])},
            {1, ?M:call(?MODULE, kill_registrar, [])},
            {2, ?M:call(?MODULE, restore_rename, [free_name(), free_name()])},
            {3, ?M:call(?MODULE, construct, [There])},
            {1, ?M:call(?MODULE, kill_owner, [There])}
        ] ++ Renames ++ Readers ++ HeldReaders ++ MadeReaders
    ).

%% A name to use, more often than not one that has a class.
there(#{classes := C}) ->
    case maps:keys(C) of
        [] -> name();
        Names -> ?M:frequency([{2, ?M:elements(Names)}, {1, name()}])
    end.

%% Where the registrar is killed: right before the write of the row, or right after it.
point() -> ?M:elements([before_row, after_row]).

precondition(S, {call, M, rename_interrupted, [O, N, _Point]}) ->
    precondition(S, {call, M, rename, [O, N]});
precondition(#{made := Made}, {call, _, read_made, [T]}) ->
    lists:keymember(T, 1, Made);
precondition(S, {call, _, rename, [O, N]}) ->
    O =/= N andalso moves(S, O, N);
precondition(#{handles := Handles}, {call, _, F, [H | _]}) when
    F =:= class_methods;
    F =:= class_local_methods;
    F =:= class_includes;
    F =:= send_held;
    F =:= construct_held
->
    lists:keymember(H, 1, Handles);
precondition(_, _) ->
    true.

next_state(S, R, Call) ->
    Step = effect_of(S, Call),
    note_history(S, note_made(S, Step, note_docs(S, Step, next_state_up(S, R, Step)))).

%% The first instant of a rename, for the parallel property: the class has both names
%% (`beamtalk_class_registrar:move_class/2` drops the old row last).
midway(S = #{classes := C, docs := Docs}, _R, Call) ->
    case renames(S, Call) of
        {O, N} ->
            Both = S#{
                classes := C#{N => maps:get(O, C)},
                docs := Docs#{N => maps:get(O, Docs)},
                renaming := {O, N}
            },
            {midway, note_history(S, Both)};
        none ->
            at_once
    end.

%% The second instant of a rename: the old name goes.
finish(S = #{classes := C, docs := Docs, renaming := {_O, N}}, R, Call) ->
    Before = S#{classes := maps:remove(N, C), docs := maps:remove(N, Docs), renaming := none},
    next_state(Before, R, Call).

%% The names of the rename that `Call` makes, if it makes one.
renames(S, Call) ->
    case effect_of(S, Call) of
        {call, _, rename, [O, N]} ->
            case moves(S, O, N) of
                true -> {O, N};
                false -> none
            end;
        _ ->
            none
    end.

%% What an interrupted write does. The row is one insert, so a definition whose registrar is
%% killed before it has done nothing, and one whose registrar is killed after it is a
%% definition. The same holds for a rename and the row of the new name: with that row there,
%% the next registrar finishes the rename.
effect_of(_S, {call, M, _Interrupted, [_, _, before_row]}) ->
    {call, M, no_effect, []};
effect_of(_S, {call, M, define_interrupted, [N, Sels, after_row]}) ->
    {call, M, define, [N, Sels]};
effect_of(_S, {call, M, rename_interrupted, [O, N, after_row]}) ->
    {call, M, rename, [O, N]};
effect_of(_S, Call) ->
    Call.

%% The class doc: the one of the last definition, or the last edit. It is in the class's row
%% beside the selectors, so the two are read together (`row/1`).
note_docs(Old, Step, S = #{docs := Docs, classes := C}) ->
    New =
        case Step of
            {call, _, define, [N, Sels]} ->
                Docs#{N => {defined, Sels}};
            {call, _, redefine, [N, Sels]} when is_map_key(N, C) ->
                Docs#{N => {defined, Sels}};
            {call, _, set_doc, [N]} when is_map_key(N, C) ->
                Docs#{N => edited};
            {call, _, rename, [O, N]} when is_map_key(N, C), is_map_key(O, Docs) ->
                case moves(Old, O, N) of
                    true -> Docs#{N => maps:get(O, Docs)};
                    false -> Docs
                end;
            _ ->
                Docs
        end,
    S#{docs := maps:with(maps:keys(C), New)}.

%% The tables the constructors of each class made: `{Made, Class}`, `gone` once the class was
%% removed. A kill of the owner does not take them.
note_made(Old, Step, S = #{made := Made}) ->
    Relabel = fun(From, To) ->
        S#{
            made := [
                {T,
                    case N of
                        From -> To;
                        _ -> N
                    end}
             || {T, N} <- Made
            ]
        }
    end,
    case Step of
        {call, _, remove, [N]} ->
            Relabel(N, gone);
        {call, _, rename, [O, N]} ->
            case moves(Old, O, N) of
                true -> Relabel(O, N);
                false -> S
            end;
        _ ->
            S
    end.

%% Whether a rename of `O` to `N` takes effect. Not in a parallel run where the class or the
%% target is not as it was generated.
moves(#{classes := C}, O, N) ->
    is_map_key(O, C) andalso not is_map_key(N, C).

%% Whether the old name `O` can lead to `N`: no class has the one, and one has the other.
is_restored(#{classes := C}, O, N) ->
    is_map_key(N, C) andalso not is_map_key(O, C).

%% What each class has held so far in the case (`hist`), absent as `[]`: a read that
%% spans several classes may answer from different instants, so the parallel form checks
%% it against everything a class held (BT-6437), the sequential form against `classes`.
note_history(Old0, S = #{hist := Hist}) ->
    #{classes := Old} = Old0,
    #{classes := New} = S,
    S#{
        hist := lists:foldl(
            fun(N, H) ->
                Now = maps:get(N, New, []),
                case maps:get(N, Old, []) =:= Now of
                    true -> H;
                    false -> H#{N => lists:usort([Now | maps:get(N, H, [[]])])}
                end
            end,
            Hist,
            ?NAMES
        )
    }.

next_state_up(
    S = #{classes := C, patched := P, renames := Rn}, _R, {call, _, define, [N, Sels]}
) ->
    %% A class that takes the name ends the record that leaves it (`forget_renames_from/1`).
    S#{
        classes := C#{N => sels_of(N, Sels)},
        patched := maps:remove(N, P),
        renames := maps:remove(N, Rn)
    };
next_state_up(S = #{classes := C, renames := Rn}, _R, {call, _, rename, [O, N]}) ->
    case moves(S, O, N) of
        true ->
            %% The registrar's order: the new name registers (dropping the record that
            %% leaves it), then the records that lead to the old name move on, and the
            %% old name leads to the new one.
            Moved = maps:map(
                fun
                    (_, T) when T =:= O -> N;
                    (_, T) -> T
                end,
                maps:remove(N, Rn)
            ),
            S#{classes := maps:remove(O, C#{N => maps:get(O, C)}), renames := Moved#{O => N}};
        false ->
            S
    end;
next_state_up(S = #{renames := Rn}, _R, {call, _, restore_rename, [O, N]}) ->
    case is_restored(S, O, N) of
        true ->
            %% No record can lead to `O`: no class has it (`remove`), or a rename moved them on.
            S#{renames := (maps:remove(N, Rn))#{O => N}};
        false ->
            S
    end;
next_state_up(S = #{classes := C, patched := P}, _R, {call, _, redefine, [N, Sels]}) ->
    case C of
        #{N := _} ->
            S#{
                classes := C#{N => sels_of(N, Sels)},
                patched := maps:remove(N, P)
            };
        _ ->
            S
    end;
%% The patch is not among the methods that the registrar keeps with the row
%% (`beamtalk_test_class_row:install_class_fun/3`), and an edit writes the row with those.
next_state_up(S = #{patched := P}, _R, {call, _, set_doc, [N]}) ->
    S#{patched := maps:remove(N, P)};
next_state_up(S = #{classes := C, patched := P}, _R, {call, _, patch, [N, Sel]}) ->
    case patchable(S, N, Sel) of
        true -> S#{patched := P#{N => lists:usort([Sel | maps:get(N, P, [])])}};
        false -> S#{classes := C}
    end;
next_state_up(S = #{classes := C, patched := P, renames := Rn}, _R, {call, _, remove, [N]}) ->
    %% A removal forgets the records that lead to the name (`forget_renames_to/1`).
    S#{
        renames := maps:filter(fun(_, T) -> T =/= N end, Rn),
        patched := maps:remove(N, P),
        classes := maps:remove(N, C)
    };
next_state_up(S = #{classes := C, handles := Hs}, R, {call, _, resolve, [N]}) ->
    case C of
        #{N := _} -> S#{handles := [{R, N} | Hs]};
        _ -> S
    end;
next_state_up(S = #{classes := C, made := Made}, R, {call, _, construct, [N]}) ->
    case is_map_key(N, C) of
        true -> S#{made := [{R, N} | Made]};
        false -> S
    end;
next_state_up(S, R, {call, M, construct_held, [H]}) ->
    next_state_up(S, R, {call, M, construct, [sent_name(S, H)]});
next_state_up(S, _R, _Call) ->
    S.

%% Between the two instants of a rename: the registrar makes one write at a time, so nothing
%% that writes a class through it comes in between. `patch` writes from its caller (BT-6441), so
%% it may.
postcondition(S = #{renaming := {_, _}}, {call, _, patch, _} = Call, R) ->
    postcondition(S#{renaming := none}, Call, R);
postcondition(S = #{renaming := {_, _}}, Call, R) ->
    Both = S#{renaming := none},
    Written = fun(State) -> maps:with([classes, docs, patched, renames], State) end,
    postcondition(Both, Call, R) andalso
        Written(next_state(Both, R, Call)) =:= Written(Both);
postcondition(_S, {call, _, define, _}, R) ->
    R =:= ok;
postcondition(#{classes := C}, {call, _, redefine, [N, _]}, R) ->
    case C of
        #{N := _} -> R =:= ok;
        _ -> R =:= not_found
    end;
postcondition(S, {call, _, rename, [O, N]}, R) ->
    case moves(S, O, N) of
        true -> R =:= ok;
        false -> R =:= not_renamed
    end;
postcondition(S, {call, _, restore_rename, [O, N]}, R) ->
    case is_restored(S, O, N) of
        true -> R =:= ok;
        false -> R =:= not_recorded
    end;
%% A write that was running when the registrar died answers a structured error, whether or not
%% it took effect.
postcondition(S, {call, _, rename_interrupted, [O, N, _Point]}, R) ->
    case moves(S, O, N) of
        true -> R =:= registrar_down;
        false -> R =:= not_renamed
    end;
postcondition(_S, {call, _, define_interrupted, _}, R) ->
    R =:= registrar_down;
postcondition(_S, {call, _, kill_registrar, []}, R) ->
    R =:= ok;
postcondition(#{classes := C}, {call, _, set_doc, [N]}, R) ->
    case C of
        #{N := _} -> R =:= ok;
        _ -> R =:= not_found
    end;
postcondition(S, {call, _, row, [N]}, R) ->
    row_is(S, N, R);
%% The class the send went to moved on while it was under way (`moved_on/3`).
postcondition(_S, {call, _, F, _}, moved_on) when
    F =:= send; F =:= construct; F =:= send_held; F =:= construct_held
->
    ?M:concurrent();
postcondition(#{classes := C}, {call, _, construct, [N]}, R) ->
    case C of
        #{N := _} ->
            is_made(R) orelse
                ((R =:= owner_killed orelse R =:= being_removed) andalso ?M:concurrent());
        _ ->
            R =:= class_not_found orelse (R =:= being_removed andalso ?M:concurrent())
    end;
%% A `resolve` that raced a removal in a parallel run holds no class object.
postcondition(_S, {call, _, F, [H | _]}, unresolved) when F =:= send_held; F =:= construct_held ->
    H =:= undefined;
postcondition(S, {call, M, construct_held, [H]}, R) ->
    postcondition(S, {call, M, construct, [sent_name(S, H)]}, R);
postcondition(S, {call, _, send_held, [H, Sel]}, R) ->
    sent(S, sent_name(S, H), Sel, R);
postcondition(_S, {call, _, kill_owner, _}, R) ->
    R =:= ok;
postcondition(#{made := Made}, {call, _, read_made, [T]}, R) ->
    case lists:keyfind(T, 1, Made) of
        _ when R =:= unresolved -> not is_made(T);
        %% The row goes first and the owner's tables next: a removal is not one step for a
        %% reader that overlaps it. `nothing_left/0` finds a table that stays.
        {_, gone} -> R =:= gone orelse (R =:= kept andalso ?M:concurrent());
        {_, _Class} -> R =:= kept
    end;
postcondition(_S, {call, _, remove, _}, R) ->
    R =:= ok;
postcondition(#{classes := C}, {call, _, lookup, [N]}, R) ->
    R =:= is_map_key(N, C);
postcondition(S = #{classes := C}, {call, _, responds, [N, Sel]}, R) ->
    R =:= understands(C, N, Sel) orelse spans_instants(S, N, Sel, R);
postcondition(S = #{classes := C}, {call, _, method_at, [N, Sel]}, R) ->
    Now =
        case C of
            #{N := _} -> {ok, understands(C, N, Sel)};
            _ -> not_found
        end,
    R =:= Now orelse
        (is_tuple(R) andalso element(1, R) =:= ok andalso
            spans_instants(S, N, Sel, element(2, R)));
postcondition(#{classes := C}, {call, _, resolve, [N]}, R) ->
    (R =/= undefined) =:= is_map_key(N, C);
postcondition(S, {call, _, send, [N, Sel, _Via]}, R) ->
    sent(S, N, Sel, R);
postcondition(S, {call, _, patch, [N, Sel]}, R) ->
    R =:=
        case patchable(S, N, Sel) of
            true -> ok;
            false -> skipped
        end;
postcondition(S, {call, _, class_methods, [H]}, R) ->
    held_all(S, H, R);
postcondition(S, {call, _, class_local_methods, [H]}, R) ->
    held(S, H, fun(Sels) -> {ok, Sels} end, R);
postcondition(S, {call, _, class_includes, [H, Sel]}, R) ->
    held(S, H, fun(Sels) -> {ok, lists:member(Sel, Sels)} end, R).

%% One read of the row: the selectors and the doc of one definition, or of the edit after it
%% (`row/1` answers `torn` for a row whose own facts disagree).
row_is(#{classes := C, docs := Docs}, N, R) ->
    R =:=
        case C of
            #{N := Sels} -> {row, Sels, maps:get(N, Docs)};
            _ -> not_found
        end.

is_made({made, _Table, _Key}) -> true;
is_made(_) -> false.

%% A class object stands for its class name (BT-6432): every read
%% through it resolves the name and answers for whichever class holds it now, or raises
%% the structured `class_not_found` when none does (BT-6466), and never
%% exits. A `resolve` that raced a removal in a parallel
%% run holds no class object (`undefined`): there is nothing to read (`unresolved`).
held(_S, _H, _Answer, unresolved) ->
    true;
held(S = #{classes := C}, H, Answer, R) ->
    R =:=
        case maps:find(held_name(S, H), C) of
            {ok, Sels} -> Answer(Sels);
            error -> class_not_found
        end.

%% The name a send to the class object `H` of an earlier `resolve` goes to: the name it holds.
sent_name(#{handles := Hs}, H) ->
    {H, Held} = lists:keyfind(H, 1, Hs),
    Held.

%% The name of the class that a read through the class object `H` answers for.
held_name(S = #{handles := Hs}, H) ->
    {H, Held} = lists:keyfind(H, 1, Hs),
    current_name(S, Held).

%% The name a class object that holds `Held` stands for (`beamtalk_class_registry:current_name/1`):
%% the held name when a class holds it, else the rename
%% record, followed hop by hop. A chain that ends at no class leaves a name nothing holds,
%% which reads empty.
current_name(#{classes := C, renames := Rn}, Held) ->
    current_name(C, Rn, Held, Held, length(?NAMES) + 1).

current_name(_C, _Rn, Name, _Held, 0) ->
    Name;
current_name(C, Rn, Name, Held, Left) ->
    case maps:is_key(Name, C) of
        true ->
            Name;
        false ->
            case Rn of
                #{Name := Next} when Next =/= Held -> current_name(C, Rn, Next, Held, Left - 1);
                _ -> Name
            end
    end.

%% The selectors a read of `N` and its ancestors can see, as `Sel`'s answer (BT-6437): the
%% walk goes from `N` up the superclass edges and stops at the first class that is not
%% there (`walk_step/5` ends the walk with what it has).
understands(C, N, Sel) ->
    case C of
        #{N := Sels} ->
            case lists:member(Sel, Sels) of
                true ->
                    true;
                false ->
                    case ?EDGES of
                        #{N := Up} -> understands(C, Up, Sel);
                        _ -> false
                    end
            end;
        _ ->
            false
    end.

%% The selectors of `N` and its ancestors.
chain_sels(C, N) ->
    case C of
        #{N := Sels} ->
            case ?EDGES of
                #{N := Up} -> lists:usort(Sels ++ chain_sels(C, Up));
                _ -> Sels
            end;
        _ ->
            []
    end.

%% The contract (ADR 0162): a read that spans several classes is linearizable per step,
%% not a snapshot of the hierarchy. A step may see a class before a concurrent change and
%% the next step an ancestor after another, so the answer can match no single instant.
%% Per step: `true` needs a class on the chain that held `Sel` at some point of the case,
%% and `false` needs every class on the chain to have lacked it at some point. The check
%% applies only while a parallel run is judged (`beamtalk_test_model:concurrent/0`); a
%% sequential case, where no command overlaps another, has to match the state exactly.
spans_instants(#{hist := Hist, classes := C}, N, Sel, R) ->
    beamtalk_test_model:concurrent() andalso
        begin
            Chain = chain_names(N),
            Held = fun(K) ->
                [Sels || Sels <- [maps:get(K, C, []) | maps:get(K, Hist, [[]])]]
            end,
            case R of
                true ->
                    lists:any(
                        fun(K) -> lists:any(fun(L) -> lists:member(Sel, L) end, Held(K)) end, Chain
                    );
                false ->
                    lists:all(
                        fun(K) -> lists:any(fun(L) -> not lists:member(Sel, L) end, Held(K)) end,
                        Chain
                    );
                _ ->
                    false
            end
        end.

chain_names(N) ->
    case ?EDGES of
        #{N := Up} -> [N | chain_names(Up)];
        _ -> [N]
    end.

%% `allMethods` through a class object: the union over the chain, read by name at each
%% step. Exact against the state, or (parallel) a subset of everything the chain held.
held_all(_S, _H, unresolved) ->
    true;
held_all(S = #{hist := Hist, classes := C}, H, R) ->
    N = held_name(S, H),
    case C of
        #{N := _} -> R =:= {ok, chain_sels(C, N)} orelse held_all_spans(R, C, N, Hist);
        %% No class holds the name: the structured `class_not_found` (BT-6466, BT-6491).
        _ -> R =:= class_not_found
    end.

held_all_spans(R, C, N, Hist) ->
    beamtalk_test_model:concurrent() andalso
        case R of
            {ok, Got} ->
                Ever = lists:usort(
                    lists:append([
                        lists:append(maps:get(K, Hist, [[]]) ++ [maps:get(K, C, [])])
                     || K <- chain_names(N)
                    ])
                ),
                (Got -- Ever) =:= [];
            _ ->
                false
        end.

%% A message sent to the class (BT-6441): the dispatch path answers what the class holds
%% now, looked up along the superclass edges (`?EDGES`, BT-6437) from the receiver up, as the
%% class-side walk does, stopping at a class that is not there. The first class on the chain
%% that holds the selector runs it: a backed class's compiled `class_<sel>/1`, an unbacked
%% class's runtime fun (`class_methods` of the `ClassInfo`, which is what a `ClassBuilder`
%% installs), or a `patch/2` fun that shadows the compiled one. No class holds it:
%% `does_not_understand`. No class holds the name: `class_not_found`. It never runs a method
%% the class dropped, or a removed class's: that is what a stale shadow flag or static-call
%% map shows as. A send that spans classes is linearizable per step,
%% as the other chain reads are (`sent_spans/4`).
sent(S = #{classes := C, patched := P}, N, Sel, R) ->
    Now =
        case C of
            #{N := _} -> sent_answer(C, P, N, Sel);
            _ -> class_not_found
        end,
    R =:= Now orelse sent_spans(S, N, Sel, R).

sent_answer(C, P, K, Sel) ->
    case C of
        #{K := Sels} ->
            case lists:member(Sel, Sels) of
                true -> ran(K, Sels, Sel, lists:member(Sel, maps:get(K, P, [])));
                false -> sent_up(C, P, K, Sel)
            end;
        _ ->
            does_not_understand
    end.

sent_up(C, P, K, Sel) ->
    case ?EDGES of
        #{K := Up} -> sent_answer(C, P, Up, Sel);
        _ -> does_not_understand
    end.

ran(K, _Sels, Sel, true) -> {ran, patched, K, Sel};
ran(K, _Sels, Sel, false) when is_map_key(K, ?MODS) -> {ran, compiled, K, Sel};
ran(K, Sels, _Sel, false) -> {ran, fun_, fun_tag(K), Sels}.

%% The name a runtime fun answers with. A free class keeps its fun across a rename, so its answer
%% names the pool, not the name it was defined under (BT-6486).
fun_tag(Name) ->
    case lists:member(Name, ?FREE) of
        true -> free;
        false -> Name
    end.

%% While a parallel run is judged: a step may see a class before a concurrent change and the
%% next step an ancestor after another. A class on the chain ran it if it held the selector
%% (with these selectors, for a fun) at some point of the case; no class holds it if every
%% class on the chain lacked it at some point.
sent_spans(#{hist := Hist, classes := C}, N, Sel, R) ->
    beamtalk_test_model:concurrent() andalso
        begin
            Held = fun(K) -> [maps:get(K, C, []) | maps:get(K, Hist, [[]])] end,
            case R of
                does_not_understand ->
                    lists:all(
                        fun(K) -> lists:any(fun(L) -> not lists:member(Sel, L) end, Held(K)) end,
                        chain_names(N)
                    );
                {ran, fun_, Tag, Sels} ->
                    lists:any(
                        fun(K) ->
                            fun_tag(K) =:= Tag andalso lists:member(Sels, Held(K)) andalso
                                lists:member(Sel, Sels)
                        end,
                        chain_names(N)
                    );
                {ran, _, K, Sel} ->
                    lists:member(K, chain_names(N)) andalso
                        lists:any(fun(L) -> lists:member(Sel, L) end, Held(K));
                _ ->
                    false
            end
        end.

%% A compiled class-side method of a backed class that exists can be shadowed by a runtime fun.
patchable(#{classes := C}, N, Sel) ->
    backed(N) andalso lists:member(Sel, maps:get(N, C, [])).

%%% ===========================================================================
%%% The calls the commands make
%%% ===========================================================================

%% `ClassInfo` of a pool class. A backed class names its module, as the compiler does.
info(Name, Sels) ->
    Base = #{
        superclass => maps:get(Name, ?EDGES, none),
        instance_methods => maps:from_list([{S, #{arity => 0}} || S <- Sels]),
        %% An unbacked class's class-side methods are runtime funs that answer the
        %% selector set they were defined with, so a replaced one is told apart. A backed
        %% class takes its class-side methods from its module's meta, which wins.
        class_methods => maps:from_list([
            {S, #{block => Block, arity => Arity}}
         || {S, Block, Arity} <- [
                {?CONSTRUCTOR, fun(_ClassSelf, _) -> make() end, 2}
                | [{S, class_fun(Name, Sels), 1} || S <- Sels]
            ],
            not backed(Name)
        ]),
        %% The same definition once more, in other columns of the row (`row/1`). The number
        %% tells one write from another (`write_of/1`).
        fields => Sels,
        doc => doc(lists:join($,, [atom_to_binary(S) || S <- Sels]))
    },
    case maps:find(Name, ?MODS) of
        {ok, Mod} -> Base#{module => Mod};
        error -> Base
    end.

doc(Text) ->
    iolist_to_binary([Text, $#, beamtalk_test_unique:id()]).

class_fun(Name, Sels) ->
    fun(_ClassSelf) -> {ran, fun_, fun_tag(Name), Sels} end.

%%% ---------------------------------------------------------------------------
%%% Excluded sequences (ADR 0162, decision 6)
%%%
%%% A runtime bug or an undecided contract is filed as its own issue, and the sequence
%%% is not generated until it is settled. Two commands on one class name are kept apart
%%% by a named lock; only the pairs listed here are, so every other overlap still runs.
%%% ---------------------------------------------------------------------------

%% NOT A FINDING, a test-only writer (BT-6441): `patch` installs its fun through
%% `beamtalk_test_class_row:install_class_fun/3`, which writes the class-method funs table and
%% the `runtime_fun` flag from the caller, outside the registrar. The flag has one writer, the
%% registrar (`beamtalk_class_shadow_flags` moduledoc), so a second one racing a
%% `define`, `redefine` or `remove` is not a state the runtime reaches. `patch` is kept
%% apart from those three; it still overlaps every reader.
%% Lock `patch_write`: `patch`, `define`, `redefine` and `remove`.

%% BT-7070: a registrar killed between the row and the last step of the same publish leaves the
%% class half published, and the fixture has not noted that the write took effect. So
%% `kill_registrar` waits for a publish that is running (found by the parallel soak, seed
%% `77,88,99`, case 12418). It still kills the registrar at every other moment.
%% Lock `whole_publish`: `kill_registrar`, and each publish in the registrar.
whole_publish(Fun) ->
    {ok, Answer} = beamtalk_fifo_lock:with_lock({?MODULE, whole_publish}, infinity, Fun),
    Answer.

%% BT-6508: the harness's own lock wakes a waiter when it is released. `global:trans/3`
%% retried a held lock after a random sleep that doubles up to 8 s, so a command that met a
%% held lock could sleep for seconds after the release. A waiter on `beamtalk_fifo_lock` queues
%% and is woken (BT-3994); a holder that dies releases it, as with `global`.
patch_write(Name, Fun) ->
    {ok, Answer} = beamtalk_fifo_lock:with_lock({?MODULE, patch_write, Name}, infinity, Fun),
    Answer.

%% BT-6508: a command that meets a held harness lock waits in the lock's queue and is woken
%% by the release, never in a sleep that outlasts it (`patch_write/2`).
harness_lock_waiter_is_queued_test() ->
    Stop = beamtalk_test_boot:registry(),
    Name = 'BT0162RegLock',
    Parent = self(),
    Holder = spawn_link(fun() ->
        patch_write(Name, fun() ->
            Parent ! {held, self()},
            receive
                release -> ok
            end
        end)
    end),
    try
        receive
            {held, Holder} -> ok
        end,
        {Waiter, Ref} = spawn_monitor(fun() -> patch_write(Name, fun() -> ok end) end),
        ok = beamtalk_test_wait:until(
            fun() ->
                lists:member(Waiter, beamtalk_fifo_lock:queue({?MODULE, patch_write, Name}))
            end,
            1000
        ),
        Holder ! release,
        receive
            {'DOWN', Ref, process, Waiter, Reason} -> ?assertEqual(normal, Reason)
        end
    after
        Holder ! release,
        Stop()
    end.

%% What the class builder and a module's load do.
define(Name, Sels) ->
    patch_write(Name, fun() -> define_class(Name, info(Name, Sels)) end).

define_class(Name, Info) ->
    case write(doc_of(Info), fun() -> beamtalk_class_registrar:register(Name, Info) end) of
        {ok, Name} -> ok;
        took_effect -> ok;
        Other -> {register, Other}
    end.

doc_of(#{doc := Doc}) -> {doc, Doc}.

%%% ---------------------------------------------------------------------------
%%% A registrar that is killed
%%%
%%% A write that was waiting for the registrar, or running in it, answers
%%% `{error, {registrar_down, _}}` and may have taken effect. The commands ask the hooks in
%%% `setup/1` whether it did. If so the write is done, and what the next commands see is what
%%% the interrupted write and the next registrar have left. If not, it is made again, which is
%%% then the first time: a write that took effect twice would not be one step.
%%% ---------------------------------------------------------------------------

write(Write, Make) ->
    write(Write, Make, 100).

write(Write, Make, Left) when Left > 0 ->
    Answer = Make(),
    case is_registrar_down(Answer) of
        false ->
            Answer;
        true ->
            ok = await_registrar(),
            case has_effect(Write) of
                true -> took_effect;
                false -> write(Write, Make, Left - 1)
            end
    end.

is_registrar_down({error, {registrar_down, _}}) -> true;
is_registrar_down(_) -> false.

%% The write that publishes `View`: the rename that is running, or the definition with its doc.
write_of(#{name := New, doc := Doc}) ->
    Olds = [
        Old
     || Old <- ?FREE,
        lists:member(New, ?FREE),
        Old =/= New,
        beamtalk_class_registry:rename_in_flight(Old) orelse
            lists:keymember(Old, 1, beamtalk_class_registry:unfinished_renames())
    ],
    case Olds of
        [Old] -> {rename, Old, New};
        [] -> {doc, Doc}
    end.

note_effect(Write) ->
    true = ets:insert(?EFFECTS, {Write, done}),
    ok.

has_effect(Write) -> ets:member(?EFFECTS, Write).

arm_registrar_kill(Write, Point) ->
    true = ets:insert(?EFFECTS, {{kill, Write, Point}, armed}),
    ok.

disarm_registrar_kill(Write, Point) ->
    true = ets:delete(?EFFECTS, {kill, Write, Point}),
    ok.

%% Runs in the registrar, and kills it.
take_registrar_kill(Write, Point) ->
    case ets:take(?EFFECTS, {kill, Write, Point}) of
        [] -> ok;
        [_] -> exit(self(), kill)
    end.

%% The registrar answers again. Its supervisor is asked first: it has then handled the death.
await_registrar() ->
    case beamtalk_class_registrar:sync(1000) of
        ok ->
            ok;
        {error, _} ->
            _ = supervisor:which_children(registrar_supervisor()),
            beamtalk_test_wait:until(fun() -> beamtalk_class_registrar:sync(1000) =:= ok end)
    end.

registrar_supervisor() -> persistent_term:get({?MODULE, registrar_supervisor}).

kill_registrar() ->
    case whereis(beamtalk_class_registrar) of
        Pid when is_pid(Pid) ->
            ok = whole_publish(fun() -> beamtalk_test_proc:kill_and_wait(Pid) end);
        undefined ->
            ok
    end,
    await_registrar().

%% A definition whose registrar is killed right before, or right after, it writes the row.
define_interrupted(Name, Sels, Point) ->
    patch_write(Name, fun() ->
        Info = info(Name, Sels),
        interrupted(doc_of(Info), Point, fun() ->
            beamtalk_class_registrar:register(Name, Info)
        end)
    end).

%% The registrar can be killed by another command first, so the write is made until it has been
%% killed at `Point`. One interrupted write of its kind at a time: two that arm the same kill share
%% it, and the second is not interrupted (found by the parallel soak, seed `11,22,33`, case 9670).
interrupted(Write, Point, Make) ->
    Lock = {interrupting, Write},
    beamtalk_test_wait:until(fun() -> ets:insert_new(?EFFECTS, {Lock, self()}) end),
    try
        ok = arm_registrar_kill(Write, Point),
        interrupted(Write, Point, Make, 100)
    after
        true = ets:delete(?EFFECTS, Lock)
    end.

interrupted(Write, Point, Make, Left) when Left > 0 ->
    Answer = Make(),
    IsArmed = ets:member(?EFFECTS, {kill, Write, Point}),
    case is_registrar_down(Answer) of
        true when IsArmed ->
            %% Another command killed the registrar first. When the row is there all the same (the
            %% next registrar finishes a rename), the write was interrupted after it.
            ok = await_registrar(),
            case has_effect(Write) of
                true ->
                    ok = disarm_registrar_kill(Write, Point),
                    registrar_down;
                false ->
                    interrupted(Write, Point, Make, Left - 1)
            end;
        true ->
            ok = await_registrar(),
            registrar_down;
        false ->
            ok = disarm_registrar_kill(Write, Point),
            Answer
    end.

%% Park points (BT-6512): the next process that reaches `Point` for `Name` tells the caller
%% `{parked, Name, Pid}` and waits for `{release, Name}`. The points are calls the registrar
%% makes into `beamtalk_class_publish` (the hooks in `setup/1`): `publish_class` (a define or a
%% rename, before the row is there) and `register_xref` (a first
%% define, after the row is there and before it has answered).
park(Point, Name) ->
    persistent_term:put({?MODULE, park, Point, Name}, self()),
    ok.

take_park(Point, Name) ->
    case persistent_term:get({?MODULE, park, Point, Name}, none) of
        none ->
            ok;
        Waiter ->
            persistent_term:erase({?MODULE, park, Point, Name}),
            Waiter ! {parked, Name, self()},
            %% sleep: bounded, under EUnit's 5 s case timeout, so a case that fails before
            %% its release reports its own error and leaves no registrar parked.
            receive
                {release, Name} -> ok
            after 4000 -> ok
            end
    end.

disarm_parks(Name) ->
    [
        persistent_term:erase({?MODULE, park, P, Name})
     || P <- [register_xref, publish_class]
    ],
    ok.

redefine(Name, Sels) ->
    patch_write(Name, fun() -> redefine_class(Name, Sels) end).

redefine_class(Name, Sels) ->
    Info = info(Name, Sels),
    case write(doc_of(Info), fun() -> update(Name, Info) end) of
        {ok, _} -> ok;
        took_effect -> ok;
        not_found -> not_found;
        Other -> {update_class, Other}
    end.

update(Name, Info) ->
    unavailable(Name, beamtalk_object_class:update_class(Name, maps:remove(module, Info))).

%% The answer of a by-name write (`update_class/2`, `rename/2`) for a class that is not there.
unavailable(Name, {error, {class_not_found, Name}}) -> not_found;
unavailable(_Name, Answer) -> Answer.

%% `renameTo:` on a dynamic class (ADR 0114). An answer that
%% says the rename found no class, or no free target, has had no effect.
rename(Old, New) ->
    ok = forget_effect({rename, Old, New}),
    rename_answer(
        Old, New, write({rename, Old, New}, fun() -> beamtalk_object_class:rename(Old, New) end)
    ).

rename_answer(Old, New, Answer) ->
    case Answer of
        {ok, New} -> ok;
        took_effect -> ok;
        registrar_down -> registrar_down;
        {error, {already_registered, New}} -> not_renamed;
        Other -> rename_answer(unavailable(Old, Other))
    end.

%% Made again when another command kills the registrar: writing the record twice is writing it once.
restore_rename(Old, New) ->
    Answer = beamtalk_class_registrar:restore_rename(Old, New),
    case is_registrar_down(Answer) of
        true ->
            ok = await_registrar(),
            restore_rename(Old, New);
        false ->
            Answer
    end.

%% A rename whose registrar is killed right before, or right after, it writes the new row.
rename_interrupted(Old, New, Point) ->
    ok = forget_effect({rename, Old, New}),
    rename_answer(
        Old,
        New,
        interrupted({rename, Old, New}, Point, fun() ->
            beamtalk_object_class:rename(Old, New)
        end)
    ).

forget_effect(Write) ->
    true = ets:delete(?EFFECTS, Write),
    ok.

%% An answer that says the rename found no class has had no effect.
rename_answer(not_found) -> not_renamed;
rename_answer(Other) -> {rename, Other}.

remove(Name) ->
    patch_write(Name, fun() -> remove_class(Name) end).

%% The runtime's removal order. The mark first (BT-6427), and `row_dropped/1` once the row is
%% gone: this removal took effect (BT-6518).
remove_class(Name) ->
    ok = beamtalk_class_removal:mark(Name),
    try
        ok = beamtalk_constructor_owner:stop_all(Name),
        ok = drop_class(Name),
        beamtalk_class_removal:row_dropped(Name)
    after
        beamtalk_class_removal:unmark(Name)
    end.

drop_class(Name) ->
    Answer = beamtalk_class_registrar:remove(Name),
    case is_registrar_down(Answer) of
        true ->
            ok = await_registrar(),
            drop_class(Name);
        false when Answer =:= ok; Answer =:= gone ->
            ok
    end.

lookup(Name) ->
    beamtalk_class_registry:class_exists(Name).

%% A message sent to the class by the normal dispatch path (BT-6441). `dynamic` is
%% `beamtalk_message_dispatch:send/3`. `static` is what a compiled class-literal send does
%% (`keyed_static_send_doc`): the target in the class's static-call map, else the miss path
%% (`static_call_target/4`), else the dynamic send. A hit calls the compiled function
%% itself, so a stale map shows as an answer the class does not give.
send(Name, Sel, Via) ->
    answered(Name, fun() -> send_class(Name, Sel, Via) end).

send_class(Name, Sel, Via) ->
    Obj = beamtalk_class_object:new(Name),
    case Via of
        dynamic -> send_dynamic(Obj, Sel);
        static -> send_static(Name, Obj, Sel)
    end.

%% The answer of a send to the class that `Name` stands for, or `moved_on`.
answered(Name, Send) ->
    Before = stands_for(Name),
    Answer = Send(),
    case moved_on(Name, Before, stands_for(Name)) of
        true -> moved_on;
        false -> Answer
    end.

moved_on(_Name, not_found, _After) -> false;
moved_on(Name, {Name, _}, not_found) -> false;
moved_on(Name, {Name, Was}, {Now, Is}) -> Now =/= Name andalso Is =/= Was;
%% Renamed away before the send began: it finds no class of the name.
moved_on(_Name, {_Now, _Is}, _After) -> false.

%% The name and the definition of the class that `Name` stands for.
stands_for(Name) ->
    case beamtalk_class_registry:current_name(Name) of
        {ok, Now} ->
            case beamtalk_class_metadata:snapshot(Now) of
                {ok, Found} -> {Now, row_facts(Now, Found)};
                not_found -> not_found
            end;
        not_found ->
            not_found
    end.

send_dynamic(Obj, Sel) ->
    try
        beamtalk_message_dispatch:send(Obj, Sel, [])
    catch
        error:Raised -> raised_send(Raised)
    end.

%% The two raises a send to a class makes that the model knows. Anything else is not an
%% answer, so it re-raises.
raised_send(#{error := #beamtalk_error{kind = does_not_understand}}) ->
    does_not_understand;
raised_send(#{error := #beamtalk_error{kind = class_not_found}}) ->
    class_not_found;
raised_send(Other) ->
    erlang:error(Other).

send_static(Name, Obj, Sel) ->
    try
        send_static_1(Name, Obj, Sel)
    catch
        error:Raised -> raised_send(Raised)
    end.

send_static_1(Name, Obj, Sel) ->
    Module = maps:get(Name, ?MODS, ?STATIC_NO_MODULE),
    Fun = list_to_atom("class_" ++ atom_to_list(Sel)),
    Tag = beamtalk_class_registry:class_object_tag(Name),
    Key = {Module, Fun, Tag},
    Ref =
        case persistent_term:get(beamtalk_class_shadow_flags:static_calls_key(Tag), #{}) of
            #{Key := Hit} -> Hit;
            _ -> beamtalk_class_shadow_flags:static_call_target(Key, Name, Sel, 1)
        end,
    case Ref of
        false -> send_dynamic(Obj, Sel);
        _ -> Module:Fun(Ref)
    end.

%% An ADR 0084 live patch: a runtime fun shadows a compiled class-side method of a backed
%% class (`beamtalk_test_class_row:install_class_fun/3`: the class-method funs table and a
%% republished row, the shadow flag raised first). A later definition, an edit of the doc or
%% a removal drops it. Skipped (`skipped`) when no backed class holds the name or the module does not
%% compile the selector.
patch(Name, Sel) ->
    patch_write(Name, fun() -> patch_class(Name, Sel) end).

patch_class(Name, Sel) ->
    case backed(Name) andalso lists:member(Sel, maps:get(Name, ?COMPILED)) of
        false ->
            skipped;
        true ->
            case beamtalk_class_registry:class_exists(Name) of
                false ->
                    skipped;
                true ->
                    Fun = fun(_ClassSelf) -> {ran, patched, Name, Sel} end,
                    beamtalk_test_class_row:install_class_fun(Name, Sel, Fun)
            end
    end.

%% `Foo respondsTo:`: the runtime resolves the name itself.
responds(Name, Sel) ->
    can_understand(Name, Sel).

can_understand(Name, Sel) ->
    try
        beamtalk_behaviour_intrinsics:classCanUnderstandFromName(Name, Sel)
    catch
        error:Reason:Stack ->
            case beamtalk_error:extract_beamtalk_error(Reason, 3) of
                #beamtalk_error{kind = class_not_found} -> class_not_found;
                _ -> erlang:raise(error, Reason, Stack)
            end
    end.

%% `Foo >> #sel`: the runtime resolves the name itself; an unknown class raises.
method_at(Name, Sel) ->
    try beamtalk_method_resolver:resolve(Name, Sel) of
        nil -> {ok, false};
        _Method -> {ok, true}
    catch
        error:Raised -> raised_not_found(Raised)
    end.

%% The raise `>>` makes for a class that is not there: a `does_not_understand` error.
%% Anything else is not an answer the model knows, so it re-raises.
raised_not_found(#{error := #beamtalk_error{kind = does_not_understand}}) -> not_found;
raised_not_found(#{error := #beamtalk_error{kind = class_not_found}}) -> class_not_found;
raised_not_found(Other) -> erlang:error(Other).

%% Resolve: the class object a caller would hold.
resolve(Name) ->
    case beamtalk_class_registry:class_exists(Name) of
        false -> undefined;
        true -> beamtalk_class_object:new(Name)
    end.

%% Every reader of a class object reads BY NAME (BT-6432): it resolves the object's name
%% and answers for whichever class holds the name now; a gone one raises `class_not_found`. None exits `noproc`; an exit
%% fails the case. `allMethods` walks the hierarchy by name too (`all_selectors/2`).
class_methods(undefined) ->
    unresolved;
class_methods(Obj) ->
    held_read(fun() -> lists:usort(beamtalk_behaviour_intrinsics:classMethods(Obj)) end).

class_local_methods(undefined) ->
    unresolved;
class_local_methods(Obj) ->
    held_read(fun() -> lists:usort(beamtalk_behaviour_intrinsics:classLocalMethods(Obj)) end).

class_includes(undefined, _Sel) ->
    unresolved;
class_includes(Obj, Sel) ->
    held_read(fun() -> beamtalk_behaviour_intrinsics:classIncludesSelector(Obj, Sel) end).

%% A message sent to a class object from an earlier `resolve` (ADR 0167 §2), by the normal
%% dispatch path.
send_held(undefined, _Sel) ->
    unresolved;
send_held(Obj, Sel) ->
    to_held(Obj, fun() -> send_dynamic(Obj, Sel) end).

%% A constructor sent the same way. The table it makes belongs to the class that answers.
construct_held(undefined) ->
    unresolved;
construct_held(Obj) ->
    constructed(Obj).

to_held(Obj, Send) ->
    answered(beamtalk_class_object:name(Obj), Send).

%% `{ok, Answer}` or `class_not_found`; any other exit or error fails the case.
held_read(Read) ->
    try
        {ok, Read()}
    catch
        error:Reason:Stack ->
            case beamtalk_error:extract_beamtalk_error(Reason, 3) of
                #beamtalk_error{kind = class_not_found} -> class_not_found;
                _ -> erlang:raise(error, Reason, Stack)
            end
    end.

%%% ---------------------------------------------------------------------------
%%% The row, and what constructors make (ADR 0167)
%%% ---------------------------------------------------------------------------

%% Reads of the class's row, as every reader makes them.
%% The definition of a pool class says the same thing in several columns (`info/2`), so a row
%% that mixes two definitions disagrees with itself: `torn`.
%%
%% BY DESIGN (BT-6544): a rename writes the new row before it drops the old one, so for a moment
%% both names have a row, and two reads could see the class under the new name and then under the
%% old one. A row read while a rename runs is checked for being whole, and read again after it.
row(Name) ->
    read_row(Name, 100).

read_row(Name, Left) when Left > 0 ->
    Row = read_whole(Name, ?ROW_READS),
    Renaming = [Old || Old <- ?FREE, beamtalk_class_registry:rename_in_flight(Old)],
    IsLeft = beamtalk_class_registry:unfinished_renames() =/= [],
    case Row of
        {torn, _} ->
            Row;
        _ when Renaming =:= [], not IsLeft ->
            Row;
        _ ->
            lists:foreach(fun beamtalk_class_registry:await_rename/1, Renaming),
            ok = await_registrar(),
            read_row(Name, Left - 1)
    end.

%% Many reads in a row, because a row that is torn is so for a moment only: the first torn one,
%% else the last.
read_whole(Name, Left) ->
    Row =
        case beamtalk_class_metadata:snapshot(Name) of
            not_found -> not_found;
            {ok, Found} -> row_facts(Name, Found)
        end,
    case Row of
        {torn, _} -> Row;
        _ when Left > 1 -> read_whole(Name, Left - 1);
        _ -> Row
    end.

row_facts(Name, Row) ->
    #{instance_methods := Methods, selectors := ClassSide, instance_variables := Fields} = Row,
    Sels = lists:sort(Methods),
    Read = read_doc(maps:get(doc, Row)),
    Agrees =
        case backed(Name) of
            true -> Fields =:= [] andalso Sels =:= maps:get(Name, ?COMPILED);
            false -> Fields =:= Sels andalso (Read =:= edited orelse Read =:= {defined, Sels})
        end,
    case Agrees andalso lists:sort(ClassSide) =:= lists:sort([?CONSTRUCTOR | Sels]) of
        true -> {row, Sels, Read};
        false -> {torn, Row}
    end.

read_doc(Doc) when is_binary(Doc) ->
    case binary:split(Doc, <<"#">>) of
        [<<"edited">>, _] ->
            edited;
        [Sels, _] ->
            {defined, [binary_to_atom(S) || S <- binary:split(Sels, <<",">>, [global, trim])]}
    end;
read_doc(_) ->
    none.

%% `Foo classDoc:` reads the class's whole row and writes it back with another doc, in the
%% registrar. An edit that ran beside a definition would put the old definition back. For a
%% backed class it is kept apart from `patch`, which writes the row too.
set_doc(Name) ->
    case backed(Name) of
        true -> patch_write(Name, fun() -> set_doc_of(Name) end);
        false -> set_doc_of(Name)
    end.

set_doc_of(Name) ->
    Doc = doc(<<"edited">>),
    case write({doc, Doc}, fun() -> beamtalk_class_registrar:set_doc(Name, Doc) end) of
        ok -> ok;
        took_effect -> ok;
        {error, class_not_found} -> not_found;
        Other -> {set_doc, Other}
    end.

%% A constructor sent to the class by the normal dispatch path. It runs in the class's
%% constructor owner and makes a table there: `{made, Table, Key}`.
construct(Name) ->
    constructed(beamtalk_class_object:new(Name)).

%% `being_removed` is a `class_not_found` that a removal running meanwhile explains.
constructed(Obj) ->
    Name = beamtalk_class_object:name(Obj),
    Generation = beamtalk_class_removal:generation(Name),
    case answered(Name, fun() -> send_constructor(Obj) end) of
        class_not_found ->
            case beamtalk_class_removal:changed_since(Name, Generation) of
                true -> being_removed;
                false -> class_not_found
            end;
        Answer ->
            Answer
    end.

send_constructor(Obj) ->
    try
        beamtalk_message_dispatch:send(Obj, ?CONSTRUCTOR, [beamtalk_class_object:name(Obj)])
    catch
        error:#{
            error := #beamtalk_error{
                kind = class_unavailable, details = #{reason := {constructor_owner, killed}}
            }
        } ->
            owner_killed;
        error:Raised ->
            raised_send(Raised)
    end.

%% The body of every pool class's constructor.
make() ->
    case beamtalk_constructor_owner:is_owner() of
        true ->
            Key = beamtalk_test_unique:id(),
            Table = ets:new(?MADE, [public]),
            true = ets:insert(Table, {key, Key}),
            {made, Table, Key};
        false ->
            {not_in_an_owner, self()}
    end.

%% Kill the constructor owner of the class, if it has one. A table that the owner has not given
%% its heir yet dies with it (`beamtalk_constructor_owner`: a table that was hidden by the
%% deletion of another is found once the owner is idle), so that is waited for.
kill_owner(Name) ->
    case beamtalk_constructor_owner:lookup(Name) of
        {ok, Owner} ->
            ok = beamtalk_test_wait:until(fun() ->
                [
                    T
                 || T <- ets:all(),
                    ets:info(T, owner) =:= Owner,
                    ets:info(T, heir) =:= none
                ] =:= []
            end),
            beamtalk_test_proc:kill_and_wait(Owner);
        not_found ->
            ok
    end.

read_made({made, Table, Key}) ->
    try ets:lookup(Table, key) of
        [{key, Key}] -> kept;
        Other -> {not_kept, Other}
    catch
        error:badarg ->
            %% BY DESIGN: a removal stops the owner before it drops the row, because what a
            %% constructor linked may still run the class's code. So the tables go first, and
            %% `gone` is the answer once the removal is done.
            lists:foreach(fun beamtalk_class_removal:await/1, ?NAMES),
            gone
    end;
read_made(_) ->
    unresolved.
