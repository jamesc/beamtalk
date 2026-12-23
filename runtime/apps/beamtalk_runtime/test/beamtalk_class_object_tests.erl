%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_object_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
Tests for the tagged class and metaclass object tuples (ADR 0158 D2, ADR 0167 §2):
building, recognising and taking them apart, what a held one means after a reload, a
crash, a rename and a removal, and the wire terms. The older shapes (`{Tag, Name, Pid}`, and
the ones from before BT-5939) are not class objects.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

-define(NAME, 'BT5939Shape').

%%====================================================================
%% Shape
%%====================================================================

class_object_is_its_tag_and_name_test() ->
    ?assertEqual({?BT_CLASS_OBJECT_TAG, ?NAME}, beamtalk_class_object:new(?NAME)),
    ?assertEqual({?BT_METACLASS_OBJECT_TAG, ?NAME}, beamtalk_class_object:new_meta(?NAME)).

tag_atoms_are_the_adr_0158_atoms_test() ->
    ?assertEqual('$beamtalk_class', ?BT_CLASS_OBJECT_TAG),
    ?assertEqual('$beamtalk_metaclass', ?BT_METACLASS_OBJECT_TAG),
    ?assertEqual('$beamtalk_class_ref', ?BT_CLASS_REF_TAG),
    ?assertEqual('$beamtalk_metaclass_ref', ?BT_METACLASS_REF_TAG).

predicates_tell_class_metaclass_and_actor_apart_test() ->
    Class = beamtalk_class_object:new(?NAME),
    Meta = beamtalk_class_object:new_meta(?NAME),
    Actor = #beamtalk_object{class = ?NAME, class_mod = some_mod, pid = self()},
    ?assert(beamtalk_class_object:is_class(Class)),
    ?assertNot(beamtalk_class_object:is_class(Meta)),
    ?assert(beamtalk_class_object:is_metaclass(Meta)),
    ?assertNot(beamtalk_class_object:is_metaclass(Class)),
    ?assert(beamtalk_class_object:is_class_or_meta(Class)),
    ?assert(beamtalk_class_object:is_class_or_meta(Meta)),
    ?assertNot(beamtalk_class_object:is_class_or_meta(Actor)),
    ?assertNot(beamtalk_class_object:is_class(Actor)).

%% The old convention: an actor whose class atom happens to end in " class" is
%% still an actor. Only the tuple tag makes a class object.
an_atom_ending_in_class_is_not_a_class_object_test() ->
    Actor = #beamtalk_object{class = 'Weird class', class_mod = some_mod, pid = self()},
    ?assertNot(beamtalk_class_object:is_class(Actor)),
    ?assertEqual(
        {actor, self(), 'Weird class'}, beamtalk_message_dispatch:classify_receiver(Actor)
    ).

accessors_and_conversions_test() ->
    Class = beamtalk_class_object:new(?NAME),
    Meta = beamtalk_class_object:to_meta(Class),
    ?assertEqual(?NAME, beamtalk_class_object:name(Class)),
    ?assertEqual(?NAME, beamtalk_class_object:name(Meta)),
    ?assertEqual(beamtalk_class_object:new_meta(?NAME), Meta),
    %% idempotent in both directions (ADR 0036 self-grounding)
    ?assertEqual(Meta, beamtalk_class_object:to_meta(Meta)),
    ?assertEqual(Class, beamtalk_class_object:to_class(Meta)),
    ?assertEqual(Class, beamtalk_class_object:to_class(Class)),
    ?assertEqual(<<"BT5939Shape">>, beamtalk_class_object:label(Class)),
    ?assertEqual(<<"BT5939Shape class">>, beamtalk_class_object:label(Meta)).

%% The older shape, with the class process as a third element, is not a class object: no reader
%% takes it, and a send treats it as the plain tuple it is.
the_older_shape_is_not_a_class_object_test_() ->
    [
        {
            atom_to_list(Tag),
            fun() ->
                Older = {Tag, ?NAME, self()},
                ?assertNot(beamtalk_class_object:is_class_or_meta(Older)),
                ?assertError(function_clause, beamtalk_class_object:name(Older)),
                ?assertNotMatch(
                    {class, _}, beamtalk_message_dispatch:classify_receiver(Older)
                ),
                ?assertNotEqual(metaclass, beamtalk_message_dispatch:classify_receiver(Older))
            end
        }
     || Tag <- [?BT_CLASS_OBJECT_TAG, ?BT_METACLASS_OBJECT_TAG]
    ].

normalise_drops_the_pid_of_the_older_shape_test() ->
    [
        ?assertEqual({Tag, ?NAME}, beamtalk_class_object:normalise({Tag, ?NAME, self()}))
     || Tag <- [?BT_CLASS_OBJECT_TAG, ?BT_METACLASS_OBJECT_TAG]
    ].

normalise_leaves_other_terms_alone_test() ->
    Actor = #beamtalk_object{class = ?NAME, class_mod = some_mod, pid = self()},
    lists:foreach(
        fun(Term) -> ?assertEqual(Term, beamtalk_class_object:normalise(Term)) end,
        [Actor, {a, b, c}, {?BT_CLASS_OBJECT_TAG, ?NAME}, ?NAME, [], #{}, self()]
    ).

classify_receiver_tells_a_class_from_a_metaclass_test() ->
    ?assertEqual(
        {class, ?NAME},
        beamtalk_message_dispatch:classify_receiver(beamtalk_class_object:new(?NAME))
    ),
    ?assertEqual(
        metaclass,
        beamtalk_message_dispatch:classify_receiver(beamtalk_class_object:new_meta(?NAME))
    ).

%%====================================================================
%% A held class object (ADR 0167 §2, BT-6712)
%%====================================================================

%% Each test gets a class of its own, `Old`, and a name that no class has, `New`. `who`
%% answers the generation the class was defined as, and `startLink` is its constructor.
held_test_() ->
    {foreach, fun() -> beamtalk_test_boot:boot_real_stdlib('Integer') end, fun(_) -> ok end, [
        {Title, fun() -> with_names(Test) end}
     || {Title, Test} <- [
            {"a reload keeps it equal and answers the new method", fun held_across_reload/2},
            {"a crash and restart keep it equal, and a send recovers the class",
                fun held_across_crash/2},
            {"after a rename every send raises class_not_found and names the new class",
                fun held_across_rename/2},
            {"it follows no chain of renames", fun held_across_two_renames/2},
            {"after a rename it stands for the next class of its name", fun old_name_reused/2},
            {"after a removal every send raises class_not_found", fun held_across_removal/2},
            {"a send to a crashed class waits for the removal, then raises class_not_found",
                fun crashed_and_removed/2},
            {"a send to a crashed class waits for the removal, and reaches a class it left there",
                fun crashed_and_removal_given_up/2},
            {"a class given as an argument raises class_not_found after a rename",
                fun gone_as_an_argument/2},
            {"after a rename and a removal it raises class_not_found",
                fun held_across_rename_and_removal/2},
            {"it stands for a class defined under its name later", fun held_until_defined/2}
        ]
    ]}.

held_across_reload(Old, _New) ->
    ok = define(Old, 1),
    assert_answers(1, Old, Old),
    {ok, _} = beamtalk_object_class:update_class(Old, info(2)),
    assert_answers(2, Old, Old).

held_across_crash(Old, _New) ->
    Mod = beamtalk_test_unique:atom("bt6712_restartable"),
    ok = beamtalk_test_module:load(Mod, restartable_source(Mod)),
    {ok, Pid} = beamtalk_class_registrar:register(Old, #{
        module => Mod, superclass => 'Object', class_methods => #{}
    }),
    try
        beamtalk_test_proc:kill_and_wait(Pid),
        [
            ?assertEqual(restartable, beamtalk_message_dispatch:send(Held, who, []))
         || Held <- [beamtalk_class_object:new(Old), beamtalk_class_object:new_meta(Old)]
        ],
        ?assertNotEqual(Pid, beamtalk_class_registry:whereis_class(Old)),
        ?assertEqual(
            beamtalk_class_object:new(Old), beamtalk_class_registry:resolve_class_object(Old)
        )
    after
        ok = remove(Old),
        ok = beamtalk_test_module:unload(Mod)
    end.

held_across_rename(Old, New) ->
    ok = define(Old, 1),
    ok = rename(Old, New),
    assert_not_found(Old),
    assert_answers(1, New, New),
    %% The held object and the class's name in code are the same: both say where the class went.
    Hint = beamtalk_primitive:string_from_binary(
        iolist_to_binary([atom_to_list(Old), " was renamed to ", atom_to_list(New)])
    ),
    [
        ?assertError(
            #{
                error := #beamtalk_error{
                    kind = class_not_found,
                    class = Old,
                    hint = Hint,
                    details = #{renamed_to := New}
                }
            },
            Send()
        )
     || Send <- [
            fun() -> beamtalk_message_dispatch:send(beamtalk_class_object:new(Old), who, []) end,
            fun() -> beamtalk_object_class:class_send(Old, who, []) end
        ]
    ].

held_across_two_renames(Old, New) ->
    Between = beamtalk_test_unique:atom("BT6712Between"),
    ok = define(Old, 1),
    ok = rename(Old, Between),
    ok = rename(Between, New),
    assert_not_found(Old),
    assert_not_found(Between),
    assert_answers(1, New, New).

%% The held object is the new `Old`, never the renamed class or what its name became.
old_name_reused(Old, New) ->
    ok = define(Old, 1),
    ok = rename(Old, New),
    ok = remove(New),
    ok = define(New, 3),
    assert_not_found(Old),
    ok = define(Old, 2),
    assert_answers(2, Old, Old),
    assert_answers(3, New, New),
    ?assertEqual(
        beamtalk_class_object:new(Old), beamtalk_class_registry:resolve_class_object(Old)
    ).

held_across_removal(Old, _New) ->
    ok = define(Old, 1),
    ok = remove(Old),
    assert_not_found(Old).

%% Found by the registry model. A send that meets a crashed class restarts it, and a removal
%% refuses the restart. The class is not gone until the removal returns (BT-6499), so the send
%% answers after it, by either route: `class_not_found` when the removal took the class ...
crashed_and_removed(Old, _New) ->
    sent_during_removal(
        Old,
        fun(Mod) ->
            ok = beamtalk_object_class_teardown:remove_dead_class_registration(Old, Mod, silent),
            ok = beamtalk_class_removal:row_dropped(Old)
        end,
        fun(Answer) -> ?assertBtError(class_not_found, Old, who, Answer()) end
    ).

%% ... and the class's own answer when the removal was given up and left it there (BT-6713).
crashed_and_removal_given_up(Old, _New) ->
    sent_during_removal(
        Old,
        fun(_Mod) -> ok end,
        fun(Answer) -> ?assertEqual(restartable, Answer()) end
    ).

%% `Finish` is what the removal does before it returns, `Check` gets each send's answer as a fun
%% that answers or raises what the send did.
sent_during_removal(Old, Finish, Check) ->
    Mod = beamtalk_test_unique:atom("bt6712_removed"),
    ok = beamtalk_test_module:load(Mod, restartable_source(Mod)),
    {ok, Pid} = beamtalk_class_registrar:register(Old, #{
        module => Mod, superclass => 'Object', class_methods => #{}
    }),
    ok = beamtalk_class_monitor:unwatch(Old),
    ok = beamtalk_class_removal:mark(Old),
    Parent = self(),
    Held = beamtalk_class_object:new(Old),
    try
        beamtalk_test_proc:kill_and_wait(Pid),
        Senders = [
            spawn_link(fun() -> Parent ! {self(), answer_of(Send)} end)
         || Send <- [
                fun() -> beamtalk_message_dispatch:send(Held, who, []) end,
                fun() ->
                    beamtalk_class_dispatch_recovery:handle_class_crash_recovery(
                        Pid, who, fun(_NewPid) ->
                            beamtalk_message_dispatch:send(Held, who, [])
                        end
                    )
                end
            ]
        ],
        [
            ok = beamtalk_test_wait:until(fun() ->
                process_info(Sender, status) =:= {status, waiting} orelse
                    not is_process_alive(Sender)
            end)
         || Sender <- Senders
        ],
        ?assertEqual([true, true], [is_process_alive(Sender) || Sender <- Senders]),
        Finish(Mod),
        ok = beamtalk_class_removal:unmark(Old),
        [
            receive
                {Sender, Answer} -> Check(Answer)
            after 4000 -> error(no_answer)
            end
         || Sender <- Senders
        ]
    after
        ok = beamtalk_class_removal:unmark(Old),
        _ = beamtalk_class_registry:restart_class(Old),
        ok = remove(Old),
        ok = beamtalk_test_module:unload(Mod)
    end.

answer_of(Send) ->
    try Send() of
        Answer -> fun() -> Answer end
    catch
        error:Reason -> fun() -> error(Reason) end
    end.

%% A class object handed to a method that works on the class it names (BT-6713).
gone_as_an_argument(Old, New) ->
    ok = define(Old, 1),
    Held = beamtalk_class_object:new(Old),
    Uses = [
        fun() -> beamtalk_behaviour_intrinsics:notInherited(Held) end,
        fun() ->
            beamtalk_behaviour_intrinsics:notInherited(beamtalk_class_object:new_meta(Old))
        end,
        fun() -> beamtalk_message_dispatch:send(1, 'isKindOf:', [Held]) end,
        fun() -> beamtalk_behaviour_intrinsics:objectIsKindOf(1, Held) end,
        %% The charlist retry hands a class object to Erlang as its process.
        fun() -> beamtalk_erlang_proxy:direct_call(erlang, list_to_atom, [Held], stock) end,
        fun() -> beamtalk_refactor_support:argument_class_pid(Held) end
    ],
    ok = rename(Old, New),
    [
        ?assertError(
            #{
                error := #beamtalk_error{
                    kind = class_not_found, class = Old, details = #{renamed_to := New}
                }
            },
            Use()
        )
     || Use <- Uses
    ],
    ?assertExit(
        #beamtalk_error{kind = class_not_found, class = Old},
        beamtalk_supervisor_init_config:child_class_entry(sup, Held)
    ),
    ok = define(Old, 2),
    ?assertEqual(false, beamtalk_message_dispatch:send(1, 'isKindOf:', [Held])).

held_across_rename_and_removal(Old, New) ->
    ok = define(Old, 1),
    ok = rename(Old, New),
    ok = remove(New),
    assert_not_found(Old),
    assert_not_found(New).

held_until_defined(Old, _New) ->
    assert_not_found(Old),
    ok = define(Old, 3),
    assert_answers(3, Old, Old).

%% Both sides of the object held as `HeldName`: a class method, a constructor
%% and the class a method sees as `self`, which is the class now named `Name`.
assert_answers(Generation, HeldName, Name) ->
    [
        begin
            ?assertEqual(Generation, beamtalk_message_dispatch:send(Held, who, [])),
            ?assertEqual(Generation, beamtalk_message_dispatch:send(Held, who, [], 1000)),
            ?assertEqual(
                {made, Generation}, beamtalk_message_dispatch:send(Held, startLink, [])
            ),
            ?assertEqual(
                beamtalk_class_object:new(Name),
                beamtalk_message_dispatch:send(Held, itself, [])
            )
        end
     || Held <- held(HeldName)
    ],
    ok.

assert_not_found(HeldName) ->
    [
        ?assertBtError(
            class_not_found,
            HeldName,
            Selector,
            beamtalk_message_dispatch:send(Held, Selector, [])
        )
     || Held <- held(HeldName), Selector <- [who, startLink, name]
    ],
    ?assertEqual(
        nil, beamtalk_message_dispatch:send(beamtalk_class_object:new(HeldName), liveName, [])
    ).

held(Name) ->
    [beamtalk_class_object:new(Name), beamtalk_class_object:new_meta(Name)].

with_names(Test) ->
    Old = beamtalk_test_unique:atom("BT6712Old"),
    New = beamtalk_test_unique:atom("BT6712New"),
    try
        Test(Old, New)
    after
        [ok = remove(Name) || Name <- [Old, New]]
    end.

info(Generation) ->
    #{
        superclass => none,
        class_methods => #{
            who => #{block => fun(_Self) -> Generation end, arity => 1},
            itself => #{block => fun(Self) -> Self end, arity => 1},
            startLink => #{block => fun(_Self) -> {made, Generation} end, arity => 1}
        }
    }.

define(Name, Generation) ->
    {ok, _} = beamtalk_class_registrar:register(Name, info(Generation)),
    ok.

rename(Old, New) ->
    {ok, _} = beamtalk_class_registrar:rename(Old, New),
    ok.

remove(Name) ->
    case beamtalk_class_registry:whereis_class(Name) of
        undefined -> ok;
        Pid -> beamtalk_test_proc:stop(Pid)
    end.

restartable_source(Mod) ->
    "-module(" ++ atom_to_list(Mod) ++
        ").\n"
        "-export(['__beamtalk_meta'/0, class_who/1]).\n"
        "'__beamtalk_meta'() ->\n"
        "    #{module_abi => " ++ integer_to_list(beamtalk_module_abi:abi()) ++
        ",\n"
        "      class_method_info => #{who => #{arity => 0, return_type => none}}}.\n"
        "class_who(_ClassSelf) -> restartable.\n".

%%====================================================================
%% Wire: current terms
%%====================================================================

wire_encodes_class_and_metaclass_by_name_test() ->
    lists:foreach(
        fun({Ref, Obj}) -> ?assertEqual({ok, {Ref, ?NAME}}, beamtalk_wire:encode(Obj)) end,
        [
            {?BT_CLASS_REF_TAG, {?BT_CLASS_OBJECT_TAG, ?NAME}},
            {?BT_METACLASS_REF_TAG, {?BT_METACLASS_OBJECT_TAG, ?NAME}}
        ]
    ).

%% The class ref term is unchanged for every peer (ADR 0158 D2).
class_ref_wire_term_is_unchanged_test() ->
    ?assertEqual(
        {ok, {'$beamtalk_class_ref', ?NAME}},
        beamtalk_wire:encode(beamtalk_class_object:new(?NAME))
    ).

%% The new metaclass term is a plain two-tuple: a peer from before
%% BT-5939 is not supported (ADR 0158 D2), and `?BT_WIRE_VERSION` is
%% unchanged.
metaclass_ref_is_a_plain_two_tuple_and_the_wire_version_is_unchanged_test() ->
    {ok, Term} = beamtalk_wire:encode(beamtalk_class_object:new_meta(?NAME)),
    ?assertMatch({?BT_METACLASS_REF_TAG, ?NAME}, Term),
    ?assertEqual(2, tuple_size(Term)),
    ?assertEqual(1, ?BT_WIRE_VERSION).

%% The pre-BT-5939 spellings (`{beamtalk_object, 'Foo class', Mod, Pid}`, the
%% `'Metaclass'`-tagged tuple) are no longer special (ADR 0158 D2): they are
%% ordinary actor-shaped records. The decoder leaves them alone, a send classifies
%% them as actors, and the encoder sends them as actors, never as class refs.
old_class_shapes_are_plain_actor_records_test() ->
    RemotePid = remote_pid(),
    Class = #beamtalk_object{class = 'BT5939Shape class', class_mod = some_mod, pid = self()},
    Meta = #beamtalk_object{class = 'Metaclass', class_mod = beamtalk_metaclass_bt, pid = self()},
    ?assertEqual({ok, Class}, beamtalk_wire:decode(Class)),
    ?assertEqual({ok, Meta}, beamtalk_wire:decode(Meta)),
    ?assertMatch(
        {actor, RemotePid, 'BT5939Shape class'},
        beamtalk_message_dispatch:classify_receiver(Class#beamtalk_object{pid = RemotePid})
    ),
    ?assertMatch(
        {actor, RemotePid, 'Metaclass'},
        beamtalk_message_dispatch:classify_receiver(Meta#beamtalk_object{pid = RemotePid})
    ),
    ?assertMatch({ok, #beamtalk_object{class = 'BT5939Shape class'}}, beamtalk_wire:encode(Class)).

%%====================================================================
%% Helpers
%%====================================================================

%% A pid that is not on this node (a fabricated node name, never connected).
remote_pid() ->
    binary_to_term(<<131, 88, 119, 10, "nohost@xxx", 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0, 1>>).
