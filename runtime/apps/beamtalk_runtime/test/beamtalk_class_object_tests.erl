%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_object_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
Tests for the tagged class and metaclass object tuples (ADR 0158 D2, BT-5939):
building, recognising and taking them apart, and the wire terms for a
mixed-version cluster. The pre-BT-5939 shapes are no longer accepted.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").

-define(NAME, 'BT5939Shape').

%%====================================================================
%% Shape
%%====================================================================

class_object_is_a_tagged_tuple_that_keeps_the_pid_test() ->
    Pid = self(),
    ?assertEqual({?BT_CLASS_OBJECT_TAG, ?NAME, Pid}, beamtalk_class_object:new(?NAME, Pid)),
    ?assertEqual(
        {?BT_METACLASS_OBJECT_TAG, ?NAME, Pid}, beamtalk_class_object:new_meta(?NAME, Pid)
    ).

tag_atoms_are_the_adr_0158_atoms_test() ->
    ?assertEqual('$beamtalk_class', ?BT_CLASS_OBJECT_TAG),
    ?assertEqual('$beamtalk_metaclass', ?BT_METACLASS_OBJECT_TAG),
    ?assertEqual('$beamtalk_class_ref', ?BT_CLASS_REF_TAG),
    ?assertEqual('$beamtalk_metaclass_ref', ?BT_METACLASS_REF_TAG).

predicates_tell_class_metaclass_and_actor_apart_test() ->
    Class = beamtalk_class_object:new(?NAME, self()),
    Meta = beamtalk_class_object:new_meta(?NAME, self()),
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
    Class = beamtalk_class_object:new(?NAME, self()),
    Meta = beamtalk_class_object:to_meta(Class),
    ?assertEqual(?NAME, beamtalk_class_object:name(Class)),
    ?assertEqual(?NAME, beamtalk_class_object:name(Meta)),
    ?assertEqual(self(), beamtalk_class_object:pid(Meta)),
    ?assertEqual(beamtalk_class_object:new_meta(?NAME, self()), Meta),
    %% idempotent in both directions (ADR 0036 self-grounding)
    ?assertEqual(Meta, beamtalk_class_object:to_meta(Meta)),
    ?assertEqual(Class, beamtalk_class_object:to_class(Meta)),
    ?assertEqual(Class, beamtalk_class_object:to_class(Class)),
    Other = spawn(fun() -> ok end),
    ?assertEqual(
        {?BT_CLASS_OBJECT_TAG, ?NAME, Other}, beamtalk_class_object:with_pid(Class, Other)
    ).

classify_receiver_matches_the_tag_test() ->
    Pid = self(),
    ?assertEqual(
        {class, Pid},
        beamtalk_message_dispatch:classify_receiver(beamtalk_class_object:new(?NAME, Pid))
    ),
    ?assertEqual(
        metaclass,
        beamtalk_message_dispatch:classify_receiver(beamtalk_class_object:new_meta(?NAME, Pid))
    ).

%%====================================================================
%% Wire: current terms and a mixed-version cluster
%%====================================================================

wire_encodes_class_and_metaclass_by_name_test() ->
    Pid = self(),
    ?assertEqual(
        {ok, {?BT_CLASS_REF_TAG, ?NAME}},
        beamtalk_wire:encode(beamtalk_class_object:new(?NAME, Pid))
    ),
    ?assertEqual(
        {ok, {?BT_METACLASS_REF_TAG, ?NAME}},
        beamtalk_wire:encode(beamtalk_class_object:new_meta(?NAME, Pid))
    ).

%% The class ref term is unchanged for every peer (ADR 0158 D2).
class_ref_wire_term_is_unchanged_test() ->
    ?assertEqual(
        {ok, {'$beamtalk_class_ref', ?NAME}},
        beamtalk_wire:encode(beamtalk_class_object:new(?NAME, self()))
    ).

%% The new metaclass term is a plain two-tuple: a peer on a release without
%% BT-5939 walks it as an ordinary tuple (the accepted mixed-version cost,
%% ADR 0158 D2), and `?BT_WIRE_VERSION` is unchanged so the envelope is still
%% accepted by it.
metaclass_ref_is_a_plain_two_tuple_and_the_wire_version_is_unchanged_test() ->
    {ok, Term} = beamtalk_wire:encode(beamtalk_class_object:new_meta(?NAME, self())),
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
