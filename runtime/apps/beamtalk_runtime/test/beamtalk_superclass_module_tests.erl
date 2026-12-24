%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_superclass_module_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
The note that compiled code reads for a class that left its module (BT-7099), as each change of a
class writes it. `tests/repl-protocol/cases/repl_class_leaves_module.btscript` checks what the
compiled code does with it.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

-define(CLASS, 'SuperclassModuleFx').
-define(MOD, 'bt@superclass_module_fx').

%% The value that compiled code sees with `?MOD` as the module it was compiled against.
seen() ->
    persistent_term:get(beamtalk_superclass_module:key(?CLASS), ?MOD).

note_test_() ->
    {foreach, fun() -> ok end,
        fun(_) -> persistent_term:erase(beamtalk_superclass_module:key(?CLASS)) end, [
            {"a class that stays in its module needs no note", fun stays/0},
            {"a class made with ClassBuilder has no module", fun module_less/0},
            {"a class loaded again after ClassBuilder is called directly again", fun back/0},
            {"a class loaded into another module is not in the old one", fun moved/0},
            {"a class that is gone keeps a note until it is there again", fun gone/0},
            {"a removal that is finished later writes the note too", fun removal_finished/0},
            {"a send to a class that went is class_not_found", fun class_went/0}
        ]}.

stays() ->
    ok = beamtalk_superclass_module:note_publish(?CLASS, undefined, ?MOD),
    ok = beamtalk_superclass_module:note_publish(?CLASS, ?MOD, ?MOD),
    ?assertEqual(none, persistent_term:get(beamtalk_superclass_module:key(?CLASS), none)),
    ?assertEqual(?MOD, seen()).

module_less() ->
    ok = beamtalk_superclass_module:note_publish(?CLASS, undefined, ?CLASS),
    ?assertEqual(module_less, seen()),
    ok = beamtalk_superclass_module:note_publish(?CLASS, ?MOD, undefined),
    ?assertEqual(module_less, seen()).

back() ->
    ok = beamtalk_superclass_module:note_publish(?CLASS, ?MOD, ?CLASS),
    ok = beamtalk_superclass_module:note_publish(?CLASS, ?CLASS, ?MOD),
    ?assertEqual(?MOD, seen()).

moved() ->
    ok = beamtalk_superclass_module:note_publish(?CLASS, ?MOD, 'bt@superclass_module_fx__2'),
    ?assertEqual('bt@superclass_module_fx__2', seen()).

gone() ->
    ok = beamtalk_superclass_module:note_gone(?CLASS, removed),
    ?assertEqual(removed, seen()),
    ok = beamtalk_superclass_module:note_gone(?CLASS, renamed),
    ?assertEqual(renamed, seen()),
    %% No row before it, but a note: the class is in `?MOD` again.
    ok = beamtalk_superclass_module:note_publish(?CLASS, undefined, ?MOD),
    ?assertEqual(?MOD, seen()).

%% The first try took the row, and was killed before the note.
removal_finished() ->
    ?assertNot(beamtalk_class_metadata:delete(?CLASS)),
    ?assertEqual(removed, seen()).

class_went() ->
    ?assertBtError(
        class_not_found, ?CLASS, foo, beamtalk_dispatch:inherited_value(foo, [], #{}, ?CLASS)
    ).

%% The compiler emits no direct call for such a name, so there is nothing to note.
name_too_long_for_a_key_test() ->
    Long = binary_to_atom(binary:copy(<<"L">>, 250), utf8),
    ?assertEqual(undefined, beamtalk_superclass_module:key(Long)),
    ?assertEqual(ok, beamtalk_superclass_module:note_publish(Long, ?MOD, Long)),
    ?assertEqual(ok, beamtalk_superclass_module:note_gone(Long, removed)).
