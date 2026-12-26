%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_superclass_module).

%%% **DDD Context:** Object System Context

-moduledoc """
One `persistent_term` per class that is not, or may not be, in the module that other code was
compiled against (BT-7099).

Compiled code calls the module of a class directly in three places: a class calls its superclass's
for what it inherits (`new/0`, `init/1`, an inherited method), a send whose receiver has a known
class calls that class's, and so does a `spawn`. The name of that module is fixed when the caller is
compiled. It is wrong for a class made with `ClassBuilder`, which has no module, and for one that was
redefined with `ClassBuilder` or loaded into another module since, whose old module still answers
with the old code. So the compiled code first asks the guard of the class (`beamtalk_class_guard`), which answers
`false` as long as nothing about the class changed. After that it reads the key of
the class (`key/1`) in line and compares the value with the module it was compiled against. The key is
not there for a class that never moved. When the two differ, the compiled code asks
the runtime, which reads the class table (`beamtalk_dispatch:inherited_value/4` and
`inherits_method/2`, `beamtalk_class_instantiation:parent_new/1`, `parent_init/2` and
`resolve_spawn_module_or_raise/3`, `beamtalk_message_dispatch:send/3`).

The value is the module the class is in, or an atom that is no class's module: `module_less`,
`renamed` or `removed`. A class that is loaded into its old module again is called directly again.

A class of the standard library can't be redefined, so its key is never read.

**Cost of a write.** The value is an atom, so replacing one makes no process look for the old term.
A key is never erased.
""".

-include("beamtalk_sentinel_tags.hrl").

-export([key/1, has_moved/1, note_publish/3, note_gone/2, has_left/2]).

-define(MAX_ATOM_CHARS, 255).

-doc """
The `persistent_term` key of `Name`; `undefined` when it would be too long for an atom. The
compiler spells it the same (`superclass_module.rs`).
""".
-spec key(atom()) -> atom().
key(Name) ->
    Key = <<
        (atom_to_binary(?BT_SUPERCLASS_MODULE_PREFIX, utf8))/binary,
        (atom_to_binary(Name, utf8))/binary
    >>,
    case length(unicode:characters_to_list(Key)) =< ?MAX_ATOM_CHARS of
        true -> binary_to_atom(Key, utf8);
        false -> undefined
    end.

-doc "Whether `Name` ever left its module on this node, or has too long a name to say so.".
-spec has_moved(atom()) -> boolean().
has_moved(Name) ->
    Key = key(Name),
    Key =:= undefined orelse persistent_term:get(Key, undefined) =/= undefined.

-doc "The row of `Name` names `Module` now, and named `OldModule` before (`undefined`: no row).".
-spec note_publish(atom(), module() | undefined, module() | undefined) -> ok.
note_publish(Name, _OldModule, Module) when Module =:= Name; Module =:= undefined ->
    put_value(Name, module_less);
note_publish(Name, OldModule, Module) when OldModule =:= undefined; OldModule =:= Module ->
    %% The first module of a class that never moved is what other code is compiled against.
    case persistent_term:get(key(Name), undefined) of
        undefined -> ok;
        _ -> put_value(Name, Module)
    end;
note_publish(Name, OldModule, Module) ->
    case
        beamtalk_class_registry:is_bootstrap_stub_module(OldModule) andalso
            beamtalk_class_registry:is_stdlib_module(Module)
    of
        %% Each start does this for three classes of the standard library, which code may rely on.
        true -> ok;
        false -> put_value(Name, Module)
    end.

-doc "`Name` has no row any more.".
-spec note_gone(atom(), renamed | removed) -> ok.
note_gone(Name, Why) ->
    put_value(Name, Why).

-doc """
Whether `Module` no longer has the class `Name`: it was removed or renamed, or it was last in
another module, which is loaded still. It holds when the class table is gone too, after a
stop of the runtime.
""".
-spec has_left(atom(), module()) -> boolean().
has_left(Name, Module) ->
    case persistent_term:get(key(Name), Module) of
        Module -> false;
        removed -> true;
        renamed -> true;
        Current -> erlang:module_loaded(Current)
    end.

-spec put_value(atom(), atom()) -> ok.
put_value(Name, Value) ->
    case key(Name) of
        undefined ->
            ok;
        Key ->
            %% Before the key: compiled code reads no key until then.
            ok = beamtalk_class_guard:change(Name, Value),
            persistent_term:put(Key, Value)
    end.
