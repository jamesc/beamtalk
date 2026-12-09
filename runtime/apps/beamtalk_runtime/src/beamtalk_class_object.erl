%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_object).

%%% **DDD Context:** Runtime Context

-moduledoc """
The one place that builds, recognises and takes apart class and metaclass
objects (ADR 0158 D2, BT-5939).

A class object is `{'$beamtalk_class', Name, Pid}` and a metaclass object is
`{'$beamtalk_metaclass', Name, Pid}` (the atoms are `?BT_CLASS_OBJECT_TAG` and
`?BT_METACLASS_OBJECT_TAG`, generated from `sentinel_tags.rs`). The tag says
what the value is, so nothing reads a name suffix to tell a class from an actor.
`Name` is the class's own name (`'Counter'`, for both `Counter` and
`Counter class`); the pid is the per-class process, kept until that process
goes (ADR 0158 D3).

## Legacy shapes

Releases before BT-5939 spelled a class object `{beamtalk_object, 'Foo class',
Mod, Pid}` and a metaclass object `{beamtalk_object, 'Metaclass',
beamtalk_metaclass_bt, Pid}`. An older peer's raw-term traffic (FFI, `erpc`
results, raw messages) still carries them, so `from_legacy/1` accepts them for at
least one release (ADR 0158 D2, "accept old, send new"). Nothing here ever
*emits* a legacy shape. `from_legacy/1` is the only function that reads the old
convention.
""".

-include("beamtalk.hrl").

-export([
    new/2,
    new_meta/2,
    is_class/1,
    is_metaclass/1,
    is_class_or_meta/1,
    name/1,
    pid/1,
    with_pid/2,
    module/1,
    to_meta/1,
    to_class/1,
    from_legacy/1,
    legacy_shape/1
]).

-export_type([class_object/0, metaclass_object/0, t/0]).

-type class_object() :: {?BT_CLASS_OBJECT_TAG, atom(), pid()}.
-type metaclass_object() :: {?BT_METACLASS_OBJECT_TAG, atom(), pid()}.
-type t() :: class_object() | metaclass_object().

-doc "A class object for the class `Name` whose process is `Pid`.".
-spec new(atom(), pid()) -> class_object().
new(Name, Pid) when is_atom(Name) ->
    {?BT_CLASS_OBJECT_TAG, Name, Pid}.

-doc "A metaclass object (`Name class`) for the class `Name` whose process is `Pid`.".
-spec new_meta(atom(), pid()) -> metaclass_object().
new_meta(Name, Pid) when is_atom(Name) ->
    {?BT_METACLASS_OBJECT_TAG, Name, Pid}.

-doc "Whether `Term` is a class object.".
-spec is_class(term()) -> boolean().
is_class(Term) -> ?IS_CLASS_OBJECT(Term).

-doc "Whether `Term` is a metaclass object.".
-spec is_metaclass(term()) -> boolean().
is_metaclass(Term) -> ?IS_METACLASS_OBJECT(Term).

-doc "Whether `Term` is a class object or a metaclass object.".
-spec is_class_or_meta(term()) -> boolean().
is_class_or_meta(Term) -> ?IS_CLASS_OBJECT(Term) orelse ?IS_METACLASS_OBJECT(Term).

-doc "The class name of a class or metaclass object.".
-spec name(class_object() | metaclass_object()) -> atom().
name({Tag, Name, _Pid}) when Tag =:= ?BT_CLASS_OBJECT_TAG; Tag =:= ?BT_METACLASS_OBJECT_TAG ->
    Name.

-doc "The class process of a class or metaclass object.".
-spec pid(class_object() | metaclass_object()) -> pid().
pid({Tag, _Name, Pid}) when Tag =:= ?BT_CLASS_OBJECT_TAG; Tag =:= ?BT_METACLASS_OBJECT_TAG ->
    Pid.

-doc "The same class or metaclass object with its process replaced.".
-spec with_pid
    (class_object(), pid()) -> class_object();
    (metaclass_object(), pid()) -> metaclass_object().
with_pid({Tag, Name, _OldPid}, Pid) when
    Tag =:= ?BT_CLASS_OBJECT_TAG; Tag =:= ?BT_METACLASS_OBJECT_TAG
->
    {Tag, Name, Pid}.

-doc """
The backing module of the class a class or metaclass object names, from the
published class row (no class-process call), or `undefined` when the class has
no row. A class object carries no module (ADR 0158 D2).
""".
-spec module(t()) -> module() | undefined.
module({Tag, Name, _Pid}) when Tag =:= ?BT_CLASS_OBJECT_TAG; Tag =:= ?BT_METACLASS_OBJECT_TAG ->
    case beamtalk_class_metadata:lookup_module(Name) of
        {ok, Module} -> Module;
        not_found -> undefined
    end.

-doc "The metaclass object of a class object (`Foo` -> `Foo class`). Idempotent.".
-spec to_meta(class_object() | metaclass_object()) -> metaclass_object().
to_meta({?BT_CLASS_OBJECT_TAG, Name, Pid}) -> {?BT_METACLASS_OBJECT_TAG, Name, Pid};
to_meta({?BT_METACLASS_OBJECT_TAG, _Name, _Pid} = Meta) -> Meta.

-doc "The class object of a metaclass object (`Foo class` -> `Foo`). Idempotent.".
-spec to_class(class_object() | metaclass_object()) -> class_object().
to_class({?BT_METACLASS_OBJECT_TAG, Name, Pid}) -> {?BT_CLASS_OBJECT_TAG, Name, Pid};
to_class({?BT_CLASS_OBJECT_TAG, _Name, _Pid} = Class) -> Class.

-doc """
Normalise a pre-BT-5939 class or metaclass object to the current shape; any
other term, including a current-shape class object, is returned unchanged.

The only reader of the old suffix convention. A legacy metaclass object
(`'Metaclass'`) names its class only through its pid, so it is named from the
class row when the pid is local, and left as it is when the pid is a peer's (the
name cannot be asked of a peer's class process).
""".
-spec from_legacy(term()) -> term().
from_legacy(#beamtalk_object{class = 'Metaclass', pid = Pid} = Legacy) when is_pid(Pid) ->
    case node(Pid) =:= node() of
        true ->
            case beamtalk_class_registry:class_name_for_pid(Pid) of
                {ok, Name} -> new_meta(Name, Pid);
                not_found -> Legacy
            end;
        false ->
            Legacy
    end;
from_legacy(#beamtalk_object{class = Tag, pid = Pid} = Legacy) when is_atom(Tag), is_pid(Pid) ->
    case legacy_base_name(Tag) of
        {ok, Name} -> new(Name, Pid);
        error -> Legacy
    end;
from_legacy(Term) ->
    Term.

-doc """
The pre-BT-5939 spelling of a current class or metaclass object. Nothing sends
it (we emit the new shape only); it exists so a test can build the legacy shapes
`from_legacy/1` must accept.
""".
-spec legacy_shape(class_object() | metaclass_object()) -> #beamtalk_object{}.
legacy_shape({?BT_CLASS_OBJECT_TAG, Name, Pid}) ->
    #beamtalk_object{
        class = list_to_atom(atom_to_list(Name) ++ " class"),
        class_mod = undefined,
        pid = Pid
    };
legacy_shape({?BT_METACLASS_OBJECT_TAG, _Name, Pid}) ->
    #beamtalk_object{class = 'Metaclass', class_mod = beamtalk_metaclass_bt, pid = Pid}.

-spec legacy_base_name(atom()) -> {ok, atom()} | error.
legacy_base_name(Tag) ->
    Bin = atom_to_binary(Tag, utf8),
    Size = byte_size(Bin) - 6,
    case Size > 0 andalso binary:part(Bin, Size, 6) =:= <<" class">> of
        % elp:fixme W0023 intentional atom creation, one per legacy class tag
        true -> {ok, binary_to_atom(binary:part(Bin, 0, Size), utf8)};
        false -> error
    end.
