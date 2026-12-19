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
""".

-include("beamtalk.hrl").

-export([
    new/2,
    new_meta/2,
    is_class/1,
    is_metaclass/1,
    is_class_or_meta/1,
    name/1,
    current_name/1,
    pid/1,
    with_pid/2,
    module/1,
    to_meta/1,
    to_class/1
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

-doc """
The name the object stands for now (BT-6479): its held name, else the name the class
was renamed to (`beamtalk_class_registry:current_name/1`), else the held name again
when no class is there (a read answers empty for it, an edit raises `class_not_found`).
Every read and edit of a class object resolves its name through this, never through
`pid/1`.
""".
-spec current_name(class_object() | metaclass_object()) -> atom().
current_name(Self) ->
    Held = name(Self),
    case beamtalk_class_registry:current_name(Held) of
        {ok, Current} -> Current;
        not_found -> Held
    end.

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
