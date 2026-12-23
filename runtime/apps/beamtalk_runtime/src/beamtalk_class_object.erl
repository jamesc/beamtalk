%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_object).

%%% **DDD Context:** Runtime Context

-moduledoc """
The one place that builds, recognises and takes apart class and metaclass
objects (ADR 0158 D2, ADR 0167 §2).

A class object is `{'$beamtalk_class', Name}` and a metaclass object is
`{'$beamtalk_metaclass', Name}` (the atoms are `?BT_CLASS_OBJECT_TAG` and
`?BT_METACLASS_OBJECT_TAG`, generated from `sentinel_tags.rs`). The tag says
what the value is, so nothing reads a name suffix to tell a class from an actor.
`Name` is the class's own name (`'Counter'`, for both `Counter` and
`Counter class`).

**A class object is its name.** It holds no process and no module, so:

- Two class objects are `==` exactly when they have the same tag and name. A held
  reference equals a fresh one after the class was reloaded, crashed and restarted, or
  removed and defined again.
- A send goes to the class that has the name now, and raises `class_not_found` when none has
  it (`beamtalk_class_dispatch:class_object_send/4`).
- Neither a send nor equality follows a rename. After `Foo renameTo: #Bar` a held `Foo` fails,
  as the word `Foo` does. When a new `Foo` is defined later, the held `Foo` stands for that new
  class, and is `==` to it.
- The runtime's own functions that take a class object still follow the rename record
  (`current_name/1`): a read that is under way while the class is renamed, and the tools that
  edit classes. A message to a renamed class fails before it reaches them.

**The older shape.** `{Tag, Name, Pid}`, with the class process as a third element, is what
earlier releases built. A module compiled by one, or a peer node running one, can still hand
it over, so every reader accepts it and ignores the pid (`name/1`, `normalise/1`,
`?IS_CLASS_OBJECT`). Nothing here builds it. It is not `==` to the name-only shape, so the
places where a raw term enters (an FFI result) normalise it. A build recompiles everything when
the compiler changes (its toolchain stamp), so a project never mixes the two. After a release
upgrade that left a module of the earlier release loaded, messages from it work, and its
`x == Foo` is `false` until that module is replaced.
""".

-include("beamtalk.hrl").

-export([
    new/1,
    new_meta/1,
    is_class/1,
    is_metaclass/1,
    is_class_or_meta/1,
    normalise/1,
    name/1,
    current_name/1,
    live_name/1,
    module/1,
    label/1,
    to_meta/1,
    to_class/1
]).

-export_type([class_object/0, metaclass_object/0, t/0]).

-type class_object() :: {?BT_CLASS_OBJECT_TAG, atom()} | {?BT_CLASS_OBJECT_TAG, atom(), pid()}.
-type metaclass_object() ::
    {?BT_METACLASS_OBJECT_TAG, atom()} | {?BT_METACLASS_OBJECT_TAG, atom(), pid()}.
-type t() :: class_object() | metaclass_object().

-doc "A class object for the class `Name`.".
-spec new(atom()) -> class_object().
new(Name) when is_atom(Name) ->
    {?BT_CLASS_OBJECT_TAG, Name}.

-doc "A metaclass object (`Name class`) for the class `Name`.".
-spec new_meta(atom()) -> metaclass_object().
new_meta(Name) when is_atom(Name) ->
    {?BT_METACLASS_OBJECT_TAG, Name}.

-doc "Whether `Term` is a class object.".
-spec is_class(term()) -> boolean().
is_class(Term) -> ?IS_CLASS_OBJECT(Term).

-doc "Whether `Term` is a metaclass object.".
-spec is_metaclass(term()) -> boolean().
is_metaclass(Term) -> ?IS_METACLASS_OBJECT(Term).

-doc "Whether `Term` is a class object or a metaclass object.".
-spec is_class_or_meta(term()) -> boolean().
is_class_or_meta(Term) -> ?IS_CLASS_OBJECT(Term) orelse ?IS_METACLASS_OBJECT(Term).

-doc """
`Term` with the older `{Tag, Name, Pid}` shape rewritten to `{Tag, Name}`; any other term
unchanged. Shallow: it looks at `Term` itself, not inside it.
""".
-spec normalise(term()) -> term().
normalise({Tag, Name, _Pid}) when Tag =:= ?BT_CLASS_OBJECT_TAG; Tag =:= ?BT_METACLASS_OBJECT_TAG ->
    {Tag, Name};
normalise(Term) ->
    Term.

-doc "The class name of a class or metaclass object.".
-spec name(t()) -> atom().
name({Tag, Name}) when Tag =:= ?BT_CLASS_OBJECT_TAG; Tag =:= ?BT_METACLASS_OBJECT_TAG ->
    Name;
name({Tag, Name, _Pid}) when Tag =:= ?BT_CLASS_OBJECT_TAG; Tag =:= ?BT_METACLASS_OBJECT_TAG ->
    Name.

-doc """
The name the object stands for now (BT-6479): its held name, else the name the class
was renamed to (`beamtalk_class_registry:current_name/1`), else the held name again
when no class is there (a read answers empty for it, an edit raises `class_not_found`).
The functions behind a read or an edit of a class object resolve its name through this. A send
does not (`beamtalk_class_dispatch:class_object_send/4`).
""".
-spec current_name(t()) -> atom().
current_name(Self) ->
    Held = name(Self),
    case beamtalk_class_registry:current_name(Held) of
        {ok, Current} -> Current;
        not_found -> Held
    end.

-doc """
The object's name, or `nil` when no class has it (`Behaviour liveName`, BT-6291): the class was
removed, or renamed. Reads the class rows only: it sends nothing to the class, never raises, and
does not restart a class whose process is down (its row stays, so it still answers its name,
BT-4552).
""".
-spec live_name(t()) -> atom() | nil.
live_name(Self) ->
    Name = name(Self),
    case beamtalk_class_metadata:is_published(Name) of
        true -> Name;
        false -> nil
    end.

-doc """
The backing module of the class a class or metaclass object stands for, from the
published class row (no class-process call), or `undefined` when the class has
no row. A class object carries no module (ADR 0158 D2).
""".
-spec module(t()) -> module() | undefined.
module(Self) ->
    case beamtalk_class_metadata:lookup_module(current_name(Self)) of
        {ok, Module} -> Module;
        not_found -> undefined
    end.

-doc "How the object prints: `Foo` for a class (ADR 0094), `Foo class` for a metaclass (ADR 0036).".
-spec label(t()) -> binary().
label(Self) ->
    NameBin = atom_to_binary(name(Self), utf8),
    case is_metaclass(Self) of
        true -> <<NameBin/binary, " class">>;
        false -> NameBin
    end.

-doc "The metaclass object of a class object (`Foo` -> `Foo class`). Idempotent.".
-spec to_meta(t()) -> metaclass_object().
to_meta(Self) -> new_meta(name(Self)).

-doc "The class object of a metaclass object (`Foo class` -> `Foo`). Idempotent.".
-spec to_class(t()) -> class_object().
to_class(Self) -> new(name(Self)).
