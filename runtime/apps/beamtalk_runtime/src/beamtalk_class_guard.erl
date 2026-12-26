%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_guard).
-compile({parse_transform, beamtalk_class_guard_transform}).

%%% **DDD Context:** Object System Context

-moduledoc """
Whether anything that compiled code took for granted about a class stopped being so (BT-7120).

Each class that loaded code knows something about has a guard, and so has every class of a loaded package: a module of its own,
`bt_class_guard@<Class>`, with one function. Its `changed/0` answers `false` until something about
the class changes that code relies on (`beamtalk_class_assumptions`), and `true` from then on.
Compiled code asks it instead of looking the class up, which costs less than half of a
`persistent_term` read:

```erlang
case case 'bt_class_guard@Counter':changed() of
         false -> 'bt@app@counter';
         _ -> persistent_term:get('$bt_superclass_module:Counter', 'bt@app@counter')
     end
of
    'bt@app@counter' -> Direct;
    _ -> AskTheRuntime
end
```

So a change slows down only the code that uses the class that changed.

**The modules have no file.** They are made here, from a template that is compiled with the runtime
(`beamtalk_class_guard_transform`): a release has no compiler. So no upgrade and no `l/1` in a shell can
put an older answer back.

**A guard changes at most once**, and never back until the node stops. Loading a module again makes
the version before it old, which stops nobody; loading it a second time would purge that version, and
kill a process which the scheduler stopped at the entry of its `changed/0`.
""".

-export([name/1, has_changed/1, set/1, change/2, change_all/1]).

-include("beamtalk_sentinel_tags.hrl").
-include_lib("kernel/include/logger.hrl").

%% The limit on a module's name in the atom chunk of a `.beam`.
-define(MAX_NAME_BYTES, 255).

-doc """
The guard module of `Class`; `undefined` when its name would be too long. The compiler spells it the
same (`class_assumptions.rs`), and relies on nothing about such a class.
""".
-spec name(atom()) -> module() | undefined.
name(Class) ->
    Name = <<
        (atom_to_binary(?BT_CLASS_GUARD_PREFIX, utf8))/binary, (atom_to_binary(Class, utf8))/binary
    >>,
    case byte_size(Name) =< ?MAX_NAME_BYTES of
        true -> binary_to_atom(Name, utf8);
        false -> undefined
    end.

-doc "What the guard of `Class` answers; `none` when the class has no guard, and so no loaded\n"
"code relies on it.".
-spec has_changed(atom()) -> boolean() | none.
has_changed(Class) ->
    state(name(Class)).

-spec state(module() | undefined) -> boolean() | none.
state(Guard) ->
    case erlang:function_exported(Guard, changed, 0) of
        true -> Guard:changed();
        false -> none
    end.

-doc """
Each class has a guard when this returns, which answers `true` if the class is given with
`{changed, Why}`. A guard that is there and answers `true` stays so.
""".
-spec set([{atom(), unchanged | {changed, Why :: term()}}]) -> ok.
set(Classes) ->
    case wanted(Classes) of
        [] -> ok;
        _ -> load(fun() -> wanted(Classes) end)
    end.

-doc """
Something about `Class` that code relies on is about to change. When this returns its guard answers
`true` in every process, so the caller may make the change. Nothing happens for a class without a
guard.
""".
-spec change(atom(), Why :: term()) -> ok.
change(Class, Why) ->
    case has_changed(Class) of
        false -> set([{Class, {changed, Why}}]);
        _ -> ok
    end.

-doc "`change/2` for every class that has a guard.".
-spec change_all(Why :: term()) -> ok.
change_all(Why) ->
    Prefix = atom_to_list(?BT_CLASS_GUARD_PREFIX),
    Classes = [
        list_to_atom(lists:nthtail(length(Prefix), Name))
     || {Module, _} <- code:all_loaded(),
        Name <- [atom_to_list(Module)],
        lists:prefix(Prefix, Name)
    ],
    set([{Class, {changed, Why}} || Class <- Classes]).

%% The guards to load, with what each has to answer.
-spec wanted([{atom(), unchanged | {changed, term()}}]) -> [{module(), boolean(), term()}].
wanted(Classes) ->
    [
        {Guard, Changed, Why}
     || {Class, State} <- Classes,
        Guard <- [name(Class)],
        Guard =/= undefined,
        {Changed, Why} <- [
            case State of
                unchanged -> {false, none};
                {changed, Reason} -> {true, Reason}
            end
        ],
        Now <- [state(Guard)],
        Now =:= none orelse (Changed andalso not Now)
    ].

%% One at a time, and `Wanted` is asked again then: two processes that both saw `false` would
%% otherwise load the second version twice.
-spec load(fun(() -> [{module(), boolean(), term()}])) -> ok.
load(Wanted) ->
    Loaded = beamtalk_fifo_lock:with_lock(?MODULE, infinity, fun() ->
        Guards = Wanted(),
        ok = load_all([
            {Guard, atom_to_list(Guard), beam(Guard, Changed)}
         || {Guard, Changed, _} <- Guards
        ]),
        _ = [
            ?LOG_DEBUG("A class changed, code that relied on it looks it up from here on", #{
                guard => Guard, reason => Why, domain => [beamtalk, runtime]
            })
         || {Guard, true, Why} <- Guards
        ],
        ok
    end),
    case Loaded of
        {ok, ok} -> ok;
        {error, Reason} -> exit({guard_not_loaded, Reason})
    end.

%% It fails when somebody else loaded a guard: the version before it is old then. Where a process
%% still runs that version, nobody may go on as if the guard had changed. This exit ends the
%% registrar (`beamtalk_class_registrar:handle/1`), and the next one compares all facts.
-spec load_all([{module(), file:filename(), binary()}]) -> ok.
load_all(Beams) ->
    case code:atomic_load(Beams) of
        ok ->
            ok;
        {error, _} ->
            _ = [code:soft_purge(Guard) || {Guard, _, _} <- Beams],
            case code:atomic_load(Beams) of
                ok -> ok;
                {error, Reason} -> exit({guard_not_loaded, Reason})
            end
    end.

%% The template under the name `Guard`. The atoms are written as OTP did before 28, with a positive
%% count and one byte for each length, which every OTP reads.
-spec beam(module(), boolean()) -> binary().
beam(Guard, Changed) ->
    {Chunks, Others} = template(Changed),
    Atoms = [Guard | Others],
    Table = [
        <<(byte_size(Name)), Name/binary>>
     || Atom <- Atoms, Name <- [atom_to_binary(Atom, utf8)]
    ],
    AtomChunk = {"AtU8", iolist_to_binary([<<(length(Atoms)):32>> | Table])},
    {ok, Beam} = beam_lib:build_module([AtomChunk | Chunks]),
    Beam.

%% The parse transform puts the two templates here.
-spec template(boolean()) -> {[{string(), binary()}], [atom()]}.
template(_Changed) ->
    {[], []}.
