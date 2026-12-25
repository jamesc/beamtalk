%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_assumptions).

%%% **DDD Context:** Object System Context

-moduledoc """
What the loaded modules were compiled to rely on, so that the guard changes before it stops being so
(BT-7120).

While `beamtalk_class_guard:changed/0` answers `false`, compiled code uses two kinds of facts about
other classes without looking them up:

- `{chain, Class, Chain}`: `Class` has the superclasses that `Chain` names
  (`beamtalk_superclass_chain:encode/1`);
- `{class_side, Class, Selector, Module, Fun}`: `Selector` sent to the class `Class` runs the
  compiled `Module:Fun` in the caller.

Each module gives its facts in its `-on_load` (`record/1`), before any of its code can run. The
facts are compared with the class table there, and again whenever a class changes. The first fact
that doesn't hold swaps the guard (`beamtalk_class_guard_swap`), and from then on compiled code
looks everything up, as it did before there was a guard.

**No change is missed.** `beamtalk_class_registrar` alone writes classes, and it also runs `record/1`.
So a module's facts are there either before a write, which then finds them, or after it, when they
are compared with what it wrote.

**A class that isn't loaded contradicts nothing.** Its caller can be loaded first, and the first use
of the class loads it. A class that is removed, renamed, or put into another module swaps the guard
whatever was recorded (`beamtalk_superclass_module`).

The facts of a module stay when it is loaded again, because processes can still run its old code. At
worst that swaps the guard for a fact that nobody relies on any more.
""".

-export([record/1, recorded/1, chain_changes/2, class_side_changed/1, check_class_side/0]).

-export_type([assumption/0]).

-define(TABLE, ?MODULE).

-type assumption() ::
    {chain, Class :: atom(), Chain :: atom()}
    | {class_side, Class :: atom(), Selector :: atom(), module(), Fun :: atom()}.

-doc "Called by a compiled module's `-on_load` with the facts its code relies on.".
-spec record([assumption()]) -> ok.
record(Assumptions) ->
    case beamtalk_class_registrar:assume(Assumptions) of
        ok -> ok;
        %% The registrar went away. Nobody compares the facts now, so nobody may rely on them.
        {error, Reason} -> beamtalk_class_guard_swap:note_change({not_recorded, Reason})
    end.

-doc "Keep `Assumptions` and compare them with the classes. Only the registrar calls it.".
-spec recorded([assumption()]) -> ok.
recorded(Assumptions) ->
    ok = beamtalk_ets_heir:ensure_shared_table(?TABLE, [
        bag, public, named_table, {read_concurrency, true}
    ]),
    true = ets:insert(?TABLE, [row(A) || A <- Assumptions]),
    lists:foreach(fun check/1, Assumptions).

-spec row(assumption()) -> tuple().
row({chain, Class, Chain}) -> {{chain, Class}, Chain};
row({class_side, Class, Selector, Module, Fun}) -> {{class_side, Class}, {Selector, Module, Fun}}.

-spec check(assumption()) -> ok.
check({chain, Class, Chain} = Assumption) ->
    case beamtalk_superclass_chain:of_class(Class) of
        undefined -> ok;
        Chain -> ok;
        Other -> broken(Assumption, Other)
    end;
check({class_side, Class, Selector, Module, Fun} = Assumption) ->
    case beamtalk_class_shadow_flags:class_side_target(Class, Selector) of
        unknown -> ok;
        {Module, Fun} -> ok;
        Other -> broken(Assumption, Other)
    end.

-doc "The chain of `Class` is about to become `New` (`undefined`: it is about to go).".
-spec chain_changes(atom(), atom()) -> ok.
chain_changes(Class, New) ->
    lists:foreach(
        fun
            ({_, Chain}) when Chain =:= New -> ok;
            ({_, Chain}) -> broken({chain, Class, Chain}, New)
        end,
        rows({chain, Class})
    ).

-doc """
Something that decides which function a class-side send to `Class` runs has changed. Called where
the keys of the call sites are erased (`beamtalk_class_shadow_flags:invalidate/1`), so a send by a
fact is never wrong for longer than a send by a key.
""".
-spec class_side_changed(atom()) -> ok.
class_side_changed(Class) ->
    lists:foreach(fun check_row/1, rows({class_side, Class})).

-doc "Compare all class-side facts. Before the runtime is ready no class answers for them.".
-spec check_class_side() -> ok.
check_class_side() ->
    lists:foreach(fun check_row/1, rows({class_side, '_'})).

-spec check_row(tuple()) -> ok.
check_row({{class_side, Class}, {Selector, Module, Fun}}) ->
    check({class_side, Class, Selector, Module, Fun}).

-spec rows(term()) -> [tuple()].
rows(Key) ->
    try
        ets:match_object(?TABLE, {Key, '_'})
    catch
        error:badarg -> []
    end.

-spec broken(assumption(), term()) -> ok.
broken(Assumption, Now) ->
    beamtalk_class_guard_swap:note_change({Assumption, Now}).
