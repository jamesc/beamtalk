%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_assumptions).

%%% **DDD Context:** Object System Context

-moduledoc """
What the loaded modules were compiled to rely on, so that a class's guard changes before it stops
being so (BT-7120).

While the guard of a class (`beamtalk_class_guard`) answers `false`, compiled code uses these facts
about the class without looking them up:

- `{module, Class}`: `Class` never left the module that it was in (`beamtalk_superclass_module`),
  which the facts below say too;
- `{chain, Class, Chain}`: `Class` has the superclasses that `Chain` names
  (`beamtalk_superclass_chain:encode/1`);
- `{class_side, Class, Selector, Module, Fun}`: `Selector` sent to the class `Class` runs the
  compiled `Module:Fun` in the caller;
- `{getter, Class, Selector}`: the compiler generated the method `Selector` of `Class` to answer the
  field of that name.

Each module gives its facts in its `-on_load` (`record/1`), before any of its code can run. That makes
the guards which aren't there yet. The facts are compared with the class table there, and again
whenever a class changes. The first fact about a class that doesn't hold changes the guard of that
class, and from then on compiled code looks everything about it up.

**No change is missed.** `beamtalk_class_registrar` alone writes classes, and it also runs `record/1`.
So a module's facts are there either before a write, which then finds them, or after it, when they
are compared with what it wrote. `check_class_side/0` runs in another process. So `recorded/1` makes
the guards, then the rows, and compares last: whoever finds a fact finds its guard too. A write that
changes several classes, such as another superclass for one that has subclasses, changes the guard of
each before it writes that class. When a guard can't be changed, the registrar ends, and the next one
compares all facts.

**A class that isn't loaded contradicts nothing**, unlike one that is loaded without a superclass. Its
caller can be loaded first, also after the superclass that defines the method, and the facts are
compared when the class is loaded. A call before that runs the method that the source names. When the
module of the class isn't on the node, the guard changes: the send then looks the class up and raises
`class_not_found`. A module that goes away later, or that can't be loaded, leaves `undef` at the call,
which `beamtalk_exception_handler` turns into the same error; a method that the class inherits still
runs. A class that the runtime refuses, or that is removed, renamed, or put into another module,
changes its guard whatever was recorded.

The facts of a module stay when it is loaded again, because processes can still run its old code. At
worst that changes a guard for a fact that nobody relies on any more.
""".

-export([
    start/0,
    record/1,
    recorded/1,
    chain_changes/2,
    getters_change/2,
    class_side_changes/2,
    class_side_changed/1,
    check_class_side/0
]).

-export_type([assumption/0, class_side/0]).

-define(TABLE, ?MODULE).
-define(DECLARED, {?MODULE, declared}).

-type assumption() ::
    {module, Class :: atom()}
    | {chain, Class :: atom(), Chain :: atom()}
    | {class_side, Class :: atom(), Selector :: atom(), module(), Fun :: atom()}
    | {getter, Class :: atom(), Selector :: atom()}.
%% The class side of a class as its row will say. `selectors` has the ones of `funs` too. A class
%% that `is_abstract` refuses `new` and `new:`, whoever defines them.
-type class_side() :: #{
    module := module() | undefined,
    superclass := atom(),
    selectors := [atom()],
    funs := [atom()],
    is_abstract := boolean() | undefined
}.

-doc """
The registrar starts. One that was killed between a write and the comparison left facts that nobody
compared, so all are compared now. Facts that are gone with their table can't be: nobody may rely on
them.
""".
-spec start() -> ok.
start() ->
    Lost = ets:whereis(?TABLE) =:= undefined andalso persistent_term:get(?TABLE, false),
    case Lost of
        true -> beamtalk_class_guard:change_all(facts_lost);
        false -> ok
    end,
    ok = ensure_table(),
    lists:foreach(fun compare_row/1, ets:tab2list(?TABLE)).

-spec ensure_table() -> ok.
ensure_table() ->
    beamtalk_ets_heir:ensure_shared_table(?TABLE, [
        bag, public, named_table, {read_concurrency, true}
    ]).

-doc "Called by a compiled module's `-on_load` with the facts its code relies on.".
-spec record([assumption()]) -> ok.
record(Assumptions) ->
    case beamtalk_class_registrar:assume(Assumptions) of
        ok -> ok;
        %% The registrar went away. Nobody compares the facts now, so nobody may rely on them.
        {error, Reason} -> set_guards([{A, {not_recorded, Reason}} || A <- Assumptions])
    end.

-doc "Keep `Assumptions` and compare them with the classes. Only the registrar calls it.".
-spec recorded([assumption()]) -> ok.
recorded(Assumptions) ->
    ok = ensure_table(),
    persistent_term:get(?TABLE, false) orelse persistent_term:put(?TABLE, true),
    Facts = Assumptions ++ [{module, Class} || Class <- package_classes(Assumptions)],
    %% The guards come first, and the comparison after the rows can be seen. A change is compared
    %% outside the registrar too (`check_class_side/0`): one that comes before the rows is found
    %% here, and one that comes after them finds a guard to change.
    ok = set_guards([{Fact, unless_moved(Fact)} || Fact <- Facts]),
    true = ets:insert(?TABLE, [row(A) || A <- Assumptions, element(1, A) =/= module]),
    set_guards([{Fact, Now} || Fact <- Facts, Now <- [check_new(Fact)], Now =/= ok]).

%% When a class has no guard yet, the classes of each package that is new since the last time get
%% theirs too. A module costs more to load the more there are, and a hundred in one batch cost
%% about as much as one: without this a package of 2,000 classes took half as long again to load.
-spec package_classes([assumption()]) -> [atom()].
package_classes(Assumptions) ->
    case lists:any(fun(A) -> is_unguarded(element(2, A)) end, Assumptions) of
        true ->
            lists:append([
                new_package_classes(App)
             || {App, _, _} <- application:loaded_applications()
            ]);
        false ->
            []
    end.

-spec is_unguarded(atom()) -> boolean().
is_unguarded(Class) ->
    beamtalk_class_guard:has_changed(Class) =:= none.

-spec new_package_classes(atom()) -> [atom()].
new_package_classes(App) ->
    case declared() of
        #{App := _} ->
            [];
        Declared ->
            Modules = beamtalk_package:declared_modules(App),
            ok = persistent_term:put(?DECLARED, Declared#{App => Modules}),
            maps:keys(Modules)
    end.

%% The classes that each application had declared when it was first seen, with their modules. Only the
%% registrar writes it.
-spec declared() -> #{App :: atom() => #{Class :: atom() => module() | undefined}}.
declared() ->
    persistent_term:get(?DECLARED, #{}).

%% The guard of each class that is mentioned, all loaded at once.
-spec set_guards([{assumption(), ok | term()}]) -> ok.
set_guards(Checked) ->
    States = lists:foldl(
        fun
            ({Fact, ok}, Acc) -> maps:merge(#{element(2, Fact) => unchanged}, Acc);
            ({Fact, Now}, Acc) -> Acc#{element(2, Fact) => {changed, {Fact, Now}}}
        end,
        #{},
        Checked
    ),
    beamtalk_class_guard:set(maps:to_list(States)).

-spec check_new(assumption()) -> ok | term().
check_new(Fact) ->
    case unless_moved(Fact) of
        ok when element(1, Fact) =/= module -> check(Fact);
        Known -> Known
    end.

%% A class that moved before is looked up, also by code that is compiled against where it is now.
-spec unless_moved(assumption()) -> ok | moved.
unless_moved(Fact) ->
    case beamtalk_superclass_module:has_moved(element(2, Fact)) of
        true -> moved;
        false -> ok
    end.

-spec row(assumption()) -> tuple().
row({chain, Class, Chain}) -> {{chain, Class}, Chain};
row({class_side, Class, Selector, Module, Fun}) -> {{class_side, Class}, {Selector, Module, Fun}};
row({getter, Class, Selector}) -> {{getter, Class}, Selector}.

-spec assumption(tuple()) -> assumption().
assumption({{chain, Class}, Chain}) ->
    {chain, Class, Chain};
assumption({{getter, Class}, Selector}) ->
    {getter, Class, Selector};
assumption({{class_side, Class}, {Selector, Module, Fun}}) ->
    {class_side, Class, Selector, Module, Fun}.

%% `ok`, or what is so instead.
-spec check(assumption()) -> ok | term().
check({chain, Class, Chain}) ->
    case beamtalk_superclass_chain:of_class(Class) of
        Chain ->
            ok;
        undefined ->
            case beamtalk_class_registry:class_exists(Class) of
                true -> superclass_missing;
                false -> ok
            end;
        Other ->
            {chain, Other}
    end;
check({getter, Class, Selector}) ->
    case
        beamtalk_class_registry:class_exists(Class) andalso
            not lists:member(Selector, beamtalk_class_metadata:lookup_slot_getters(Class))
    of
        true -> no_getter;
        false -> ok
    end;
check({class_side, Class, Selector, Module, Fun}) ->
    case beamtalk_class_shadow_flags:class_side_target(Class, Selector) of
        unknown -> check_absent(Class, Module);
        {Module, Fun} -> ok;
        Other -> {class_side, Other}
    end.

%% No class answers before the runtime is ready (`check_class_side/0` asks again then), nor does one
%% without its superclasses. A class that isn't loaded is compared when its module is, if there is one.
-spec check_absent(atom(), module()) -> ok | term().
check_absent(Class, Module) ->
    case beamtalk_class_registry:class_exists(Class) of
        true ->
            case beamtalk_class_shadow_flags:is_ready() of
                true -> superclass_missing;
                false -> ok
            end;
        false ->
            case lists:any(fun can_load/1, modules_of(Class, Module)) of
                true -> ok;
                false -> no_module
            end
    end.

%% The module that the class itself is in, which its package says. A fact names the one that defines
%% the method, which is another one for a method of a superclass (BT-7120).
-spec modules_of(atom(), module()) -> [module()].
modules_of(Class, Definer) ->
    case [Module || #{Class := Module} <- maps:values(declared()), Module =/= undefined] of
        [] -> [Definer];
        Modules -> Modules
    end.

-spec can_load(module()) -> boolean().
can_load(Module) ->
    not erlang:module_loaded(Module) andalso
        is_list(code:where_is_file(atom_to_list(Module) ++ ".beam")).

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

-doc "`Class` is about to be published with the generated getters `New`.".
-spec getters_change(atom(), [atom()]) -> ok.
getters_change(Class, New) ->
    lists:foreach(
        fun({_, Selector}) ->
            lists:member(Selector, New) orelse broken({getter, Class, Selector}, no_getter)
        end,
        rows({getter, Class})
    ).

-doc """
The class side of `Class` is about to become `Next`, or to go (`gone`). The guards change of the
classes that will run something else for a selector than a recorded fact says: `Class`, and the
classes below it that inherit the method.
""".
-spec class_side_changes(atom(), class_side() | gone) -> ok.
class_side_changes(Class, gone) ->
    walk_class_side(Class, nobody, [], #{});
class_side_changes(Class, #{superclass := Superclass, is_abstract := IsAbstract} = Next) ->
    %% Of `Class` alone: a class below may be concrete.
    lists:foreach(
        fun({_, {Selector, Module, Fun}}) ->
            IsAbstract =/= false andalso
                (Selector =:= new orelse Selector =:= 'new:') andalso
                broken({class_side, Class, Selector, Module, Fun}, abstract)
        end,
        rows({class_side, Class})
    ),
    After =
        case superclasses_answer(Superclass) of
            true -> fun(Fact, Below) -> check_after(Fact, Below, Next) end;
            false -> nobody
        end,
    walk_class_side(Class, After, [], #{}).

%% Before the runtime is ready no class answers (`check_absent/2`).
-spec superclasses_answer(atom()) -> boolean().
superclasses_answer(Superclass) ->
    Superclass =:= none orelse
        beamtalk_superclass_chain:has_all_superclasses(Superclass) orelse
        not beamtalk_class_shadow_flags:is_ready().

%% `check/1` with the row that is about to be written: it asks what
%% `beamtalk_class_shadow_flags:class_side_target/2` asks. `Below`: the modules of the classes from
%% the fact's own up to the one that changes, whose own methods still win. A supervisor starts its
%% tree whoever defines the method, so that is decided first.
-spec check_after(assumption(), [module()], class_side()) -> ok | term().
check_after({class_side, _, Selector, Module, _}, Below, Next) ->
    #{module := Own, superclass := Superclass, selectors := Selectors, funs := Funs} = Next,
    Starts =
        beamtalk_class_dispatch:is_supervisor_start(Selector) andalso
            beamtalk_supervisor:is_supervisor(Superclass),
    IsBelow = lists:member(Module, Below),
    case {lists:member(Selector, Funs), lists:member(Selector, Selectors)} of
        _ when Starts -> supervisor_start;
        _ when IsBelow -> ok;
        {true, _} -> class_fun;
        {false, true} when Own =:= Module -> ok;
        {false, true} -> {class_side, Own};
        {false, false} -> inherited(Superclass, Selector, Module)
    end.

-spec inherited(atom(), atom(), module()) -> ok | term().
inherited(Superclass, Selector, Module) ->
    case beamtalk_class_dispatch:find_class_side_method_from_class(Selector, Superclass) of
        {method, Definer, Module} ->
            case beamtalk_class_dispatch:class_method_body(Definer, Selector) of
                compiled -> ok;
                _ -> class_fun
            end;
        Other ->
            %% Before the runtime is ready a class above can be missing (`check_absent/2`).
            case beamtalk_class_shadow_flags:is_ready() of
                true -> {class_side, Other};
                false -> ok
            end
    end.

%% `Below` is for `check_after/3`. When the class that changes goes (`nobody`), a class without all
%% its superclasses answers nothing.
-spec walk_class_side(
    atom(),
    nobody | fun((assumption(), [module()]) -> ok | term()),
    [module()],
    #{atom() => true}
) -> ok.
walk_class_side(Class, _After, _Below, Seen) when is_map_key(Class, Seen) ->
    ok;
walk_class_side(Class, After, Below, Seen) ->
    lists:foreach(
        fun(Row) ->
            Fact = assumption(Row),
            Now =
                case After of
                    nobody -> superclass_missing;
                    _ -> After(Fact, Below)
                end,
            Now =:= ok orelse broken(Fact, Now)
        end,
        rows({class_side, Class})
    ),
    lists:foreach(
        fun(Sub) ->
            SubModules =
                case beamtalk_class_metadata:lookup_module(Sub) of
                    {ok, Module} -> [Module];
                    not_found -> []
                end,
            walk_class_side(Sub, After, SubModules ++ Below, Seen#{Class => true})
        end,
        beamtalk_class_metadata:match_subclasses(Class)
    ).

-doc """
Something that decides which function a class-side send to `Class` runs has changed. Called where
the keys of the call sites are erased (`beamtalk_class_shadow_flags:invalidate/1`). The guards have
changed before (`class_side_changes/2`); this compares with what was written.
""".
-spec class_side_changed(atom()) -> ok.
class_side_changed(Class) ->
    lists:foreach(fun compare_row/1, rows({class_side, Class})).

-doc "Compare all class-side facts. Before the runtime is ready no class answers for them.".
-spec check_class_side() -> ok.
check_class_side() ->
    lists:foreach(fun compare_row/1, rows({class_side, '_'})).

-spec compare_row(tuple()) -> ok.
compare_row(Row) ->
    Fact = assumption(Row),
    case check(Fact) of
        ok -> ok;
        Now -> broken(Fact, Now)
    end.

-spec rows(term()) -> [tuple()].
rows(Key) ->
    try
        ets:match_object(?TABLE, {Key, '_'})
    catch
        error:badarg -> []
    end.

-spec broken(assumption(), term()) -> ok.
broken(Assumption, Now) ->
    beamtalk_class_guard:change(element(2, Assumption), {Assumption, Now}).
