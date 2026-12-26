%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_side_model_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
Model of the compiled shortcuts on the class side (ADR 0162, ADR 0166; BT-6614).

Compiled code does not look a class method up on every send. It reads a `persistent_term`
that an earlier look-up left, and calls the compiled function, or answers the literal, that
the look-up found:

- a class-side self-send reads the class's derived key
  (`beamtalk_class_shadow_flags:derived_key/1`);
- a send to a class named in the code reads the class's static calls
  (`beamtalk_class_shadow_flags:static_calls_key/1`), for a method of the class or an
  inherited one, and for one whose body is a literal;
- `x isKindOf: C` reads whether `C` exists and whether it left `Object`
  (`beamtalk_class_outside_object`), and then a memo of the class's ancestors.

The model runs loads, `ClassBuilder` registrations, class-side funs, removals and renames in
any order, and requires that no shortcut gives another answer than the ordinary look-up. It
judges in two ways:

- `ordinary/2` finds the method by walking the class rows, the funs and the superclasses. It
  reads no flag, no key and no memo. After every change (`stale_keys/0`), each key that is
  installed must name what `ordinary/2` finds. At the end of a case (`disagreements/0`) each
  kind of send must answer what `ordinary/2` finds.
- In a sequential case each answer must also be the one the model state gives, so a row that is
  itself wrong is found too.

In a parallel case a send that overlaps a change may see it before, after or half done. Such a
send only has to end as a send can end: with an answer of some method of the pool, or as not
understood. The check at the end of the case, when nothing runs, finds a key that a race left.

The classes are modules that register from `-on_load`, as compiled classes do, with the call
sites of `class_reference.rs` and `class_send.rs` written out here. `compile_variant/3`,
`site/3` and `kind_site/2` have to follow the compiler.

`beamtalk_class_registry_model_tests` is the model of the registry itself: rows, held class
objects, constructors, a killed registrar. Not modelled here either: `new` (the key
`{Module, new, Tag}`), `super` sends, signals raised in the caller, and the rename of a compiled
class, which the workspace does by compiling its source again.

One disagreement is accepted (`right_kind/4`): compiled `x isKindOf: C` answers `true` for an
instance of exactly `C` while a superclass of `C` is not loaded, and the send is not understood
(`docs/known-limitations.md`).

## What it catches

Each of these changes to the runtime makes the sequential property fail:

- `beamtalk_class_shadow_flags`: a class with a fun counts as not shadowed (so its derived key
  is true); an erase leaves the derived key, or the static calls; `invalidate/1` leaves the keys
  of the subclasses; a literal's key is installed without a comparison of the literal; a fun on
  the class that defines an inherited method is ignored (this one needs more cases than a pull
  request runs).
- `beamtalk_class_metadata`: a publish or a removal erases no key; a publish does not set the
  fun flag; the memo of derived facts is not dropped.
- `beamtalk_class_outside_object`: a class that leaves `Object` is not noted, or its subclasses
  are not (more cases again).

The parallel property alone finds a publish that erases the keys before it writes the row and not
after. It does not find an installer that skips its second check under the class's tag lock
(`static_call_target/4`): not one of 4,000 cases hit that window.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").

%% PropEr callbacks
-export([initial_state/0, command/1, precondition/2, next_state/3, postcondition/3]).
-export([reset/0, around_case/1, real_time_order/0, pull_request_enabled/0]).
%% Commands
-export([
    load/3, build/3, install_fun/3, remove_fun/2, remove/1, rename/2, sends/3, self_send/1, kind/2
]).
%% For `beamtalk_class_side_parallel_model_tests`
-export([setup/0, teardown/1]).
%% For `beamtalk_class_guard_model_tests`, which runs these commands too
-export([
    ancestors/1,
    any_selector/0,
    chain/2,
    change/2,
    dynamic/2,
    ending/2,
    function/1,
    known/1,
    loading/1,
    module_of/1,
    names/0,
    ordinary/2,
    outcome/1,
    run/3
]).
%% Called by the modules of the pool
-export([registers/1]).

%% Lowest first: a class's superclass is one of a lower rank, so there is no cycle. The last
%% one is the other name of the second, and has no module.
-define(A, 'BT6614SideA').
-define(B, 'BT6614SideB').
-define(C, 'BT6614SideC').
% Its name is so long that no atom holds the chain of a class below it (`beamtalk_superclass_chain`).
-define(RENAMED,
    'BT6614SideRxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx'
).
-define(NAMES, [?A, ?B, ?C, ?RENAMED]).
-define(MODULES, #{?A => bt6614_side_a, ?B => bt6614_side_b, ?C => bt6614_side_c}).
-define(SELECTORS, [alpha, beta]).
%% What a module defines. `{method, N}` is a method, `{literal, N}` one whose body is a literal, and
%% `{bound, N}` a method that the class's constructor owner runs, not the caller.
-define(VARIANTS, #{
    1 => #{},
    2 => #{alpha => {method, 1}, beta => {method, 1}},
    3 => #{alpha => {method, 2}},
    4 => #{beta => {method, 2}},
    5 => #{alpha => {literal, 1}, beta => {method, 1}},
    6 => #{alpha => {literal, 2}, beta => {literal, 1}},
    7 => #{alpha => {method, 1}, beta => {literal, 2}},
    8 => #{alpha => {bound, 1}, beta => {method, 1}}
}).
%% Fewer than the usual 100: a load of a module takes over a millisecond, and a case has several.
%% Every change listed above that a pull request catches fails by case 60.
-define(PULL_REQUEST_CASES, 65).
-define(LOADS, bt6614_side_loads).
-define(OUTSIDE(Name), {beamtalk_class_outside_object, Name}).

%%% ===========================================================================
%%% Properties
%%% ===========================================================================

sequential_test_() ->
    {setup, fun setup/0, fun teardown/1,
        {timeout, 900, fun() -> [probe(N) || N <- lists:seq(1, 4)] end}}.

probe(N) ->
    erlang:put(probe_loads, []),
    {Us, _} = timer:tc(fun() ->
        beamtalk_test_model:check(sequential, ?MODULE, #{cases => ?PULL_REQUEST_CASES})
    end),
    Loads = lists:sort(erlang:get(probe_loads)),
    L = length(Loads),
    Trivial = fun(Extra) ->
        {M, B} = beamtalk_test_module:compile(["-module(probe_trivial).\n-export([a/0]).\n", Extra]),
        T = lists:sort([
            element(1, timer:tc(fun() -> beamtalk_test_module:load_binary(M, B) end))
         || _ <- lists:seq(1, 50)
        ]),
        {lists:nth(25, T), lists:last(T)}
    end,
    Plain = Trivial("a() -> 1.\n"),
    Literal = Trivial("a() -> {a, [1, 2, 3]}.\n"),
    Pt = lists:sort([
        element(1, timer:tc(fun() -> persistent_term:put(probe_key, {X, x}) end))
     || X <- lists:seq(1, 50)
    ]),
    Idle = lists:sort([
        element(1, timer:tc(fun() -> gen_server:call(beamtalk_class_registrar, sync) end))
     || _ <- lists:seq(1, 50)
    ]),
    ok = file:write_file(
        "model-probe.txt",
        io_lib:format(
            "round ~0p: total ~0p ms; ~0p loads, ~0p ms in loads, median ~0p us, p90 ~0p us, max ~0p us; trivial load {median,max} ~0p us, with a literal ~0p us; persistent_term put median ~0p us; registrar sync median ~0p us; "
            "processes ~0p, modules ~0p, persistent terms ~0p, atoms ~0p, memory ~0p MB, schedulers ~0p, otp ~s, code_server heap ~0p~n",
            [
                N,
                Us div 1000,
                L,
                lists:sum(Loads) div 1000,
                lists:nth(L div 2, Loads),
                lists:nth(L * 9 div 10, Loads),
                lists:last(Loads),
                Plain,
                Literal,
                lists:nth(25, Pt),
                lists:nth(25, Idle),
                erlang:system_info(process_count),
                length(code:all_loaded()),
                maps:get(count, persistent_term:info()),
                erlang:system_info(atom_count),
                erlang:memory(total) div 1048576,
                erlang:system_info(schedulers_online),
                erlang:system_info(otp_release),
                process_info(whereis(code_server), [message_queue_len, total_heap_size])
            ]
        ),
        [append]
    ),
    ok.

%% Only when BT_MODEL_CASES is set (the nightly run and `just test-models-soak`). The parallel
%% property is in `beamtalk_class_side_parallel_model_tests`.
soak_test_() ->
    beamtalk_test_model:soak([sequential], ?MODULE, fun setup/0, fun teardown/1).

pull_request_enabled() -> true.

%% With it a command learns whether another branch runs (`beamtalk_test_model:concurrent/0`).
real_time_order() -> true.

%%% ===========================================================================
%%% Fixture
%%% ===========================================================================

setup() ->
    _ = beamtalk_test_boot:registry(),
    StopOwners = beamtalk_test_boot:constructor_owners(),
    Registrar = beamtalk_test_boot:ensure_server(beamtalk_class_registrar, [], #{unlink => true}),
    Roots = [
        root(Root, Super)
     || {Root, Super} <- [{'ProtoObject', none}, {'Object', 'ProtoObject'}]
    ],
    ?LOADS = ets:new(?LOADS, [named_table, public, set]),
    [
        true = ets:insert(?LOADS, {{Name, Number}, compile_variant(Name, Module, Methods)})
     || {Name, Module} <- maps:to_list(?MODULES),
        {Number, Methods} <- maps:to_list(?VARIANTS)
    ],
    %% A node that has not started the runtime installs no key (BT-3676).
    Ready = beamtalk_class_shadow_flags:is_ready(),
    ok = beamtalk_class_shadow_flags:mark_ready(),
    ok = reset(),
    #{registrar => Registrar, stop_owners => StopOwners, ready => Ready, roots => Roots}.

teardown(#{registrar := Registrar, stop_owners := StopOwners, ready := Ready, roots := Roots}) ->
    ok = reset(),
    Ready orelse persistent_term:erase(beamtalk_class_shadow_ready),
    [ok = beamtalk_class_registrar:remove(Root) || {made, Root} <- Roots],
    [ok = beamtalk_test_module:unload(Module) || Module <- maps:values(?MODULES)],
    true = ets:delete(?LOADS),
    ok = beamtalk_test_boot:stop_server(Registrar),
    ok = StopOwners().

%% The two classes the pool stands on, unless the node has the standard library.
root(Name, Superclass) ->
    case beamtalk_class_registry:class_exists(Name) of
        true ->
            {found, Name};
        false ->
            {ok, Name} = beamtalk_class_registrar:register(Name, #{superclass => Superclass}),
            {made, Name}
    end.

%% A compiled class: its class methods, a class method `viaSelf` that is `self alpha`, and the
%% `-on_load` that registers it while the module's old code is still the current one.
compile_variant(Name, Module, Methods) ->
    Literals = #{Sel => literal(Name, Sel, N) || Sel := {literal, N} <- Methods},
    Meta = #{
        module_abi => beamtalk_module_abi:abi(),
        fields => [],
        method_info => #{},
        class_method_info => maps:map(fun(_, _) -> #{arity => 0} end, Methods#{viaSelf => self}),
        constant_class_methods => Literals,
        %% For `beamtalk_class_guard_model_tests`: some variants have a generated getter.
        slot_getters => [value || #{alpha := {method, _}} <- [Methods]],
        process_bound_class_selectors => [new, spawn] ++ [Sel || Sel := {bound, _} <- Methods]
    },
    ViaSelf =
        case Methods of
            #{alpha := _} ->
                io_lib:format(
                    "class_viaSelf(Self) ->\n"
                    "  case element(2, Self) of\n"
                    "    ~p -> case persistent_term:get(~p, false) of\n"
                    "      true -> class_alpha(Self);\n"
                    "      _ -> case beamtalk_class_dispatch:class_self_direct_ok(\n"
                    "             element(2, Self), ~p, ~p, alpha) of\n"
                    "        true -> class_alpha(Self);\n"
                    "        _ -> beamtalk_class_dispatch:class_self_send(Self, alpha, [])\n"
                    "      end end;\n"
                    "    _ -> beamtalk_class_dispatch:class_self_send(Self, alpha, [])\n"
                    "  end.\n",
                    [Name, tag(Name), tag(Name), Name]
                );
            #{} ->
                "class_viaSelf(Self) -> beamtalk_class_dispatch:class_self_send(Self, alpha, []).\n"
        end,
    {Module, Beam} = beamtalk_test_module:compile([
        io_lib:format("-module(~p).\n-on_load(register_class/0).\n", [Module]),
        io_lib:format(
            "-export(['__beamtalk_meta'/0, '$handle_undefined_function'/2, class_viaSelf/1~s]).\n",
            [
                [io_lib:format(", ~p/1", [function(Sel)]) || Sel <- maps:keys(Methods)]
            ]
        ),
        io_lib:format("'__beamtalk_meta'() -> ~0p.\n", [Meta]),
        %% As the compiler generates it: a call of a method that a reload took away is a send.
        io_lib:format(
            "'$handle_undefined_function'(F, Args) ->\n"
            "  beamtalk_class_dispatch:undefined_class_function(~p, ~p, F, Args).\n",
            [Module, Name]
        ),
        io_lib:format("register_class() -> ~p:registers(~p).\n", [?MODULE, Name]),
        ViaSelf,
        [
            case Kind of
                literal ->
                    io_lib:format("~p(_) -> ~p.\n", [function(Sel), literal(Name, Sel, N)]);
                _ ->
                    io_lib:format("~p(Self) -> {~p, ~p, ~p, element(2, Self)}.\n", [
                        function(Sel), Name, Sel, N
                    ])
            end
         || Sel := {Kind, N} <- Methods
        ]
    ]),
    {Module, Beam, Meta}.

literal(Name, Sel, N) -> list_to_atom(lists:concat([Name, "_", Sel, "_", N])).

function(Sel) -> list_to_atom("class_" ++ atom_to_list(Sel)).

tag(Name) -> beamtalk_class_registry:class_object_tag(Name).

names() -> ?NAMES.

module_of(Name) -> maps:get(Name, ?MODULES, bt6614_side_none).

%% Per case, by name (decision 2). It cleans up after a runtime that does not, so that one case
%% cannot make the next one fail.
reset() ->
    ok = remove_pool(),
    lists:foreach(
        fun(Name) ->
            _ = persistent_term:erase(tag(Name)),
            _ = persistent_term:erase(beamtalk_class_shadow_flags:static_calls_key(tag(Name))),
            %% Never cleared in a running system, so a class that was outside `Object` in one
            %% case would hide the flag's absence from all later ones.
            _ = persistent_term:erase(?OUTSIDE(Name))
        end,
        ?NAMES
    ).

remove_pool() ->
    lists:foreach(fun beamtalk_class_registrar:remove/1, lists:reverse(?NAMES)).

%% The commands of one case, and then the check of what they leave: with the classes there, and
%% with them gone. What it finds is the result of the case, so the case is saved and shrunk.
around_case(Fun) ->
    beamtalk_test_log:quietly(fun() ->
        Result = Fun(),
        Wrong = disagreements(),
        ok = remove_pool(),
        Left = [{left, Key} || Key <- stale_keys()],
        ok = reset(),
        case {Result, Wrong ++ Left} of
            {_, []} -> Result;
            {{History, State, ok}, Found} -> {History, State, {disagreements, Found}};
            {{ok, History}, Found} -> {{disagreements, Found}, History};
            {{_History, _State, _Failed}, _} -> Result;
            {{_Failed, _History}, _} -> Result
        end
    end).

%%% ===========================================================================
%%% Changes
%%% ===========================================================================

%% Load the module of `Name`, variant `Number`, as a compiled class under `Super`.
load(Name, Number, Super) ->
    [{_, {Module, Beam, Meta}}] = ets:lookup(?LOADS, {Name, Number}),
    changed(fun() ->
        true = ets:insert(?LOADS, {Name, Module, Super, Meta}),
        {Us, R} = timer:tc(fun() -> beamtalk_test_module:load_binary(Module, Beam) end),
        case erlang:get(probe_loads) of
            undefined -> ok;
            Ls -> erlang:put(probe_loads, [Us | Ls])
        end,
        R
    end).

%% `register_class/0` of a compiled module.
registers(Name) ->
    [{Name, Module, Super, Meta}] = ets:lookup(?LOADS, Name),
    {ok, Name} = beamtalk_class_builder:register(#{
        className => Name,
        superclassRef => Super,
        moduleName => Module,
        meta => Meta#{superclass => Super}
    }),
    ok.

%% `ClassBuilder ... classMethods: #{...}; register`: a class of funs, without a module.
build(Name, Super, Funs) ->
    changed(fun() ->
        Answer = beamtalk_class_builder:register(#{
            className => Name,
            superclassRef => Super,
            classMethods => maps:map(fun(Sel, N) -> class_fun(Name, Sel, N) end, Funs)
        }),
        case Answer of
            {ok, Name} -> ok;
            {error, #beamtalk_error{kind = class_not_found}} -> no_superclass
        end
    end).

%% A fun over whatever a compiled class has for the selector. No Beamtalk code can do this
%% today: `ClassBuilder` replaces the compiled methods, too. The shortcuts must hold when it can.
install_fun(Name, Sel, N) ->
    changed(fun() ->
        beamtalk_test_class_row:install_class_fun(Name, Sel, class_fun(Name, Sel, N))
    end).

%% `Foo class removeSelector: #sel` of a fun.
remove_fun(Name, Sel) ->
    changed(fun() -> beamtalk_class_registrar:remove_class_method(Name, Sel) end).

remove(Name) ->
    changed(fun() -> beamtalk_class_registrar:remove(Name) end).

rename(Old, New) ->
    changed(fun() -> beamtalk_class_registrar:rename(Old, New) end).

class_fun(Name, Sel, N) ->
    fun(Self) -> {Name, Sel, {'fun', N}, beamtalk_class_object:name(Self)} end.

%% One change at a time, as the workspace's single writer makes them (ADR 0157); sends and
%% `isKindOf:` race them. `install_class_fun/3` writes the row in two steps outside the
%% registrar, and the code server refuses two loads of one module at once (`not_purged`).
%% While another branch runs, its change may be the one that is not finished.
changed(Change) ->
    Answer = beamtalk_fifo_lock:with_lock_or_raise(
        {?MODULE, change}, infinity, {?MODULE, change}, Change
    ),
    case beamtalk_test_model:concurrent() of
        true -> raced;
        false -> {Answer, stale_keys()}
    end.

%%% ===========================================================================
%%% Sends
%%% ===========================================================================

%% `Name sel` from code: looked up, through a call site that was compiled when the pool was in
%% another state (`Before`), and through the ones a compiler would write now.
sends(Name, Sel, Before) ->
    Now =
        case ordinary(Name, Sel) of
            {method, Definer, _} -> [Definer];
            {literal, Definer, Value} -> [Definer, {constant, Definer, Value}];
            _ -> []
        end,
    Sites = lists:usort([Before | Now]),
    answers([{look_up, dynamic(Name, Sel)} | [{Site, site(Site, Name, Sel)} || Site <- Sites]]).

%% A class-side self-send, in the method `viaSelf`.
self_send(Name) -> answers([{self_send, dynamic(Name, viaSelf)}]).

answers(Answers) ->
    case beamtalk_test_model:concurrent() of
        true -> {raced, Answers};
        false -> Answers
    end.

dynamic(Name, Sel) ->
    outcome(fun() -> beamtalk_object_class:class_send(Name, Sel, []) end).

%% BT-4900: kept hand-written, as the error kind is an answer to compare, not an assertion.
outcome(Send) ->
    try
        Send()
    catch
        error:#{error := #beamtalk_error{kind = Kind}} when
            Kind =:= does_not_understand; Kind =:= class_not_found
        ->
            Kind
    end.

%% The call site of a send to a class named in the code (`class_send.rs`).
site({constant, Owner, Value}, Name, Sel) ->
    Key = {constant_value, Value, module_of(Owner), function(Sel), tag(Name)},
    direct(Key, Name, Sel, fun(_) -> Value end);
site(Owner, Name, Sel) ->
    Module = module_of(Owner),
    Function = function(Sel),
    direct({Module, Function, tag(Name)}, Name, Sel, fun(Ref) -> Module:Function(Ref) end).

direct(Key, Name, Sel, Answer) ->
    Ref =
        case installed(Name) of
            #{Key := Installed} -> Installed;
            _ -> beamtalk_class_shadow_flags:static_call_target(Key, Name, Sel, 1)
        end,
    case Ref of
        false -> dynamic(Name, Sel);
        _ -> outcome(fun() -> Answer(Ref) end)
    end.

installed(Name) ->
    persistent_term:get(beamtalk_class_shadow_flags:static_calls_key(tag(Name)), #{}).

%% `x isKindOf: Kind` for an instance of `Name` (`intrinsics/object.rs`): the answer the call
%% site gives itself, or `sent` when it leaves the answer to a send.
kind(Name, Kind) ->
    Answer = kind_site(Name, Kind),
    case beamtalk_test_model:concurrent() of
        true -> {raced, [{is_kind_of, Answer}]};
        false -> Answer
    end.

kind_site(Name, Kind) ->
    case beamtalk_class_registry:class_exists(Kind) of
        false ->
            sent;
        true when Name =:= Kind ->
            case beamtalk_class_outside_object:is_set(Kind) of
                true -> sent;
                false -> true
            end;
        true ->
            case beamtalk_behaviour_intrinsics:isKindOfNamed(#{?BT_CLASS_TAG_KEY => Name}, Kind) of
                undecided -> sent;
                Answer -> Answer
            end
    end.

%%% ===========================================================================
%%% The ordinary look-up, from the rows
%%% ===========================================================================

%% What answers `Name sel`: `{method, Definer, Module}`, `{literal, Definer, Value}`,
%% `{'fun', Fun}`, or the error.
ordinary(Name, Sel) ->
    case beamtalk_class_metadata:lookup_superclass(Name) of
        not_found -> class_not_found;
        {ok, _} -> look_up(Name, Sel)
    end.

look_up(Name, Sel) ->
    case beamtalk_class_metadata:lookup_superclass(Name) of
        {ok, Super} ->
            case
                {
                    beamtalk_class_metadata:lookup_class_method_fun(Name, Sel),
                    beamtalk_class_metadata:lookup_method_records(Name, class)
                }
            of
                {{ok, #{block := Fun}}, _} ->
                    {'fun', Fun};
                {error, #{Sel := _}} ->
                    case beamtalk_class_metadata:lookup_module(Name) of
                        {ok, Module} -> compiled(Module, Name, Sel);
                        %% Removed since the first read, in a parallel case.
                        not_found -> class_not_found
                    end;
                {error, #{}} ->
                    look_up(Super, Sel)
            end;
        not_found ->
            does_not_understand
    end.

%% The literal is read from the module that is loaded, not from the row. A class of funs has no
%% module; its record without its fun is what a reader can see while the fun is being removed.
compiled(Module, Name, Sel) ->
    case
        erlang:function_exported(Module, '__beamtalk_meta', 0) andalso Module:'__beamtalk_meta'()
    of
        false -> {no_body, Name};
        #{constant_class_methods := #{Sel := Value}} -> {literal, Name, Value};
        #{} -> {method, Name, Module}
    end.

run({'fun', Fun}, Name, _Sel) ->
    Fun(beamtalk_class_object:new(Name));
run({method, _, Module}, Name, Sel) ->
    Function = function(Sel),
    Module:Function(beamtalk_class_object:new(Name));
run({literal, _, Value}, _Name, _Sel) ->
    Value;
run(Error, _Name, _Sel) ->
    Error.

%% The superclasses of `Name` from the rows, itself first, and how the walk ends: at `Object`,
%% `outside` it, at a superclass that is `missing`, or `gone` when there is no class `Name`.
ancestors(Name) ->
    case beamtalk_class_metadata:lookup_superclass(Name) of
        not_found -> {[], gone};
        _ -> ancestors(Name, [])
    end.

ancestors('Object', Above) ->
    {Above, object};
ancestors(none, Above) ->
    {Above, outside};
ancestors(Name, Above) ->
    case beamtalk_class_metadata:lookup_superclass(Name) of
        {ok, Super} -> ancestors(Super, [Name | Above]);
        not_found -> {Above, missing}
    end.

%% Whether a call site may answer `Answer` itself for an instance of `Name`.
right_kind(sent, _Name, _Kind, _Ancestors) ->
    true;
right_kind(Answer, _Name, Kind, {Above, object}) ->
    Answer =:= lists:member(Kind, Above);
right_kind(Answer, Name, Name, {_Above, missing}) ->
    %% A class whose superclass is not loaded: nothing is known, and an instance of exactly the
    %% class gets `true` (`beamtalk_class_outside_object`). A send is not understood.
    Answer;
right_kind(_Answer, _Name, _Kind, _Ancestors) ->
    false.

%%% ===========================================================================
%%% Checks
%%% ===========================================================================

%% The installed keys that name something else than the ordinary look-up finds. Only reads.
stale_keys() ->
    [
        {Name, Key}
     || Name <- ?NAMES,
        Key <-
            [derived || beamtalk_class_shadow_flags:is_direct_flag_set(tag(Name))] ++
                maps:to_list(installed(Name)),
        not holds(Key, Name)
    ].

%% The derived key says that every compiled class method of the class runs: no fun is in front.
holds(derived, Name) ->
    [
        Sel
     || Sel <- [viaSelf | ?SELECTORS],
        beamtalk_class_metadata:lookup_class_method_fun(Name, Sel) =/= error
    ] =:= [];
holds({Key, Ref}, Name) ->
    Ref =:= beamtalk_class_object:new(Name) andalso key_holds(Key, Name).

key_holds({constant_value, Value, Module, Function, _Tag}, Name) ->
    case ordinary(Name, selector(Function)) of
        {literal, Definer, Found} -> Found =:= Value andalso module_of(Definer) =:= Module;
        _ -> false
    end;
key_holds({Module, Function, _Tag}, Name) ->
    case ordinary(Name, selector(Function)) of
        {method, _, Found} -> Found =:= Module;
        {literal, Definer, _} -> module_of(Definer) =:= Module;
        _ -> false
    end.

selector(Function) ->
    "class_" ++ Sel = atom_to_list(Function),
    list_to_existing_atom(Sel).

%% Every kind of send of the pool, against the ordinary look-up. Nothing else may run.
disagreements() ->
    Stale = stale_keys(),
    Sends = [
        {Name, Sel, Site, Answer, Expected}
     || Name <- ?NAMES,
        Sel <- ?SELECTORS,
        Expected <- [run(ordinary(Name, Sel), Name, Sel)],
        {Site, Answer} <- sends(Name, Sel, ?A),
        Answer =/= Expected
    ],
    SelfSends = [
        {Name, viaSelf, Answer, Expected}
     || Name <- ?NAMES,
        Expected <- [
            case ordinary(Name, viaSelf) of
                {method, _, _} -> run(ordinary(Name, alpha), Name, alpha);
                Error -> Error
            end
        ],
        {_, Answer} <- self_send(Name),
        Answer =/= Expected
    ],
    Kinds = [
        {Name, is_kind_of, Kind, Answer, Ancestors}
     || Name <- ?NAMES,
        Ancestors <- [ancestors(Name)],
        Kind <- ?NAMES,
        Answer <- [kind_site(Name, Kind)],
        not right_kind(Answer, Name, Kind, Ancestors)
    ],
    [{stale, Key} || Key <- Stale] ++ Sends ++ SelfSends ++ Kinds.

%%% ===========================================================================
%%% Model
%%% ===========================================================================

%% Class => `#{super, built, methods, funs, was}`: whether it is a `ClassBuilder` class, what it
%% defines, the funs in front of that, and the names it had before a rename.
initial_state() -> #{}.

command(State) ->
    beamtalk_test_model:frequency([
        {5, loading(State)},
        {1, building(State)},
        {2, change(install_fun, [known(State), any_selector(), beamtalk_test_model:integer(1, 2)])},
        {1, change(remove_fun, [known(State), any_selector()])},
        {1, change(remove, [known(State)])},
        {1,
            beamtalk_test_model:elements([
                {call, ?MODULE, rename, [?B, ?RENAMED]}, {call, ?MODULE, rename, [?RENAMED, ?B]}
            ])},
        {6,
            beamtalk_test_model:bind(any_selector(), fun(Sel) ->
                change(sends, [
                    known(State), Sel, beamtalk_test_model:elements(older_sites(Sel))
                ])
            end)},
        {2, change(self_send, [known(State)])},
        {2, change(kind, [known(State), known(State)])}
    ]).

%% A class that exists, more often than any class. The ones that inherit come first: a
%% shortcut to an inherited method is the one that a change elsewhere has to undo.
known(State) ->
    Inherit = [Name || Name := #{super := Super} <- State, is_map_key(Super, State)],
    beamtalk_test_model:elements(
        ?NAMES ++ lists:append(lists:duplicate(2, lists:sort(maps:keys(State)))) ++
            lists:append(lists:duplicate(4, lists:sort(Inherit)))
    ).

older_sites(Sel) ->
    [Owner || Owner <- [?A, ?B, ?C], _ <- [1, 2]] ++
        [{constant, Owner, literal(Owner, Sel, N)} || Owner <- [?A, ?B, ?C], N <- [1, 2]].

change(Command, Args) -> beamtalk_test_model:call(?MODULE, Command, Args).

any_selector() -> beamtalk_test_model:elements(?SELECTORS).

loading(State) ->
    beamtalk_test_model:bind(beamtalk_test_model:elements([?A, ?B, ?C]), fun(Name) ->
        change(load, [
            Name,
            beamtalk_test_model:elements(lists:sort(maps:keys(?VARIANTS))),
            super(Name, State)
        ])
    end).

%% Also over a class that exists, and then with another superclass than it had (BT-7100).
building(State) ->
    beamtalk_test_model:bind(beamtalk_test_model:elements(?NAMES), fun(Name) ->
        Funs = [#{Sel => N || Sel <- Sels} || Sels <- [[alpha], [beta], ?SELECTORS], N <- [3, 4]],
        change(build, [Name, super(Name, State), beamtalk_test_model:elements(Funs)])
    end).

%% A class of the pool that exists, more often than another. A superclass need not exist:
%% modules load in any order.
super(?A, _State) ->
    beamtalk_test_model:elements(['Object', 'Object', 'Object', 'ProtoObject']);
super(Name, State) ->
    Lower =
        case Name of
            ?C -> [?A, ?B, ?RENAMED];
            _ -> [?A]
        end,
    Known = [Super || Super <- Lower, is_map_key(Super, State)],
    beamtalk_test_model:elements(['Object' | Lower] ++ Known ++ Known ++ Known).

precondition(State, {call, ?MODULE, install_fun, [Name, Sel, _]}) ->
    %% `install_class_fun/3` writes the funs table alone, so a rename does not move such a fun,
    %% and the removal of one of them drops the others.
    case State of
        #{Name := #{built := false, funs := Funs}} -> map_size(maps:remove(Sel, Funs)) =:= 0;
        #{} -> false
    end;
precondition(State, {call, ?MODULE, remove, [Name]}) ->
    %% `removeFromSystem` refuses a class with subclasses.
    [Sub || Sub := #{super := Super} <- State, Super =:= Name] =:= [];
precondition(State, {call, ?MODULE, rename, [Old, _New]}) ->
    %% `renameTo:` compiles a class that has a module again; only a class of funs is moved.
    case State of
        #{Old := #{built := Built}} -> Built;
        #{} -> true
    end;
precondition(_State, _Call) ->
    true.

next_state(State, _Result, {call, ?MODULE, load, [Name, Number, Super]}) ->
    defined(Name, Super, false, maps:get(Number, ?VARIANTS), State);
next_state(State, _Result, {call, ?MODULE, build, [Name, Super, Funs]}) ->
    case is_buildable(Name, Super, State) of
        true ->
            defined(Name, Super, true, maps:map(fun(_, N) -> {'fun', Name, N} end, Funs), State);
        false ->
            State
    end;
next_state(State, _Result, {call, ?MODULE, install_fun, [Name, Sel, N]}) ->
    #{Name := #{funs := Funs} = Class} = State,
    State#{Name := Class#{funs := Funs#{Sel => {'fun', Name, N}}}};
next_state(State, _Result, {call, ?MODULE, remove_fun, [Name, Sel]}) ->
    case State of
        #{Name := #{built := true, methods := Methods} = Class} ->
            State#{Name := Class#{methods := maps:remove(Sel, Methods)}};
        #{Name := #{funs := Funs} = Class} ->
            State#{Name := Class#{funs := maps:remove(Sel, Funs)}};
        #{} ->
            State
    end;
next_state(State, _Result, {call, ?MODULE, remove, [Name]}) ->
    maps:remove(Name, State);
next_state(State, _Result, {call, ?MODULE, rename, [Old, New]}) ->
    case State of
        #{Old := #{was := Was} = Class} when not is_map_key(New, State) ->
            Moved =
                #{
                    Name =>
                        case Other of
                            #{super := Old} -> Other#{super := New};
                            #{} -> Other
                        end
                 || Name := Other <- maps:remove(Old, State)
                },
            (no_longer(New, Moved))#{New => Class#{was := lists:delete(New, [Old | Was])}};
        #{} ->
            State
    end;
next_state(State, _Result, _Send) ->
    State.

%% `ClassBuilder` does not move a class that exists below one that does not.
is_buildable(Name, Super, State) ->
    case State of
        #{Name := #{super := Super}} -> true;
        #{Name := _} when Super =:= 'Object'; Super =:= 'ProtoObject' -> true;
        #{Name := _} -> is_map_key(current(Super, State), State);
        #{} -> true
    end.

%% A definition that names a superclass which was renamed away means the renamed class
%% (`beamtalk_class_registrar:with_current_superclass/1`, BT-6544).
defined(Name, Super, Built, Methods, State) ->
    Was =
        case State of
            #{Name := #{was := Before}} -> Before;
            #{} -> []
        end,
    Class = #{
        super => current(Super, State), built => Built, methods => Methods, funs => #{}, was => Was
    },
    (no_longer(Name, State))#{Name => Class}.

%% A class that is defined under a name ends the renames away from it.
no_longer(Name, State) ->
    #{Class => Facts#{was := lists:delete(Name, Was)} || Class := #{was := Was} = Facts <- State}.

current(Name, State) when is_map_key(Name, State) ->
    Name;
current(Name, State) ->
    case [Now || Now := #{was := Was} <- State, lists:member(Name, Was)] of
        [Now] -> Now;
        [] -> Name
    end.

postcondition(_State, _Change, raced) ->
    true;
postcondition(_State, _Send, {raced, Answers}) ->
    lists:all(fun({_Site, Answer}) -> possible(Answer) end, Answers);
postcondition(State, {call, ?MODULE, sends, [Name, Sel, _Before]}, Answers) ->
    all_answer(modelled(Name, Sel, State), Answers);
postcondition(State, {call, ?MODULE, self_send, [Name]}, Answers) ->
    %% Every compiled class of the pool has `viaSelf`.
    Compiled = [Class || Class <- chain(Name, State), not maps:get(built, maps:get(Class, State))],
    Expected =
        case State of
            #{Name := _} when Compiled =:= [] -> does_not_understand;
            #{} -> modelled(Name, alpha, State)
        end,
    all_answer(Expected, Answers);
postcondition(State, {call, ?MODULE, kind, [Name, Kind]}, Answer) ->
    Ancestors =
        case State of
            #{Name := _} -> {chain(Name, State), ending(Name, State)};
            #{} -> {[], gone}
        end,
    right_kind(Answer, Name, Kind, Ancestors);
postcondition(State, {call, ?MODULE, Change, Args}, {Answer, Stale}) ->
    Stale =:= [] andalso Answer =:= change_answer(Change, Args, State).

change_answer(remove_fun, [Name, Sel], State) ->
    case State of
        #{Name := #{funs := #{Sel := _}}} -> removed;
        #{Name := #{built := true, methods := #{Sel := _}}} -> removed;
        #{} -> absent
    end;
change_answer(remove, [Name], State) ->
    case State of
        #{Name := _} -> ok;
        #{} -> gone
    end;
change_answer(rename, [Old, New], State) ->
    case State of
        #{Old := _, New := _} -> {error, {already_registered, New}};
        #{Old := _} -> {ok, New};
        #{} -> {error, class_not_found}
    end;
change_answer(build, [Name, Super, _Funs], State) ->
    case is_buildable(Name, Super, State) of
        true -> ok;
        false -> no_superclass
    end;
change_answer(_Define, _Args, _State) ->
    ok.

all_answer(Expected, Answers) ->
    lists:all(fun({_Site, Answer}) -> Answer =:= Expected end, Answers).

%% What a send can end with when a change overlaps it.
possible(Answer) when is_boolean(Answer); Answer =:= sent -> true;
possible(does_not_understand) -> true;
possible(class_not_found) -> true;
possible({_Definer, _Sel, _N, _Receiver}) -> true;
possible(Literal) -> lists:member(Literal, literals()).

literals() ->
    [
        literal(Name, Sel, N)
     || Name <- maps:keys(?MODULES), Sel <- ?SELECTORS, N <- [1, 2]
    ].

%% The superclasses of a class of the pool, itself first, as far as they exist.
chain(Name, State) ->
    case State of
        #{Name := #{super := Super}} -> [Name | chain(Super, State)];
        #{} -> []
    end.

ending(Name, State) ->
    case State of
        #{Name := #{super := Super}} -> ending(Super, State);
        #{} when Name =:= 'Object' -> object;
        #{} when Name =:= 'ProtoObject' -> outside;
        #{} -> missing
    end.

modelled(Name, _Sel, State) when not is_map_key(Name, State) ->
    class_not_found;
modelled(Name, Sel, State) ->
    Found = [
        {Definer, Method}
     || Definer <- chain(Name, State),
        #{methods := Methods, funs := Funs} <- [maps:get(Definer, State)],
        #{Sel := Method} <- [maps:merge(Methods, Funs)]
    ],
    case Found of
        [] -> does_not_understand;
        [{_, {'fun', Made, N}} | _] -> {Made, Sel, {'fun', N}, Name};
        [{Definer, {literal, N}} | _] -> literal(Definer, Sel, N);
        [{Definer, {_, N}} | _] -> {Definer, Sel, N, Name}
    end.
