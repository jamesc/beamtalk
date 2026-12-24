%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_constructor_owner_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
The constructor owner of a class (ADR 0167 §4, `beamtalk_constructor_owner`): which
constructors it runs, what outlives the caller, and what a reload, a rename, a removal and a
kill of the owner do.

Most classes here are `ClassBuilder` classes whose `new:`, `new` and `startLink:` are runtime
funs that run the fun they are sent, so a test can do anything in the owner. The class
process of the class is suspended where the test shows that it is not asked.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% Called by the source of `compiled/3`.
-export([hold/0]).

setup() ->
    ok = beamtalk_test_boot:boot_real_stdlib('Integer').

teardown(_) ->
    _ = meck:unload(),
    ok.

tests(Tests) ->
    {foreach, fun setup/0, fun teardown/1, [
        {Title, fun() -> with_class(Test) end}
     || {Title, Test} <- Tests
    ]}.

%%% ============================================================================
%%% Which process runs a constructor
%%% ============================================================================

routing_test_() ->
    tests([
        {"every constructor runs in the one owner", fun(Class) ->
            Owner = new(Class, fun self/0),
            ?assertEqual({ok, Owner}, beamtalk_constructor_owner:lookup(Class)),
            ?assertNotEqual(self(), Owner),
            ?assertEqual(Owner, send(Class, new, [])),
            ?assertEqual(Owner, send(Class, 'startLink:', [fun self/0])),
            ?assertEqual({ok, Owner}, beamtalk_object_class:new(Class, [fun self/0])),
            ?assertEqual(
                Owner,
                beamtalk_class_dispatch:metaclass_object_send(Class, 'new:', [fun self/0])
            )
        end},
        {"the constructor's self is the class object", fun(Class) ->
            ok = define(Class, #{'new:' => fun(Self, _) -> Self end}),
            ?assertEqual(
                beamtalk_class_object:new(Class),
                new(Class, any)
            )
        end},
        {"a nested constructor of the same class runs in place", fun(Class) ->
            {Outer, Inner} = new(Class, fun() -> {self(), new(Class, fun self/0)} end),
            ?assertEqual(Outer, Inner),
            ?assertEqual(
                Outer, new(Class, fun() -> send(Class, 'startLink:', [fun self/0]) end)
            )
        end},
        {"a constructor of another class runs in that class's owner", fun(Class) ->
            with_class(fun(Other) ->
                {Owner, OtherOwner} = new(Class, fun() -> {self(), new(Other, fun self/0)} end),
                ?assertEqual({ok, Owner}, beamtalk_constructor_owner:lookup(Class)),
                ?assertEqual({ok, OtherOwner}, beamtalk_constructor_owner:lookup(Other)),
                ?assertNotEqual(Owner, OtherOwner)
            end)
        end},
        {"a subclass has an owner of its own", fun(Class) ->
            Sub = beamtalk_test_unique:atom("Bt6709Sub"),
            ClassName = beamtalk_test_class:start(Sub, #{superclass => Class, class_methods => #{}}),
            beamtalk_test_class:with_class(ClassName, fun() ->
                Owner = send(Sub, 'startLink:', [fun self/0]),
                ?assertEqual({ok, Owner}, beamtalk_constructor_owner:lookup(Sub)),
                ?assertEqual(not_found, beamtalk_constructor_owner:lookup(Class))
            end)
        end},
        {"many first constructors at once share one owner", fun(Class) ->
            Senders = [run(fun() -> new(Class, fun self/0) end) || _ <- lists:seq(1, 20)],
            ?assertMatch([{value, _}], lists:usort([answer(S) || S <- Senders])),
            ?assertMatch([_], beamtalk_constructor_owner:owners(Class))
        end},
        {"without the supervisor of the owners, a constructor raises a structured error", fun(
            Class
        ) ->
            ok = supervisor:terminate_child(
                beamtalk_runtime_sup, beamtalk_constructor_owner_sup
            ),
            try
                ?assertError(
                    #{
                        error := #beamtalk_error{
                            kind = class_unavailable,
                            class = Class,
                            selector = 'new:',
                            details = #{reason := {constructor_owner_not_started, noproc}}
                        }
                    },
                    new(Class, fun self/0)
                )
            after
                {ok, _} = supervisor:restart_child(
                    beamtalk_runtime_sup, beamtalk_constructor_owner_sup
                )
            end,
            ?assert(is_pid(new(Class, fun self/0)))
        end},
        {"a class that needs none never gets one", fun(Class) ->
            ok = define(Class, #{}),
            ?assertMatch(#{}, send(Class, new, [])),
            ?assertMatch(#{}, send(Class, 'new:', [#{}])),
            ?assertBtError(unknown_field, Class, 'new:', send(Class, 'new:', [#{x => 1}])),
            ?assertBtError(does_not_understand, Class, startLink, send(Class, startLink, [])),
            ?assertEqual(not_found, beamtalk_constructor_owner:lookup(Class))
        end},
        {"new: on an abstract class gets the error, and no owner", fun(Class) ->
            ok = define_abstract(Class),
            ?assertBtError(instantiation_error, Class, 'new:', new(Class, fun self/0)),
            ?assertEqual(not_found, beamtalk_constructor_owner:lookup(Class))
        end},
        {"startLink: on an abstract class runs in the owner", fun(Class) ->
            ok = define_abstract(Class),
            Owner = send(Class, 'startLink:', [fun self/0]),
            ?assertEqual({ok, Owner}, beamtalk_constructor_owner:lookup(Class)),
            ?assertNotEqual(self(), Owner)
        end},
        {"the owners count the constructors they run", fun(Class) ->
            #{owners := Owners, calls := Calls} = beamtalk_constructor_owner:stats(),
            [new(Class, fun() -> new(Class, fun self/0) end) || _ <- lists:seq(1, 3)],
            ?assertMatch(
                #{classes := #{Class := 3}}, beamtalk_constructor_owner:stats()
            ),
            ?assertEqual(
                {Owners + 1, Calls + 3},
                begin
                    #{owners := O, calls := C} = beamtalk_constructor_owner:stats(),
                    {O, C}
                end
            )
        end}
    ]).

%%% ============================================================================
%%% The caller's context
%%% ============================================================================

context_test_() ->
    tests([
        {"output reaches the caller's group leader", fun(Class) ->
            _ = new(Class, fun self/0),
            Test = self(),
            Sink = spawn_link(fun() -> sink(Test) end),
            Sender = run(fun() ->
                true = group_leader(Sink, self()),
                new(Class, fun() -> io:put_chars("from the constructor") end)
            end),
            ?assertEqual({value, ok}, answer(Sender)),
            ?awaitMessage({printed, <<"from the constructor">>}),
            ?assertNotEqual(Sink, new(Class, fun erlang:group_leader/0)),
            unlink(Sink),
            exit(Sink, kill)
        end},
        {"the session and the caller's pid are mirrored, and dropped after", fun(Class) ->
            %% White-box: the session keys are what `Session current` reads in a constructor.
            Read = fun() ->
                {
                    get(beamtalk_session_pid),
                    get(beamtalk_session_id),
                    beamtalk_class_session:dispatch_caller_pid()
                }
            end,
            Test = self(),
            Sender = run(fun() ->
                put(beamtalk_session_pid, Test),
                put(beamtalk_session_id, <<"s1">>),
                new(Class, Read)
            end),
            ?assertEqual({value, {Test, <<"s1">>, Sender}}, answer(Sender)),
            ?assertEqual({undefined, undefined, Test}, new(Class, Read)),
            %% Dropped after an error too.
            Failing = run(fun() ->
                put(beamtalk_session_id, <<"s2">>),
                new(Class, fun() -> error(oops) end)
            end),
            ?assertMatch({raised, _}, answer(Failing)),
            {ok, Owner} = beamtalk_constructor_owner:lookup(Class),
            {dictionary, Dictionary} = process_info(Owner, dictionary),
            ?assertEqual(
                [], [
                    K
                 || {K, _} <- Dictionary,
                    K =:= beamtalk_session_id orelse
                        K =:= beamtalk_dispatch_caller_pid
                ]
            )
        end}
    ]).

%% An IO server that hands on what is printed to it.
sink(Test) ->
    receive
        {io_request, From, Ref, {put_chars, unicode, Chars}} ->
            From ! {io_reply, Ref, ok},
            Test ! {printed, unicode:characters_to_binary(Chars)},
            sink(Test)
    end.

%%% ============================================================================
%%% Errors
%%% ============================================================================

error_test_() ->
    tests([
        {"an error goes to the caller and the owner lives", fun(Class) ->
            Owner = new(Class, fun self/0),
            Error = beamtalk_error:new(type_error, 'Bt6709', 'new:'),
            ?assertBtError(
                type_error, 'Bt6709', 'new:', new(Class, fun() -> beamtalk_error:raise(Error) end)
            ),
            ?assertException(error, _, new(Class, fun() -> exit(oops) end)),
            ?assertException(error, _, new(Class, fun() -> throw(oops) end)),
            ?assertEqual(Owner, new(Class, fun self/0))
        end},
        {"a ^ and a script exit unwind the caller", fun(Class) ->
            Nlr = {?BT_NLR_TAG, make_ref(), 7},
            ?assertThrow(Nlr, new(Class, fun() -> throw(Nlr) end)),
            ?assertThrow(
                {beamtalk_script_exit, 3}, new(Class, fun() -> throw({beamtalk_script_exit, 3}) end)
            )
        end},
        {"a linked process that dies does not take the owner with it", fun(Class) ->
            {Owner, Linked} = new(Class, fun() -> {self(), spawn_link(fun hold/0)} end),
            beamtalk_test_log:quietly(fun() -> beamtalk_test_proc:kill_and_wait(Linked) end),
            ?assertEqual(Owner, new(Class, fun self/0)),
            Stopped = new(Class, fun() -> spawn_link(fun() -> ok end) end),
            ok = beamtalk_test_wait:dead(Stopped),
            ?assertEqual(Owner, new(Class, fun self/0))
        end},
        {"startLink: has the longer default timeout of a class method", fun(Class) ->
            ok = meck:new(beamtalk_class_dispatch, [passthrough]),
            ok = meck:expect(beamtalk_class_dispatch, instantiation_call_timeout, fun
                (default) -> 50;
                (Timeout) -> Timeout
            end),
            Test = self(),
            Slow = fun() ->
                Test ! {running, self()},
                hold(),
                started
            end,
            Sender = run(fun() -> send(Class, 'startLink:', [Slow]) end),
            Owner = running(),
            %% Its turn does not come within the 50 ms that `new:` waits.
            ?assertBtError(timeout, Class, 'new:', new(Class, fun self/0)),
            Owner ! stop,
            ?assertEqual({value, started}, answer(Sender))
        end},
        {"a constructor that outlasts the timeout", fun(Class) ->
            Test = self(),
            Slow = fun() ->
                Test ! {running, self()},
                hold()
            end,
            ?assertBtError(
                timeout,
                Class,
                'new:',
                beamtalk_class_dispatch:class_send(Class, 'new:', [Slow], 50)
            ),
            Owner = running(),
            Owner ! stop,
            ?assertEqual(Owner, new(Class, fun self/0)),
            ?assertEqual({messages, []}, process_info(self(), messages))
        end}
    ]).

%%% ============================================================================
%%% What a constructor makes
%%% ============================================================================

resources_test_() ->
    tests([
        {"an ETS table, a link and a port outlive the caller", fun(Class) ->
            Make = fun() ->
                {ets:new(bt6709, [public]), spawn_link(fun hold/0), open_port({spawn, "cat"}, [])}
            end,
            Sender = run(fun() -> new(Class, Make) end),
            {value, {Table, Linked, Port}} = answer(Sender),
            ok = beamtalk_test_wait:dead(Sender),
            {ok, Owner} = beamtalk_constructor_owner:lookup(Class),
            ?assertEqual(Owner, ets:info(Table, owner)),
            ?assertEqual(whereis(beamtalk_ets_heir), ets:info(Table, heir)),
            ?assertEqual({connected, Owner}, erlang:port_info(Port, connected)),
            ?assert(is_process_alive(Linked))
        end},
        {"a table whose constructor names an heir keeps it", fun(Class) ->
            Test = self(),
            Table = new(Class, fun() -> ets:new(bt6709, [{heir, Test, mine}]) end),
            ?assertEqual(Test, ets:info(Table, heir))
        end},
        {"a table hidden by the deletion of another gets its heir once the owner is idle", fun(
            Class
        ) ->
            Other = ets:new(other, [public]),
            Table = new(Class, fun() ->
                New = ets:new(bt6709, [public]),
                true = ets:delete(Other),
                New
            end),
            {ok, Owner} = beamtalk_constructor_owner:lookup(Class),
            %% The idle timeout, without waiting for it.
            Owner ! timeout,
            ok = beamtalk_test_wait:sync(Owner),
            ?assertEqual(whereis(beamtalk_ets_heir), ets:info(Table, heir))
        end}
    ]).

%%% ============================================================================
%%% Hot code loading
%%% ============================================================================

change_test_() ->
    tests([
        {"a redefined class keeps its owner, which runs the new method", fun(Class) ->
            {Owner, Table} = new(Class, fun() -> {self(), ets:new(bt6709, [public])} end),
            ok = define(Class, #{'new:' => fun(_, _) -> {second, self()} end}),
            ?assertEqual({second, Owner}, new(Class, any)),
            ?assertEqual(Owner, ets:info(Table, owner))
        end},
        {"a dynamic class is renamed", fun(Class) ->
            renamed(Class, fun(New) -> {ok, _} = beamtalk_object_class:rename(Class, New) end)
        end},
        {"a class with a file is renamed", fun(Class) ->
            renamed(Class, fun(New) ->
                %% What the recompile of the renamed file does.
                ok = define(New, methods()),
                _ = beamtalk_class_refactor:install_class_rename(Class, New, recompiled)
            end)
        end},
        {"a class is renamed to a name that has an owner", fun(Class) ->
            renamed_onto_owner(Class)
        end},
        {"a removed class takes its owner and what it holds", fun(Class) ->
            {Owner, Table, Linked} = new(Class, fun() ->
                {self(), ets:new(bt6709, [public]), spawn_link(fun hold/0)}
            end),
            ok = remove(Class),
            ?assertNot(is_process_alive(Owner)),
            ok = beamtalk_test_wait:dead(Linked),
            ?assertEqual(undefined, ets:info(Table)),
            ?assertEqual([], beamtalk_constructor_owner:owners(Class)),
            #{classes := Classes} = beamtalk_constructor_owner:stats(),
            ?assertNot(maps:is_key(Class, Classes)),
            %% A class defined under the name again starts afresh.
            ok = define(Class, methods()),
            ?assertNotEqual(Owner, new(Class, fun self/0))
        end},
        {"a removal waits for the constructor that runs, and a queued one is not run",
            fun removed_while_running/1},
        {"a removal gives up on a constructor that does not end", fun gives_up/1},
        {"a removal waits for an owner that has begun to stop", fun begun_to_stop/1},
        {"a request that was given up does not end the wait for the idle scan", fun(_Class) ->
            GivenUp = atomics:new(1, []),
            ok = atomics:put(GivenUp, 1, 1),
            {noreply, state, Wait} =
                beamtalk_constructor_owner:handle_cast({class_removed, GivenUp}, state),
            ?assert(is_integer(Wait))
        end},
        {"a table given to another class's owner goes with that class", fun table_given_away/1},
        {"a constructor cannot remove its own class", fun(Class) ->
            ?assertBtError(
                dispatch_error, Class, removeFromSystem, new(Class, fun() -> remove(Class) end)
            ),
            ?assert(beamtalk_class_registry:class_exists(Class))
        end},
        {"a removal that the constructor waits for is refused", fun(Class) ->
            beamtalk_test_boot:with_app_env(
                beamtalk_runtime, class_responsive_timeout_ms, 50, fun() ->
                    Remover = remover(Class),
                    ?assertBtError(
                        timeout,
                        Class,
                        removeFromSystem,
                        erlang:error(new(Class, fun() -> gen_server:call(Remover, remove) end))
                    ),
                    ?assertMatch({ok, _}, beamtalk_constructor_owner:lookup(Class))
                end
            )
        end},
        {"no owner starts for a class that is gone, or being removed", fun(Class) ->
            ok = beamtalk_class_removal:mark(Class),
            ?assertEqual(class_gone, beamtalk_constructor_owner:ensure(Class)),
            ok = beamtalk_class_removal:unmark(Class),
            ?assertMatch({ok, _}, beamtalk_constructor_owner:ensure(Class)),
            ?assertEqual(
                class_gone,
                beamtalk_constructor_owner:ensure(beamtalk_test_unique:atom("Bt6709NoClass"))
            )
        end},
        {"an owner that is told to stop takes its tables with it, also when it is not the last",
            fun one_of_two_owners/1},
        {"a removal does not wait for the ETS heir", fun busy_heir/1},
        {"a constructor that ran and threw not_found is not run again after a rename",
            fun threw_not_found/1}
    ]).

compiled_class_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {"reloaded, and removed, while its owner holds something", fun() ->
            with_compiled(fun(Class, Module, Load) ->
                {1, Owner} = send(Class, 'new:', [tag]),
                {1, Owner, Linked} = send(Class, new, []),
                %% Twice, so that the code the owner first ran is purged.
                ok = Load(2),
                ok = Load(3),
                ?assertEqual({3, Owner}, send(Class, 'new:', [tag])),
                ?assert(is_process_alive(Linked)),
                ok = remove(Class),
                ?assertNot(is_process_alive(Owner)),
                ok = beamtalk_test_wait:dead(Linked),
                ?assertNot(erlang:module_loaded(Module))
            end)
        end},
        {"moved to a module that is still loading: the send waits for its code", fun() ->
            with_compiled(fun(Class, _Module, _Load) ->
                {1, Owner} = send(Class, 'new:', [tag]),
                moved_while_loading(Class, Owner)
            end)
        end}
    ]}.

renamed(Class, Rename) ->
    New = beamtalk_test_unique:atom("Bt6709Renamed"),
    {Owner, Table} = new(Class, fun() -> {self(), ets:new(bt6709, [public])} end),
    _ = Rename(New),
    try
        ?assertEqual({ok, Owner}, beamtalk_constructor_owner:lookup(New)),
        ?assertEqual(not_found, beamtalk_constructor_owner:lookup(Class)),
        ?assertEqual({Owner, New}, new(New, fun() -> {self(), owned_name(New)} end)),
        ?assertBtError(class_not_found, new(Class, fun self/0)),
        #{classes := Classes} = beamtalk_constructor_owner:stats(),
        ?assertEqual(2, maps:get(New, Classes)),
        ?assertNot(maps:is_key(Class, Classes))
    after
        ok = remove(New)
    end,
    ?assertNot(is_process_alive(Owner)),
    ?assertEqual(undefined, ets:info(Table)).

owned_name(Name) ->
    case beamtalk_constructor_owner:is_owner_of(Name) of
        true -> Name;
        false -> other
    end.

renamed_onto_owner(Class) ->
    New = beamtalk_test_unique:atom("Bt6709Taken"),
    {OldOwner, Table} = new(Class, fun() -> {self(), ets:new(bt6709, [public])} end),
    ok = define(New, methods()),
    NewOwner = new(New, fun self/0),
    _ = beamtalk_class_refactor:install_class_rename(Class, New, recompiled),
    ?assertEqual({ok, NewOwner}, beamtalk_constructor_owner:lookup(New)),
    ?assertEqual(
        lists:sort([OldOwner, NewOwner]), lists:sort(beamtalk_constructor_owner:owners(New))
    ),
    ?assertEqual(OldOwner, ets:info(Table, owner)),
    ok = remove(New),
    ?assertNot(is_process_alive(OldOwner)),
    ?assertNot(is_process_alive(NewOwner)),
    ?assertEqual(undefined, ets:info(Table)).

busy_heir(Class) ->
    {Owner, Table} = new(Class, fun() -> {self(), ets:new(bt6711, [public])} end),
    Heir = whereis(beamtalk_ets_heir),
    ok = beamtalk_test_proc:kill_and_wait(Owner),
    ok = beamtalk_test_wait:until(fun() -> ets:info(Table, owner) =:= Heir end),
    ok = sys:suspend(Heir),
    try
        ?assertEqual(
            {value, ok}, answer(run(fun() -> beamtalk_class_registrar:remove(Class) end))
        )
    after
        ok = sys:resume(Heir)
    end,
    ok = beamtalk_test_wait:sync(beamtalk_ets_heir),
    ?assertEqual(undefined, ets:info(Table)).

threw_not_found(Class) ->
    New = beamtalk_test_unique:atom("Bt6711Threw"),
    Runs = counters:new(1, []),
    ?assertError(
        _,
        new(Class, fun() ->
            ok = counters:add(Runs, 1, 1),
            _ = beamtalk_class_registrar:rename(Class, New),
            throw(not_found)
        end)
    ),
    ?assert(beamtalk_class_registry:class_exists(New)),
    ?assertEqual(1, counters:get(Runs, 1)),
    ok = remove(New).

%% Found by the model test. The last owner deletes what is left of the class, but cannot delete
%% a table whose owner has not quite ended: that table would go to the heir, and stay.
one_of_two_owners(Class) ->
    New = beamtalk_test_unique:atom("Bt6711Two"),
    {First, Table} = new(Class, fun() -> {self(), ets:new(bt6711, [public])} end),
    ok = define(New, methods()),
    Second = new(New, fun self/0),
    _ = beamtalk_class_refactor:install_class_rename(Class, New, recompiled),
    ok = sys:suspend(Second),
    ok = beamtalk_class_registrar:remove(New),
    ok = beamtalk_test_wait:dead(First),
    ?assertEqual(undefined, ets:info(Table)),
    ok = sys:resume(Second),
    ok = beamtalk_test_wait:dead(Second).

%% The row names the new module before the load of that module ends.
moved_while_loading(Class, Owner) ->
    Test = self(),
    New = beamtalk_test_unique:atom("bt6709_moved"),
    ok = meck:new(beamtalk_class_registrar, [passthrough]),
    ok = meck:expect(beamtalk_class_registrar, register, fun(Name, Info) ->
        Result = meck:passthrough([Name, Info]),
        Test ! {running, self()},
        hold(),
        Result
    end),
    Loader = run(fun() -> beamtalk_test_module:load(New, compiled(New, Class, 2)) end),
    OnLoad = running(),
    ?assertEqual({ok, New}, beamtalk_class_metadata:lookup_module(Class)),
    %% One that waits in the caller, and one that is already in the owner.
    Sender = run(fun() -> send(Class, 'new:', [tag]) end),
    InOwner = run(fun() ->
        beamtalk_constructor_owner:construct(
            Owner, instantiate, {'new:', [tag]}, 4000
        )
    end),
    [
        ok = beamtalk_test_wait:until(fun() ->
            process_info(Pid, status) =:= {status, waiting}
        end)
     || Pid <- [Sender, InOwner]
    ],
    OnLoad ! stop,
    ?assertEqual({value, ok}, answer(Loader)),
    ?assertEqual({value, {2, Owner}}, answer(Sender)),
    ?assertEqual({value, {ok, {2, Owner}}}, answer(InOwner)),
    ok = remove(Class),
    beamtalk_test_module:unload(New).

with_compiled(Fun) ->
    Class = beamtalk_test_unique:atom("Bt6709Compiled"),
    Module = beamtalk_test_unique:atom("bt6709_compiled"),
    Load = fun(Version) ->
        beamtalk_test_module:load(Module, compiled(Module, Class, Version))
    end,
    ok = Load(1),
    try
        Fun(Class, Module, Load)
    after
        beamtalk_test_class:stop(Class),
        ok = beamtalk_constructor_owner:stop_all(Class),
        beamtalk_test_module:unload(Module)
    end.

%% The shape of a compiled class with a `class new: x` and a `class new`.
compiled(Module, Class, Version) ->
    lists:flatten([
        io_lib:format("-module(~p).\n-on_load(register_class/0).\n", [Module]),
        "-export([new/0, class_new/1, 'class_new:'/2, '__beamtalk_meta'/0]).\n",
        "-export([register_class/0]).\n",
        "new() -> class_new(undefined).\n",
        io_lib:format(
            "class_new(_) -> {~p, self(), spawn_link(~p, hold, [])}.\n"
            "'class_new:'(_, _) -> {~p, self()}.\n",
            [Version, ?MODULE, Version]
        ),
        io_lib:format(
            "'__beamtalk_meta'() -> #{class => ~p, superclass => nil, module_abi => ~p,\n"
            "    defines_user_class_new0 => true, defines_user_class_new1 => true,\n"
            "    process_bound_class_selectors => [new, 'new:'],\n"
            "    class_method_info => #{new => #{arity => 0}, 'new:' => #{arity => 1}}}.\n",
            [Class, beamtalk_module_abi:abi()]
        ),
        io_lib:format(
            "register_class() ->\n"
            "    {ok, _} = beamtalk_class_registrar:register(~p, #{superclass => none,\n"
            "        module => ~p, meta => '__beamtalk_meta'()}),\n"
            "    ok.\n",
            [Class, Module]
        )
    ]).

%% BT-6866: the constructor starts after the removal has looked at what the owner waits for.
gives_up(Class) ->
    Test = self(),
    {Owner, Table} = new(Class, fun() -> {self(), ets:new(bt6866, [public])} end),
    ok = meck:new(beamtalk_class_removal, [passthrough]),
    ok = meck:expect(beamtalk_class_removal, mark, fun(Name) ->
        Remover = self(),
        Slow = fun() ->
            Remover ! {running, self()},
            hold(),
            finished
        end,
        Sender = spawn(fun() -> Test ! {answer, self(), {value, new(Class, Slow)}} end),
        Owner = running(),
        Test ! {sender, Sender},
        meck:passthrough([Name])
    end),
    Remover = run(fun() ->
        beamtalk_test_boot:with_app_env(
            beamtalk_runtime, class_responsive_timeout_ms, 50, fun() -> remove(Class) end
        )
    end),
    {raised, Error} = answer(Remover),
    ?assertBtError(timeout, Class, removeFromSystem, erlang:error(Error)),
    ok = meck:unload(beamtalk_class_removal),
    ?assert(beamtalk_class_registry:class_exists(Class)),
    ?assertNot(beamtalk_class_removal:in_progress(Class)),
    %% The constructor ends as if nothing had been, and the owner keeps what it holds.
    Owner ! stop,
    Sender =
        receive
            {sender, Pid} -> Pid
        after 0 -> erlang:error(not_started)
        end,
    ?assertEqual({value, finished}, answer(Sender)),
    ?assertEqual(Owner, new(Class, fun self/0)),
    ?assertEqual(Owner, ets:info(Table, owner)),
    ok = remove(Class),
    ?assertNot(is_process_alive(Owner)).

%% BT-6866: the tables of the class are deleted by then, so the class has to go as well.
begun_to_stop(Class) ->
    {Killed, Table} = new(Class, fun() -> {self(), ets:new(bt6866, [public])} end),
    ok = beamtalk_test_proc:kill_and_wait(Killed),
    Owner = new(Class, fun self/0),
    ok = meck:new(beamtalk_ets_heir, [passthrough]),
    ok = meck:expect(beamtalk_ets_heir, drop, fun(Dropped) ->
        %% sleep: the owner takes longer to stop than the removal waits for a constructor.
        timer:sleep(600),
        meck:passthrough([Dropped])
    end),
    ok = beamtalk_test_boot:with_app_env(
        beamtalk_runtime, class_responsive_timeout_ms, 500, fun() -> remove(Class) end
    ),
    ?assertNot(is_process_alive(Owner)),
    ?assertEqual(undefined, ets:info(Table)),
    ?assertNot(beamtalk_class_registry:class_exists(Class)).

%% BT-6866: the table outlives the class whose constructor made it, and then its owner.
table_given_away(Class) ->
    with_class(fun(Other) ->
        Table = new(Class, fun() -> ets:new(bt6866, [public]) end),
        OtherOwner = new(Other, fun self/0),
        true = new(Class, fun() -> ets:give_away(Table, OtherOwner, given) end),
        ok = remove(Class),
        ?assertEqual(OtherOwner, ets:info(Table, owner)),
        %% White-box: nothing else shows that the removed class left nothing behind.
        ?assertEqual([], ets:match(beamtalk_constructor_owners, {{table, '$1'}, Class})),
        ok = beamtalk_test_proc:kill_and_wait(OtherOwner),
        ok = remove(Other),
        ?assertEqual(undefined, ets:info(Table))
    end).

removed_while_running(Class) ->
    Test = self(),
    First = run(fun() ->
        new(Class, fun() ->
            Test ! {running, self()},
            hold(),
            finished
        end)
    end),
    Owner = running(),
    Queued = run(fun() -> new(Class, fun() -> Test ! ran_after_the_stop end) end),
    Remover = run(fun() -> remove(Class) end),
    ok = beamtalk_test_wait:until(fun() ->
        beamtalk_class_removal:in_progress(Class) andalso
            process_info(Owner, message_queue_len) =:= {message_queue_len, 2}
    end),
    Owner ! stop,
    ?assertEqual({value, finished}, answer(First)),
    ?assertEqual({value, ok}, answer(Remover)),
    %% The queued one came before the stop, so it ran or was refused, and never hung.
    case answer(Queued) of
        {value, _} -> ?awaitMessage(ran_after_the_stop);
        {raised, #{error := #beamtalk_error{kind = Kind}}} -> ?assertEqual(class_not_found, Kind)
    end,
    ?assertNot(is_process_alive(Owner)),
    ?assertBtError(
        class_not_found, Class, 'new:', beamtalk_class_dispatch:class_send(Class, 'new:', [any])
    ).

%%% ============================================================================
%%% A killed owner
%%% ============================================================================

killed_test_() ->
    tests([
        {"its table survives, and the next constructor starts another owner", fun(Class) ->
            {Owner, Table} = new(Class, fun() ->
                T = ets:new(bt6709, [public]),
                true = ets:insert(T, {kept, 1}),
                {self(), T}
            end),
            beamtalk_test_proc:kill_and_wait(Owner),
            Next = new(Class, fun self/0),
            ?assertNotEqual(Owner, Next),
            ?assertEqual([Next], beamtalk_constructor_owner:owners(Class)),
            ?assertEqual(1, ets:lookup_element(Table, kept, 2)),
            ?assertEqual(whereis(beamtalk_ets_heir), ets:info(Table, owner)),
            ?assertMatch(#{classes := #{Class := 2}}, beamtalk_constructor_owner:stats()),
            %% The removal of the class still finds it.
            ok = remove(Class),
            ?assertEqual(undefined, ets:info(Table))
        end},
        {"the removal of a class whose owner was killed deletes its tables", fun(Class) ->
            {Owner, Table} = new(Class, fun() -> {self(), ets:new(bt6709, [public])} end),
            beamtalk_test_proc:kill_and_wait(Owner),
            ok = remove(Class),
            ?assertEqual(undefined, ets:info(Table))
        end},
        %% BT-6711: found by the class-registry model. Nobody knew of the table, for good.
        {"killed as soon as its table has the heir, the table still goes with the class", fun(
            Class
        ) ->
            Test = self(),
            ok = meck:new(beamtalk_ets_heir, [passthrough]),
            ok = meck:expect(beamtalk_ets_heir, maybe_set_heir, fun(Table) ->
                ok = meck:passthrough([Table]),
                Test ! {has_heir, Table},
                exit(self(), kill),
                hold()
            end),
            ?assertBtError(
                class_unavailable, Class, 'new:', new(Class, fun() -> ets:new(bt6711, [public]) end)
            ),
            Table =
                receive
                    {has_heir, Made} -> Made
                after 0 -> erlang:error(no_table)
                end,
            ?assertEqual(whereis(beamtalk_ets_heir), ets:info(Table, owner)),
            ok = remove(Class),
            ?assertEqual(undefined, ets:info(Table))
        end},
        %% BT-6711: found by the class-registry model. The removal raised `{killed, _}`.
        {"one that is killed while a removal waits for it does not stop the removal", fun(Class) ->
            Test = self(),
            Sender = run(fun() ->
                new(Class, fun() ->
                    Test ! {running, self()},
                    ets:new(bt6711, [public, named_table]),
                    hold()
                end)
            end),
            Owner = running(),
            Remover = run(fun() -> remove(Class) end),
            ok = beamtalk_test_wait:until(fun() ->
                beamtalk_class_removal:in_progress(Class) andalso
                    process_info(Owner, message_queue_len) =:= {message_queue_len, 1}
            end),
            ok = beamtalk_test_proc:kill_and_wait(Owner),
            ?assertEqual({value, ok}, answer(Remover)),
            ?assertMatch({raised, _}, answer(Sender)),
            ?assertNot(beamtalk_class_registry:class_exists(Class)),
            ?assertEqual(undefined, ets:info(bt6711))
        end},
        {"the constructor it ran raises, and is not run again", fun(Class) ->
            Ran = counters:new(1, []),
            Kill = fun() ->
                ok = counters:add(Ran, 1, 1),
                exit(self(), kill),
                hold()
            end,
            ?assertBtError(class_unavailable, Class, 'new:', new(Class, Kill)),
            ?assertEqual(1, counters:get(Ran, 1)),
            ?assert(is_pid(new(Class, fun self/0)))
        end},
        {"an owner that starts while the old one's tables are deleted stays", fun(Class) ->
            {Old, OldTable} = new(Class, fun() -> {self(), ets:new(bt6709, [public])} end),
            ok = beamtalk_test_proc:kill_and_wait(Old),
            Test = self(),
            ok = meck:new(beamtalk_ets_heir, [passthrough]),
            ok = meck:expect(beamtalk_ets_heir, drop, fun(Table) ->
                Test ! {started, new(Class, fun() -> {self(), ets:new(bt6709, [public])} end)},
                meck:passthrough([Table])
            end),
            ok = beamtalk_constructor_owner:stop_all(Class),
            ok = meck:unload(beamtalk_ets_heir),
            {Next, Table} =
                receive
                    {started, Started} -> Started
                after 0 -> erlang:error(not_started)
                end,
            %% The constructor it ran meanwhile is counted.
            ?assertMatch(#{classes := #{Class := 1}}, beamtalk_constructor_owner:stats()),
            ?assertEqual(undefined, ets:info(OldTable)),
            ?assertEqual({ok, Next}, beamtalk_constructor_owner:lookup(Class)),
            ?assertEqual(Next, new(Class, fun self/0)),
            %% Its table is still known, so it goes with the class.
            ok = beamtalk_test_proc:kill_and_wait(Next),
            ok = remove(Class),
            ?assertEqual(undefined, ets:info(Table))
        end},
        {"an owner that is stopped before it takes the call is replaced", fun(Class) ->
            Owner = new(Class, fun self/0),
            ok = sys:suspend(Owner),
            Sender = run(fun() -> new(Class, fun self/0) end),
            ok = beamtalk_test_wait:until(fun() ->
                process_info(Owner, message_queue_len) =:= {message_queue_len, 1}
            end),
            ok = sys:terminate(Owner, shutdown),
            {value, Next} = answer(Sender),
            ?assertNotEqual(Owner, Next)
        end}
    ]).

%%% ============================================================================
%%% Helpers
%%% ============================================================================

with_class(Test) ->
    Class = beamtalk_test_unique:atom("Bt6709"),
    ok = define(Class, methods()),
    try
        Test(Class)
    after
        beamtalk_test_class:stop(Class),
        ok = beamtalk_constructor_owner:stop_all(Class)
    end.

methods() ->
    #{
        new => fun(_Self) -> self() end,
        'new:' => fun(_Self, Do) -> Do() end,
        'startLink:' => fun(_Self, Do) -> Do() end
    }.

define(Class, Methods) ->
    {ok, _} = beamtalk_class_registrar:register(Class, #{
        superclass => none, class_methods => runtime_funs(Methods)
    }),
    ok.

define_abstract(Class) ->
    {ok, _} = beamtalk_class_registrar:register(Class, #{
        superclass => none, is_abstract => true, class_methods => runtime_funs(methods())
    }),
    ok.

runtime_funs(Methods) ->
    maps:map(
        fun(_Selector, Fun) ->
            {arity, Arity} = erlang:fun_info(Fun, arity),
            #{block => Fun, arity => Arity}
        end,
        Methods
    ).

remove(Class) ->
    nil = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Class),
    ok.

new(Class, Do) -> send(Class, 'new:', [Do]).

send(Class, Selector, Args) ->
    beamtalk_class_dispatch:class_send(
        Class, Selector, Args
    ).

hold() ->
    receive
        stop -> ok
    end.

running() ->
    receive
        {running, Owner} -> Owner
    after 4000 -> erlang:error(not_running)
    end.

%% A process that removes `Class` when it is asked, and answers the error.
remover(Class) ->
    spawn_link(fun() ->
        receive
            {'$gen_call', From, remove} ->
                gen_server:reply(
                    From,
                    try
                        remove(Class)
                    catch
                        error:Wrapped -> Wrapped
                    end
                )
        end
    end).

run(Fun) ->
    Test = self(),
    spawn(fun() ->
        Answer =
            try
                {value, Fun()}
            catch
                error:Wrapped -> {raised, Wrapped}
            end,
        Test ! {answer, self(), Answer}
    end).

answer(Pid) ->
    receive
        {answer, Pid, Answer} -> Answer
    after 4000 -> erlang:error({no_answer, process_info(Pid, current_stacktrace)})
    end.
