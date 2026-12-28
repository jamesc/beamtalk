%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_eval_module_pool_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
The names of the modules of evaluations (BT-7286): two evaluations never have the same
one at a time, names are used again so that their number is bounded, and that ends no
process.

The session tests hold an evaluation with a `gate`, a fun bound in the session that tells
the test it was called and waits to be let go. So no test depends on time.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-define(WAIT_MS, 4000).

%%% The pool alone

pool(MaxNames, Test) ->
    {setup,
        fun() ->
            ok = beamtalk_test_proc:stop_registered(beamtalk_eval_module_pool),
            ok = unload_all(),
            start_pool(MaxNames)
        end,
        fun(_) -> beamtalk_test_proc:stop_registered(beamtalk_eval_module_pool) end, {
            spawn, Test
        }}.

%% A server that starts takes over the modules that are loaded. The ones that other tests
%% left would count too.
unload_all() ->
    lists:foreach(
        fun beamtalk_test_module:unload/1,
        [M || {M, _} <- code:all_loaded(), beamtalk_module_name:repl_eval_index(M) =/= error]
    ).

start_pool(MaxNames) ->
    {ok, Pid} = beamtalk_eval_module_pool:start_link(#{max_names => MaxNames}),
    true = unlink(Pid),
    ok.

%% `eval/1` answers a plain value, or a block that holds the argument. Each module is
%% different: the VM takes a block of the same code under the same name for its own.
load_module(Name, Kind) ->
    Body =
        case Kind of
            plain -> "X";
            blocks -> "fun() -> X end"
        end,
    {Name, Binary} = beamtalk_test_module:compile(
        lists:flatten(
            io_lib:format(
                "-module(~ts).~n-export([eval/1, version/0]).~neval(X) -> ~ts.~nversion() -> ~b.~n",
                [Name, Body, beamtalk_test_unique:sequence()]
            )
        )
    ),
    {module, Name} = beamtalk_eval_module_pool:load(Name, Binary),
    Name.

evaluate(Kind) ->
    beamtalk_eval_module_pool:with_name(fun(Name) ->
        load_module(Name, Kind),
        {Name, Name:eval(1)}
    end).

%% A process that holds a name until it is told to go or killed.
hold() ->
    Test = self(),
    Pid = spawn(fun() ->
        beamtalk_eval_module_pool:with_name(fun(Name) ->
            Test ! {holds, self(), Name},
            receive
                go -> ok
            end
        end)
    end),
    receive
        {holds, Pid, Name} -> {Pid, Name}
    after ?WAIT_MS -> error(no_name)
    end.

names_held_at_once_differ_even_past_the_bound_test_() ->
    pool(3, fun() ->
        Holders = [hold() || _ <- lists:seq(1, 10)],
        {Pids, Names} = lists:unzip(Holders),
        ?assertEqual(10, length(lists:usort(Names))),
        [Pid ! go || Pid <- Pids],
        ok = beamtalk_test_wait:dead(Pids)
    end).

the_number_of_names_is_bounded_test_() ->
    pool(5, fun() ->
        Kinds = [plain, blocks, blocks],
        Names = [element(1, evaluate(Kind)) || _ <- lists:seq(1, 20), Kind <- Kinds],
        ?assertEqual(5, length(lists:usort(Names)))
    end).

a_name_is_new_while_there_are_new_ones_test_() ->
    pool(4, fun() ->
        ?assertEqual(4, length(lists:usort([element(1, evaluate(plain)) || _ <- lists:seq(1, 4)])))
    end).

an_input_that_does_not_compile_uses_no_name_up_test_() ->
    pool(5, fun() ->
        Name = beamtalk_eval_module_pool:with_name(fun(N) -> N end),
        ?assertEqual(Name, beamtalk_eval_module_pool:with_name(fun(N) -> N end)),
        ?assertError(oops, beamtalk_eval_module_pool:with_name(fun(_) -> error(oops) end)),
        ?assertEqual(Name, beamtalk_eval_module_pool:with_name(fun(N) -> N end))
    end).

%% Any number of inputs without a block goes by, and the block stays.
modules_without_blocks_are_replaced_first_test_() ->
    pool(3, fun() ->
        {Name, Block} = evaluate(blocks),
        Others = [element(1, evaluate(plain)) || _ <- lists:seq(1, 20)],
        ?assertNot(lists:member(Name, Others)),
        ?assertEqual(1, Block())
    end).

a_block_lives_until_the_bound_and_then_says_why_not_test_() ->
    pool(5, fun() ->
        {Name, Block} = evaluate(blocks),
        [evaluate(blocks) || _ <- lists:seq(1, 5)],
        %% The name was used again, and the VM still keeps the version before.
        ?assertEqual(1, Block()),
        [evaluate(blocks) || _ <- lists:seq(1, 5)],
        ?assert(code:is_loaded(Name) =/= false),
        try Block() of
            Value -> error({still_works, Value})
        catch
            error:Reason:Stack ->
                assert_expired(beamtalk_exception_handler:ensure_wrapped(error, Reason, Stack))
        end
    end).

assert_expired(#{error := #beamtalk_error{} = Error}) ->
    Text = beamtalk_error:format_safe(Error),
    ?assertNotEqual(nomatch, binary:match(Text, <<"comes from an old evaluation">>)),
    ?assertNotEqual(nomatch, binary:match(Text, <<"Evaluate the block again">>)).

%% A forked process waits in the code of its module. Its name can't be used twice more.
a_process_in_old_code_is_never_ended_test_() ->
    pool(2, fun() ->
        Test = self(),
        {Name, Pid} = beamtalk_eval_module_pool:with_name(fun(Name) ->
            {Name, Binary} = beamtalk_test_module:compile(
                lists:flatten(
                    io_lib:format(
                        "-module(~ts).~n-export([eval/1]).~n"
                        "eval(T) -> spawn(fun() -> receive go -> T ! {finished, self()} end end).~n",
                        [Name]
                    )
                )
            ),
            {module, Name} = beamtalk_eval_module_pool:load(Name, Binary),
            {Name, Name:eval(Test)}
        end),
        Names = [element(1, evaluate(blocks)) || _ <- lists:seq(1, 12)],
        ?assert(erlang:check_process_code(Pid, Name)),
        ?assert(is_process_alive(Pid)),
        %% One more name, for the one that is in use.
        ?assert(length(lists:usort([Name | Names])) =< 3),
        Pid ! go,
        ?awaitMessage({finished, Pid}, ?WAIT_MS),
        ok = beamtalk_test_wait:dead(Pid),
        After = [element(1, evaluate(blocks)) || _ <- lists:seq(1, 6)],
        ?assert(lists:member(Name, After)),
        ?assert(length(lists:usort(Names ++ After)) =< 3)
    end).

the_name_of_a_killed_holder_comes_back_test_() ->
    pool(1, fun() ->
        {Pid, Name} = hold(),
        ok = beamtalk_test_proc:kill_and_wait(Pid),
        ok = beamtalk_test_wait:until(fun() ->
            beamtalk_eval_module_pool:with_name(fun(N) -> N end) =:= Name
        end)
    end).

a_restarted_server_knows_the_names_in_use_test_() ->
    pool(5, fun() ->
        {Loaded, _} = evaluate(plain),
        {Pid, Held} = hold(),
        ok = beamtalk_test_proc:stop_registered(beamtalk_eval_module_pool),
        %% The holder outlives it, and so does one that comes in between.
        ?assert(is_process_alive(Pid)),
        {Between, 1} = evaluate(plain),
        ?assertNot(lists:member(Between, [Loaded, Held])),
        ok = start_pool(1),
        New = [element(1, evaluate(plain)) || _ <- lists:seq(1, 8)],
        ?assertNot(lists:member(Held, New)),
        ?assertNot(lists:member(Between, New)),
        Pid ! go,
        ok = beamtalk_test_wait:dead(Pid)
    end).

the_reason_for_an_end_is_given_once_test_() ->
    pool(1, fun() ->
        [Ended, Survivor, Other] = [beamtalk_test_proc:dead_pid() || _ <- [1, 2, 3]],
        ok = beamtalk_eval_module_pool:note_ending([Ended, Survivor], <<"why">>),
        ok = beamtalk_eval_module_pool:forget_ending([Survivor]),
        ?assertEqual(none, beamtalk_eval_module_pool:ending(Survivor)),
        ?assertEqual(none, beamtalk_eval_module_pool:ending(Other)),
        ?assertMatch(
            #beamtalk_error{kind = eval_crashed, message = {beamtalk_string, _}},
            tagged(beamtalk_repl_shell:worker_down_error(Ended, killed))
        ),
        ?assertEqual(none, beamtalk_eval_module_pool:ending(Ended))
    end).

%% The message as text, whatever its representation.
tagged(#beamtalk_error{} = Error) ->
    ?assertNotEqual(nomatch, binary:match(beamtalk_error:format_safe(Error), <<"why">>)),
    Error#beamtalk_error{message = {beamtalk_string, ok}}.

%%% Sessions

sessions(MaxNames, Test) ->
    {setup,
        fun() ->
            ok = beamtalk_test_boot:compiler(),
            {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
            ok = beamtalk_test_wait:class('Object'),
            ok = beamtalk_test_proc:stop_registered(beamtalk_eval_module_pool),
            ok = unload_all(),
            start_pool(MaxNames)
        end,
        fun(_) ->
            ok = beamtalk_test_proc:stop_registered(beamtalk_eval_module_pool),
            application:stop(beamtalk_compiler)
        end,
        {spawn, Test}}.

%% A session whose variable `gate` is the fun described above.
session(Id) ->
    {ok, Session} = beamtalk_repl_shell:start_link(<<"bt7286-", (integer_to_binary(Id))/binary>>),
    Test = self(),
    ok = beamtalk_repl_shell:bind(Session, gate, fun() ->
        Test ! {waiting, Id, self()},
        receive
            go -> Id
        end
    end),
    Session.

%% Evaluate `Source` in another process; the answer comes as `{answer, Id, Reply}`.
start_eval(Id, Session, Source) ->
    Test = self(),
    _ = spawn_link(fun() ->
        Test ! {answer, Id, beamtalk_repl_shell:eval(Session, Source)}
    end),
    receive
        {waiting, Id, Worker} -> Worker
    after ?WAIT_MS -> error({not_started, Id})
    end.

answer(Id) ->
    receive
        {answer, Id, Reply} -> Reply
    after ?WAIT_MS -> error({no_answer, Id})
    end.

first_evaluations_of_four_sessions_answer_their_own_result_test_() ->
    sessions(1000, fun() ->
        Ids = [1, 2, 3, 4],
        Sessions = [session(Id) || Id <- Ids],
        Workers = [
            start_eval(Id, Session, "r := gate value. r * " ++ integer_to_list(Id))
         || {Id, Session} <- lists:zip(Ids, Sessions)
        ],
        %% All four run now. Before BT-7286 the third load killed the first.
        ?assertEqual([true, true, true, true], [is_process_alive(W) || W <- Workers]),
        [W ! go || W <- Workers],
        ?assertMatch(
            [{ok, 1, _, _}, {ok, 4, _, _}, {ok, 9, _, _}, {ok, 16, _, _}],
            [answer(Id) || Id <- Ids]
        ),
        [ok = beamtalk_repl_shell:stop(S) || S <- Sessions]
    end).

%% The inputs load and run without waiting for each other, so a load of one falls
%% between the load and the call of another.
inputs_of_sessions_do_not_answer_for_each_other_test_() ->
    sessions(3, fun() ->
        Ids = [1, 2, 3, 4],
        Sessions = [{Id, session(Id)} || Id <- Ids],
        Test = self(),
        [
            spawn_link(fun() ->
                Test !
                    {answers, Id, [
                        beamtalk_repl_shell:eval(S, integer_to_list(Id * 1000 + N))
                     || N <- lists:seq(1, 15)
                    ]}
            end)
         || {Id, S} <- Sessions
        ],
        [
            receive
                {answers, Id, Replies} ->
                    ?assertEqual(
                        [Id * 1000 + N || N <- lists:seq(1, 15)],
                        [Value || {ok, Value, _, _} <- Replies]
                    )
            after ?WAIT_MS -> error({no_answers, Id})
            end
         || Id <- Ids
        ],
        [ok = beamtalk_repl_shell:stop(S) || {_, S} <- Sessions]
    end).

a_long_evaluation_outlives_the_reuse_of_all_names_test_() ->
    sessions(2, fun() ->
        [Long, Other] = [session(1), session(2)],
        Worker = start_eval(1, Long, "r := gate value. r + 41"),
        [
            ?assertMatch({ok, _, _, _}, beamtalk_repl_shell:eval(Other, "b := [:x | x + 1]. 3"))
         || _ <- lists:seq(1, 8)
        ],
        ?assert(is_process_alive(Worker)),
        Worker ! go,
        ?assertMatch({ok, 42, _, _}, answer(1)),
        [ok = beamtalk_repl_shell:stop(S) || S <- [Long, Other]]
    end).

a_block_in_a_variable_outlives_other_inputs_test_() ->
    sessions(3, fun() ->
        [One, Two] = [session(1), session(2)],
        {ok, _, _, _} = beamtalk_repl_shell:eval(One, "add := [:x | x + 1]"),
        [
            {ok, 7, _, _} = beamtalk_repl_shell:eval(S, "3 + 4")
         || _ <- lists:seq(1, 6), S <- [One, Two]
        ],
        ?assertMatch({ok, 6, _, _}, beamtalk_repl_shell:eval(One, "add value: 5")),
        %% Past the bound the session says so, and goes on.
        [{ok, _, _, _} = beamtalk_repl_shell:eval(Two, "b := [:x | x]. 1") || _ <- lists:seq(1, 8)],
        {error, {eval_error, error, Expired}, _, _} = beamtalk_repl_shell:eval(One, "add value: 5"),
        assert_expired(Expired),
        ?assertMatch({ok, 7, _, _}, beamtalk_repl_shell:eval(One, "3 + 4")),
        [ok = beamtalk_repl_shell:stop(S) || S <- [One, Two]]
    end).

%% The Inspector's `evaluate:` has its names from here too.
evaluate_in_an_object_uses_names_again_test_() ->
    sessions(2, fun() ->
        ?assertEqual(
            [{ok, N} || N <- lists:seq(1, 8)],
            [beamtalk_repl_eval:eval_with_self(N, <<"self">>) || N <- lists:seq(1, 8)]
        ),
        Name = beamtalk_eval_module_pool:with_name(fun(N) -> N end),
        ?assertMatch({ok, N} when N < 2, beamtalk_module_name:repl_eval_index(Name))
    end).
