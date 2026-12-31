%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_eval_self_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
EUnit tests for the stateless `evaluate:` path (`beamtalk_repl_eval:eval_with_self/2`)
— the Inspector's value `evaluate:`.

Focus: what happens to the module of an evaluation afterwards. A block of its result
stays callable and a process that runs its code stays alive. The names of the modules
come from `beamtalk_eval_module_pool`, whose tests cover their use.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% A bare `self` expression evaluates to the bound value, with no runtime
%% primitives required (only the compiler, which this suite starts itself
%% rather than relying on an earlier suite in the same VM having done so).
eval_with_self_returns_bound_self_test_() ->
    {setup, fun compiler_setup/0, fun(_) -> ok end,
        ?_assertEqual({ok, 42}, beamtalk_repl_eval:eval_with_self(42, <<"self">>))}.

%% One character of two bytes, one of three and one of four.
eval_with_self_takes_every_character_test_() ->
    {setup, fun compiler_setup/0, fun(_) -> ok end,
        ?_assertEqual(
            {ok, {beamtalk_string, <<"é€🙂"/utf8>>}},
            beamtalk_repl_eval:eval_with_self(nil, <<"\"é€🙂\""/utf8>>)
        )}.

%% `eval_with_self/2` always rejects a class-definition-shaped
%% source via `eval_not_an_expression_error/0` — it must not register (or,
%% worse, clobber) a `beamtalk_alias_xref` edge along the way, since nothing
%% ever reads the ClassInfo that would drive that registration. A pre-existing
%% edge for the same class name (as a prior real `:load` would have left
%% behind) must survive the rejected `evaluate:` call completely untouched:
%% `compile_class_definition_result/2`'s `register_class(ClassNameBin,
%% ReferencedAliases)` is whole-set replacement, not a delta, so it must
%% never be reached for a rejected evaluation.
eval_with_self_class_definition_does_not_touch_alias_xref_test_() ->
    {setup, fun alias_xref_setup/0, fun alias_xref_teardown/1, fun() ->
        ok = beamtalk_alias_xref:register_class(<<"EvalSelfXrefClass">>, [
            <<"EvalSelfXrefAlias">>
        ]),
        Source = <<"Object subclass: EvalSelfXrefClass\n\n  bar => 1\n">>,
        ?assertMatch({error, _}, beamtalk_repl_eval:eval_with_self(nil, Source)),
        ?assertEqual(
            [<<"EvalSelfXrefClass">>],
            beamtalk_alias_xref:dependents_of(<<"EvalSelfXrefAlias">>)
        )
    end}.

compiler_setup() ->
    beamtalk_test_boot:compiler().

alias_xref_setup() ->
    ok = compiler_setup(),
    {Kind, _} = beamtalk_test_boot:ensure_server(beamtalk_alias_xref),
    ok = beamtalk_alias_xref:clear(),
    Kind =:= started.

%% Stop the server only if this fixture started it: left running bare it makes
%% the workspace supervisor's own `beamtalk_alias_xref` child fail with
%% `already_started` in whichever suite starts the workspace next (BT-4934).
alias_xref_teardown(true) ->
    ok = beamtalk_alias_xref:clear(),
    beamtalk_test_proc:stop_registered(beamtalk_alias_xref);
alias_xref_teardown(false) ->
    ok = beamtalk_alias_xref:clear().

%% BT-5019: a block returned from `evaluate:` is a value the caller may call
%% later, so its code must stay loaded.
eval_with_self_returned_block_survives_test_() ->
    {setup, fun compiler_setup/0, fun(_) -> ok end,
        {spawn, ?_test(eval_with_self_returned_block_survives())}}.

eval_with_self_returned_block_survives() ->
    {ok, Block} = beamtalk_repl_eval:eval_with_self(nil, <<"[:x | x + 1]">>),
    ?assert(is_function(Block, 1)),
    ?assertEqual(8, Block(7)),
    %% A later `evaluate:` in the same process must not disturb the earlier block.
    ?assertEqual({ok, 5}, beamtalk_repl_eval:eval_with_self(5, <<"self">>)),
    ?assertEqual(8, Block(7)),
    %% ...including another block-returning call.
    {ok, Block2} = beamtalk_repl_eval:eval_with_self(nil, <<"[:x | x * 2]">>),
    ?assertEqual(8, Block(7)),
    ?assertEqual(14, Block2(7)).

%% A block nested inside a returned collection is held just the same.
eval_with_self_nested_block_survives_test_() ->
    {setup, fun compiler_setup/0, fun(_) -> ok end,
        {spawn, ?_test(eval_with_self_nested_block_survives())}}.

eval_with_self_nested_block_survives() ->
    {ok, {Block}} = beamtalk_repl_eval:eval_with_self(nil, <<"{[:x | x + 1]}">>),
    ?assertEqual({ok, 1}, beamtalk_repl_eval:eval_with_self(1, <<"self">>)),
    ?assertEqual(3, Block(2)).

%% A process still running eval-module code when `evaluate:` returns must not be
%% killed by later ones.
eval_with_self_running_process_survives_test_() ->
    {setup, fun compiler_setup/0, fun(_) -> ok end,
        {spawn, ?_test(eval_with_self_running_process_survives())}}.

eval_with_self_running_process_survives() ->
    %% The block calls the block it is given, so the holder is parked inside
    %% eval-module code until it is told to go.
    {ok, Block} = beamtalk_repl_eval:eval_with_self(nil, <<"[:f | f value. 42]">>),
    Parent = self(),
    Holder = spawn(fun() ->
        Parent !
            {done,
                Block(fun() ->
                    receive
                        go -> ok
                    end
                end)}
    end),
    Ref = erlang:monitor(process, Holder),
    %% sleep: let the holder enter the block before the next evaluate: runs
    timer:sleep(100),
    ?assertEqual({ok, 3}, beamtalk_repl_eval:eval_with_self(3, <<"self">>)),
    ?assert(erlang:is_process_alive(Holder)),
    Holder ! go,
    ?awaitMessage({done, 42}, 2000),
    ?awaitMessage({'DOWN', Ref, process, Holder, normal}, 1000).

%% A closure from another module that captures an eval-module block keeps the
%% module alive too.
eval_with_self_captured_block_survives_test_() ->
    {setup, fun compiler_setup/0, fun(_) -> ok end,
        {spawn, ?_test(eval_with_self_captured_block_survives())}}.

eval_with_self_captured_block_survives() ->
    Wrap = fun(B) -> fun(X) -> B(X) end end,
    {ok, Closure} = beamtalk_repl_eval:eval_with_self(Wrap, <<"self value: [:x | x + 1]">>),
    ?assertEqual({ok, 1}, beamtalk_repl_eval:eval_with_self(1, <<"self">>)),
    ?assertEqual(3, Closure(2)).
