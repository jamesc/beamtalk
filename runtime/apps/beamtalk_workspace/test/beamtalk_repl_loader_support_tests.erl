%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_loader_support_tests).

-moduledoc """
BT-7470: `beamtalk_repl_loader_support:await_old_code_unused/1` over many modules. It
asks about them in batches, and names each module that is in use, whatever its batch.
""".

-include_lib("eunit/include/eunit.hrl").

%% More than one batch, with a module in use in the first and one in the last.
-define(MODULES, 70).

every_module_in_use_is_named_test() ->
    Modules = [module(N) || N <- lists:seq(1, ?MODULES)],
    [First | _] = Modules,
    Last = lists:last(Modules),
    Compiled = [compile(M) || M <- Modules],
    Load = fun() -> [ok = beamtalk_test_module:load_binary(M, B) || {M, B} <- Compiled] end,
    try
        Load(),
        Holders = [hold(M) || M <- [First, Last]],
        Load(),
        {in_use, InUse} = beamtalk_repl_loader_support:await_old_code_unused(Modules),
        ?assertEqual([First, Last], [M || {M, _} <- InUse]),
        [
            ?assertNotEqual(nomatch, string:find(Text, pid_to_list(P)))
         || {P, {_, Text}} <- lists:zip(Holders, InUse)
        ],
        lists:foreach(fun beamtalk_test_proc:shutdown/1, Holders),
        ?assertEqual(ok, beamtalk_repl_loader_support:await_old_code_unused(Modules))
    after
        lists:foreach(fun beamtalk_test_module:unload/1, Modules)
    end.

no_modules_are_unused_test() ->
    ?assertEqual(ok, beamtalk_repl_loader_support:await_old_code_unused([])).

module(N) ->
    list_to_atom("bt7470_old_code_" ++ integer_to_list(N)).

compile(Module) ->
    {Module, _} = beamtalk_test_module:compile([
        ["-module(", atom_to_list(Module), ").\n"],
        "-export([wait/1]).\n",
        "wait(Test) -> Test ! {waits, self()}, receive stop -> ok end.\n"
    ]).

%% A process that waits in the code of `Module` that is loaded now.
hold(Module) ->
    Test = self(),
    Pid = spawn(Module, wait, [Test]),
    receive
        {waits, Pid} -> Pid
    end.
