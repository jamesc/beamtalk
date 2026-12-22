%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%% Fixture for `lint-dictionary-reads.escript --self-test`: the lines marked HIT
%% are the ones the lint must report, and no other.
-module(reads).
-define(ITEMS, [registered_name, dictionary]). %% HIT
-define(ONE_KEY, [{dictionary, '$beamtalk_actor'}, registered_name]).

%% process_info(Pid, dictionary) in a comment
whole(Pid) ->
    {dictionary, D} = erlang:process_info(Pid, dictionary), %% HIT
    D.

local_call(Pid) -> process_info(Pid, dictionary). %% HIT

split(Pid) ->
    erlang:process_info(
        Pid,
        dictionary %% HIT
    ).

in_a_list(Pid) -> process_info(Pid, [memory, dictionary]). %% HIT

remote(Pid) ->
    erpc:call(node(Pid), erlang, process_info, [Pid, dictionary], 5000). %% HIT

everything(Pid) -> erlang:process_info(Pid). %% HIT

one_key(Pid) ->
    "process_info(Pid, dictionary)",
    _ = process_info(Pid, ?ONE_KEY),
    erlang:process_info(Pid, {dictionary, '$initial_call'}).

crash_report(Info) ->
    {lists:keyfind(dictionary, 1, Info), proplists:get_value(dictionary, Info)}.

other_module(Pid) -> my_inspector:process_info(Pid).
