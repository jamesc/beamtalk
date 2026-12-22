%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_process_dictionary).

%%% **DDD Context:** Runtime Context

-moduledoc """
Read one key of another local process's dictionary (BT-6848).

`erlang:process_info(Pid, dictionary)` copies the whole dictionary of `Pid` to
the caller. While an actor runs a method its dictionary holds its full state
(`beamtalk_actor_state`), so that read costs as much as the actor holds.
`{dictionary, Key}` copies one value. `scripts/ci/lint-dictionary-reads.escript`
fails on a whole-dictionary read in runtime code.

A reader that needs several keys at once passes a list of `{dictionary, Key}`
items to `erlang:process_info/2` itself, which is one signal to the process
(`beamtalk_actor_scan`, `beamtalk_supervisor_pool`).
""".

-export([read/2, from_info/1]).

-doc """
The value of `Key` in the dictionary of `Pid`: `{ok, Value}`, `undefined` when
the process has no such key (or holds the atom `undefined` under it), or
`dead`. Local pids only: a remote pid raises `badarg`, as
`erlang:process_info/2` does.
""".
-spec read(pid(), term()) -> {ok, term()} | undefined | dead.
read(Pid, Key) ->
    from_info(erlang:process_info(Pid, {dictionary, Key})).

-doc """
`read/2`'s answer from the result of `process_info(Pid, {dictionary, Key})`,
for a caller that made that call on another node.
""".
-spec from_info(term()) -> {ok, term()} | undefined | dead.
from_info(undefined) -> dead;
from_info({{dictionary, _Key}, undefined}) -> undefined;
from_info({{dictionary, _Key}, Value}) -> {ok, Value}.
