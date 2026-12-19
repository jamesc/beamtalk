%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
-module(beamtalk_object_class).
%% BT-6440: a model of the two calls `beamtalk_class_builder:start_or_update/2` makes, for
%% cc_class_tests. The real module is a 1700-line gen_server over the class metadata ETS
%% tables, the class supervisor and the monitor; this keeps the parts the define races on,
%% each as its own scheduling step (see "Model" in README.md):
%%  - a class is a process that registers its name, THEN publishes its row (`cc_rows`,
%%    `{Name, Owner, Info}`), THEN tells the starter;
%%  - `start/2` answers `{error, {already_started, Pid}}` when the name is taken, and on
%%    any other failure (`killed`) removes the row its attempt published, so an error
%%    answer leaves no class (the contract the real `start/2` documents, BT-6433);
%%  - `update_class/2` resolves like `update_class_resolved/3` does through
%%    `recover_class/1`: a registered name is called (its `normal`/`killed`/`noproc` exit re-resolves,
%%    three attempts); no name and no row is `class_not_found`; no name and a row left by a
%%    dead owner is `class_unavailable` / `no_module_for_class` (the class is module-less,
%%    so it cannot be restarted);
%%  - a removal stops the class: its terminate deletes the row, then the process exits and
%%    frees the name (`remove/1`, the model of `gen_server:stop/1` under `removeFromSystem`).
%% Whether this model matches the real calls is not checked here; the EUnit tests of
%% `beamtalk_object_class` are what pin the real answers.
-export([start/2, update_class/2, remove/1]).

-define(ROWS, cc_rows).
-define(ATTEMPTS, 3).

start(Name, Info) ->
    Starter = self(),
    {Pid, Ref} = spawn_monitor(fun() -> init(Name, Info, Starter) end),
    receive
        {started, Pid} ->
            erlang:demonitor(Ref, [flush]),
            {ok, Pid};
        {not_started, Pid, Other} ->
            erlang:demonitor(Ref, [flush]),
            {error, {already_started, Other}};
        {'DOWN', Ref, process, Pid, Reason} ->
            %% The attempt died after it may have published its row: drop that row only.
            ets:match_delete(?ROWS, {Name, Pid, '_'}),
            {error, Reason}
    end.

init(Name, Info, Starter) ->
    try register(Name, self()) of
        true ->
            ets:insert(?ROWS, {Name, self(), Info}),
            Starter ! {started, self()},
            loop(Name, Info)
    catch
        error:badarg ->
            Starter ! {not_started, self(), whereis(Name)}
    end.

loop(Name, Info) ->
    receive
        {update, From, NewInfo} ->
            ets:insert(?ROWS, {Name, self(), NewInfo}),
            From ! {updated, self()},
            loop(Name, NewInfo);
        {stop, From} ->
            ets:delete(?ROWS, Name),
            _ = {From, Info},
            ok
    end.

update_class(Name, Info) ->
    update_class(Name, Info, ?ATTEMPTS).

update_class(Name, _Info, 0) ->
    {error, {class_unavailable, Name, retries_exhausted}};
update_class(Name, Info, Attempts) ->
    case whereis(Name) of
        Pid when is_pid(Pid) ->
            Ref = erlang:monitor(process, Pid),
            Pid ! {update, self(), Info},
            receive
                {updated, Pid} ->
                    erlang:demonitor(Ref, [flush]),
                    {ok, []};
                {'DOWN', Ref, process, Pid, Reason} when Reason =:= normal; Reason =:= killed; Reason =:= noproc ->
                    update_class(Name, Info, Attempts - 1)
            end;
        undefined ->
            case ets:lookup(?ROWS, Name) of
                [] -> {error, {class_not_found, Name}};
                [_DeadOwnersRow] -> {error, {class_unavailable, Name, {no_module_for_class, Name}}}
            end
    end.

%% `removeFromSystem`: stop the class and wait for it to be gone.
remove(Name) ->
    case whereis(Name) of
        undefined ->
            ok;
        Pid ->
            Ref = erlang:monitor(process, Pid),
            Pid ! {stop, self()},
            receive
                {'DOWN', Ref, process, Pid, _} -> ok
            end
    end.
