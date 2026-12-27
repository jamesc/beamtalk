%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_code_switch).

%%% **DDD Context:** Object System Context

-moduledoc """
Keeps answers that come from code about to be replaced out of the caches (BT-6956).

A class module registers its class from its `-on_load`. The class's new row is
published then, but the module's new code becomes current only after the `-on_load` has
returned. Until that switch, whatever asks the module (`has_method/1`, an export) is answered
by the version being replaced, or by nothing on a first load. A flush at registration comes too
early to drop such an answer, and nobody is told when the switch happens.

So nothing is cached from before the row is published until the switch: `registering/1` pauses
the caches (`beamtalk_class_derived_cache:pause/0`), and a watcher process resumes them. This
holds however the module is loaded: by the workspace, `code:load_file/1` or a release upgrade.

The code server makes the switch once the process that ran the `-on_load` is down. The
watcher monitors that process too, and then waits until the code server has dealt with it
(`await_switch/1`). It does not look at the module for that: one that is unloaded at once, or
loaded again with the same code, looks as it did before the switch. If the `-on_load` failed
there is no switch, and the old code goes on answering.

Nothing else resumes the caches, so the watcher must not be killed. A purge of this module kills
whatever runs its old code, and a release upgrade can purge it during a load. So the watcher
hibernates while it waits: it then runs no code, and goes on in the current version.
""".

-export([registering/1]).
%% Where a hibernating watcher goes on, also one that a previous version of this module started.
-export([loaded/2]).

-doc """
Call this before publishing a class whose module is `Module`. In the module's `-on_load`
it pauses the caches until the new code is current; anywhere else it does nothing.
`system_limit` when the node has no room for the watcher: do not publish the class then. A
retry here would block the code server.
""".
-spec registering(module()) -> ok | system_limit.
registering(Module) ->
    case is_on_load(Module) andalso get({?MODULE, Module}) =/= paused of
        true ->
            OnLoad = self(),
            Watch = fun() -> watch(OnLoad) end,
            case beamtalk_late_spawn:attempt(fun() -> spawn_monitor(Watch) end) of
                {ok, Watcher} -> await_pause(Module, Watcher);
                system_limit -> system_limit
            end;
        false ->
            ok
    end.

-spec await_pause(module(), {pid(), reference()}) -> ok.
await_pause(Module, {Watcher, Ref}) ->
    receive
        {Watcher, paused} ->
            erlang:demonitor(Ref, [flush]),
            %% One module can define several classes.
            put({?MODULE, Module}, paused),
            ok;
        {'DOWN', Ref, process, Watcher, Reason} ->
            error({caches_not_paused, Reason})
    end.

%% Whether this process runs the `-on_load` of `Module`. The code server spawns a process for
%% each. A protocol's also registers the protocol's class, whose module
%% (`beamtalk_protocol_object`) is not the one being loaded.
-spec is_on_load(module()) -> boolean().
is_on_load(Module) ->
    {parent, Parent} = erlang:process_info(self(), parent),
    is_pid(Parent) andalso Parent =:= whereis(code_server) andalso
        case erlang:module_loaded(Module) of
            true -> erlang:function_exported(Module, register_class, 0);
            false -> is_first_load(Module)
        end.

%% A module's own `-on_load` cannot wait for the module, which the code server answers with
%% `{error, deadlock}`. Another module is loaded, or has no file.
-spec is_first_load(module()) -> boolean().
is_first_load(Module) ->
    case code:ensure_loaded(Module) of
        {module, _} -> false;
        {error, nofile} -> false;
        {error, _} -> true
    end.

-spec watch(pid()) -> no_return().
watch(OnLoad) ->
    Ref = erlang:monitor(process, OnLoad),
    ok = beamtalk_class_derived_cache:pause(),
    OnLoad ! {self(), paused},
    erlang:hibernate(?MODULE, loaded, [OnLoad, Ref]).

-doc false.
-spec loaded(pid(), reference()) -> ok.
loaded(OnLoad, Ref) ->
    receive
        %% The code server keeps the new code only for this reason.
        {'DOWN', Ref, process, OnLoad, ok} -> await_switch(OnLoad);
        {'DOWN', Ref, process, OnLoad, _Failed} -> ok
    end,
    beamtalk_class_derived_cache:resume().

%% Return once the code server has made the switch, which it does when it handles the `'DOWN'`
%% message of `OnLoad`. It gets that at another time than the watcher gets its own. But when it
%% no longer monitors `OnLoad` the message is in its queue, so it answers a later call after it.
-spec await_switch(pid()) -> ok.
await_switch(OnLoad) ->
    {monitors, Monitored} = erlang:process_info(whereis(code_server), monitors),
    case lists:member({process, OnLoad}, Monitored) of
        true ->
            erlang:yield(),
            await_switch(OnLoad);
        false ->
            _ = code:root_dir(),
            ok
    end.
