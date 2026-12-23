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
watcher monitors that process too, and then waits until it sees the new code. If the `-on_load`
failed there is no switch, and the old code goes on answering.
""".

-export([registering/1]).

%% How long the watcher looks for the switch. It cannot see one to the same code whose
%% replaced copy was purged at once, and resumes after this time.
-define(SWITCH_TIMEOUT_MS, 5000).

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
            Before = code_state(Module),
            OnLoad = self(),
            Watch = fun() -> watch(OnLoad, Module, Before) end,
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

-spec watch(pid(), module(), code_state()) -> ok.
watch(OnLoad, Module, Before) ->
    Ref = erlang:monitor(process, OnLoad),
    ok = beamtalk_class_derived_cache:pause(),
    OnLoad ! {self(), paused},
    receive
        %% The code server keeps the new code only for this reason.
        {'DOWN', Ref, process, OnLoad, ok} ->
            Deadline = erlang:monotonic_time(millisecond) + ?SWITCH_TIMEOUT_MS,
            await_switch(Module, Before, Deadline, 0);
        {'DOWN', Ref, process, OnLoad, _Failed} ->
            ok
    end,
    beamtalk_class_derived_cache:resume().

%% The switch usually follows at once, so look again without sleeping at first.
-spec await_switch(module(), code_state(), integer(), non_neg_integer()) -> ok.
await_switch(Module, Before, Deadline, Tries) ->
    case has_switched(Before, code_state(Module)) orelse now_past(Deadline) of
        true ->
            ok;
        false when Tries < 100 ->
            erlang:yield(),
            await_switch(Module, Before, Deadline, Tries + 1);
        false ->
            timer:sleep(1),
            await_switch(Module, Before, Deadline, Tries)
    end.

-spec now_past(integer()) -> boolean().
now_past(Deadline) ->
    erlang:monotonic_time(millisecond) >= Deadline.

%% The current code, and whether there is replaced code. A switch replaces code, so it
%% shows in the second also when both versions are the same.
-type code_state() :: {binary() | not_loaded, boolean()}.

-spec code_state(module()) -> code_state().
code_state(Module) ->
    %% Asked first: a call into a module that is not loaded loads it.
    Current =
        case erlang:module_loaded(Module) of
            true -> md5(Module);
            false -> not_loaded
        end,
    {Current, erlang:check_old_code(Module)}.

%% `not_loaded` when the module is deleted meanwhile.
-spec md5(module()) -> binary() | not_loaded.
md5(Module) ->
    try
        erlang:get_module_info(Module, md5)
    catch
        error:badarg -> not_loaded
    end.

-spec has_switched(code_state(), code_state()) -> boolean().
has_switched({Current, _}, {Now, _}) when Now =/= Current -> true;
has_switched({_, HadOld}, {_, HasOld}) -> HasOld andalso not HadOld.
