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
the caches (`beamtalk_class_derived_cache:pause/0`), which has them resumed after it. This
holds however the module is loaded: by the workspace, `code:load_file/1` or a release upgrade.
If the `-on_load` failed there is no switch, and the old code goes on answering.
""".

-export([registering/1]).

-doc """
Call this before publishing a class whose module is `Module`. In the module's `-on_load`
it pauses the caches until the new code is current; anywhere else it does nothing.
`system_limit` when the node has no room for the process that ends the pause: do not publish
the class then. A retry here would block the code server.
""".
-spec registering(module()) -> ok | system_limit.
registering(Module) ->
    %% One module can define several classes.
    case is_on_load(Module) andalso get({?MODULE, Module}) =/= paused of
        true ->
            case beamtalk_class_derived_cache:pause() of
                ok ->
                    put({?MODULE, Module}, paused),
                    ok;
                system_limit ->
                    system_limit
            end;
        false ->
            ok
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
