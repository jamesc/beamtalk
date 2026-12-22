%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_constructor_owner_sup).
-behaviour(supervisor).

%%% **DDD Context:** Object System Context

-moduledoc """
simple_one_for_one supervisor of the constructor owners (`beamtalk_constructor_owner`,
ADR 0167 §4).

A child is started the first time an owner-path constructor of its class runs. `temporary`: an
owner that dies is started again by the next such constructor, not by this supervisor. A child's
`init/1` runs inside `start_child/1`, one at a time, so two owners of one class never start at
once.
""".

-export([start_link/0, child_spec/0, start_child/1]).
-export([init/1]).

-doc "Start the supervisor (called by beamtalk_runtime_sup).".
-spec start_link() -> supervisor:startlink_ret().
start_link() ->
    supervisor:start_link({local, ?MODULE}, ?MODULE, []).

-doc "This supervisor as a child of `beamtalk_runtime_sup`.".
-spec child_spec() -> supervisor:child_spec().
child_spec() ->
    #{
        id => ?MODULE,
        start => {?MODULE, start_link, []},
        restart => permanent,
        shutdown => 5000,
        type => supervisor,
        modules => [?MODULE]
    }.

-doc """
Start the owner of `ClassName`. `{ok, undefined}` when the class is gone, or is being removed,
or another caller's owner of it has started meanwhile.
""".
-spec start_child(atom()) -> supervisor:startchild_ret().
start_child(ClassName) ->
    supervisor:start_child(?MODULE, [ClassName]).

init([]) ->
    SupFlags = #{
        strategy => simple_one_for_one,
        intensity => 0,
        period => 1
    },
    ChildSpec = #{
        id => beamtalk_constructor_owner,
        start => {beamtalk_constructor_owner, start_link, []},
        restart => temporary,
        shutdown => 5000,
        type => worker,
        modules => [beamtalk_constructor_owner]
    },
    {ok, {SupFlags, [ChildSpec]}}.
