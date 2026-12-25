%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_guard_swap).
-compile({parse_transform, beamtalk_class_guard_transform}).

%%% **DDD Context:** Object System Context

-moduledoc """
Replaces `beamtalk_class_guard` by the version that says that a class has changed (BT-7120).

It happens at most once per node, and the first reason is logged at debug level: a program that is
slower than it was asks for that first.
""".

-export([note_change/1]).

-include_lib("kernel/include/logger.hrl").

-doc """
A fact that compiled code relies on is about to stop being so, for the reason `Why`. When this
returns, `beamtalk_class_guard:changed/0` answers `true` in every process, so the caller may make the
change.
""".
-spec note_change(term()) -> ok.
note_change(Why) ->
    case persistent_term:get(?MODULE, undefined) of
        loaded -> ok;
        _ -> global:trans({?MODULE, self()}, fun() -> load_second_version(Why) end, [node()])
    end.

%% Once per node, hence the lock: a second load would purge the first version, and that kills a
%% process which the scheduler stopped at the entry of its `changed/0`.
-spec load_second_version(term()) -> ok.
load_second_version(Why) ->
    case persistent_term:get(?MODULE, undefined) of
        loaded ->
            ok;
        _ ->
            %% From here on `beamtalk_class_guard` refuses to be loaded from its file.
            ok = persistent_term:put(?MODULE, loading),
            {module, beamtalk_class_guard} = code:load_binary(
                beamtalk_class_guard, "beamtalk_class_guard_changed", second_version()
            ),
            ok = persistent_term:put(?MODULE, loaded),
            ?LOG_DEBUG("A class changed, compiled code looks classes up from here on", #{
                reason => Why,
                domain => [beamtalk, runtime]
            })
    end.

%% The parse transform puts the binary here.
-spec second_version() -> binary().
second_version() ->
    <<>>.
