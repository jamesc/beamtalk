%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_guard_swap).
-compile({parse_transform, beamtalk_class_guard_transform}).

%%% **DDD Context:** Object System Context

-moduledoc """
Replaces `beamtalk_class_guard` by the version that says that a class has moved (BT-7120).
""".

-export([note_change/0]).

-doc """
A class is about to leave its module. When this returns, `beamtalk_class_guard:changed/0` answers
`true` in every process, so the caller may write the key of the class.
""".
-spec note_change() -> ok.
note_change() ->
    case persistent_term:get(?MODULE, undefined) of
        loaded -> ok;
        _ -> global:trans({?MODULE, self()}, fun load_second_version/0, [node()])
    end.

%% Once per node, hence the lock: a second load would purge the first version, and that kills a
%% process which the scheduler stopped at the entry of its `changed/0`.
-spec load_second_version() -> ok.
load_second_version() ->
    case persistent_term:get(?MODULE, undefined) of
        loaded ->
            ok;
        _ ->
            %% From here on `beamtalk_class_guard` refuses to be loaded from its file.
            ok = persistent_term:put(?MODULE, loading),
            {module, beamtalk_class_guard} = code:load_binary(
                beamtalk_class_guard, "beamtalk_class_guard_changed", second_version()
            ),
            persistent_term:put(?MODULE, loaded)
    end.

%% The parse transform puts the binary here.
-spec second_version() -> binary().
second_version() ->
    <<>>.
