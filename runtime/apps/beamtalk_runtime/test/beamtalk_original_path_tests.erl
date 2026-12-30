%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_original_path_tests).

%%% **DDD Context:** Runtime Context

-moduledoc "EUnit coverage for `beamtalk_original_path` (BT-7460).".

-include_lib("eunit/include/eunit.hrl").

%% It reads and sets variables, no files: the same on every system. A release's own
%% start on each of them is in the CLI's `cli_release.rs`.
-beamtalk_path_sensitive(false).

recorded_path_is_answered_and_not_inherited_test() ->
    %% A `:` and a `=` in the value, and the prefix's own text, stay as they are.
    with_recorded("set:/a dir:/b=c:set:/d", fun() ->
        ?assertEqual("/a dir:/b=c:set:/d", beamtalk_original_path:get()),
        ?assertEqual(false, os:getenv("BEAMTALK_ORIG_PATH")),
        %% The runtime application can start again in the same node.
        ok = beamtalk_original_path:capture(),
        ?assertEqual("/a dir:/b=c:set:/d", beamtalk_original_path:get())
    end).

an_unset_path_is_not_an_empty_one_test() ->
    with_recorded("unset", fun() ->
        ?assertEqual(false, beamtalk_original_path:get()),
        ?assertEqual(nil, beamtalk_system:originalPath())
    end),
    with_recorded("set:", fun() ->
        ?assertEqual("", beamtalk_original_path:get())
    end).

without_a_record_it_is_the_path_of_the_node_test() ->
    true = os:unsetenv("BEAMTALK_ORIG_PATH"),
    ok = beamtalk_original_path:capture(),
    ?assertEqual(os:getenv("PATH"), beamtalk_original_path:get()).

with_recorded(Recorded, Fun) ->
    true = os:putenv("BEAMTALK_ORIG_PATH", Recorded),
    try
        ok = beamtalk_original_path:capture(),
        Fun()
    after
        os:unsetenv("BEAMTALK_ORIG_PATH"),
        persistent_term:erase(beamtalk_original_path)
    end.
