%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_undo).

%%% **DDD Context:** Workspace Context

-moduledoc "Undo of a set of ChangeLog entries, for tests that compare what it answers.".

-include_lib("eunit/include/eunit.hrl").

-export([set/1]).

-doc """
`beamtalk_workspace_revert_set:revert_entries/1` without the numbers of the undone entries,
which are checked here: of the set, and as many as it counts.
""".
-spec set([non_neg_integer()]) ->
    {ok, beamtalk_workspace_revert_set:summary()} | {error, term()}.
set(Seqs) ->
    maybe
        {ok, #{undone := Undone} = Result} ?= beamtalk_workspace_revert_set:revert_entries(Seqs),
        ?assertEqual(maps:get(reverted, Result), length(Undone)),
        ?assertEqual([], Undone -- Seqs),
        {ok, maps:remove(undone, Result)}
    end.
