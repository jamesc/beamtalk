%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_git_planned_commit_tests).
-beamtalk_path_sensitive(true).
-moduledoc """
A commit that somebody allowed is that one or none, takes only its files, and says what a hook
made of it (ADR 0169 Amendment 6, BT-7490). With a real repository.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
