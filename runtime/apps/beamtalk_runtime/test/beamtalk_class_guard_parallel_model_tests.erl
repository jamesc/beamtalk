%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_guard_parallel_model_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
The parallel soak of the model in `beamtalk_class_guard_model_tests`, which has the model and its
sequential property. The nightly runs each `*_model_tests` module in a node of its own with one
time limit, and the two properties together came too close to it.
""".

-include_lib("eunit/include/eunit.hrl").

-define(MODEL, beamtalk_class_guard_model_tests).

%% Only when BT_MODEL_CASES is set (the nightly run and `just test-models-soak`).
soak_test_() ->
    beamtalk_test_model:soak(
        [parallel], ?MODEL, fun beamtalk_class_side_model_tests:setup/0, fun ?MODEL:teardown/1
    ).
