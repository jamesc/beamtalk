%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
-module(beamtalk_repl_errors).
%% Concuerror stub: an error is just its kind, so a test can match on it.
-export([make/3, make/4]).
make(Kind, _Class, _Msg) -> {err, Kind}.
make(Kind, _Class, _Msg, _Hint) -> {err, Kind}.
