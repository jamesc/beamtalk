%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
-module(beamtalk_class_registry).
%% BT-6440: `ensure_class/1` for cc_class_tests: the live process of the name, or
%% `undefined` (the real one also restarts a crashed class from its module; the model's
%% classes are module-less, which cannot restart).
-export([ensure_class/1]).
ensure_class(Name) -> whereis(Name).
