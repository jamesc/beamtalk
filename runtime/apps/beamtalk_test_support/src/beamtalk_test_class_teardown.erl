%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_class_teardown).

%%% **DDD Context:** Runtime Context (test support)

-moduledoc """
Shared EUnit fixtures for suites that define classes without the runtime application, and for
those that start over with no class.
""".

-export([
    remove_classes/0,
    leak_free/1
]).

-doc """
Module-level EUnit wrapper for a suite that loads compiled `bt@stdlib@*` modules
without starting the runtime app (BT-4962). Loading such a module runs its `on_load`, which
defines its class: the class tables must be there before, owned by a process that outlives the
load (`beamtalk_test_boot:registry/0`). Use it as the suite's `eunit_wrapper_/1`:
`eunit_wrapper_(Tests) -> beamtalk_test_class_teardown:leak_free(Tests).`
After the suite it removes the classes, but only when `beamtalk_runtime` is not running: with the
app up the classes belong to it.
""".
-spec leak_free(term()) -> term().
leak_free(Tests) ->
    {setup, fun beamtalk_test_boot:registry/0,
        fun(Stop) ->
            ok = remove_classes_without_app(),
            Stop()
        end,
        Tests}.

remove_classes_without_app() ->
    case lists:keymember(beamtalk_runtime, 1, application:which_applications()) of
        true -> ok;
        false -> remove_classes()
    end.

-doc "Remove every class of this node.".
-spec remove_classes() -> ok.
remove_classes() ->
    lists:foreach(fun beamtalk_test_class:stop/1, beamtalk_class_registry:all_class_names()).
