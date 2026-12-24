%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_mock_class).

%%% **DDD Context:** Runtime Context (test support)

-moduledoc """
Shared EUnit fixture: minimal classes that have just the facts the REPL completion and
chain-resolution code reads (BT-4900; extracted from `beamtalk_repl_server_tests`).
""".

-export([define/3, define_with_return_types/3, cleanup/1]).

-doc "Define `Name` with the selectors of these methods.".
-spec define(atom(), map(), [atom()]) -> atom().
define(Name, ClassMethods, InstanceMethods) ->
    ok = beamtalk_test_class_row:merge_identity(
        Name, ?MODULE, maps:keys(ClassMethods), none, undefined
    ),
    ok = beamtalk_test_class_row:put_reflection(Name, #{
        instance_methods => InstanceMethods,
        instance_variables => [],
        method_return_types => #{},
        class_method_return_types => #{}
    }),
    Name.

-spec cleanup(atom()) -> ok.
cleanup(Name) ->
    beamtalk_test_class_row:delete(Name).

-doc """
Define `Name` for return-type lookups: each argument maps a selector to its return type. A
superclass that the test gave the row before is kept.
""".
-spec define_with_return_types(atom(), #{atom() => atom()}, #{atom() => atom()}) -> atom().
define_with_return_types(Name, InstanceReturnTypes, ClassReturnTypes) ->
    Super =
        case beamtalk_class_metadata:lookup_superclass(Name) of
            {ok, S} -> S;
            not_found -> none
        end,
    beamtalk_test_class_row:merge_identity(Name, undefined, undefined, Super, undefined),
    ok = beamtalk_test_class_row:put_reflection(Name, #{
        instance_methods => maps:keys(InstanceReturnTypes),
        instance_variables => [],
        method_return_types => InstanceReturnTypes,
        class_method_return_types => ClassReturnTypes
    }),
    Name.
