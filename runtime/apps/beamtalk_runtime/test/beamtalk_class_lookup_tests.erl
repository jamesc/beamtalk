%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_lookup_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
EUnit tests for beamtalk_class_lookup: which class a text names (BT-7398).

`is_class_of_package/2` has more cases in `beamtalk_class_dispatch_tests`, under
`require_class_of_package/3`.
""".

-include_lib("eunit/include/eunit.hrl").

find_test_() ->
    {setup, fun() -> beamtalk_test_boot:boot_real_stdlib('Object') end, fun(_) -> ok end, fun(_) ->
        [
            {
                binary_to_list(iolist_to_binary(io_lib:format("~tp", [Text]))),
                ?_assertEqual(Found, beamtalk_class_lookup:find(Text))
            }
         || {Text, Found} <- [
                {<<"Integer">>, {ok, 'Integer'}},
                {'Integer', {ok, 'Integer'}},
                {<<"stdlib@Integer">>, {ok, 'Integer'}},
                {'stdlib@Integer', {ok, 'Integer'}},
                %% The class is there, but not that package's.
                {<<"json@Integer">>, {other_package, 'Integer', <<"json">>}},
                {<<"@Integer">>, {other_package, 'Integer', <<>>}},
                %% Exactly the name, in any package.
                {<<"integer">>, not_found},
                {<<"stdlib@integer">>, not_found},
                {<<"Bt7398NoSuchClass">>, not_found},
                {<<"stdlib@Bt7398NoSuchClass">>, not_found},
                {<<"stdlib@">>, not_found},
                {<<"stdlib@json@Integer">>, not_found},
                {<<>>, not_found}
            ]
        ]
    end}.

not_found_error_test_() ->
    {setup, fun() -> beamtalk_test_boot:boot_real_stdlib('Object') end, fun(_) -> ok end, fun(_) ->
        [
            ?_assertEqual(
                Shown,
                beamtalk_error:format(beamtalk_class_lookup:not_found_error(Text))
            )
         || {Text, Shown} <- [
                {<<"json@Integer">>, <<
                    "No class is called `json@Integer`.\n"
                    "Hint: The loaded class Integer is not from package 'json'"
                >>},
                {<<"json@Bt7434NoSuchClass">>, <<"No class is called `json@Bt7434NoSuchClass`.">>}
            ]
        ]
    end}.

is_qualified_test() ->
    ?assert(beamtalk_class_lookup:is_qualified(<<"json@Parser">>)),
    ?assertNot(beamtalk_class_lookup:is_qualified(<<"Parser">>)).
