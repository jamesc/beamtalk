%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_type_user).

%%% **DDD Context:** REPL Session Context (test support)

-moduledoc """
The module of a class whose fields have types, for the `type_users` tests of
`beamtalk_repl_ops_nav`: only `__beamtalk_meta/0`, which is all they read of it.
""".

-export(['__beamtalk_meta'/0]).

'__beamtalk_meta'() ->
    #{
        field_types => #{
            mode => {union, ['NavTestMode', 'Nil']},
            count => 'Integer',
            tag => {singleton, 'NavTestMode'}
        },
        module_abi => beamtalk_module_abi:abi()
    }.
