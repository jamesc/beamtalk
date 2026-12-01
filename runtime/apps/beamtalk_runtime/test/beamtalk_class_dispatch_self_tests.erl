%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_dispatch_self_tests).

%%% **DDD Context:** Runtime Context

-moduledoc """
EUnit tests for `beamtalk_class_dispatch_self`: how the outcome of a class-self
send is unwrapped into raw values and structured raises, and the DNU paths of
the class-object protocol fallthrough that need no live class process.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include("beamtalk.hrl").

-define(HELPER, beamtalk_class_dispatch_test_helper).

%% A found chain step whose class method is a `?HELPER` export.
chain(Selector) ->
    chain('BT5430Owner', Selector).

chain(Owner, Selector) ->
    beamtalk_class_dispatch_self:class_self_dispatch_chain(
        'BT5430Class',
        Selector,
        [],
        {ok, Owner, ?HELPER},
        #beamtalk_object{class = 'BT5430Class class', class_mod = ?HELPER, pid = self()}
    ).

%% A structured error's hint is a Beamtalk string, `{beamtalk_string, Bin}`.
hint_text(#beamtalk_error{hint = {beamtalk_string, Bin}}) -> Bin.

unwrap_outcome_test_() ->
    [
        {"a normal result is returned raw", fun() ->
            ?assertEqual(test_success_result, chain(testSuccess))
        end},
        {"an undef inside the method body keeps the error:undef contract", fun() ->
            ?assertError(undef, chain(testInternalUndef))
        end},
        {"a method failure is re-raised with its original class and reason", fun() ->
            ?assertError(test_deliberate_error, chain(testRaise))
        end},
        {"a non-local return is re-thrown to the caller's frame", fun() ->
            ?assertThrow({'$bt_nlr', bt3036_token, nlr_value, nlr_state}, chain(testNlrThrow))
        end},
        {"a missing method export is a structured does_not_understand", fun() ->
            ?assertBtError(does_not_understand, 'BT5430Class', chain(testNoSuchExport))
        end},
        {"a TestCase run selector self-sent from a class method is refused", fun() ->
            Error =
                try
                    chain('TestCase', runAll),
                    no_error
                catch
                    error:#{error := #beamtalk_error{} = E} -> E
                end,
            ?assertMatch(
                #beamtalk_error{
                    kind = does_not_understand, class = 'BT5430Class', selector = runAll
                },
                Error
            ),
            ?assertNotEqual(nomatch, binary:match(hint_text(Error), <<"deadlock">>))
        end}
    ].

fallthrough_dnu_test_() ->
    ClassSelf = #beamtalk_object{class = 'BT5430Class class', class_mod = ?HELPER, pid = self()},
    [
        {"a class-self send with no pid raises a hinted does_not_understand", fun() ->
            NoPid = ClassSelf#beamtalk_object{pid = undefined},
            Error =
                try
                    beamtalk_class_dispatch_self:class_self_protocol_fallthrough(
                        'BT5430Class', bt5430Missing, [], NoPid
                    ),
                    no_error
                catch
                    error:#{error := #beamtalk_error{} = E} -> E
                end,
            ?assertMatch(
                #beamtalk_error{
                    kind = does_not_understand, class = 'BT5430Class', selector = bt5430Missing
                },
                Error
            ),
            ?assertNotEqual(
                nomatch, binary:match(hint_text(Error), <<"no class method 'bt5430Missing'">>)
            )
        end},
        {"a class-side super send never consults doesNotUnderstand:args: (Forward = false)",
            fun() ->
                %% With Forward = false, the override lookup is skipped, so no class
                %% registration is needed and the DNU is raised even though the
                %% class-object protocol does not know the selector either.
                ?assertBtError(
                    does_not_understand,
                    'BT5430Class',
                    bt5430Missing,
                    beamtalk_class_dispatch_self:class_self_dispatch_chain(
                        'BT5430Class', bt5430Missing, [], not_found, ClassSelf, false
                    )
                )
            end}
    ].
