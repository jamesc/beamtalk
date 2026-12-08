%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_refactor_support_context_tests).

-moduledoc """
Tests for `beamtalk_refactor_support:raise_in_context/4` (BT-5882): a
structured workspace error keeps its kind and readable text but gains the
receiver, operation and edited-selector context.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").

foreign_class_error_gains_receiver_context_test() ->
    Err = beamtalk_error:with_message(
        beamtalk_error:new(compile_error, 'Compiler'), <<"Line 1: bad token">>
    ),
    ?assertError(
        #{
            ?BT_CLASS_TAG_KEY := _,
            error := #beamtalk_error{
                kind = compile_error,
                selector = 'precheckCompile:source:',
                details = #{receiver := 'Counter', method := bad},
                message =
                    {beamtalk_string,
                        <<"Counter precheckCompile:source: failed: Line 1: bad token">>}
            }
        },
        beamtalk_refactor_support:raise_in_context(Err, 'Counter', 'precheckCompile:source:', bad)
    ).

receiver_class_error_keeps_message_test() ->
    Err = beamtalk_error:with_message(
        beamtalk_error:new(reload_failed, 'Shape'), <<"rejected: names users">>
    ),
    ?assertError(
        #{
            ?BT_CLASS_TAG_KEY := _,
            error := #beamtalk_error{
                selector = reload,
                details = #{receiver := 'Shape'},
                message = {beamtalk_string, <<"rejected: names users">>}
            }
        },
        beamtalk_refactor_support:raise_in_context(Err, 'Shape', reload, undefined)
    ).

existing_selector_and_details_are_kept_test() ->
    Err0 = beamtalk_error:with_message(
        beamtalk_error:new(reload_failed, 'Shape'), <<"rejected: names users">>
    ),
    Err = (beamtalk_error:with_selector(Err0, 'rejectedReload'))#beamtalk_error{
        message = {beamtalk_string, <<"rejected: names users">>},
        details = #{receiver => 'Circle', method => area, users => [a, b]}
    },
    ?assertError(
        #{
            ?BT_CLASS_TAG_KEY := _,
            error := #beamtalk_error{
                selector = 'rejectedReload',
                details = #{receiver := 'Circle', method := area, users := [a, b]}
            }
        },
        beamtalk_refactor_support:raise_in_context(Err, 'Shape', reload, perimeter)
    ).

protocol_reload_error_keeps_message_test() ->
    %% The protocol-reload fan-out raises class 'Protocol' errors (see
    %% beamtalk_repl_loader_protocol); they already name the protocol.
    Err = beamtalk_error:with_message(
        beamtalk_error:new(runtime_error, 'Protocol'),
        <<"Protocol reload rejected for 'Comparable': 2 user(s) failed to recompile">>
    ),
    ?assertError(
        #{
            ?BT_CLASS_TAG_KEY := _,
            error := #beamtalk_error{
                kind = runtime_error,
                selector = reload,
                message =
                    {beamtalk_string,
                        <<"Protocol reload rejected for 'Comparable': 2 user(s) failed to recompile">>}
            }
        },
        beamtalk_refactor_support:raise_in_context(Err, 'Comparable', reload, undefined)
    ).
